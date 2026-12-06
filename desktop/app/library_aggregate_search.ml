open! Core
module P = Agent_protocol
module Service = Library_service
module Authority = Service.Scope
module Activity = Service.Catalog_activity
open Library_aggregate_source
module Results = Launcher_search_results
module Lifecycle = P.Session_lifecycle

type item =
  { source : source
  ; authority : Authority.t
  ; result : Results.item
  ; filter : Library_browser.filter
  }

type progress =
  | First
  | Next of Results.position
  | Done
  | Error of P.Error.t

type lane =
  { source : source
  ; progress : progress
  ; pending : item list
  ; loaded : Results.position option Library_lookahead.t option
  }

type scope =
  { workspace : workspace
  ; filter : Library_browser.filter
  ; current : unit -> bool
  ; sources : source list
  }

type cursor =
  { scope : scope
  ; term : P.Search_term.t
  ; lanes : lane list
  }

type position =
  { workspace : workspace
  ; filter : Library_browser.filter
  ; term : P.Search_term.t
  ; lanes : Results.position saved_lane list
  }

type page =
  { items : item list
  ; lanes : lane list
  ; origin : cursor
  }

type presentation =
  { items : item list
  ; unavailable : (source * P.Error.t) list
  ; next : cursor option
  }

let capture sources ~workspace ~filter ~current = { sources; workspace; filter; current }
let is_current t = t.current ()
let is_readable (item : item) = active item.source && Results.can_open item.result
let origin (item : item) = label item.source
let result item = item.result

let key item =
  let reference = Results.reference item.result in
  sprintf
    "%s:%s:%s:%d"
    (P.Id.Server.to_string (P.Session_ref.server_id reference))
    (P.Id.Session.to_string (P.Session_ref.session_id reference))
    (origin item)
    (Results.generation item.result)
;;

let eligible (item : item) =
  match item.filter with
  | All | Archived -> Ok true
  | Needs_input | Running ->
    let open Result.Let_syntax in
    let%map session, lifecycle =
      Service.session_status item.authority (Results.reference item.result)
    in
    Int.equal session.generation (Results.generation item.result)
    && Lifecycle.Result.Status.equal (Lifecycle.Observation.status lifecycle) Active
    &&
    let activity = Activity.for_scope item.authority session in
    (match item.filter with
     | Running -> Activity.is_running activity
     | Needs_input ->
       Option.is_some (Activity.pending activity)
       && Lifecycle.Result.Admission.equal
            (Lifecycle.Observation.admission lifecycle)
            Automatic
     | All | Archived -> false)
;;

let lane source progress = { source; progress; pending = []; loaded = None }
let item_locator item = Results.locator item.result

let first scope ~term =
  { scope; term; lanes = List.map scope.sources ~f:(fun source -> lane source First) }
;;

let position (cursor : cursor) : position =
  let lanes =
    List.map cursor.lanes ~f:(fun lane ->
      let point =
        match lane.progress with
        | First -> Start
        | Next token -> Token token
        | Done -> Exhausted
        | Error _ -> Lost
      in
      detach lane.source point ~loaded:lane.loaded ~remaining:(List.length lane.pending))
  in
  { workspace = cursor.scope.workspace
  ; filter = cursor.scope.filter
  ; term = cursor.term
  ; lanes
  }
;;

let fail lane error = { lane with progress = Error error; pending = []; loaded = None }

let source_query (scope : scope) source =
  Library_aggregate_source.source_query
    source
    ~current:scope.current
    ~workspace:scope.workspace
    ~filter:scope.filter
;;

let refill t (lane : lane) progress =
  let read () =
    let open Result.Let_syntax in
    let filter = t.scope.filter in
    let%bind authority, query = source_query t.scope lane.source in
    let%bind cursor =
      match progress with
      | None -> Results.start authority query ~term:t.term
      | Some saved -> Results.resume authority query ~term:t.term saved
    in
    let%bind page = Results.page cursor in
    let items =
      List.map page.items ~f:(fun result ->
        { source = lane.source; authority; result; filter })
    in
    let%map pending =
      Result.all
        (List.map items ~f:(fun item ->
           Result.map (eligible item) ~f:(fun allowed -> Option.some_if allowed item)))
      |> Result.map ~f:List.filter_opt
    in
    { lane with
      pending
    ; progress =
        Option.value_map page.next ~default:Done ~f:(fun token ->
          Next (Results.position token))
    ; loaded = Some (Library_lookahead.loaded progress pending ~locator:item_locator)
    }
  in
  match read () with
  | Ok lane -> lane
  | Error error -> fail lane error
;;

let resume (scope : scope) (saved : position) : cursor =
  let scope = { scope with workspace = saved.workspace; filter = saved.filter } in
  let cursor = { scope; term = saved.term; lanes = [] } in
  let lanes =
    Eio.Fiber.List.map
      (fun (previous : _ saved_lane) ->
         match rebound previous scope.sources with
         | Error error -> lane (source previous.selection None) (Error error)
         | Ok source ->
           let progress =
             match previous.point with
             | Start -> First
             | Token token -> Next token
             | Exhausted -> Done
             | Lost -> Error (missing_position (source_query scope source))
           in
           let lane = lane source progress in
           (match previous.lookahead with
            | None -> lane
            | Some position ->
              let refreshed = refill cursor lane (Library_lookahead.request position) in
              (match refreshed.progress with
               | Error _ -> refreshed
               | First | Next _ | Done ->
                 (match
                    Library_lookahead.resume
                      position
                      refreshed.pending
                      ~locator:item_locator
                  with
                  | Ok pending -> { refreshed with pending }
                  | Error error -> fail refreshed error))))
      saved.lanes
  in
  { cursor with lanes }
;;

let fence (lane : lane) =
  match lane.progress, lane.source.authority with
  | Error _, None -> lane
  | _ when active lane.source -> lane
  | _ -> fail lane (unavailable ())
;;

let read (t : cursor) =
  let lanes =
    Eio.Fiber.List.map
      (fun lane ->
         let lane = fence lane in
         match lane.progress, lane.pending with
         | First, [] -> refill t lane None
         | Next token, [] -> refill t lane (Some token)
         | _ -> lane)
      t.lanes
  in
  let rec collect lanes remaining acc =
    let progressed = ref false in
    let lanes, remaining, acc =
      List.fold_map lanes ~init:(remaining, acc) ~f:(fun (remaining, acc) lane ->
        match lane.pending with
        | item :: pending when remaining > 0 ->
          progressed := true;
          (remaining - 1, item :: acc), { lane with pending }
        | _ -> (remaining, acc), lane)
      |> fun ((remaining, acc), lanes) -> lanes, remaining, acc
    in
    if remaining = 0 || not !progressed
    then lanes, List.rev acc
    else collect lanes remaining acc
  in
  let lanes, items = collect lanes 12 [] in
  { items; lanes; origin = t }
;;

let current (page : page) =
  let lanes = List.map page.lanes ~f:fence in
  let lane_conflict (lane : lane) =
    match lane.progress with
    | Error error -> cursor_conflict error
    | First | Next _ | Done -> false
  in
  let visible (item : item) =
    is_readable item
    && List.exists lanes ~f:(fun lane ->
      phys_equal lane.source item.source
      &&
      match lane.progress with
      | Error error -> cursor_conflict error
      | First | Next _ | Done -> true)
  in
  { items = List.filter page.items ~f:visible
  ; unavailable =
      List.filter_map lanes ~f:(fun lane ->
        match lane.progress with
        | Error error -> Some (lane.source, error)
        | _ -> None)
  ; next =
      Option.some_if
        ((not (List.exists lanes ~f:lane_conflict))
         && List.exists lanes ~f:(fun lane ->
           (not (List.is_empty lane.pending))
           ||
           match lane.progress with
           | First | Next _ -> true
           | _ -> false))
        { page.origin with lanes }
  }
;;

let preserve_on_conflict ~(previous : page) ~(attempted : page) =
  let attempted = List.map attempted.lanes ~f:fence in
  let has_conflict =
    List.exists attempted ~f:(fun lane ->
      match lane.progress with
      | Error error -> cursor_conflict error
      | First | Next _ | Done -> false)
  in
  Option.some_if
    has_conflict
    { previous with
      lanes =
        List.map previous.lanes ~f:(fun lane ->
          match
            List.find attempted ~f:(fun candidate ->
              phys_equal candidate.source lane.source)
          with
          | Some ({ progress = Error _; _ } as failed) -> failed
          | _ -> lane)
    }
;;

let admit item ~still_selected =
  let open Result.Let_syntax in
  let authority = Authority.restrict item.authority ~current:still_selected in
  let%bind () = Authority.check authority in
  let%bind accepted = eligible { item with authority } in
  if accepted
  then Results.admit item.result ~still_current:still_selected
  else
    Error (P.Error.invalid_request "This session no longer matches the current filter.")
;;
