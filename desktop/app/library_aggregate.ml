open! Core
module P = Agent_protocol
module Service = Library_service
module Authority = Service.Scope
module Activity = Service.Catalog_activity
module Profile = Library_hosts.Profile

type workspace =
  | Authorized_catalog
  | Configured of P.Id.Workspace_definition.t
  | Embedded_workspace
[@@deriving equal]

type source =
  { selection : Library_hosts.selection
  ; authority : Authority.t option
  ; still_current : unit -> bool
  }

let source ?(still_current = fun () -> true) selection authority =
  { selection; authority; still_current }
;;

let selection t = t.selection

let label t =
  match t.selection with
  | This_mac -> "This Mac"
  | Named profile -> Profile.name profile
;;

let is_local t =
  match t.selection with
  | This_mac -> true
  | Named _ -> false
;;

let same_selection (a : Library_hosts.selection) (b : Library_hosts.selection) =
  match a, b with
  | Library_hosts.This_mac, This_mac -> true
  | Named a, Named b ->
    Result.equal Bool.equal (fun _ _ -> false) (Profile.same_approval a b) (Ok true)
  | _ -> false
;;

let same_source t other =
  same_selection t.selection other.selection
  && Option.equal phys_equal t.authority other.authority
;;

type 'token point =
  | Start
  | Token of 'token
  | Exhausted
  | Lost

type 'token saved_lane =
  { selection : Library_hosts.selection
  ; identity : Authority.identity option
  ; point : 'token point
  ; lookahead : 'token option Library_lookahead.position option
  }

let detach (source : source) point ~loaded ~remaining =
  { selection = source.selection
  ; identity = Option.map source.authority ~f:Authority.identity
  ; point
  ; lookahead =
      (if remaining = 0
       then None
       else Option.map loaded ~f:(fun page -> Library_lookahead.position page ~remaining))
  }
;;

let unavailable () =
  P.Error.create
    Interrupted
    ~message:"This runtime’s catalog is disconnected. Reconnect in Runtime hosts."
    ~retryable:true
    ()
;;

let denied ?(message = "This account cannot read the requested catalog.") () =
  P.Error.create Permission_denied ~message ~retryable:false ()
;;

let active t = t.still_current () && Option.exists t.authority ~f:Authority.is_current

let rebound (saved : _ saved_lane) sources =
  let current =
    List.find sources ~f:(fun (source : source) ->
      same_selection saved.selection source.selection && active source)
  in
  match current, saved.identity with
  | Some source, Some identity ->
    if Option.exists source.authority ~f:(fun a -> Authority.matches_identity a identity)
    then Ok source
    else Error (denied ~message:"The original catalog account is no longer available." ())
  | _ -> Error (unavailable ())
;;

let catalog t ~workspace ~archive =
  let open Result.Let_syntax in
  let%bind authority =
    match t.authority with
    | Some authority when active t ->
      Ok (Authority.restrict authority ~current:t.still_current)
    | Some _ | None -> Error (unavailable ())
  in
  let%map workspace_id =
    match workspace with
    | Authorized_catalog -> Ok None
    | Embedded_workspace when is_local t -> Ok None
    | Embedded_workspace ->
      Error
        (P.Error.create
           Workspace_not_found
           ~message:"The local workspace is only available on This Mac."
           ~retryable:false
           ())
    | Configured id ->
      let%bind workspace = Service.workspace authority id in
      (match Service.Offered.row workspace with
       | Some workspace when P.Id.Workspace_definition.equal id workspace.id ->
         Ok (Some id)
       | _ -> Error (denied ()))
  in
  ( authority
  , Service.catalog_query
      ~organization:P.Session_organization.Query.default
      ~workspace_id
      ~archive )
;;

type row =
  { source : source
  ; summary : P.Session_catalog.t
  ; reference : P.Session_ref.t
  }

let reference_for authority (summary : P.Session_catalog.t) =
  P.Session_ref.create
    ~server_id:(Authority.server_id authority)
    ~session_id:summary.session.id
;;

let reference row = row.reference

let row_key row =
  let reference = reference row in
  let label = label row.source in
  sprintf
    "%s:%s:%s:%d"
    (P.Id.Server.to_string (P.Session_ref.server_id reference))
    (P.Id.Session.to_string (P.Session_ref.session_id reference))
    label
    row.summary.session.generation
;;

let approval_visible t =
  Option.exists t.authority ~f:(fun authority ->
    Authority.has_scope authority View_security_state)
;;

let activity row =
  Activity.project
    ~view_security_state:(active row.source && approval_visible row.source)
    row.summary.session
;;

let require_filter_grant (filter : Library_browser.filter) authority =
  match filter with
  | All | Running | Archived -> Ok ()
  | Needs_input -> Activity.require_security authority
;;

let source_query ?(current = fun () -> true) source ~workspace ~filter =
  let open Result.Let_syntax in
  let archive : P.Session_catalog_query.Archive_filter.t =
    match (filter : Library_browser.filter) with
    | Archived -> Archived
    | All | Running | Needs_input -> Active
  in
  let%bind authority, query = catalog source ~workspace ~archive in
  let authority = Authority.restrict authority ~current in
  let%map () = require_filter_grant filter authority in
  authority, query
;;

let missing_position = function
  | Error error -> error
  | Ok (authority, _)
    when Authority.is_verified authority
         && not (Service.Selection.can_read_transcript authority) -> denied ()
  | Ok _ ->
    P.Error.create
      Conflict
      ~message:"No saved page position for this runtime. Refresh to include it."
      ~retryable:true
      ()
;;

let permission row =
  if
    row.summary.archived
    || not (P.Session_lifecycle.Result.Admission.equal row.summary.admission Automatic)
  then None
  else Activity.pending (activity row)
;;

let can_open row =
  active row.source
  && Option.exists row.source.authority ~f:(fun authority ->
    Service.Selection.can_open_catalog_row authority row.summary)
;;

let admit row ~still_selected =
  let open Result.Let_syntax in
  let%bind authority =
    match row.source.authority with
    | Some authority when active row.source && still_selected () ->
      Ok
        (Authority.restrict authority ~current:(fun () ->
           row.source.still_current () && still_selected ()))
    | _ -> Error (unavailable ())
  in
  let%bind selection = Service.Selection.for_catalog_row authority row.summary in
  Service.Selection.admission selection
;;

type progress =
  | First
  | Next of P.Page.Cursor.t
  | End
  | Failed of P.Error.t

type lane =
  { source : source
  ; pending : row list
  ; progress : progress
  ; loaded : P.Page.Cursor.t option Library_lookahead.t option
  ; counts_complete : bool
  ; total : int
  ; running : int
  ; needs_input : int
  }

type cursor =
  { lanes : lane list
  ; workspace : workspace
  ; filter : Library_browser.filter
  }

type position =
  { lanes : P.Page.Cursor.t saved_lane list
  ; workspace : workspace
  ; filter : Library_browser.filter
  }

type count =
  | Complete of int
  | At_least of int

type page =
  { rows : row list
  ; cursor : cursor
  }

type presentation =
  { rows : row list
  ; total : count
  ; running : count
  ; needs_input : count
  ; unavailable : (source * P.Error.t) list
  ; next : cursor option
  }

let lane source progress ~counts_complete =
  { source
  ; pending = []
  ; progress
  ; loaded = None
  ; counts_complete
  ; total = 0
  ; running = 0
  ; needs_input = 0
  }
;;

let first sources ~workspace ~filter : cursor =
  { lanes = List.map sources ~f:(fun source -> lane source First ~counts_complete:true)
  ; workspace
  ; filter
  }
;;

let position (cursor : cursor) : position =
  let lanes =
    List.map cursor.lanes ~f:(fun lane ->
      let point =
        match lane.progress with
        | First -> Start
        | Next token -> Token token
        | End -> Exhausted
        | Failed _ -> Lost
      in
      detach lane.source point ~loaded:lane.loaded ~remaining:(List.length lane.pending))
  in
  { lanes; workspace = cursor.workspace; filter = cursor.filter }
;;

let row_locator row =
  [%sexp
    (row.reference : P.Session_ref.t)
  , (row.summary.session.generation : int)
  , (row.summary.session.updated_at : P.Timestamp.t)]
;;

let running row = Activity.is_running (activity row)

let cursor_conflict (error : P.Error.t) =
  P.Error.equal_code error.code Conflict
  &&
  match error.data with
  | `Object fields ->
    (match List.Assoc.find fields ~equal:String.equal "refresh_required" with
     | Some `True -> true
     | _ -> false)
  | _ -> false
;;

let fail lane error = { lane with pending = []; loaded = None; progress = Failed error }

let refill lane ~workspace ~(filter : Library_browser.filter) progress =
  let read () =
    let open Result.Let_syntax in
    let%bind authority, query = source_query lane.source ~workspace ~filter in
    let%bind page =
      Service.sessions
        authority
        { query with page = { query.page with cursor = progress } }
    in
    let updated = ref lane in
    let%map () =
      Authority.publish authority (fun () ->
        let rows =
          List.map page.items ~f:(fun summary ->
            { source = lane.source; summary; reference = reference_for authority summary })
        in
        let waiting row = Option.is_some (permission row) in
        let pending =
          match filter with
          | All | Archived -> rows
          | Running -> List.filter rows ~f:running
          | Needs_input -> List.filter rows ~f:waiting
        in
        let loaded = Library_lookahead.loaded progress pending ~locator:row_locator in
        let progress =
          match page.next_cursor with
          | None -> End
          | Some cursor ->
            if Option.exists progress ~f:(P.Page.Cursor.equal cursor)
            then
              Failed
                (P.Error.invalid_request "The runtime did not advance its catalog page.")
            else Next cursor
        in
        updated
        := { lane with
             pending
           ; progress
           ; loaded = Some loaded
           ; total = lane.total + List.length rows
           ; running = lane.running + List.count rows ~f:running
           ; needs_input = lane.needs_input + List.count rows ~f:waiting
           })
    in
    !updated
  in
  match read () with
  | Ok result -> result
  | Error error -> fail lane error
;;

let resume (saved : position) sources : cursor =
  let lanes =
    Eio.Fiber.List.map
      (fun (previous : _ saved_lane) ->
         match rebound previous sources with
         | Error error ->
           lane (source previous.selection None) (Failed error) ~counts_complete:false
         | Ok source ->
           let progress =
             match previous.point with
             | Start -> First
             | Token token -> Next token
             | Exhausted -> End
             | Lost ->
               Failed
                 (missing_position
                    (source_query source ~workspace:saved.workspace ~filter:saved.filter))
           in
           let cursor =
             lane
               source
               progress
               ~counts_complete:
                 (match progress with
                  | First -> true
                  | _ -> false)
           in
           (match previous.lookahead with
            | None -> cursor
            | Some position ->
              let refreshed =
                refill
                  cursor
                  ~workspace:saved.workspace
                  ~filter:saved.filter
                  (Library_lookahead.request position)
              in
              (match refreshed.progress with
               | Failed _ -> refreshed
               | First | Next _ | End ->
                 (match
                    Library_lookahead.resume
                      position
                      refreshed.pending
                      ~locator:row_locator
                  with
                  | Ok pending -> { refreshed with pending }
                  | Error error -> fail refreshed error))))
      saved.lanes
  in
  { lanes; workspace = saved.workspace; filter = saved.filter }
;;

let compare_rows a b =
  match P.Timestamp.compare b.summary.session.updated_at a.summary.session.updated_at with
  | 0 ->
    (match P.Session_ref.compare (reference a) (reference b) with
     | 0 -> String.compare (label a.source) (label b.source)
     | order -> order)
  | order -> order
;;

let can_refill lane =
  List.is_empty lane.pending
  &&
  match lane.progress with
  | First | Next _ -> true
  | End | Failed _ -> false
;;

let fence lane =
  match lane.progress, lane.source.authority with
  | Failed _, None -> lane
  | _ when active lane.source -> lane
  | _ -> fail lane (unavailable ())
;;

let lane_conflict lane =
  match lane.progress with
  | Failed error -> cursor_conflict error
  | First | Next _ | End -> false
;;

let read (t : cursor) =
  (* A sparse filter cannot scan an unbounded host catalog in one action. An
     empty frontier with an unseen head ends this page before a lower-ranked
     row from another host is emitted. The next action resumes exact cursors. *)
  let rec loop lanes remaining rows =
    let lanes = List.map lanes ~f:(fun (lane, used) -> fence lane, used) in
    if remaining = 0
    then lanes, rows
    else if List.exists lanes ~f:(fun (lane, used) -> can_refill lane && used >= 2)
    then lanes, rows
    else if List.exists lanes ~f:(fun (lane, _) -> can_refill lane)
    then (
      let refill (lane, used) =
        match lane.pending, lane.progress with
        | [], First -> refill lane ~workspace:t.workspace ~filter:t.filter None, used + 1
        | [], Next cursor ->
          refill lane ~workspace:t.workspace ~filter:t.filter (Some cursor), used + 1
        | _ -> lane, used
      in
      loop (Eio.Fiber.List.map refill lanes) remaining rows)
    else (
      let head =
        List.filter_map lanes ~f:(fun (lane, _) -> List.hd lane.pending)
        |> List.min_elt ~compare:compare_rows
      in
      match head with
      | None -> lanes, rows
      | Some head ->
        let lanes =
          List.map lanes ~f:(fun (lane, used) ->
            match lane.pending with
            | candidate :: pending when phys_equal candidate head ->
              { lane with pending }, used
            | _ -> lane, used)
        in
        loop lanes (remaining - 1) (head :: rows))
  in
  let lanes, rows = loop (List.map t.lanes ~f:(fun lane -> lane, 0)) 10 [] in
  { rows = List.rev rows; cursor = { t with lanes = List.map lanes ~f:fst } }
;;

let current (page : page) =
  let lanes = List.map page.cursor.lanes ~f:fence in
  let readable lane =
    active lane.source
    &&
    match lane.progress with
    | Failed error -> cursor_conflict error
    | First | Next _ | End -> true
  in
  let valid = List.filter lanes ~f:readable in
  let complete lane =
    match lane.progress with
    | End -> lane.counts_complete
    | _ -> false
  in
  let count ~eligible ~f =
    let counted =
      List.filter valid ~f:(fun lane -> eligible lane && not (lane_conflict lane))
    in
    let total = List.sum (module Int) counted ~f in
    if List.for_all lanes ~f:(fun lane -> complete lane && eligible lane)
    then Complete total
    else At_least total
  in
  let available (row : row) =
    List.exists valid ~f:(fun lane -> phys_equal lane.source row.source)
  in
  { rows = List.filter page.rows ~f:available
  ; total = count ~eligible:(Fn.const true) ~f:(fun lane -> lane.total)
  ; running = count ~eligible:(Fn.const true) ~f:(fun lane -> lane.running)
  ; needs_input =
      count
        ~eligible:(fun lane -> approval_visible lane.source)
        ~f:(fun lane -> lane.needs_input)
  ; unavailable =
      List.filter_map lanes ~f:(fun lane ->
        match lane.progress with
        | Failed error -> Some (lane.source, error)
        | _ -> None)
  ; next =
      Option.some_if
        ((not (List.exists lanes ~f:lane_conflict))
         && List.exists valid ~f:(fun lane ->
           can_refill lane || not (List.is_empty lane.pending)))
        { page.cursor with lanes }
  }
;;

let preserve_on_conflict ~previous ~attempted =
  let attempted = List.map attempted.cursor.lanes ~f:fence in
  Option.some_if
    (List.exists attempted ~f:lane_conflict)
    { previous with
      cursor =
        { previous.cursor with
          lanes =
            List.map previous.cursor.lanes ~f:(fun lane ->
              match
                List.find attempted ~f:(fun candidate ->
                  phys_equal candidate.source lane.source)
              with
              | Some { progress = Failed error; _ } -> fail lane error
              | _ -> lane)
        }
    }
;;

module Search = struct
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

  let capture sources ~workspace ~filter ~current =
    { sources; workspace; filter; current }
  ;;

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
    source_query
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
end
