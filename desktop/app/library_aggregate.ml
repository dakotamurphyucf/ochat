open! Core
module P = Agent_protocol
module Service = Library_service
module Authority = Service.Scope
module Activity = Service.Catalog_activity
module Source = Library_aggregate_source
open Source

type workspace = Source.workspace =
  | Authorized_catalog
  | Configured of P.Id.Workspace_definition.t
  | Embedded_workspace

type source = Source.source

let equal_workspace = Source.equal_workspace
let source = Source.source
let selection = Source.selection
let label = Source.label
let is_local = Source.is_local
let same_source = Source.same_source
let catalog = Source.catalog

type row =
  { source : source
  ; summary : P.Session_catalog.t
  ; reference : P.Session_ref.t
  ; configured_workspace_name : string option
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

let permission row =
  if
    row.summary.archived
    || not (P.Session_lifecycle.Result.Admission.equal row.summary.admission Automatic)
  then None
  else Activity.pending (activity row)
;;

let workspace_name row =
  if
    active row.source
    && Option.exists row.source.authority ~f:(fun authority ->
      Authority.has_scope authority List_workspaces)
  then row.configured_workspace_name
  else None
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
  ; workspace_names : (P.Id.Workspace_definition.t * string) list option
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
  ; workspace_names = None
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
let fail lane error = { lane with pending = []; loaded = None; progress = Failed error }

let workspace_names lane authority sessions =
  match lane.workspace_names with
  | Some _ as cached -> cached
  | None ->
    let has_configured_workspace (row : P.Session_catalog.t) =
      Option.is_some (Service.original_workspace_id row.session)
    in
    if
      Authority.has_scope authority List_workspaces
      && List.exists sessions ~f:has_configured_workspace
    then (
      (* Labels are supplemental metadata. One bounded list on this exact
         retained lane supplies names throughout its traversal. *)
      let page = { P.Page.Request.limit = 32; cursor = None } in
      let visible =
        Result.ok (Service.workspaces authority page)
        |> Option.value_map ~default:[] ~f:(fun page ->
          List.filter_map page.items ~f:(fun offered ->
            Option.map (Service.Offered.row offered) ~f:(fun (row : P.Workspace.t) ->
              ( row.id
              , Library_browser.workspace_label ~legacy:lane.source.legacy_labels row ))))
      in
      Some visible)
    else None
;;

let refill lane ~workspace ~(filter : Library_browser.filter) progress =
  let read () =
    let open Result.Let_syntax in
    let%bind authority, query = source_query lane.source ~workspace ~filter in
    let%bind page =
      Service.sessions
        authority
        { query with page = { query.page with cursor = progress } }
    in
    let workspace_names = workspace_names lane authority page.items in
    let updated = ref lane in
    let%map () =
      Authority.publish authority (fun () ->
        let rows =
          List.map page.items ~f:(fun summary ->
            let configured_workspace_name =
              Option.bind (Service.original_workspace_id summary.session) ~f:(fun id ->
                List.Assoc.find
                  (Option.value workspace_names ~default:[])
                  ~equal:P.Id.Workspace_definition.equal
                  id)
            in
            { source = lane.source
            ; summary
            ; reference = reference_for authority summary
            ; configured_workspace_name
            })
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
           ; workspace_names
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

module Search = Library_aggregate_search
