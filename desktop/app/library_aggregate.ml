open! Core
module P = Agent_protocol
module Service = Library_service
module Authority = Service.Scope
module Profile = Library_hosts.Profile

type workspace =
  | Authorized_catalog
  | Configured of P.Id.Workspace_definition.t
  | Embedded_workspace

type source =
  { selection : Library_hosts.selection
  ; authority : Authority.t option
  }

let source selection authority = { selection; authority }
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

let same_source t other =
  let approval =
    match t.selection, other.selection with
    | This_mac, This_mac -> true
    | Named a, Named b ->
      Result.equal Bool.equal (fun _ _ -> false) (Profile.same_approval a b) (Ok true)
    | _ -> false
  in
  approval && Option.equal phys_equal t.authority other.authority
;;

let unavailable () =
  P.Error.create
    Interrupted
    ~message:"This runtime’s catalog is disconnected. Reconnect in Runtime hosts."
    ~retryable:true
    ()
;;

let denied () =
  P.Error.create
    Permission_denied
    ~message:"This account cannot read the requested catalog."
    ~retryable:false
    ()
;;

let active t = Option.exists t.authority ~f:Authority.is_current

let catalog t ~workspace ~archive =
  let open Result.Let_syntax in
  let%bind authority =
    match t.authority with
    | Some authority when Authority.is_current authority -> Ok authority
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
      let%map _ = Service.workspace authority id in
      Some id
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

let permission row =
  if
    row.summary.archived
    || (not (P.Session_lifecycle.Result.Admission.equal row.summary.admission Automatic))
    || not (active row.source && approval_visible row.source)
  then None
  else (
    match row.summary.session.observed_state with
    | Waiting_for_permission id -> Some id
    | _ -> None)
;;

let admit row ~still_selected =
  let open Result.Let_syntax in
  let%bind authority =
    match row.source.authority with
    | Some authority when still_selected () ->
      Ok (Authority.restrict authority ~current:still_selected)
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
  ; total : int
  ; running : int
  ; needs_input : int
  }

type cursor =
  { lanes : lane list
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

let first sources ~workspace ~filter =
  let lanes =
    List.map sources ~f:(fun source ->
      { source; pending = []; progress = First; total = 0; running = 0; needs_input = 0 })
  in
  { lanes; workspace; filter }
;;

let running row =
  match row.summary.session.observed_state with
  | Running_turn _ -> true
  | _ -> false
;;

let fail lane error = { lane with pending = []; progress = Failed error }

let refill lane ~workspace ~(filter : Library_browser.filter) progress =
  let read () =
    let open Result.Let_syntax in
    let archive : P.Session_catalog_query.Archive_filter.t =
      match filter with
      | Archived -> Archived
      | All | Running | Needs_input -> Active
    in
    let%bind authority, query = catalog lane.source ~workspace ~archive in
    let%bind () =
      match filter with
      | Needs_input when not (approval_visible lane.source) -> Error (denied ())
      | _ -> Ok ()
    in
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
  match lane.progress with
  | Failed _ -> lane
  | _ when active lane.source -> lane
  | _ -> fail lane (unavailable ())
;;

let read t =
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
    match lane.progress with
    | Failed _ -> false
    | _ -> active lane.source
  in
  let valid = List.filter lanes ~f:readable in
  let complete lane =
    match lane.progress with
    | End -> true
    | _ -> false
  in
  let count ~eligible ~f =
    let total = List.sum (module Int) (List.filter valid ~f:eligible) ~f in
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
        (List.exists valid ~f:(fun lane ->
           can_refill lane || not (List.is_empty lane.pending)))
        { page.cursor with lanes }
  }
;;
