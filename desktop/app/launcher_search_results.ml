open! Core
module P = Agent_protocol
module Service = Library_service

type target =
  | Catalog of
      { generation : int
      ; query : P.Session.List_request.t
      ; term : P.Search_term.t
      }
  | Passage of Service.Search.t * P.Search_hit.t

type item =
  { scope : Service.Scope.t
  ; reference : P.Session_ref.t
  ; title : string
  ; workspace : string option
  ; target : target
  }

type progress =
  | First
  | Next of P.Page.Cursor.t
  | Done

type position =
  { names : progress
  ; passages : progress
  }

type cursor =
  { scope : Service.Scope.t
  ; catalog : P.Session.List_request.t
  ; term : P.Search_term.t
  ; search : Service.Search.t
  ; position : position
  }

type t =
  { items : item list
  ; more : bool
  ; next : cursor option
  }

let reference t = t.reference
let title t = t.title
let can_open (t : item) = Service.Selection.can_read_transcript t.scope

let workspace_name (t : item) ~embedded =
  if Service.Scope.has_scope t.scope List_workspaces
  then (
    match t.workspace, (Service.Scope.identity t.scope).approval with
    | Some "embedded.workspace", Embedded -> Option.first_some embedded t.workspace
    | _ -> t.workspace)
  else None
;;

let generation t =
  match t.target with
  | Catalog { generation; _ } -> generation
  | Passage (_, hit) -> P.Search_hit.generation hit
;;

let locator t =
  let target =
    match t.target with
    | Catalog _ -> Sexp.Atom "catalog"
    | Passage (_, hit) ->
      [%sexp
        "passage"
      , (P.Search_hit.session_revision hit : int64)
      , (P.Search_hit.history_id hit : P.History.Id.t)
      , (P.Search_hit.content_revision hit : P.History.Content_revision.t)
      , (P.Search_hit.part_index hit : int)]
  in
  [%sexp (t.reference : P.Session_ref.t), (generation t : int), (target : Sexp.t)]
;;

let excerpt t =
  match t.target with
  | Catalog _ -> None
  | Passage (_, hit) -> Some (P.Search_snippet.text (P.Search_hit.snippet hit))
;;

let workspace_rows scope (catalog : P.Session.List_request.t) =
  match catalog.workspace_id with
  | Some id -> Service.workspace scope id |> Result.ok |> Option.to_list
  | None ->
    P.Page.Request.create ~limit:64 ()
    |> Result.bind ~f:(Service.workspaces scope)
    |> Result.ok
    |> Option.value_map ~default:[] ~f:(fun page -> page.P.Page.items)
;;

let advance before = function
  | Some token when not (Option.equal P.Page.Cursor.equal before (Some token)) ->
    Ok (Next token)
  | None -> Ok Done
  | Some _ ->
    Error (P.Error.invalid_request "The runtime did not advance its search page.")
;;

let fetch progress ~read ~items ~next =
  let open Result.Let_syntax in
  match progress with
  | Done -> Ok ([], Done, None)
  | First | Next _ ->
    let position =
      match progress with
      | Next cursor -> Some cursor
      | _ -> None
    in
    let%bind page = read position in
    let%map progress = advance position (next page) in
    items page, progress, position
;;

let page (cursor : cursor) =
  let open Result.Let_syntax in
  let { scope; catalog; term; search; position = { names; passages } } = cursor in
  let limit = 13 in
  let%bind page = P.Page.Request.create ~limit () in
  let query cursor = { catalog with page = { page with cursor } } in
  let%bind names, next_names, name_cursor =
    fetch
      names
      ~read:(fun cursor -> Service.sessions scope (query cursor))
      ~items:(fun page -> page.P.Page.items)
      ~next:(fun page -> page.P.Page.next_cursor)
  in
  let%bind hits, next_passages, _ =
    fetch
      passages
      ~read:(Service.Search.page search)
      ~items:P.Search_page.hits
      ~next:P.Search_page.next_cursor
  in
  let matching_hit (row : P.Session_catalog.t) hit =
    P.Id.Session.equal
      row.session.id
      (P.Session_ref.session_id (P.Search_hit.session hit))
    && Int.equal row.session.generation (P.Search_hit.generation hit)
  in
  let matches_name row =
    Service.matches_name_or_tag row ~term:(P.Search_term.text term)
  in
  (* Workspace names are optional catalog metadata. Use one bounded read from
     the same authority and match typed workspace IDs, independent of paging. *)
  let workspaces =
    if
      Service.Scope.has_scope scope List_workspaces
      && List.exists names ~f:(fun row ->
        Option.is_some (Service.original_workspace_id row.session)
        && matches_name row
        && not (List.exists hits ~f:(matching_hit row)))
    then workspace_rows scope catalog |> List.filter_map ~f:Service.Offered.row
    else []
  in
  let%bind () = Service.Scope.check scope in
  let workspace_name session =
    Option.bind (Service.original_workspace_id session) ~f:(fun id ->
      List.find_map workspaces ~f:(fun (row : P.Workspace.t) ->
        let name = String.strip row.name in
        Option.some_if
          (P.Id.Workspace_definition.equal row.id id
           && (not (String.is_empty name))
           && (not (String.contains name '\000'))
           && String.Utf8.is_valid name)
          name))
  in
  let for_row (row : P.Session_catalog.t) =
    let reference =
      P.Session_ref.create
        ~server_id:(Service.Scope.server_id scope)
        ~session_id:row.session.id
    in
    let title =
      Option.filter row.session.spec.display_name ~f:(fun name ->
        String.length name <= 4080
        && (not (String.is_empty (String.strip name)))
        && String.Utf8.is_valid name
        && not (String.contains name '\000'))
      |> Option.value ~default:(P.Id.Session.to_string row.session.id)
    in
    match List.find hits ~f:(matching_hit row) with
    | Some hit ->
      Some { scope; reference; title; workspace = None; target = Passage (search, hit) }
    | None when matches_name row ->
      Some
        { scope
        ; reference
        ; title
        ; workspace = workspace_name row.session
        ; target =
            Catalog
              { generation = row.session.generation; query = query name_cursor; term }
        }
    | None -> None
  in
  let catalog_items = List.filter_map names ~f:for_row in
  let extra =
    List.fold hits ~init:[] ~f:(fun acc hit ->
      let reference = P.Search_hit.session hit in
      let matches item = P.Session_ref.equal item.reference reference in
      if List.exists catalog_items ~f:matches || List.exists acc ~f:matches
      then acc
      else
        { scope
        ; reference
        ; title = P.Id.Session.to_string (P.Session_ref.session_id reference)
        ; workspace = None
        ; target = Passage (search, hit)
        }
        :: acc)
  in
  let items = catalog_items @ List.rev extra in
  let next =
    match next_names, next_passages with
    | Done, Done -> None
    | _ ->
      Some { cursor with position = { names = next_names; passages = next_passages } }
  in
  Ok { items; more = Option.is_some next; next }
;;

let position cursor = cursor.position

let resume scope catalog ~term position =
  let%map.Result search = Service.Search.create scope catalog ~term in
  { scope; catalog; term; search; position }
;;

let start scope catalog ~term =
  resume scope catalog ~term { names = First; passages = First }
;;

let read scope catalog ~term =
  let open Result.Let_syntax in
  let%bind cursor = start scope catalog ~term in
  let%map first = page cursor in
  { first with
    items = List.take first.items 12
  ; more = first.more || List.length first.items > 12
  }
;;

let admit (item : item) ~still_current =
  let open Result.Let_syntax in
  let authority = Service.Scope.restrict item.scope ~current:still_current in
  let%bind () = Service.Scope.check authority in
  let%bind () =
    if Service.Selection.can_read_transcript authority
    then Ok ()
    else
      Error
        (P.Error.create
           Permission_denied
           ~message:"This account cannot open session transcripts."
           ~retryable:false
           ())
  in
  match item.target with
  | Catalog { generation; query; term } ->
    let%bind page = Service.sessions authority query in
    let row =
      List.find page.items ~f:(fun row ->
        P.Id.Session.equal row.session.id (P.Session_ref.session_id item.reference)
        && Int.equal row.session.generation generation
        && Service.matches_name_or_tag row ~term:(P.Search_term.text term))
    in
    (match row with
     | None ->
       Error
         (P.Error.invalid_request "This session result changed. Search again to find it.")
     | Some row ->
       let%bind selection = Service.Selection.for_catalog_row authority row in
       let%map admission = Service.Selection.admission selection in
       admission, None)
  | Passage (search, hit) ->
    let%map admission, anchor = Service.Search.admit_hit search ~authority hit in
    admission, Some anchor
;;
