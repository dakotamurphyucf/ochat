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
  ; target : target
  }

type t =
  { items : item list
  ; more : bool
  }

let reference t = t.reference
let title t = t.title

let excerpt t =
  match t.target with
  | Catalog _ -> None
  | Passage (_, hit) -> Some (P.Search_snippet.text (P.Search_hit.snippet hit))
;;

let read scope (catalog : P.Session.List_request.t) ~term =
  let open Result.Let_syntax in
  let limit = 12 in
  let%bind page = P.Page.Request.create ~limit:(limit + 1) () in
  let%bind search = Service.Search.create scope catalog ~term in
  let name_query = { catalog with page } in
  let%bind names = Service.sessions scope name_query in
  let%bind passages = Service.Search.page search None in
  let%bind () = Service.Scope.check scope in
  let hits = P.Search_page.hits passages in
  let matching_hit (row : P.Session_catalog.t) hit =
    P.Id.Session.equal
      row.session.id
      (P.Session_ref.session_id (P.Search_hit.session hit))
    && Int.equal row.session.generation (P.Search_hit.generation hit)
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
    | Some hit -> Some { scope; reference; title; target = Passage (search, hit) }
    | None when Service.matches_name_or_tag row ~term:(P.Search_term.text term) ->
      Some
        { scope
        ; reference
        ; title
        ; target =
            Catalog { generation = row.session.generation; query = name_query; term }
        }
    | None -> None
  in
  let catalog_items = List.filter_map names.items ~f:for_row in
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
        ; target = Passage (search, hit)
        }
        :: acc)
  in
  let items = catalog_items @ List.rev extra in
  Ok
    { items = List.take items limit
    ; more =
        List.length items > limit
        || Option.is_some names.next_cursor
        || not (P.Search_page.reached_end passages)
    }
;;

let admit item ~still_current =
  let open Result.Let_syntax in
  let authority = Service.Scope.restrict item.scope ~current:still_current in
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
