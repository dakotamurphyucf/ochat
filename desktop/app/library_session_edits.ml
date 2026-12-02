open! Core
module P = Agent_protocol

let is_tag (key, value) = String.is_empty value && not (String.mem key ',')

let tag_keys (session : P.Session.t) =
  List.filter_map session.spec.labels ~f:(fun ((key, _) as label) ->
    Option.some_if (is_tag label) key)
;;

let tags session = String.concat (tag_keys session) ~sep:", "

let metadata (session : P.Session.t) ~name ~tags =
  let name = String.strip name in
  let requested =
    String.split tags ~on:','
    |> List.map ~f:String.strip
    |> List.filter ~f:(Fn.non String.is_empty)
    |> String.Set.of_list
  in
  let previous = String.Set.of_list (tag_keys session) in
  let set = Set.diff requested previous |> Set.to_list in
  let remove_labels = Set.diff previous requested |> Set.to_list in
  let conflicts =
    List.exists set ~f:(List.Assoc.mem session.spec.labels ~equal:String.equal)
  in
  if String.is_empty name
  then Error (P.Error.invalid_request "Enter a session name.")
  else if conflicts
  then Error (P.Error.invalid_request "A tag name is already used by a valued label.")
  else (
    let name =
      if Option.exists session.spec.display_name ~f:(String.equal name)
      then P.Session_metadata.Patch.Keep
      else Set name
    in
    match name, set, remove_labels with
    | Keep, [], [] -> Ok None
    | _ ->
      P.Session_metadata.Patch.create
        ~name
        ~set_labels:(List.map set ~f:(fun key -> key, ""))
        ~remove_labels
      |> Result.map ~f:Option.some)
;;

let organization (previous : P.Session_organization.Values.t) ~project ~collections =
  let open Result.Let_syntax in
  let%bind proposed =
    P.Session_organization.Values.create ~project_id:project ~collection_ids:collections
  in
  if P.Session_organization.Values.equal previous proposed
  then Ok None
  else (
    let project =
      if Option.equal P.Id.Project.equal previous.project_id project
      then P.Session_organization.Patch.Keep
      else (
        match project with
        | Some project -> Set project
        | None -> Clear)
    in
    let difference left right =
      List.filter left ~f:(fun id -> not (List.mem right id ~equal:P.Id.Collection.equal))
    in
    P.Session_organization.Patch.create
      ~project
      ~add_collections:(difference proposed.collection_ids previous.collection_ids)
      ~remove_collections:(difference previous.collection_ids proposed.collection_ids)
    |> Result.map ~f:Option.some)
;;
