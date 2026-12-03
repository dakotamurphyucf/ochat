open! Core
module P = Agent_protocol

let items = function
  | Library_pages.Ready page
  | Loading (Some page)
  | Failed { last_authorized = Some page; _ } -> page.P.Page.items
  | Unloaded | Loading None | Failed { last_authorized = None; _ } -> []
;;

let legacy_name legacy name ~reserved ~label =
  if String.equal name reserved
  then Option.value_map legacy ~default:name ~f:label
  else name
;;

let workspace_name ~legacy (workspace : P.Workspace.t) =
  legacy_name legacy workspace.name ~reserved:"embedded.workspace" ~label:(fun labels ->
    labels.Library_browser.workspace_name)
;;

let agent_name ~legacy (prompt : P.Prompt.t) =
  legacy_name legacy prompt.name ~reserved:"embedded.prompt" ~label:(fun labels ->
    labels.Library_browser.agent_name)
;;

let revision id =
  let version = P.Id.Prompt_revision.to_string id in
  "rev " ^ String.prefix (String.chop_prefix_if_exists version ~prefix:"prv_") 8
;;

let workspace (view : Library_browser.presentation) (session : P.Session.t) =
  match session.spec.workspace with
  | Configured sought ->
    List.find_map (items view.workspaces) ~f:(fun entry ->
      let open Option.Let_syntax in
      let%bind (workspace : P.Workspace.t) = Library_service.Offered.row entry in
      Option.some_if
        (P.Id.Workspace_definition.equal workspace.id sought)
        (workspace_name ~legacy:view.legacy_labels workspace))
  | Current -> None
  | Local_path path -> Some (Filename.basename path)
;;

let project (view : Library_browser.presentation) sought =
  List.find_map
    (items view.projects)
    ~f:(fun (project : P.Organization_group.Project.t) ->
      Option.some_if
        (P.Id.Project.equal project.id sought)
        (P.Organization_group.Name.to_string project.name))
;;

let prompt (view : Library_browser.presentation) (session : P.Session.t) =
  match session.spec.prompt with
  | Catalog sought ->
    List.find_map (items view.prompts) ~f:(fun entry ->
      let open Option.Let_syntax in
      let%bind (prompt : P.Prompt.t) = Library_service.Offered.row entry in
      Option.some_if
        (P.Id.Prompt_definition.equal prompt.id sought)
        (agent_name ~legacy:view.legacy_labels prompt))
  | Local_path path -> Some (Filename.basename path)
  | Generated _ -> Some "Generated agent"
;;

let session view (session : P.Session.t) =
  [ prompt view session
  ; Option.map session.prompt_revision ~f:revision
  ; workspace view session
  ]
  |> List.filter_opt
  |> String.concat ~sep:" · "
;;
