open! Core
module P = Agent_protocol

let items = function
  | Library_pages.Ready page
  | Loading (Some page)
  | Failed { last_authorized = Some page; _ } -> page.P.Page.items
  | Unloaded | Loading None | Failed { last_authorized = None; _ } -> []
;;

let workspace (view : Library_browser.presentation) (session : P.Session.t) =
  match session.spec.workspace with
  | Configured sought ->
    List.find_map (items view.workspaces) ~f:(fun entry ->
      let open Option.Let_syntax in
      let%bind (workspace : P.Workspace.t) = Library_service.Offered.row entry in
      Option.some_if (P.Id.Workspace_definition.equal workspace.id sought) workspace.name)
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
      Option.some_if (P.Id.Prompt_definition.equal prompt.id sought) prompt.name)
  | Local_path path -> Some (Filename.basename path)
  | Generated _ -> Some "Generated agent"
;;

let session view (session : P.Session.t) =
  [ prompt view session
  ; Option.map session.prompt_revision ~f:(fun id ->
      let version = P.Id.Prompt_revision.to_string id in
      "rev " ^ String.prefix (String.chop_prefix_if_exists version ~prefix:"prv_") 8)
  ; workspace view session
  ]
  |> List.filter_opt
  |> String.concat ~sep:" · "
;;
