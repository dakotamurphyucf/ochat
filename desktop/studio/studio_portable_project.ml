open! Core
module P = Agent_protocol
module B = P.Authoring_bundle.Bundle
module Manifest = B.Manifest
module Files = Studio_workspace_files.Workspace_files
module Saved = Studio_workspace_files.Workspace_saved_capture
module Layout = Studio_workspace_files.Portable_project_layout
module Contract = Chatml.Chatml_compiler_contract
module Source_policy = Agent_server.Project_source_policy
module Captured = Chatml_source
module Lock = Chatml_project.Lock

let policy, limits =
  let profile =
    Source_policy.create
      ~attempt_wall_time:(Time_ns.Span.of_sec 8.)
      ~max_semantic_work_steps:10_000_000
      ~max_native_work_steps:40_000_000
      ~max_acquisition_work_steps:160_000_000
    |> Or_error.ok_exn
  in
  let configured =
    Source_policy.configure profile Agent_server.Project_source_configuration.local_only
    |> Or_error.ok_exn
  in
  ( Source_policy.Configured.project_policy configured
  , Source_policy.Configured.project_limits configured )
;;

let compiler_target : P.Developer_common.Target.t -> Contract.Target.t = function
  | One_off_v1 -> One_off_v1
  | Tool_v1 -> Tool_v1
  | Developer_tool_v1 -> Developer_tool_v1
  | Moderator_v1 -> Moderator_v1
  | Delegated_moderator_v1 -> Delegated_moderator_v1
;;

let capture files project ~entry ~environment ~clock =
  let open Result.Let_syntax in
  let%bind selected =
    Saved.entry_target project entry
    |> Result.of_option ~error:"Select a saved Project entry before capturing it."
  in
  let%bind target =
    P.Developer_common.Target.of_string selected
    |> Result.map_error ~f:(fun _ ->
      "The saved Project needs an unsupported compiler target.")
  in
  let contract =
    Contract.for_target (compiler_target target) ~checkpoint:Eio.Fiber.check
  in
  Saved.capture_portable
    files
    project
    ~entry
    ~environment
    ~contract
    ~policy
    ~limits
    ~clock
;;

let upload_member source =
  let open Result.Let_syntax in
  let%bind source =
    P.Authoring.Source.create
      ~id:(Captured.id source)
      ~digest:(Captured.digest source)
      ~byte_length:(Captured.byte_length source)
      ~editor_revision:None
  in
  B.Member.create ~source
;;

let manifest saved =
  let open Result.Let_syntax in
  match Saved.portable_lock saved, Saved.selection saved with
  | Some lock, Project { entry = Some (name, _); requested_environment; _ } ->
    let%bind selection =
      P.Authoring.Context.Selection.create
        ~target:(Entry name)
        ~environment:requested_environment
    in
    let sources = Saved.members saved in
    let%bind members = List.map sources ~f:upload_member |> Result.all in
    let%bind routes =
      List.map (Lock.catalogs lock) ~f:(fun catalog ->
        Manifest.Route.create
          ~declaration:(Lock.Catalog.declaration catalog)
          ~origin:(Lock.Catalog.origin catalog)
          ~dependencies:(Lock.Catalog.dependencies catalog))
      |> Result.all
    in
    let%bind project =
      Manifest.Project.create
        ~root_source:(Lock.root lock)
        ~selection
        ~entry:Declared
        ~source_members:(List.map sources ~f:Captured.id)
        ~routes
        ~mode:
          (Compose
             { selected_previous_lock = None; generated_lock = Layout.generated_lock_id })
    in
    Manifest.create ~basis:(Project project) ~members
  | _ ->
    Error
      (P.Error.invalid_request
         "Capture an exact portable saved Project entry before publishing.")
;;
