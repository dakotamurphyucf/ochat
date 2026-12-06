open! Core
module P = Agent_protocol
module D = P.Developer_common
module Plan = Studio_testing.Testing_service.Plan

let invalid message = P.Error.invalid_request message

module Live_target = struct
  type t =
    { prompt : P.Prompt.t
    ; workspace : P.Workspace.t
    }

  let prompt t = t.prompt
  let workspace t = t.workspace

  let create (prompt : P.Prompt.t) (workspace : P.Workspace.t) =
    if
      prompt.enabled
      && P.Prompt.equal_availability prompt.availability Available
      && Option.is_some prompt.current_revision
      && P.Workspace.equal_availability workspace.availability Available
      && List.mem
           prompt.allowed_workspaces
           workspace.id
           ~equal:P.Id.Workspace_definition.equal
    then Some { prompt; workspace }
    else None
  ;;

  let equal t other =
    P.Id.Prompt_definition.equal t.prompt.id other.prompt.id
    && Option.equal
         P.Id.Prompt_revision.equal
         t.prompt.current_revision
         other.prompt.current_revision
    && String.equal t.prompt.permission_profile other.prompt.permission_profile
    && Option.equal String.equal t.prompt.runtime_policy other.prompt.runtime_policy
    && P.Id.Workspace_definition.equal t.workspace.id other.workspace.id
    && P.Workspace.equal_kind t.workspace.kind other.workspace.kind
    && P.Workspace.equal_access t.workspace.access other.workspace.access
  ;;

  let verify ?(description = "Live target") t connection =
    let open Result.Let_syntax in
    let%bind prompt = Agent_client.Catalog.get_prompt connection t.prompt.id in
    let%bind workspace = Agent_client.Catalog.get_workspace connection t.workspace.id in
    if Option.exists (create prompt workspace) ~f:(equal t)
    then Ok ()
    else
      Error
        (P.Error.create
           Conflict
           ~message:
             ("The prompt or workspace changed. Review the current " ^ description ^ ".")
           ~retryable:false
           ())
  ;;
end

module Catalog = struct
  type t =
    { prompts : P.Prompt.t list
    ; workspaces : P.Workspace.t list
    }

  let read connection =
    let open Result.Let_syntax in
    let%bind page = P.Page.Request.create ~limit:64 () in
    let%bind prompts =
      Agent_client.Catalog.enumerate_prompts
        connection
        ~query:{ page; enabled = Some true; available = Some true }
        ~max_prompts:256
        ~max_pages:4
    in
    let%map workspaces =
      Agent_client.Catalog.enumerate_workspaces
        connection
        ~query:{ page; kind = None; access = None; available = Some true }
        ~max_workspaces:256
        ~max_pages:4
    in
    { prompts; workspaces }
  ;;

  let targets t id =
    Option.value_map
      (List.find t.prompts ~f:(fun prompt -> P.Id.Prompt_definition.equal prompt.id id))
      ~default:[]
      ~f:(fun prompt -> List.filter_map t.workspaces ~f:(Live_target.create prompt))
  ;;

  let prompts t =
    List.filter t.prompts ~f:(fun prompt ->
      List.exists t.workspaces ~f:(fun workspace ->
        Option.is_some (Live_target.create prompt workspace)))
  ;;
end

let parse connection text =
  let open Result.Let_syntax in
  let%bind capabilities = Agent_client.Connection.developer_capabilities connection in
  let limits = D.Capabilities.limits capabilities in
  let request_limits = D.Limits.request limits in
  let%map json =
    Document_schema.Json.decode ~limits:request_limits text
    |> Result.map_error ~f:(fun _ ->
      if String.length text > Document_schema.Limits.max_bytes request_limits
      then invalid "Execution input exceeds the host request limit."
      else invalid "Enter valid JSON within the host input limits.")
  in
  json, limits
;;

let fixture connection text =
  let open Result.Let_syntax in
  let%bind json, limits = parse connection text in
  let%bind input, fixtures =
    match json with
    | `Object fields ->
      (match List.sort fields ~compare:(fun (a, _) (b, _) -> String.compare a b) with
       | [ ("input", input) ] -> Ok (input, `Object [ "steps", `Array [] ])
       | [ ("fixtures", fixtures); ("input", input) ] -> Ok (input, fixtures)
       | _ -> Error (invalid "Fixture JSON needs input and may include fixtures."))
    | _ -> Error (invalid "Fixture JSON must be an object with input.")
  in
  let%map fixtures =
    D.Fixture.of_json
      ~limits:(D.Limits.request limits)
      ~max_steps:(D.Limits.max_fixture_steps limits)
      ~max_bytes:(D.Limits.max_fixture_bytes limits)
      fixtures
  in
  Plan.Fixture { input; fixtures }
;;

let live connection target text =
  let open Result.Let_syntax in
  let%map input, _ = parse connection text in
  Plan.Live
    { input
    ; prompt = (Live_target.prompt target).id
    ; workspace = (Live_target.workspace target).id
    }
;;
