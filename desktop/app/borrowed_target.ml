open! Core
module P = Agent_protocol

type subject =
  | New_session of
      { prompt : P.Prompt.t
      ; workspace : P.Workspace.t
      ; name : string option
      }
  | Retained of
      { expected : P.Session_lifecycle.Expected.t
      ; session : P.Session.t
      }

type t =
  { profile : Borrowed_host.Profile.t
  ; subject : subject
  }

let create ~profile ~server_id ~principal_id ~authentication_kind ~subject =
  let module Expected = P.Session_lifecycle.Expected in
  let saved = Borrowed_host.Profile.authority profile in
  let permitted =
    P.Id.Server.equal saved.server server_id
    && P.Id.Principal.equal saved.account.principal principal_id
    && String.equal saved.account.authentication_kind authentication_kind
  in
  if not permitted
  then
    Error
      (P.Error.create
         Permission_denied
         ~message:"The Library selection belongs to another runtime approval."
         ~retryable:false
         ())
  else (
    match subject with
    | Retained { expected; session }
      when (not
              (P.Id.Server.equal
                 (P.Session_ref.server_id (Expected.reference expected))
                 server_id))
           || (not
                 (P.Id.Session.equal
                    (P.Session_ref.session_id (Expected.reference expected))
                    session.id))
           || (not (Int.equal (Expected.generation expected) session.generation))
           || Int64.(session.revision < Expected.session_revision expected) ->
      Error (P.Error.invalid_request "The selected session observation is inconsistent.")
    | Retained _ | New_session _ -> Ok { profile; subject })
;;

let profile t = t.profile

let reference t =
  match t.subject with
  | New_session _ -> None
  | Retained { expected; _ } -> Some (P.Session_lifecycle.Expected.reference expected)
;;

let create_spec ~(prompt : P.Prompt.t) ~(workspace : P.Workspace.t) ~name =
  let open Result.Let_syntax in
  let%bind revision =
    match
      prompt.enabled, prompt.availability, workspace.availability, prompt.current_revision
    with
    | true, Available, Available, Some revision -> Ok revision
    | _ ->
      Error (P.Error.invalid_request "The selected agent or workspace is unavailable.")
  in
  let%map spec =
    P.Session.Spec.create
      ~execution_host:Daemon
      ~prompt:(Catalog prompt.id)
      ~workspace:(Configured workspace.id)
      ~liveness:Detached
      ~persistence:Durable
      ~start_immediately:false
      ?display_name:name
      ~labels:[]
      ()
  in
  spec, revision
;;

type choice =
  { selection : Ochat_desktop_session.Session_controller.Selection.t
  ; agent : string
  ; workspace : string
  }

let choice t =
  match t.subject with
  | New_session { prompt; workspace; name } ->
    let%map.Result spec, prompt_revision = create_spec ~prompt ~workspace ~name in
    { selection = Create_verified { spec; prompt_revision }
    ; agent = prompt.name
    ; workspace = workspace.name
    }
  | Retained { expected; session } ->
    let agent =
      match session.spec.prompt with
      | Catalog id -> P.Id.Prompt_definition.to_string id
      | Generated id -> P.Id.Prompt_revision.to_string id
      | Local_path _ -> "Retained agent"
    in
    let workspace =
      match session.spec.workspace with
      | Configured id -> P.Id.Workspace_definition.to_string id
      | Current | Local_path _ -> "Retained workspace"
    in
    Ok { selection = Attach_verified expected; agent; workspace }
;;
