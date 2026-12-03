open! Core
module C = Agent_client
module P = Agent_protocol
module Runtime = Ochat_desktop_session.Session_runtime
module Scope = Gpuio_eio.Scope

module Source = struct
  type t =
    { workspace : string
    ; prompt_file : string
    }
  [@@deriving equal]

  let validate env path ~label ~accept =
    if not (Filename.is_absolute path && String.Utf8.is_valid path)
    then Error ("Choose an absolute " ^ label ^ " path.")
    else (
      match Eio.Path.kind ~follow:true Eio.Path.(Eio.Stdenv.fs env / path) with
      | actual when accept actual -> Ok path
      | _ | (exception Eio.Io _) -> Error ("Choose an accessible " ^ label ^ "."))
  ;;

  let create ~env ~workspace ~prompt_file =
    let open Result.Let_syntax in
    let%bind workspace =
      validate env workspace ~label:"workspace folder" ~accept:(function
        | `Directory -> true
        | _ -> false)
    in
    let%map prompt_file =
      validate env prompt_file ~label:"ChatMD file" ~accept:(function
        | `Regular_file -> true
        | _ -> false)
    in
    { workspace; prompt_file }
  ;;

  let workspace_name t = Filename.basename t.workspace
  let agent_name t = Filename.basename t.prompt_file
end

type startup =
  { catalog_path : string option
  ; developer_policy_path : string option
  }

type t =
  { source : Source.t
  ; options : Agent_server.Embedded.options
  ; runtime : Runtime.t
  }

let source t = t.source
let runtime t = t.runtime
let principal t = Runtime.Authority.principal_id (Runtime.authority t.runtime)

let with_open ?daemon_options ~env startup (source : Source.t) ~f =
  Eio.Switch.run
  @@ fun sw ->
  let options =
    Agent_server.Embedded.
      { prompt_file = source.prompt_file
      ; workspace = source.workspace
      ; tool_dir = source.workspace
      ; home = Sys.getenv "HOME"
      ; storage = Default
      ; start_immediately = false
      ; permission_profile = default_permission_profile
      ; attachment_mode = Owner_read_write
      ; event_capacity = 4096
      }
  in
  let open Result.Let_syntax in
  let%bind local_policy =
    match startup.developer_policy_path with
    | None -> Ok None
    | Some path ->
      Agent_server.Embedded.load_local_policy ~env ~path |> Result.map ~f:Option.some
  in
  let%bind catalog =
    match startup.catalog_path with
    | None -> Ok None
    | Some path ->
      Agent_server.Embedded.Local_catalog.load ~env ~legacy:options ~path ()
      |> Result.map ~f:Option.some
  in
  let%bind daemon_options =
    match
      match daemon_options with
      | Some options -> options
      | None ->
        Inference_composition.daemon_options_default
          ~sw
          ~env
          ~default_model:"gpt-4.5-preview"
    with
    | options -> Ok options
    | exception Failure _ ->
      Error
        (P.Error.create
           Configuration_invalid
           ~message:
             "Provider configuration is unavailable. Check your local OChat provider \
              setup."
           ~retryable:true
           ())
  in
  let open_runtime runtime = f { source; options; runtime } in
  match catalog with
  | None ->
    Runtime.with_local ~sw ~env ~daemon_options ?local_policy options ~f:open_runtime
  | Some catalog ->
    Runtime.with_local_catalog
      ~sw
      ~env
      ~daemon_options
      ?local_policy
      catalog
      ~f:open_runtime
;;

let run_scoped ~scope ~env startup source ~on_open =
  let stopping, stop = Eio.Promise.create () in
  let open Result.Let_syntax in
  let%bind unregister =
    Scope.on_cancel scope (fun () -> Eio.Promise.resolve stop ())
    |> Result.map_error ~f:(fun _ ->
      P.Error.create
        Interrupted
        ~message:"The application is closing."
        ~retryable:false
        ())
  in
  Exn.protect ~finally:unregister ~f:(fun () ->
    (* Scope cancellation signals the host to join its controllers while the
       daemon's fibers can still answer their final detach and close. *)
    Eio.Cancel.protect (fun () ->
      with_open ~env startup source ~f:(fun host ->
        Scope.Expert.enqueue scope (fun () -> on_open host);
        Eio.Promise.await stopping;
        Ok ())))
;;

let new_session t ~name =
  let name = String.strip name in
  let open Result.Let_syntax in
  let%bind () =
    if String.is_empty name
    then Error (P.Error.invalid_request "Enter a session name.")
    else Ok ()
  in
  let%bind spec = Agent_server.Embedded.session_spec t.options in
  P.Session.Spec.create
    ~execution_host:spec.execution_host
    ~prompt:spec.prompt
    ~workspace:spec.workspace
    ~liveness:spec.liveness
    ~persistence:spec.persistence
    ?permission_profile:spec.permission_profile
    ~start_immediately:spec.start_immediately
    ~display_name:name
    ~labels:spec.labels
    ()
;;

module Retained = struct
  type t =
    { expected : P.Session_lifecycle.Expected.t
    ; session : P.Session.t
    }
end

type selected =
  { expected : P.Session_lifecycle.Expected.t
  ; agent : string
  ; workspace : string
  }

let with_connection t f =
  let open Result.Let_syntax in
  let%bind connection, initialized =
    Runtime.connect t.runtime ~max_inbound_event_bytes:None
    |> Result.map_error ~f:(function Unavailable error | Authority_changed error -> error)
  in
  Fun.protect
    ~finally:(fun () -> Eio.Cancel.protect (fun () -> C.Connection.close connection))
    (fun () -> f connection initialized.server_id)
;;

let sessions t =
  with_connection t (fun connection server_id ->
    let open Result.Let_syntax in
    let%bind page = P.Page.Request.create ~limit:40 () in
    let query =
      P.Session.List_request.
        { organization = P.Session_organization.Query.default
        ; page
        ; desired_state = None
        ; prompt_id = None
        ; workspace_id = None
        ; owner_principal_id = None
        ; creator_principal_id = None
        ; active_owner_principal_id = None
        ; labels = []
        ; sort = { field = Updated_at; direction = Descending }
        ; archive = Active
        }
    in
    let%bind read = C.Admin.list_sessions_page connection query in
    let%map items =
      List.map read.items ~f:(fun { P.Session_catalog.session; lifecycle_revision; _ } ->
        let reference = P.Session_ref.create ~server_id ~session_id:session.id in
        let%map expected =
          P.Session_lifecycle.Expected.create
            ~reference
            ~generation:session.generation
            ~session_revision:session.revision
            ~lifecycle_revision
        in
        { Retained.expected; session })
      |> Result.all
    in
    { P.Page.items; next_cursor = read.next_cursor })
;;

let retained_agent connection (session : P.Session.t) =
  let fallback =
    if Option.is_some session.prompt_revision
    then "Pinned agent definition"
    else "Agent definition unavailable"
  in
  match session.spec.prompt with
  | Catalog id ->
    (match C.Catalog.get_prompt connection id with
     | Ok prompt
       when Option.is_some session.prompt_revision
            && Option.equal
                 P.Id.Prompt_revision.equal
                 prompt.current_revision
                 session.prompt_revision
            && not (String.equal prompt.name "embedded.prompt") -> prompt.name
     | Ok _ | Error _ -> fallback)
  | Generated _ -> "Generated agent definition"
  | Local_path _ -> fallback
;;

let retained_workspace connection (session : P.Session.t) =
  let fallback =
    match session.workspace_instance with
    | Some instance ->
      let id = P.Id.Workspace_instance.to_string instance in
      "Workspace " ^ String.prefix id 14 ^ "…"
    | None -> "Workspace unavailable"
  in
  match session.spec.workspace with
  | Configured id ->
    (match C.Catalog.get_workspace connection id with
     | Ok workspace when not (String.equal workspace.name "embedded.workspace") ->
       workspace.name
     | Ok _ | Error _ -> fallback)
  | Current | Local_path _ -> fallback
;;

let retained t reference =
  with_connection t (fun connection server_id ->
    let open Result.Let_syntax in
    let expected_server = P.Session_ref.server_id reference in
    if not (P.Id.Server.equal server_id expected_server)
    then
      Error
        (P.Error.create
           Permission_denied
           ~message:"This session belongs to another runtime."
           ~retryable:false
           ())
    else (
      let session_id = P.Session_ref.session_id reference in
      let history =
        P.History.Window_request.{ position = Tail 1; limit = 1; effective = false }
      in
      let%bind snapshot =
        match
          C.Connection.request
            connection
            (Session_get { session_id; history = Some history })
        with
        | Ok (Session_get value) -> Ok value
        | Ok _ -> Error (P.Error.invalid_request "Unexpected retained-session result.")
        | Error _ as error -> error
      in
      let fields = P.Public.Snapshot.fields snapshot in
      match fields.lifecycle with
      | Some lifecycle
        when P.Session_lifecycle.Result.Status.equal
               (P.Session_lifecycle.Observation.status lifecycle)
               Active
             && P.Session_ref.equal
                  (P.Session_lifecycle.Expected.reference
                     (P.Session_lifecycle.Observation.expected lifecycle))
                  reference
             && P.Session_lifecycle.Observation.matches_session lifecycle fields.session
        ->
        let agent = retained_agent connection fields.session in
        let workspace = retained_workspace connection fields.session in
        Ok
          { expected = P.Session_lifecycle.Observation.expected lifecycle
          ; agent
          ; workspace
          }
      | Some _ | None ->
        Error
          (P.Error.create
             Invalid_state
             ~message:"This retained session is unavailable for attachment."
             ~retryable:true
             ())))
;;
