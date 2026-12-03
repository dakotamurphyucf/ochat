open! Core
module P = Agent_protocol
module C = Agent_client
module Server = Agent_server
module Support = Agent_server_test_support

let name = "Review the pinned prompt"
let message = "Keep the previously authored conversation."
let principal_id = "pri_named_fixture"
let token = "fixture-daemon-prompt-upgrade"

let scopes : P.Scope.t list =
  [ List_prompts
  ; List_workspaces
  ; Create_sessions
  ; View_session_transcript
  ; Send_messages
  ; Own_sessions
  ; Stop_sessions
  ]
;;

let moderator =
  {|<script language="chatml" kind="moderator">
type state = int
type event = [ `Session_start | `Session_resume | `Tick ]
let initial_state = 0
let on_event : context -> state -> event -> state task =
  fun _ st _ -> Task.pure (st + 1)
</script>|}
;;

let initial = "<developer>Keep the original prompt and messages.</developer>" ^ moderator
let updated = "<developer>Use the new verified catalog prompt.</developer>" ^ moderator

let next =
  "<developer>Offer a subsequent verified catalog update.</developer>" ^ moderator
;;

let config_text =
  {|(version 1)
(server ((data_dir "./data") (unix_socket "./agent.sock")))
(workspaces (((id "restart.workspace") (source (physical ".")) (access shared_write))))
(prompts (((id "restart.prompt") (path "./named-runtime.chatmd")
  (allowed_workspaces ("restart.workspace")) (permission_profile no-tools) (enabled true))))
(permission_profiles (((id no-tools) (tool_default deny) (manifest_authorization assume_authorized))))|}
;;

let save path text = Eio.Path.save ~create:(`Or_truncate 0o600) path text

let diagnostics_ok = function
  | Ok value -> value
  | Error errors -> raise_s [%sexp (errors : Server.Config.Diagnostic.t list)]
;;

let config env ~root ~prompt =
  save Eio.Path.(Eio.Stdenv.fs env / prompt) initial;
  let config = Filename.concat root "server.sexp" in
  save Eio.Path.(Eio.Stdenv.fs env / config) config_text;
  Server.Config_parser.parse_string ~source_file:config config_text
  |> diagnostics_ok
  |> Server.Config_validator.validate ~env
  |> diagnostics_ok
;;

let auth () =
  P.Principal.create
    ~id:(P.Id.Principal.of_string principal_id |> Support.protocol_ok)
    ~authentication_kind:"synthetic.bearer"
    ~scopes:(P.Scope.Set.of_list scopes)
    ~attributes:[]
  |> Support.protocol_ok
;;

let with_connection daemon ~id ~features ~f =
  let ok = Support.protocol_ok in
  let notifications = Eio.Stream.create 32 in
  let context =
    Server.Connection_context.create_authenticated
      ~actor:(Operator_authorization.trusted_local (auth ()))
      ~connection_id:id
      ~transport:In_memory
      ~publish_notification:(Eio.Stream.add notifications)
      ~max_attachments:4
  in
  let connection =
    C.In_memory.create
      ~notifications
      ~request:
        (Server.Dispatcher.dispatch_command (Server.Daemon.dispatcher daemon) ~context)
      ~close:(fun () -> Server.Daemon.close_connection daemon context)
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close connection)
    ~f:(fun () ->
      C.Session_handle.initialize_with_features
        connection
        ~implementation_name:"prompt-upgrade-fixture"
        ~implementation_version:"1"
        ~features
      |> ok
      |> ignore;
      f connection)
;;

type witness =
  { publish_next : unit -> unit
  ; verify : unit -> unit
  }

let prepare ~sw env ~root ~prompt ~provider_requested daemon =
  let ok = Support.protocol_ok in
  with_connection
    daemon
    ~id:"prompt-upgrade-fixture"
    ~features:[ "sessions.seed" ]
    ~f:(fun connection ->
      let definition = C.Catalog.resolve_prompt connection ~name:"restart.prompt" |> ok in
      let workspace =
        C.Catalog.resolve_workspace connection ~name:"restart.workspace" |> ok
      in
      let original = Option.value_exn definition.current_revision in
      let spec =
        P.Session.Spec.create
          ~execution_host:Daemon
          ~prompt:(Catalog definition.id)
          ~workspace:(Configured workspace.id)
          ~liveness:Detached
          ~persistence:Durable
          ~display_name:name
          ~start_immediately:false
          ~labels:[]
          ()
        |> ok
      in
      let history_id =
        History_entry.Id.create ~namespace:"native-prompt-upgrade" ~sequence:1
        |> Result.ok_or_failwith
      in
      let history =
        Agent_session.History_codec.user_text ~id:history_id message
        |> Agent_session.History_codec.to_canonical
      in
      let transcript =
        P.Session_seed.Transcript.create
          [ history ]
          ~next_history_sequence:0L
          ~limits:Document_schema.Limits.default
          ~max_entries:8
          ~max_work_steps:32_000
          ~checkpoint:Eio.Fiber.check
        |> ok
      in
      let request =
        P.Session_seed.Request.create
          spec
          ~code:(Catalog { definition_id = definition.id; expected_revision = original })
          ~transcript
          ~idempotency_key:(P.Idempotency_key.of_string "native-upgrade-seed" |> ok)
        |> ok
      in
      let session_id = (C.Session_handle.seed connection request |> ok).session_id in
      let handle =
        C.Session_handle.attach
          ~sw
          ~clock:(Eio.Stdenv.clock env)
          ~connection
          ~session_id
          ~mode:Read_write
          ~subscribe:false
          ()
        |> ok
      in
      let _ : P.Session.t = C.Session_handle.start handle ~queue_if_limited:false |> ok in
      let stopped = C.Session_handle.stop handle ~mode:Graceful |> ok in
      let entry =
        Server.Session_registry.find (Server.Daemon.registry daemon) session_id
        |> Option.value_exn
      in
      let state = Agent_session.Session_actor.state entry.actor |> ok in
      assert (Option.is_some state.moderator);
      assert (
        List.exists state.conversation.canonical_history ~f:(fun entry ->
          P.History.Id.equal entry.id history_id));
      (match stopped.desired_state, stopped.observed_state with
       | Stopped, Stopped -> ()
       | _ -> failwith "native prompt upgrade fixture did not stop");
      save Eio.Path.(Eio.Stdenv.fs env / prompt) updated;
      Server.Daemon.reload_config daemon |> diagnostics_ok |> ignore;
      let current = C.Catalog.get_prompt connection definition.id |> ok in
      let target = Option.value_exn current.current_revision in
      assert (not (P.Id.Prompt_revision.equal original target));
      save
        Eio.Path.(Eio.Stdenv.fs env / root / "reviewed-revisions.json")
        (Jsonaf.to_string
           (`Object
               [ "session", P.Id.Session.to_json session_id
               ; "agentName", `String definition.name
               ; "installed", P.Id.Prompt_revision.to_json original
               ; "target", P.Id.Prompt_revision.to_json target
               ]));
      let history state =
        List.map
          state.Agent_session.Session_state.conversation.canonical_history
          ~f:P.History.entry_to_json
      in
      let original_history = history state in
      let publish_next () =
        save Eio.Path.(Eio.Stdenv.fs env / prompt) next;
        Server.Daemon.reload_config daemon |> diagnostics_ok |> ignore;
        let revision =
          with_connection
            daemon
            ~id:"prompt-upgrade-readback"
            ~features:[]
            ~f:(fun inspector ->
              let prompt = C.Catalog.get_prompt inspector definition.id |> ok in
              Option.value_exn prompt.current_revision)
        in
        assert (not (P.Id.Prompt_revision.equal target revision));
        save
          Eio.Path.(Eio.Stdenv.fs env / root / "next-revision")
          (P.Id.Prompt_revision.to_string revision ^ "\n")
      in
      let verify () =
        let upgraded = Agent_session.Session_actor.state entry.actor |> ok in
        let same_generation =
          Int.equal state.identity.generation upgraded.identity.generation
        in
        let same_history =
          List.equal Jsonaf.exactly_equal original_history (history upgraded)
        in
        let stopped =
          match
            ( upgraded.lifecycle.desired
            , upgraded.lifecycle.observed
            , upgraded.active_operation )
          with
          | Stopped, Stopped, None -> true
          | _ -> false
        in
        let same_definition =
          Option.equal
            P.Id.Prompt_definition.equal
            state.spec.prompt_definition_id
            upgraded.spec.prompt_definition_id
        in
        let verified_pin =
          P.Id.Prompt_revision.equal target upgraded.spec.prompt_revision_id
        in
        let no_provider_requests = not (provider_requested ()) in
        assert (
          same_generation
          && same_history
          && same_definition
          && stopped
          && verified_pin
          && no_provider_requests);
        save
          Eio.Path.(Eio.Stdenv.fs env / root / "verified-upgrade.json")
          (Jsonaf.to_string
             (`Object
                 [ "session", P.Id.Session.to_json session_id
                 ; "newPin", P.Id.Prompt_revision.to_json upgraded.spec.prompt_revision_id
                 ; "sameGeneration", `True
                 ; "sameCanonicalHistory", `True
                 ; "sameDefinition", `True
                 ; "stopped", `True
                 ; "noProviderRequests", `True
                 ]))
      in
      { publish_next; verify })
;;
