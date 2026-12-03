open! Core
module P = Agent_protocol
module C = Agent_client
module Server = Agent_server
module Embedded = Server.Embedded
module Runtime = Ochat_desktop_session.Session_runtime
module Controller = Ochat_desktop_session.Session_controller

let ok = function
  | Ok result -> result
  | Error failure -> raise_s [%sexp (failure : P.Error.t)]
;;

let expect_error expected = function
  | Error failure -> [%test_eq: P.Error.code] failure.P.Error.code expected
  | Ok _ -> failwith "expected a protocol rejection"
;;

let with_client runtime ~f =
  let connection, initialized =
    Runtime.connect runtime ~max_inbound_event_bytes:None
    |> Result.map_error ~f:(function Unavailable error | Authority_changed error -> error)
    |> ok
  in
  Exn.protect
    ~f:(fun () -> f connection initialized)
    ~finally:(fun () -> C.Connection.close connection)
;;

let create_session connection ~key spec =
  let request =
    P.Session.Create_request.
      { spec
      ; requested_mode = None
      ; subscribe = false
      ; idempotency_key = P.Idempotency_key.of_string key |> ok
      }
  in
  match C.Connection.request connection (Session_create request) with
  | Ok (Session_create result) -> Ok result.session
  | Ok _ -> failwith "unexpected create response"
  | Error _ as failure -> failure
;;

let selected_spec (prompt : P.Prompt.t) (workspace : P.Workspace.t) ~name =
  P.Session.Spec.create
    ~execution_host:Embedded
    ~prompt:(Catalog prompt.id)
    ~workspace:(Configured workspace.id)
    ~liveness:Process_bound
    ~persistence:Durable
    ~display_name:name
    ~start_immediately:false
    ~labels:[]
    ()
  |> ok
;;

let choose_rows connection =
  let page = P.Page.Request.create ~limit:8 () |> ok in
  let prompts =
    C.Catalog.prompts_page connection { page; enabled = None; available = None } |> ok
  in
  let workspaces =
    C.Catalog.workspaces_page
      connection
      { page; kind = None; access = None; available = None }
    |> ok
  in
  assert (Option.is_none prompts.next_cursor && Option.is_none workspaces.next_cursor);
  [%test_eq: int] (List.length prompts.items) 2;
  [%test_eq: int] (List.length workspaces.items) 2;
  let prompt name =
    List.find_exn prompts.items ~f:(fun row -> String.equal row.P.Prompt.name name)
  in
  let workspace name =
    List.find_exn workspaces.items ~f:(fun row -> String.equal row.P.Workspace.name name)
  in
  ( (prompt "embedded.prompt", workspace "embedded.workspace")
  , (prompt "alternate", workspace "alternate") )
;;

let check_pin (original : P.Session.t) (actual : P.Session.t) =
  [%test_eq: P.Id.Session.t] actual.id original.id;
  assert (Option.is_some original.prompt_revision);
  assert (
    Option.equal
      P.Id.Prompt_revision.equal
      actual.prompt_revision
      original.prompt_revision);
  [%test_eq: P.Id.Workspace_instance.t]
    (Option.value_exn actual.workspace_instance)
    (Option.value_exn original.workspace_instance)
;;

let verify_retained env runtime (session : P.Session.t) =
  let read connection =
    let snapshot = C.Admin.get_session connection session.id |> ok in
    let fields = P.Public.Snapshot.fields snapshot in
    check_pin session fields.session;
    P.Session_lifecycle.Observation.expected (Option.value_exn fields.lifecycle)
  in
  let expected = with_client runtime ~f:(fun connection _ -> read connection) in
  let controller =
    Controller.open_session
      ~clock:(Eio.Stdenv.clock env)
      ~runtime
      ~selection:(Select_retained expected)
      ~mode:Read_write
      ()
    |> ok
  in
  Exn.protect
    ~finally:(fun () -> Controller.close controller)
    ~f:(fun () ->
      let binding = Controller.bind controller |> ok in
      let rec inspect state =
        match Controller.State.view state with
        | Ready { projection; _ } ->
          let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
          check_pin session fields.session;
          (match fields.session.observed_state with
           | Stopped -> ()
           | _ -> failwith "retained stopped catalog session changed state")
        | Failed failure | Access_fenced failure | Unattached (_, Some failure) ->
          raise_s [%sexp (failure : P.Error.t)]
        | Opening | Unattached (_, None) | Created_unattached _ | Recovering _ | Detached
          ->
          Controller.Binding.await_after binding (Controller.State.revision state)
          |> Option.value_exn
          |> inspect
      in
      Controller.Binding.read binding |> Option.value_exn |> inspect)
;;

let borrowed_reader host ~f =
  let scope = P.Scope.Set.singleton List_workspaces in
  let principal =
    Agent_server_test_support.principal_with_scopes "pri_catalog_reader" scope
  in
  let connect () =
    let notifications = Eio.Stream.create 16 in
    let context =
      Server.Connection_context.create
        ~connection_id:(P.Id.Attachment.create () |> P.Id.Attachment.to_string)
        ~principal
        ~transport:In_memory
        ~publish_notification:(Eio.Stream.add notifications)
        ~max_attachments:8
    in
    Ok
      (C.In_memory.create
         ~request:
           (Server.Dispatcher.dispatch_command (Embedded.host_dispatcher host) ~context)
         ~notifications
         ~close:(fun () -> Embedded.host_close_connection host context))
  in
  let initial = connect () |> ok in
  let initialized =
    Exn.protect
      ~finally:(fun () -> C.Connection.close initial)
      ~f:(fun () ->
        C.Session_handle.initialize
          initial
          ~implementation_name:"catalog-reader"
          ~implementation_version:"test"
        |> ok)
  in
  Runtime.with_borrowed
    ~authority:(Runtime.Authority.of_initialized initialized)
    ~connect
    ~f
;;

type fixture =
  { legacy : Embedded.options
  ; alternate_prompt : Server.Config.Prompt.t
  ; alternate_workspace : Server.Config.Workspace.t
  ; project_sources : Server.Project_source_configuration.t
  ; daemon_options : Server.Daemon.options
  }

let with_fixture f =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let home = "/tmp/ochat-local-catalog-" ^ P.Id.Transaction.(create () |> to_string) in
    let root = Eio.Path.(Eio.Stdenv.fs env / home) in
    Eio.Path.mkdir ~perm:0o700 root;
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true root)
      ~f:(fun () ->
        let source name text =
          let workspace = Filename.concat home name in
          let prompt_file = Filename.concat workspace "agent.chatmd" in
          let fs = Eio.Stdenv.fs env in
          Eio.Path.mkdir ~perm:0o700 Eio.Path.(fs / workspace);
          Eio.Path.save ~create:(`Exclusive 0o600) Eio.Path.(fs / prompt_file) text;
          workspace, prompt_file
        in
        let workspace, prompt_file =
          source "original" "<developer>Original definition.</developer>"
        in
        let alternate_dir, alternate_file =
          source
            "alternate"
            {|<developer>Alternate definition.</developer>
<script id="catalog" language="chatml" kind="moderator" project="../external/chatml.project.json" environment="selected">
let initial_state = Counter.seed
let on_event = fun ctx state event -> Task.pure(state)
</script>|}
        in
        let external_root = Filename.concat home "external" in
        let fs = Eio.Stdenv.fs env in
        Eio.Path.mkdir ~perm:0o700 Eio.Path.(fs / external_root);
        Eio.Path.save
          ~create:(`Exclusive 0o600)
          Eio.Path.(fs / external_root / "chatml.project.json")
          {|{"schema_version":1,"namespace":"catalog.fixture","modules":{"Seed":{"implementation":"seed.chatml"}},"environments":{"selected":{"modules":{"Counter":"self.Seed"}}},"default_environment":"selected"}|};
        Eio.Path.save
          ~create:(`Exclusive 0o600)
          Eio.Path.(fs / external_root / "seed.chatml")
          "let seed = 40";
        let project_sources =
          Server.Project_source_configuration.
            { external_roots = [ external_root ]; git = None }
        in
        let storage =
          Server.Local_storage.Root.create ~path:(Filename.concat home "durable-store") ()
          |> ok
        in
        let legacy =
          Embedded.
            { workspace
            ; prompt_file
            ; tool_dir = workspace
            ; home = Some home
            ; storage = Durable storage
            ; start_immediately = false
            ; permission_profile = default_permission_profile
            ; attachment_mode = Read_write
            ; event_capacity = 64
            }
        in
        let alternate_prompt =
          Server.Config.Prompt.
            { id = "alternate"
            ; path = alternate_file
            ; description = None
            ; allowed_workspaces = [ "alternate" ]
            ; permission_profile = legacy.permission_profile.id
            ; runtime_policy = None
            ; tool_contract = Standard
            ; document_originals = Rendered_only
            ; enabled = true
            }
        in
        let alternate_workspace =
          Server.Config.Workspace.
            { id = "alternate"
            ; source = Physical alternate_dir
            ; access = Shared_write
            ; conflict_domain = None
            ; prompt_limits =
                [ { prompt = "alternate"; max_root_agents = 1; overflow = Reject } ]
            }
        in
        let daemon_options =
          { Server.Daemon.default_options with
            inference_policy =
              Agent_server_test_support.inference_policy
                ~default_model:"catalog-fixture"
                ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
          }
        in
        Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 20. (fun () ->
          Eio.Switch.run (fun sw ->
            f
              env
              sw
              { legacy
              ; alternate_prompt
              ; alternate_workspace
              ; project_sources
              ; daemon_options
              }))))
;;

let%expect_test "explicit local catalog preserves first-slice store and source pins" =
  with_fixture (fun env sw fixture ->
    let { legacy; alternate_prompt; alternate_workspace; project_sources; daemon_options }
      =
      fixture
    in
    let initial, original =
      Runtime.with_local ~sw ~env ~daemon_options legacy ~f:(fun runtime ->
        with_client runtime ~f:(fun connection initialized ->
          let spec = Embedded.session_spec legacy |> ok in
          let%map.Result session = create_session connection ~key:"catalog-legacy" spec in
          initialized, session))
      |> ok
    in
    let same_authority (current : P.Initialize.Response.t) =
      [%test_eq: P.Id.Server.t] current.server_id initial.server_id;
      [%test_eq: P.Id.Principal.t] current.principal.id initial.principal.id
    in
    let catalog ?project_sources legacy prompt =
      Embedded.Local_catalog.create
        ~env
        ?project_sources
        ~legacy
        ~prompts:[ prompt ]
        ~workspaces:[ alternate_workspace ]
        ()
      |> ok
    in
    let fixture_home = Option.value_exn legacy.home in
    let catalog_path = Filename.concat fixture_home "desktop-catalog.sexp" in
    let config =
      {|
      (workspaces (((id alternate)
                    (source (physical alternate))
                    (access shared_write)
                    (prompt_limits (((prompt alternate) (max_root_agents 1)))))))
      (prompts (((id alternate)
                 (path alternate/agent.chatmd)
                 (allowed_workspaces (alternate))
                 (permission_profile embedded.interactive))))
      |}
    in
    Eio.Path.save
      ~create:(`Exclusive 0o600)
      Eio.Path.(Eio.Stdenv.fs env / catalog_path)
      config;
    let load ?project_sources legacy =
      Embedded.Local_catalog.load ~env ?project_sources ~legacy ~path:catalog_path ()
      |> ok
    in
    Runtime.with_local_catalog ~sw ~env ~daemon_options (load legacy) ~f:(fun _ ->
      failwith "denied source must not invoke the desktop host callback")
    |> expect_error Configuration_invalid;
    print_endline "A trusted file cannot grant external source access.";
    let ungranted = catalog legacy alternate_prompt in
    Runtime.with_local_catalog ~sw ~env ~daemon_options ungranted ~f:(fun runtime ->
      with_client runtime ~f:(fun connection initialized ->
        same_authority initialized;
        let _, (prompt, workspace) = choose_rows connection in
        (match prompt.availability with
         | Unavailable _ -> assert (Option.is_none prompt.current_revision)
         | Available ->
           failwith "the selected path implicitly granted the external project");
        expect_error
          Prompt_unavailable
          (create_session
             connection
             ~key:"catalog-ungranted"
             (selected_spec prompt workspace ~name:"Ungranted external project")));
      Ok ())
    |> ok;
    print_endline
      "The alternate definition requires a separately granted external project.";
    let both = load ~project_sources legacy in
    let secondary, prompt_id, workspace_id =
      Runtime.with_local_catalog ~sw ~env ~daemon_options both ~f:(fun runtime ->
        with_client runtime ~f:(fun connection initialized ->
          same_authority initialized;
          let (legacy_prompt, legacy_workspace), (prompt, workspace) =
            choose_rows connection
          in
          assert (
            Option.equal
              P.Id.Prompt_revision.equal
              legacy_prompt.current_revision
              original.prompt_revision);
          assert (not (P.Id.Prompt_definition.equal legacy_prompt.id prompt.id));
          assert (not (P.Id.Workspace_definition.equal legacy_workspace.id workspace.id));
          let primary =
            create_session
              connection
              ~key:"catalog-primary"
              (selected_spec legacy_prompt legacy_workspace ~name:"Regular original")
            |> ok
          in
          assert (
            Option.equal
              P.Id.Prompt_revision.equal
              primary.prompt_revision
              original.prompt_revision);
          let secondary =
            create_session
              connection
              ~key:"catalog-alternate"
              (selected_spec prompt workspace ~name:"New alternate")
            |> ok
          in
          assert (
            Option.equal
              P.Id.Prompt_revision.equal
              secondary.prompt_revision
              prompt.current_revision);
          expect_error
            Permission_denied
            (create_session
               connection
               ~key:"catalog-crossed"
               (selected_spec prompt legacy_workspace ~name:"Denied crossed pair"));
          Ok (secondary, prompt.id, workspace.id)))
      |> ok
    in
    print_endline
      "Same durable host and principal admitted both explicit pairs and denied a crossed \
       grant.";
    let cold = load ~project_sources { legacy with home = None } in
    Runtime.with_local_catalog ~sw ~env ~daemon_options cold ~f:(fun runtime ->
      with_client runtime ~f:(fun connection current ->
        same_authority current;
        let _, (prompt, workspace) = choose_rows connection in
        [%test_eq: P.Id.Prompt_definition.t] prompt.id prompt_id;
        [%test_eq: P.Id.Workspace_definition.t] workspace.id workspace_id;
        [%test_eq: int] (List.length (C.Admin.list_sessions connection |> ok)) 3);
      verify_retained env runtime original;
      verify_retained env runtime secondary;
      Ok ())
    |> ok;
    print_endline
      "Cold restart without a home retained both catalog identities and reopened the \
       exact pinned sessions.";
    let mutated =
      catalog ~project_sources legacy { alternate_prompt with path = legacy.prompt_file }
    in
    Embedded.Local_catalog.with_host
      mutated
      ~sw
      ~env
      ~daemon_options
      ~f:(fun host ->
        let connection = Embedded.host_connection host in
        same_authority (C.Connection.initialization connection |> Option.value_exn);
        let (original_prompt, _), (prompt, workspace) = choose_rows connection in
        assert (
          Option.equal
            P.Id.Prompt_revision.equal
            original_prompt.current_revision
            original.prompt_revision);
        [%test_eq: P.Id.Prompt_definition.t] prompt.id prompt_id;
        (match prompt.availability with
         | Unavailable { reason } ->
           [%test_eq: string]
             reason
             "Dependency history belongs to a different source intent"
         | Available -> failwith "changed source took over a retained definition");
        assert (Option.is_none prompt.current_revision);
        let rejected = selected_spec prompt workspace ~name:"Changed source" in
        expect_error
          Prompt_unavailable
          (create_session connection ~key:"catalog-source-rebind" rejected);
        let original_row =
          C.Admin.get_session connection original.id |> ok |> P.Public.Snapshot.fields
        in
        check_pin original original_row.session;
        let retained =
          C.Admin.get_session connection secondary.id |> ok |> P.Public.Snapshot.fields
        in
        check_pin secondary retained.session;
        borrowed_reader host ~f:(fun runtime ->
          with_client runtime ~f:(fun reader _ ->
            let row = C.Catalog.get_workspace reader workspace.id |> ok in
            [%test_eq: P.Id.Workspace_definition.t] row.id workspace.id;
            expect_error Permission_denied (C.Catalog.get_prompt reader prompt.id);
            expect_error
              Permission_denied
              (create_session reader ~key:"borrowed-catalog-denied" rejected)));
        [%test_eq: int] (List.length (C.Admin.list_sessions connection |> ok)) 3;
        Ok ())
      ()
    |> ok;
    print_endline
      "Changed source was unavailable and left both pins intact. The borrowed principal \
       kept only its workspace grant.");
  [%expect
    {|
    A trusted file cannot grant external source access.
    The alternate definition requires a separately granted external project.
    Same durable host and principal admitted both explicit pairs and denied a crossed grant.
    Cold restart without a home retained both catalog identities and reopened the exact pinned sessions.
    Changed source was unavailable and left both pins intact. The borrowed principal kept only its workspace grant.
    |}]
;;

let%expect_test "local catalog validation preserves reserved and linked entries" =
  with_fixture (fun env _ fixture ->
    let { legacy; alternate_prompt = prompt; alternate_workspace = workspace; _ } =
      fixture
    in
    let check ~prompts ~workspaces =
      Embedded.Local_catalog.create ~env ~legacy ~prompts ~workspaces ()
      |> expect_error Configuration_invalid
    in
    let file =
      Eio.Path.(Eio.Stdenv.fs env / Option.value_exn legacy.home / "invalid-catalog.sexp")
    in
    let file_path = Option.value_exn (Eio.Path.native file) in
    List.iter
      [ "(workspaces ()) (prompts ()) (permission_profiles ())"
      ; "(workspaces (("
      ; "(workspaces ()) (workspaces ()) (prompts ())"
      ; {|
        (workspaces ())
        (prompts (((id embedded.prompt)
                   (path original/agent.chatmd)
                   (allowed_workspaces (embedded.workspace))
                   (permission_profile embedded.interactive))))
        |}
      ]
      ~f:(fun contents ->
        Eio.Path.save ~create:(`Or_truncate 0o600) file contents;
        Embedded.Local_catalog.load ~env ~legacy ~path:file_path ()
        |> expect_error Configuration_invalid);
    check ~prompts:[ { prompt with id = "embedded.prompt" } ] ~workspaces:[ workspace ];
    check ~prompts:[ prompt ] ~workspaces:[ { workspace with id = "embedded.workspace" } ];
    check ~prompts:[ prompt ] ~workspaces:[];
    check ~prompts:[] ~workspaces:[ workspace ];
    check
      ~prompts:[ { prompt with permission_profile = "missing" } ]
      ~workspaces:[ workspace ];
    check
      ~prompts:[ { prompt with path = Filename.dirname prompt.path ^ "/./agent.chatmd" } ]
      ~workspaces:[ workspace ];
    let project_sources =
      Server.Project_source_configuration.{ external_roots = [ "relative" ]; git = None }
    in
    Embedded.Local_catalog.create
      ~env
      ~project_sources
      ~legacy
      ~prompts:[ prompt ]
      ~workspaces:[ workspace ]
      ()
    |> expect_error Configuration_invalid;
    print_endline
      "Reserved identities, invalid catalog references, non-normalized paths and invalid \
       project-source grants rejected.");
  [%expect
    {| Reserved identities, invalid catalog references, non-normalized paths and invalid project-source grants rejected. |}]
;;
