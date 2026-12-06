open! Core
module P = Agent_protocol
module C = Agent_client
module Server = Agent_server
module Embedded = Server.Embedded
module Runtime = Ochat_desktop_session.Session_runtime
module Controller = Ochat_desktop_session.Session_controller
module Catalog = Library_service

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let with_session env runtime spec f =
  let controller =
    Controller.open_session
      ~clock:(Eio.Stdenv.clock env)
      ~runtime
      ~selection:(Create spec)
      ~mode:Read_write
      ()
    |> ok
  in
  Exn.protect
    ~finally:(fun () -> Controller.close controller)
    ~f:(fun () ->
      let binding = Controller.bind controller |> ok in
      let rec wait state =
        match Controller.State.view state with
        | Ready { projection; _ } ->
          let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
          fields.session
        | Failed error | Access_fenced error -> raise_s [%sexp (error : P.Error.t)]
        | _ -> next state
      and next state =
        Controller.Binding.await_after binding (Controller.State.revision state)
        |> Option.value_exn
        |> wait
      in
      let original = Controller.Binding.read binding |> Option.value_exn |> wait in
      f controller binding original)
;;

let check_handoff env host (options : Embedded.options) =
  let authority =
    C.Connection.initialization (Embedded.host_connection host)
    |> Option.value_exn
    |> Runtime.Authority.of_initialized
  in
  let lose_reply = ref true in
  let hide_receipt = ref true in
  let connect () =
    let%map.Result connection = Embedded.connect_host host in
    let request command =
      let open Result.Let_syntax in
      let%bind result = C.Connection.request connection command in
      match command with
      | Session_send_message _ when !lose_reply ->
        lose_reply := false;
        Error
          (P.Error.create
             Interrupted
             ~message:"fixture lost send reply"
             ~retryable:true
             ())
      | Command_receipt _ when !hide_receipt ->
        (match result with
         | Non_history actual ->
           (match P.Public.Result.Non_history.value actual with
            | Command_receipt (Committed (Sent_message _)) -> ()
            | _ -> failwith "expected the real Embedded committed send receipt")
         | _ -> failwith "unexpected Embedded receipt response");
        hide_receipt := false;
        P.Public.Result.Non_history.of_internal (Command_receipt Missing)
        |> Result.map ~f:(fun missing -> P.Public.Result.Non_history missing)
      | _ -> Ok result
    in
    C.Transport.create
      ~request
      ~next_notification:(fun () -> C.Connection.next_notification connection)
      ~close:(fun () -> C.Connection.close connection)
    |> C.Connection.create
  in
  Runtime.with_borrowed ~authority ~connect ~f:(fun runtime ->
    let current = ref true in
    let scope = Catalog.Scope.embedded runtime ~current:(fun () -> !current) in
    let page = P.Page.Request.create ~limit:12 () |> ok in
    let decode entry = Catalog.Offered.row entry |> Option.value_exn in
    let prompt =
      (Catalog.prompts scope page |> ok).items
      |> List.find_exn ~f:(fun entry -> String.equal (decode entry).name "zz.recovery")
    in
    let first = Catalog.workspaces scope page |> ok in
    let later =
      Catalog.workspaces
        scope
        { page with cursor = Some (Option.value_exn first.next_cursor) }
      |> ok
    in
    let chosen = List.hd_exn later.items in
    let id = (decode chosen).id in
    assert (
      not
        (List.exists first.items ~f:(fun row ->
           P.Id.Workspace_definition.equal (decode row).id id)));
    let defaults = Embedded.session_spec options |> ok in
    let choose workspace name =
      let selected = Catalog.Selection.for_create scope ~prompt ~workspace |> ok in
      Catalog.Selection.create_spec selected ~defaults ~name |> ok
    in
    let original_spec = choose chosen "Original office" in
    with_session env runtime original_spec (fun controller binding original ->
      let message =
        P.Session.Message_content.
          { kind = Plain_text
          ; text = "A real committed Embedded send."
          ; attachments = []
          }
      in
      let await request =
        Controller.Request.await request ~for_binding:binding |> Option.value_exn
      in
      (match
         Controller.start controller ~binding ~queue_if_limited:false |> ok |> await
       with
       | Accepted _ -> ()
       | _ -> failwith "the original fixture did not start");
      let rec await_idle state =
        match Controller.State.view state with
        | Ready { projection; _ } ->
          let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
          (match fields.session.observed_state with
           | Idle -> ()
           | _ -> next state)
        | Failed error | Access_fenced error -> raise_s [%sexp (error : P.Error.t)]
        | _ -> next state
      and next state =
        Controller.Binding.await_after binding (Controller.State.revision state)
        |> Option.value_exn
        |> await_idle
      in
      Controller.Binding.read binding |> Option.value_exn |> await_idle;
      let token =
        match Controller.submit controller ~binding message |> ok |> await with
        | Uncertain token -> token
        | _ -> failwith "lost Embedded reply did not retain the original request"
      in
      (match Controller.reconcile controller ~binding token |> ok |> await |> ok with
       | Missing -> ()
       | _ -> failwith "expected original receipt to remain unresolved");
      let original_id = Catalog.original_workspace_id original |> Option.value_exn in
      [%test_eq: P.Id.Workspace_definition.t] original_id id;
      let offered = Catalog.workspace scope original_id |> ok in
      [%test_eq: P.Id.Workspace_definition.t] (decode offered).id id;
      let next = choose offered "Another office" in
      with_session env runtime next (fun _ _ created ->
        assert (not (P.Id.Session.equal created.id original.id));
        [%test_eq: P.Id.Workspace_definition.t option]
          (Catalog.original_workspace_id created)
          (Some id));
      assert (
        Controller.Binding.read binding
        |> Option.value_exn
        |> Controller.State.pending
        |> List.exists ~f:(phys_equal token));
      current := false;
      assert (Option.is_none (Catalog.Offered.row offered));
      match Catalog.workspace scope id with
      | Error { code = Permission_denied; _ } -> ()
      | _ -> failwith "a retired Embedded origin resolved an actionable choice");
    Ok ())
;;

let verify env root =
  let directory name =
    let path = Filename.concat root name in
    Eio.Path.mkdir ~perm:0o700 Eio.Path.(Eio.Stdenv.fs env / path);
    path
  in
  let prompt_file = Filename.concat root "review.chatmd" in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    Eio.Path.(Eio.Stdenv.fs env / prompt_file)
    "<developer>Work in the selected office.</developer>";
  let workspace = directory "initial" in
  let storage =
    Server.Local_storage.Root.create ~path:(Filename.concat root "sessions") () |> ok
  in
  let options =
    Embedded.
      { workspace
      ; prompt_file
      ; tool_dir = workspace
      ; home = Some root
      ; storage = Durable storage
      ; start_immediately = true
      ; permission_profile = default_permission_profile
      ; attachment_mode = Read_write
      ; event_capacity = 64
      }
  in
  let workspaces =
    List.map
      ("zz-office" :: List.init 13 ~f:(sprintf "chooser-%02d"))
      ~f:(fun id ->
        { Server.Config.Workspace.id
        ; source = Physical (directory id)
        ; access = Shared_write
        ; conflict_domain = None
        ; prompt_limits = []
        })
  in
  let prompts =
    [ { Server.Config.Prompt.id = "zz.recovery"
      ; path = prompt_file
      ; description = None
      ; allowed_workspaces = List.map workspaces ~f:(fun row -> row.id)
      ; permission_profile = options.permission_profile.id
      ; runtime_policy = None
      ; tool_contract = Standard
      ; document_originals = Rendered_only
      ; enabled = true
      }
    ]
  in
  let catalog =
    Embedded.Local_catalog.create ~env ~legacy:options ~prompts ~workspaces () |> ok
  in
  let daemon_options =
    { Server.Daemon.default_options with
      inference_policy =
        Agent_server_test_support.inference_policy
          ~default_model:"recovery-fixture"
          ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
    }
  in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 15. (fun () ->
    Eio.Switch.run (fun sw ->
      Embedded.Local_catalog.with_host
        catalog
        ~sw
        ~env
        ~daemon_options
        ~f:(fun host -> check_handoff env host options)
        ()
      |> ok));
  print_endline
    "Embedded committed original, exact off-page recovery workspace and distinct new \
     session passed."
;;

module Checkpoint = Desktop_route_checkpoint
module Route_store = Desktop_route_store
module Profile = Ochat_desktop_hosts.Runtime_profile

let cold_message = "Exact canonical history across a new process."

let cold_seed env root =
  let prompt_file = Filename.concat root "cold.chatmd" in
  let workspace = Filename.concat root "workspace" in
  Eio.Path.mkdir ~perm:0o700 Eio.Path.(Eio.Stdenv.fs env / workspace);
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    Eio.Path.(Eio.Stdenv.fs env / prompt_file)
    "<developer>Read the retained conversation.</developer>";
  let options =
    Embedded.
      { prompt_file
      ; workspace
      ; tool_dir = workspace
      ; home = Some root
      ; storage = Default
      ; start_immediately = false
      ; permission_profile = default_permission_profile
      ; attachment_mode = Read_write
      ; event_capacity = 64
      }
  in
  let daemon_options =
    { Server.Daemon.default_options with
      inference_policy =
        Agent_server_test_support.inference_policy
          ~default_model:"cold-route-fixture"
          ~post_stream:(fun ~sw:_ ~inputs:_ -> Seq.empty)
    }
  in
  let target, stopped =
    Eio.Switch.run (fun sw ->
      Runtime.with_local ~sw ~env ~daemon_options options ~f:(fun runtime ->
        let authority = Runtime.authority runtime in
        let target (session : P.Session.t) =
          let reference =
            P.Session_ref.create
              ~server_id:(Runtime.Authority.server_id authority)
              ~session_id:session.id
          in
          Checkpoint.Session.embedded
            reference
            ~generation:session.generation
            ~principal:(Runtime.Authority.principal_id authority)
          |> Option.value_exn
        in
        let spec = Embedded.session_spec options |> ok in
        let stopped = with_session env runtime spec (fun _ _ session -> target session) in
        let eligible = { spec with display_name = Some "Cold route fixture" } in
        let selected =
          with_session env runtime eligible (fun controller binding session ->
            let await request =
              Controller.Request.await request ~for_binding:binding |> Option.value_exn
            in
            (match
               Controller.start controller ~binding ~queue_if_limited:false |> ok |> await
             with
             | Accepted _ -> ()
             | _ -> failwith "eligible cold fixture did not start");
            let rec idle state =
              match Controller.State.view state with
              | Ready { projection; _ } ->
                let fields =
                  P.Public.Snapshot.fields (C.Projection.snapshot projection)
                in
                (match fields.session.observed_state with
                 | Idle -> ()
                 | _ -> wait state)
              | Failed error | Access_fenced error -> raise_s [%sexp (error : P.Error.t)]
              | _ -> wait state
            and wait state =
              Controller.Binding.await_after binding (Controller.State.revision state)
              |> Option.value_exn
              |> idle
            in
            Controller.Binding.read binding |> Option.value_exn |> idle;
            let content =
              P.Session.Message_content.
                { kind = Plain_text; text = cold_message; attachments = [] }
            in
            (match Controller.submit controller ~binding content |> ok |> await with
             | Accepted _ -> ()
             | _ -> failwith "cold fixture did not commit the canonical message");
            Controller.Binding.read binding |> Option.value_exn |> idle;
            target session)
        in
        Ok (selected, stopped)))
    |> ok
  in
  assert (Route_store.save (Conversation target) ~env ~home:(Some root));
  let stopped_id = P.Session_ref.session_id (Checkpoint.Session.reference stopped) in
  let generation = Checkpoint.Session.generation stopped in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    Eio.Path.(Eio.Stdenv.fs env / root / "stopped-target")
    (sprintf "%s\n%d\n" (P.Id.Session.to_string stopped_id) generation);
  print_endline
    "Seed process closed after committing the eligible and stopped Embedded sessions."
;;

let cold_read env root =
  let home = Some root in
  let restore checkpoint = Route_store.restore checkpoint ~env ~home in
  let checkpoint = Route_store.load ~env ~home in
  let selected =
    match restore checkpoint with
    | Saved_history (selected, projection) ->
      let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
      assert (
        Option.equal
          String.equal
          fields.session.spec.display_name
          (Some "Cold route fixture"));
      assert (Option.is_none fields.session.active_operation);
      assert (List.length fields.canonical_history.entries <= 24);
      assert (
        List.exists fields.canonical_history.entries ~f:(fun entry ->
          Option.exists (P.Public.History.full_payload entry) ~f:(fun payload ->
            Option.exists
              (P.History_edit.plain_user_parts payload ~provenance:entry.provenance)
              ~f:(fun parts -> String.equal (String.concat parts) cold_message))));
      selected
    | _ -> failwith "cold process did not read the exact eligible Embedded conversation"
  in
  let recover target =
    match restore (Conversation target) with
    | Recover_session same -> assert (Checkpoint.Session.equal target same)
    | _ -> failwith "unavailable or unauthorized cold target reached the conversation"
  in
  let reference = Checkpoint.Session.reference selected in
  let generation = Checkpoint.Session.generation selected in
  let principal = Checkpoint.Session.embedded_principal selected |> Option.value_exn in
  let embedded reference ~generation ~principal =
    Checkpoint.Session.embedded reference ~generation ~principal |> Option.value_exn
  in
  recover (embedded reference ~generation:(generation + 1) ~principal);
  recover (embedded reference ~generation ~principal:(P.Id.Principal.create ()));
  let foreign =
    P.Session_ref.create
      ~server_id:(P.Id.Server.create ())
      ~session_id:(P.Session_ref.session_id reference)
  in
  recover (embedded foreign ~generation ~principal);
  let absent =
    P.Session_ref.create
      ~server_id:(P.Session_ref.server_id reference)
      ~session_id:(P.Id.Session.create ())
  in
  recover (embedded absent ~generation ~principal);
  let stopped_id, stopped_generation =
    match
      String.split_lines
        (Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / root / "stopped-target"))
    with
    | [ id; generation ] -> P.Id.Session.of_string id |> ok, Int.of_string generation
    | _ -> failwith "invalid stopped fixture identity"
  in
  let stopped =
    P.Session_ref.create
      ~server_id:(P.Session_ref.server_id reference)
      ~session_id:stopped_id
  in
  recover (embedded stopped ~generation:stopped_generation ~principal);
  let proposed_principal =
    P.Principal.create
      ~id:principal
      ~authentication_kind:"synthetic-cold-fixture"
      ~scopes:P.Scope.Set.empty
      ~attributes:[]
    |> ok
  in
  let descriptor =
    Profile.create_descriptor
      ~home
      ~name:"Cold named fixture"
      ~endpoint:"http://127.0.0.1:1"
      ~daemon_credential_file:None
    |> ok
  in
  let proposal =
    Profile.confirm
      descriptor
      ~authority:
        (Profile.Authority.of_identity
           ~server:(P.Session_ref.server_id reference)
           ~principal:proposed_principal)
    |> ok
  in
  let approved = Profile.approve proposal ~env in
  let target =
    Checkpoint.Session.named reference ~generation ~profile:approved |> Option.value_exn
  in
  let round_trip route =
    assert (Route_store.save route ~env ~home);
    let read = Route_store.load ~env ~home in
    assert (Checkpoint.equal read route);
    read
  in
  List.iter
    [ Checkpoint.Sessions
    ; Runtime_hosts
    ; Studio None
    ; Studio (Some selected)
    ; Studio (Some target)
    ]
    ~f:(fun route -> ignore (round_trip route : Checkpoint.t));
  (match round_trip (Conversation target) with
   | Conversation loaded ->
     assert (Checkpoint.Session.matches_profile loaded approved);
     assert (
       not (Checkpoint.Session.matches_profile loaded (Profile.approve proposal ~env)));
     recover loaded
   | _ -> failwith "named checkpoint round-trip changed its route");
  ignore (round_trip checkpoint : Checkpoint.t);
  let file =
    Eio.Path.(Eio.Stdenv.fs env / root / ".ochat" / "desktop" / "workbench-route.json")
  in
  Eio.Path.save ~create:(`Or_truncate 0o600) file (String.make 2049 'x');
  assert (Checkpoint.equal (Route_store.load ~env ~home) Sessions);
  ignore (round_trip checkpoint : Checkpoint.t);
  print_endline
    "Fresh process read exact Embedded history without attaching. Wrong host, account \
     and generation, missing and stopped targets, re-pair and oversized metadata were \
     fenced."
;;

let () =
  match Sys.get_argv () with
  | [| _; ("--cold-route-seed" | "--cold-route-read") as mode; root |]
    when Filename.is_absolute root ->
    Eio_main.run (fun env ->
      Mirage_crypto_rng_unix.use_default ();
      let run = if String.equal mode "--cold-route-seed" then cold_seed else cold_read in
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 30. (fun () -> run env root))
  | [| _; root |] when Filename.is_absolute root ->
    Eio_main.run (fun env ->
      Mirage_crypto_rng_unix.use_default ();
      verify env root)
  | _ -> failwith "usage: recovery_workspace_acceptance.exe ABSOLUTE_PRIVATE_FIXTURE_ROOT"
;;
