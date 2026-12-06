open! Core
open Ochat_desktop_hosts
module P = Agent_protocol
module C = Agent_client
module Profile = Runtime_profile
module Runtime = Ochat_desktop_session.Session_runtime

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let change_unopened_session env ~endpoint ~archive session_id =
  Eio.Switch.run (fun sw ->
    let connection =
      Agent_transport_http.Client.connect
        ~sw
        ~env
        ~uri:(Uri.of_string endpoint)
        ~bearer_token:(Some "fixture-creation-lifecycle")
        ~notification_capacity:8
      |> ok
    in
    Exn.protect
      ~finally:(fun () -> C.Connection.close connection)
      ~f:(fun () ->
        ignore
          (C.Session_handle.initialize
             connection
             ~implementation_name:"creation-recovery-fixture"
             ~implementation_version:"1"
           |> ok
           : P.Initialize.Response.t);
        let key () =
          P.Id.Transaction.(create () |> to_string) |> P.Idempotency_key.of_string |> ok
        in
        let attachment_id =
          match
            C.Connection.request
              connection
              (Session_attach
                 { session_id
                 ; requested_mode = Owner_read_write
                 ; subscribe = false
                 ; after_sequence = None
                 ; history_budget = None
                 ; reclaim_token = None
                 ; idempotency_key = key ()
                 })
            |> ok
          with
          | Session_attach reply -> reply.attachment.id
          | _ -> failwith "fixture could not acquire the separate lifecycle attachment"
        in
        let observation () =
          match
            C.Connection.request connection (Session_get { session_id; history = None })
            |> ok
          with
          | Session_get snapshot -> P.Public.Snapshot.fields snapshot
          | _ -> failwith "fixture could not read the original session"
        in
        let original = (observation ()).session in
        assert (Int.equal original.generation 0);
        let command : P.Command.t =
          if archive
          then
            Session_delete
              { session_id
              ; attachment_id
              ; expected_revision = original.revision
              ; policy = Archive
              ; confirmation = P.Id.Session.to_string session_id
              ; idempotency_key = key ()
              }
          else
            Session_reset
              { session_id
              ; attachment_id
              ; expected_revision = original.revision
              ; keep_history = true
              ; keep_tasks = true
              ; keep_cache = true
              ; keep_workspace = true
              ; keep_grants = true
              ; keep_labels = true
              ; idempotency_key = key ()
              }
        in
        ignore (C.Connection.request connection command |> ok : P.Public.Result.t);
        let current = observation () in
        let module L = P.Session_lifecycle in
        let lifecycle = Option.value_exn current.lifecycle in
        if archive
        then (
          assert (Int.equal current.session.generation 0);
          assert (L.Result.Status.equal (L.Observation.status lifecycle) Archived);
          None)
        else (
          assert (Int.equal current.session.generation 1);
          Some (L.Observation.expected lifecycle))))
;;

type creation_reset =
  | No_reset
  | Before_attach
  | After_lost_attach
  | Archived_before_attach
[@@deriving equal, sexp_of]

let run
      env
      ~endpoint
      ~set_credential
      ~store
      ~profile
      ~replace_approval
      ~still_current:live
  =
  let module Controller = Ochat_desktop_session.Session_controller in
  let module Expected = P.Session_lifecycle.Expected in
  let authority = Profile.authority profile in
  let features =
    [ P.History_budget.feature
    ; P.Session_lifecycle.Observed_attach.feature
    ; P.Session.Upgrade_prompt_request.current_catalog_feature
    ]
  in
  let open_physical profile ~sw ~max_inbound_event_bytes =
    let recheck () = Runtime_profiles.check_current store ~env profile in
    match
      Profile.connect
        profile
        ~sw
        ~env
        ~still_current:live
        ~recheck
        ~notification_capacity:64
        ?max_inbound_event_bytes
        ~features
        ()
    with
    | Ok (Verified opened) -> Ok opened
    | Ok (Mismatch _) ->
      Error
        (P.Error.create
           Permission_denied
           ~message:"The fixture pairing no longer matches the initialized account."
           ~retryable:false
           ())
    | Error _ as failure -> failure
  in
  let with_runtime ?intercept profile ~f =
    let initialized =
      Eio.Switch.run (fun sw ->
        let opened = open_physical profile ~sw ~max_inbound_event_bytes:None |> ok in
        C.Connection.close opened.connection;
        opened.initialized)
    in
    let last_connection = ref None in
    Runtime.with_borrowed_scoped
      ~authority:(Runtime.Authority.of_initialized initialized)
      ~verify:(fun () -> Runtime_profiles.check_current store ~env profile)
      ~connect:(fun ~sw ~max_inbound_event_bytes ->
        Result.bind (open_physical profile ~sw ~max_inbound_event_bytes) ~f:(fun opened ->
          last_connection := Some opened.connection;
          match intercept with
          | None -> Ok opened.connection
          | Some intercept ->
            let wrapped =
              C.Transport.create
                ~request:(function
                  | Protocol_initialize _ ->
                    P.Public.Result.Non_history.of_internal
                      (Protocol_initialize opened.initialized)
                    |> Result.map ~f:(fun result -> P.Public.Result.Non_history result)
                  | command ->
                    intercept command ~forward:(fun () ->
                      C.Connection.request opened.connection command))
                ~next_notification:(fun () ->
                  C.Connection.next_notification opened.connection)
                ~close:(fun () -> C.Connection.close opened.connection)
              |> C.Connection.create
            in
            (match
               C.Session_handle.initialize_with_features
                 wrapped
                 ~implementation_name:"creation-recovery-fixture"
                 ~implementation_version:"1"
                 ~features
             with
             | Ok _ -> Ok wrapped
             | Error _ as failure ->
               C.Connection.close wrapped;
               failure)))
      ~f:(fun runtime ->
        f runtime ~selected_connection:(fun () -> Option.value_exn !last_connection))
  in
  let choose_catalog () =
    Eio.Switch.run (fun sw ->
      let opened = open_physical profile ~sw ~max_inbound_event_bytes:None |> ok in
      Exn.protect
        ~finally:(fun () -> C.Connection.close opened.connection)
        ~f:(fun () ->
          let page = P.Page.Request.create ~limit:8 () |> ok in
          let prompts =
            C.Catalog.prompts_page
              opened.connection
              { page; enabled = Some true; available = Some true }
            |> ok
          in
          let workspaces =
            C.Catalog.workspaces_page
              opened.connection
              { page; kind = None; access = None; available = Some true }
            |> ok
          in
          let prompt =
            List.find_exn prompts.items ~f:(fun row ->
              String.equal row.P.Prompt.name "restart.prompt")
          in
          let workspace =
            List.find_exn workspaces.items ~f:(fun row ->
              String.equal row.P.Workspace.name "restart.workspace")
          in
          prompt, workspace))
  in
  let wait binding =
    let rec wait state =
      match Controller.State.view state with
      | Opening ->
        Controller.Binding.await_after binding (Controller.State.revision state)
        |> Option.value_exn
        |> wait
      | settled -> settled
    in
    Controller.Binding.read binding |> Option.value_exn |> wait
  in
  let with_controller runtime selection ~f =
    let owner =
      Controller.open_session
        ~runtime
        ~clock:(Eio.Stdenv.clock env)
        ~selection
        ~mode:Read_write
        ()
      |> ok
    in
    Exn.protect
      ~finally:(fun () -> Controller.close owner)
      ~f:(fun () ->
        let binding = Controller.bind owner |> ok in
        f owner binding (wait binding))
  in
  set_credential "fixture-daemon-conversation";
  let prompt, workspace = choose_catalog () in
  let spec =
    P.Session.Spec.create
      ~execution_host:Daemon
      ~prompt:(Catalog prompt.id)
      ~workspace:(Configured workspace.id)
      ~liveness:Detached
      ~persistence:Durable
      ~start_immediately:false
      ~display_name:"Borrowed fixture"
      ~labels:[]
      ()
    |> ok
  in
  let check_creation_recovery reset =
    let creates = ref 0
    and created = ref None
    and attaches = ref [] in
    let change_session ~archive original =
      change_unopened_session env ~endpoint ~archive original
    in
    let lost () =
      Error
        (P.Error.create
           Interrupted
           ~message:"fixture lost the committed reply"
           ~retryable:true
           ())
    in
    let intercept command ~forward =
      match command with
      | P.Command.Session_create _ ->
        Int.incr creates;
        (match forward () |> ok with
         | P.Public.Result.Session_create reply -> created := Some reply.session.id
         | _ -> failwith "fixture did not observe a successful Create");
        lost ()
      | Session_attach_observed request ->
        let first = List.is_empty !attaches in
        attaches := request.expected :: !attaches;
        if
          first
          && (equal_creation_reset reset No_reset
              || equal_creation_reset reset After_lost_attach)
        then (
          ignore (forward () |> ok : P.Public.Result.t);
          lost ())
        else forward ()
      | _ -> forward ()
    in
    let passed, current =
      with_runtime ~intercept profile ~f:(fun runtime ~selected_connection:_ ->
        let prompt_revision = Option.value_exn prompt.current_revision in
        with_controller
          runtime
          (Create_verified { spec; prompt_revision })
          ~f:(fun owner binding view ->
            (match view with
             | Failed _ -> ()
             | _ -> failwith "fixture did not lose Create reply");
            let pending () =
              Controller.Binding.read binding
              |> Option.value_exn
              |> Controller.State.pending
              |> List.hd_exn
            in
            let await request =
              Controller.Request.await request ~for_binding:binding |> Option.value_exn
            in
            let reconcile original =
              Controller.reconcile owner ~binding original |> ok |> await |> ok
            in
            let original = Option.value_exn !created in
            let current =
              match reset with
              | Before_attach -> change_session ~archive:false original
              | Archived_before_attach -> change_session ~archive:true original
              | No_reset | After_lost_attach -> None
            in
            (match reconcile (pending ()) with
             | Committed (Created_session id) -> assert (P.Id.Session.equal id original)
             | _ -> failwith "fixture lacked the real committed Create receipt");
            let retry () = Controller.retry_attachment owner ~binding |> ok |> await in
            let current =
              match reset with
              | Before_attach | Archived_before_attach -> current
              | No_reset | After_lost_attach ->
                (match retry () with
                 | Uncertain original ->
                   assert (Controller.Pending.is_attachment original)
                 | _ -> failwith "fixture did not lose the first guarded Attach reply");
                let current =
                  if equal_creation_reset reset After_lost_attach
                  then change_session ~archive:false original
                  else None
                in
                (match reconcile (pending ()) with
                 | Committed (Attached_session id) ->
                   assert (P.Id.Session.equal id original)
                 | _ ->
                   failwith "fixture lacked the real committed guarded Attach receipt");
                current
            in
            let outcome = retry () in
            assert (Int.equal !creates 1);
            let expected_dispatches =
              match reset with
              | No_reset -> 2
              | Before_attach | Archived_before_attach -> 0
              | After_lost_attach -> 1
            in
            let matched =
              match reset, outcome with
              | No_reset, Accepted () ->
                (match wait binding with
                 | Ready { mode = Read_write; projection } ->
                   let session =
                     (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
                   in
                   P.Id.Session.equal session.id original
                   && Int.equal session.generation 0
                 | _ -> false)
              | ( (Before_attach | After_lost_attach | Archived_before_attach)
                , Rejected { code = Conflict; retryable = false; _ } ) ->
                Option.is_some (Controller.creation_requires_selection owner)
              | _ -> false
            in
            let passed =
              matched
              && Int.equal (List.length !attaches) expected_dispatches
              && List.for_all !attaches ~f:(fun expected ->
                Int.equal (Expected.generation expected) 0
                && P.Id.Session.equal
                     (P.Session_ref.session_id (Expected.reference expected))
                     original)
            in
            passed, current))
    in
    Option.iter current ~f:(fun expected ->
      with_runtime profile ~f:(fun runtime ~selected_connection:_ ->
        with_controller runtime (Attach_verified expected) ~f:(fun _ _ -> function
          | Ready { mode = Read_write; projection } ->
            let session =
              (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
            in
            assert (Int.equal session.generation 1);
            assert (
              P.Id.Session.equal
                session.id
                (P.Session_ref.session_id (Expected.reference expected)))
          | _ ->
            failwith
              "an explicit current Library selection did not reopen the reset session")));
    print_s [%sexp "named Create recovery", (reset : creation_reset), (passed : bool)];
    passed
  in
  assert (
    List.for_all
      (List.map
         [ No_reset; Before_attach; After_lost_attach; Archived_before_attach ]
         ~f:check_creation_recovery)
      ~f:Fn.id);
  let check_confirmed_create_prompt_pin () =
    let module L = P.Session_lifecycle in
    let module Public = P.Public.Result in
    let installed_revision = Option.value_exn prompt.current_revision in
    let reviewed_revision =
      P.Id.Prompt_revision.of_string "prv_reviewed_before_reload" |> ok
    in
    assert (not (P.Id.Prompt_revision.equal reviewed_revision installed_revision));
    let reviewed = ref false in
    let created = ref None in
    let observed_birth = ref false in
    let attempted_attach = ref false in
    let check_installed_pin (session : P.Session.t) =
      assert (Int.equal session.generation 0);
      assert (
        Option.equal
          P.Id.Prompt_revision.equal
          session.prompt_revision
          (Some installed_revision))
    in
    let intercept (command : P.Command.t) ~forward =
      match command with
      | Session_attach _ | Session_attach_observed _ ->
        attempted_attach := true;
        Error (P.Error.invalid_request "fixture blocked an unexpected Attach")
      | _ ->
        let reply = forward () |> ok in
        (match command, reply with
         | Prompt_get _, Public.Non_history result ->
           (match Public.Non_history.value result with
            | Prompt_get row ->
              assert (P.Id.Prompt_definition.equal row.id prompt.id);
              (* The last catalog read still sees the reviewed pin. Create and
                 its retained observation come unchanged from the daemon. *)
              reviewed := true;
              Public.Non_history.of_internal
                (Prompt_get { row with current_revision = Some reviewed_revision })
              |> Result.map ~f:(fun result -> Public.Non_history result)
            | _ -> failwith "missing prompt catalog read before Create")
         | Session_create _, Public.Session_create { session; attachment = None; _ } ->
           assert !reviewed;
           assert (Option.is_none !created);
           check_installed_pin session;
           created
           := Some
                (P.Session_ref.create ~server_id:authority.server ~session_id:session.id);
           Ok reply
         | Session_get { session_id; _ }, Public.Session_get snapshot ->
           let fields = P.Public.Snapshot.fields snapshot in
           let lifecycle = Option.value_exn fields.lifecycle in
           let expected = L.Observation.expected lifecycle in
           let original = Option.value_exn !created in
           check_installed_pin fields.session;
           assert (P.Id.Session.equal (P.Session_ref.session_id original) session_id);
           assert (L.Observation.matches_session lifecycle fields.session);
           assert (P.Session_ref.equal (Expected.reference expected) original);
           assert (L.Revision.equal (Expected.lifecycle_revision expected) L.Revision.zero);
           assert (L.Result.Status.equal (L.Observation.status lifecycle) Active);
           assert (L.Result.Admission.equal (L.Observation.admission lifecycle) Automatic);
           observed_birth := true;
           Ok reply
         | _ -> Ok reply)
    in
    with_runtime ~intercept profile ~f:(fun runtime ~selected_connection:_ ->
      with_controller
        runtime
        (Create_verified { spec; prompt_revision = reviewed_revision })
        ~f:(fun owner _ view ->
          if !attempted_attach
          then failwith "Create dispatched Attach for a different prompt revision";
          match view with
          | Created_unattached (reference, Some { code = Conflict; retryable = false; _ })
            ->
            assert !observed_birth;
            assert (P.Session_ref.equal reference (Option.value_exn !created));
            assert (Option.is_some (Controller.creation_requires_selection owner))
          | _ ->
            failwith "confirmed Create did not require selection after the pin changed"));
    print_endline "confirmed named Create refused Attach for a changed prompt revision"
  in
  check_confirmed_create_prompt_pin ();
  let expected =
    with_runtime profile ~f:(fun runtime ~selected_connection ->
      let prompt_revision = Option.value_exn prompt.current_revision in
      with_controller
        runtime
        (Create_verified { spec; prompt_revision })
        ~f:(fun owner binding -> function
          | Ready { mode = Read_write; projection } ->
            let row =
              (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
            in
            assert (
              P.Id.Server.equal
                authority.server
                (Runtime.Authority.server_id (Runtime.authority runtime)));
            (match row.observed_state with
             | Stopped -> ()
             | _ -> failwith "Create activated the remote session");
            assert (
              Option.equal
                P.Id.Prompt_revision.equal
                row.prompt_revision
                (Some prompt_revision));
            let observed = Controller.observed_incarnation owner |> Option.value_exn in
            let selected = Controller.Selected.acquire owner ~binding |> ok in
            assert (Controller.Selected.can_review_prompt_upgrade selected);
            let lookup =
              Controller.Selected.read selected (Prompt_upgrade_target prompt.id)
              |> ok
              |> Controller.Request.await ~for_binding:binding
              |> Option.value_exn
              |> ok
            in
            assert (P.Id.Prompt_definition.equal lookup.id prompt.id);
            let ready = Controller.Binding.read binding |> Option.value_exn in
            C.Connection.close (selected_connection ());
            let disconnected =
              Controller.Binding.await_after binding (Controller.State.revision ready)
              |> Option.value_exn
            in
            (match Controller.State.view disconnected with
             | Access_fenced { code = Interrupted; _ } -> ()
             | _ -> failwith "a disconnected named client retained its projection");
            assert (Controller.State.can_reconnect_verified disconnected);
            assert (Option.is_none (Controller.State.session disconnected));
            assert (not (Controller.Selected.is_current selected));
            with_controller
              runtime
              (Attach_verified observed)
              ~f:(fun fresh binding -> function
              | Ready { projection; mode = Read_write } ->
                let original_connection = selected_connection () in
                let row =
                  (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
                in
                assert (
                  P.Id.Session.equal
                    row.id
                    (P.Session_ref.session_id (Expected.reference observed)));
                assert (Int.equal row.generation (Expected.generation observed));
                Controller.take_receipts fresh ~from:owner |> ok;
                let verify_reselection () =
                  Controller.verify_writer_reselection
                    fresh
                    ~binding
                    ~expected:observed
                    ~require_writer:false
                    ~still_selected:live
                  |> ok
                  |> Controller.Request.await ~for_binding:binding
                  |> Option.value_exn
                  |> ok
                in
                let original =
                  Controller.command_observation fresh ~binding |> Option.value_exn
                in
                let preserved () =
                  let current =
                    Controller.command_observation fresh ~binding |> Option.value_exn
                  in
                  assert (
                    P.Id.Attachment.equal original.attachment.id current.attachment.id);
                  match wait binding with
                  | Ready { projection = current; mode = Read_write } ->
                    assert (phys_equal projection current)
                  | _ -> failwith "the retained writer's live projection changed"
                in
                (match verify_reselection () with
                 | Reuse_writer -> preserved ()
                 | Reattach_writer ->
                   failwith "an unchanged writer required a new attachment");
                set_credential "fixture-daemon-reader";
                (match verify_reselection () with
                 | Reattach_writer -> preserved ()
                 | Reuse_writer -> failwith "a reduced grant reused the live writer");
                set_credential "fixture-daemon-conversation";
                with_controller
                  runtime
                  (Attach_verified observed)
                  ~f:(fun temporary binding -> function
                  | Ready { mode = Read_write; _ } ->
                    let selected = Controller.Selected.acquire temporary ~binding |> ok in
                    let settlement =
                      Controller.Selected.detach selected ~receipt_binding:binding
                      |> ok
                      |> Controller.Selected.await_detach ~for_binding:binding
                    in
                    (match settlement, wait binding with
                     | Some (Accepted ()), Detached -> ()
                     | _ -> failwith "detach acknowledgement kept a writer in Ready")
                  | _ -> failwith "independent attachment failed");
                (match verify_reselection () with
                 | Reattach_writer -> preserved ()
                 | Reuse_writer ->
                   failwith "a revision-only host advance reused a stale writer");
                let ready = Controller.Binding.read binding |> Option.value_exn in
                C.Connection.close original_connection;
                let disconnected =
                  Controller.Binding.await_after binding (Controller.State.revision ready)
                  |> Option.value_exn
                in
                assert (Controller.State.can_reconnect_verified disconnected);
                set_credential "fixture-daemon-changed-kind";
                with_controller runtime (Attach_verified observed) ~f:(fun _ _ -> function
                  | Access_fenced ({ code = Permission_denied; _ } as failure) ->
                    Controller.reject_verified_reconnect fresh failure
                  | _ -> failwith "a new authentication kind reopened the conversation");
                let denied = Controller.Binding.read binding |> Option.value_exn in
                assert (not (Controller.State.can_reconnect_verified denied));
                assert (Option.is_none (Controller.State.session denied))
              | _ -> failwith "explicit reconnect did not verify the original session");
            observed
          | Unattached (_, Some error)
          | Created_unattached (_, Some error)
          | Failed error
          | Access_fenced error -> raise_s [%sexp (error : P.Error.t)]
          | _ -> failwith "borrowed create did not install the negotiated writer"))
  in
  set_credential "fixture-daemon-conversation";
  with_runtime profile ~f:(fun runtime ~selected_connection ->
    with_controller runtime (Attach_verified expected) ~f:(fun owner binding -> function
      | Ready { mode = Read_write; _ } ->
        let original =
          Controller.command_observation owner ~binding |> Option.value_exn
        in
        let key = P.Idempotency_key.of_string "retained-writer-detached-by-peer" |> ok in
        let detached =
          C.Connection.request
            (selected_connection ())
            (Session_detach
               { session_id = original.attachment.session_id
               ; attachment_id = original.attachment.id
               ; idempotency_key = key
               })
          |> ok
        in
        (match detached with
         | Non_history result ->
           (match P.Public.Result.Non_history.value result with
            | Session_detach _ -> ()
            | _ -> failwith "the fixture did not acknowledge the external detach")
         | _ -> failwith "the fixture returned an unexpected detach response");
        let request =
          Controller.verify_writer_reselection
            owner
            ~binding
            ~expected
            ~require_writer:false
            ~still_selected:live
          |> ok
        in
        assert (Option.is_none (Controller.Request.await request ~for_binding:binding));
        let fenced = Controller.Binding.read binding |> Option.value_exn in
        (match Controller.State.view fenced with
         | Access_fenced { code = Permission_denied; _ } ->
           assert (Controller.State.can_reconnect_verified fenced)
         | _ -> failwith "a missing writer did not preserve verified reconnect");
        with_controller
          runtime
          (Attach_verified expected)
          ~f:(fun fresh binding -> function
          | Ready { mode = Read_write; _ } ->
            Controller.take_receipts fresh ~from:owner |> ok;
            let current =
              Controller.command_observation fresh ~binding |> Option.value_exn
            in
            assert (
              not (P.Id.Attachment.equal original.attachment.id current.attachment.id))
          | _ -> failwith "the missing writer could not be reopened")
      | _ -> failwith "the old attachment was unavailable before the fixture detach"));
  set_credential "fixture-daemon-reader";
  let replacement =
    with_runtime profile ~f:(fun runtime ~selected_connection:_ ->
      let stale =
        Expected.create
          ~reference:(Expected.reference expected)
          ~generation:(Expected.generation expected + 1)
          ~session_revision:(Expected.session_revision expected)
          ~lifecycle_revision:(Expected.lifecycle_revision expected)
        |> ok
      in
      with_controller runtime (Attach_verified stale) ~f:(fun _ _ -> function
        | Unattached (_, Some { code = Conflict; _ }) -> ()
        | _ -> failwith "changed incarnation was not rejected before publication");
      with_controller runtime (Attach_verified_writer expected) ~f:(fun _ _ -> function
        | Unattached (_, Some { code = Permission_denied; _ }) -> ()
        | Access_fenced { code = Permission_denied; _ } -> ()
        | _ ->
          failwith "the explicit edit request admitted an unrequested read-only lease");
      with_controller runtime (Attach_verified expected) ~f:(fun owner binding -> function
        | Ready { mode = Read_only; _ } ->
          let labels = Controller.borrowed_labels owner |> Option.value_exn in
          assert (Option.equal String.equal labels.agent (Some prompt.name));
          assert (Option.equal String.equal labels.workspace (Some workspace.name));
          let replacement = replace_approval () in
          let request = Controller.history_page owner ~binding ~position:Latest |> ok in
          (* The old physical Initialize and subscription are still alive at
             revocation. A read must fence rather than returning its contents. *)
          assert (Option.is_none (Controller.Request.await request ~for_binding:binding));
          (match wait binding with
           | Access_fenced { code = Conflict; _ } -> ()
           | _ -> failwith "the live old projection survived durable revocation");
          let fenced = Controller.Binding.read binding |> Option.value_exn in
          assert (not (Controller.State.can_reconnect_verified fenced));
          replacement
        | Unattached (_, Some error) | Failed error | Access_fenced error ->
          raise_s [%sexp (error : P.Error.t)]
        | _ ->
          failwith "the actual fresh account did not reduce the attachment to read only"))
  in
  with_runtime replacement ~f:(fun runtime ~selected_connection:_ ->
    with_controller runtime (Attach_verified expected) ~f:(fun _ _ -> function
      | Ready { projection; mode = Read_only } ->
        let row = (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session in
        assert (
          P.Id.Session.equal
            row.id
            (P.Session_ref.session_id (Expected.reference expected)))
      | _ -> failwith "closing the retired clients changed the host-owned session"));
  print_endline
    "borrowed guarded Create, explicit verified reconnect, stale selection, fresh \
     read-only mode, live revocation and re-pair passed"
;;
