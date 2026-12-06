open! Core
module P = Agent_protocol
module Profile = Ochat_desktop_hosts.Runtime_profile
module Profiles = Ochat_desktop_hosts.Runtime_profiles
module Authority = Library_service.Scope
module Peers = Library_read_peers
module Daemon = Agent_server.Daemon
module Scope = Gpuio_eio.Scope
module Aggregate = Library_aggregate
module Search = Aggregate.Search
module Support = Agent_server_test_support

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let live () = true
let session_name = "Catalog review from two runtimes"

let seed ?(key = "all-hosts-catalog-fixture") ?(name = session_name) daemon =
  let writer =
    Support.connection daemon (Support.principal_with_id "pri_catalog_fixture")
  in
  Exn.protect
    ~finally:(fun () -> Agent_client.Connection.close writer)
    ~f:(fun () ->
      Support.initialize writer;
      let request = Support.create_request ~key () in
      let request =
        { request with spec = { request.spec with display_name = Some name } }
      in
      match Agent_client.Connection.request writer (Session_create request) |> ok with
      | Session_create result -> result.session
      | _ -> failwith "Expected one synthetic catalog session")
;;

type host =
  { proposal : Profile.proposal
  ; opened : int ref
  ; closed : int ref
  ; connections_changed : Eio.Condition.t
  ; disconnect : (unit -> unit) option ref
  }

let start_host env sw ~root ~name scopes =
  let path filename = Eio.Path.(Eio.Stdenv.fs env / filename) in
  let directory = Filename.concat root name in
  Eio.Path.mkdir ~perm:0o700 (path directory);
  let prompt = Filename.concat directory "agent.chatmd" in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    (path prompt)
    "<developer>Library catalog fixture. Never run inference.</developer>";
  let options =
    { Daemon.default_options with
      inference_policy =
        Agent_server_test_support.inference_policy
          ~default_model:"never-called"
          ~post_stream:(fun ~sw:_ ~inputs:_ -> failwith "unexpected inference")
    }
  in
  let daemon =
    Daemon.start
      ~sw
      ~env
      ~config:(Agent_server_test_support.config directory directory prompt)
      ~tool_dir:directory
      ~home:directory
      ~process_start_identity:None
      ~options
      ()
    |> ok
  in
  let server = Agent_store.Session_store.server_id (Daemon.store daemon) in
  let principal =
    Agent_server_test_support.principal_with_scopes
      "pri_catalog_fixture"
      (P.Scope.Set.of_list scopes)
  in
  let socket = Filename.concat directory "agent.sock" in
  let listener = Eio.Net.listen ~sw ~backlog:4 (Eio.Stdenv.net env) (`Unix socket) in
  let opened = ref 0 in
  let closed = ref 0 in
  let connections_changed = Eio.Condition.create () in
  let disconnect = ref None in
  let authenticate flow _ =
    Int.incr opened;
    (* The server's parked read holds the descriptor until the socket shuts
       down. Signal EOF to the client and let the server own the close. *)
    disconnect := Some (fun () -> Eio.Flow.shutdown flow `All);
    Ok (Operator_authorization.trusted_local principal)
  in
  let serve =
    Agent_transport_socket.Server.serve
      ~dispatcher:(Daemon.dispatcher daemon)
      ~close_connection:(Daemon.close_connection daemon)
      ~authenticate
      ~max_line_length:1048576
      ~outgoing_capacity:16
      ~max_attachments:4
      ~on_protocol_error:ignore
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Eio.Net.run_server
      listener
      (fun flow address ->
         Exn.protect
           ~f:(fun () -> serve flow address)
           ~finally:(fun () ->
             Int.incr closed;
             Eio.Condition.broadcast connections_changed))
      ~on_error:(function
        | Eio.Io _ | End_of_file -> ()
        | exn -> raise exn));
  let descriptor =
    Profile.create_descriptor
      ~home:(Some root)
      ~name
      ~endpoint:("unix://" ^ socket)
      ~daemon_credential_file:None
    |> ok
  in
  let authority = Profile.Authority.of_identity ~server ~principal in
  ( { proposal = Profile.confirm descriptor ~authority |> ok
    ; opened
    ; closed
    ; connections_changed
    ; disconnect
    }
  , daemon )
;;

let pair store ~env ?previous (host : host) =
  let update = Profiles.Pair { previous; paired = host.proposal } in
  let settlement = Profiles.update store ~env ~admit:live update |> ok in
  let published = settlement.result |> ok in
  Option.value_exn published.paired
;;

let verify_catalog_denial env daemon ~hosts ~full ~limited =
  let module Service = Library_service in
  let module Results = Launcher_search_results in
  let principal = Support.principal_with_scopes "pri_catalog_fixture" P.Scope.Set.empty in
  let requests = ref [] in
  let connection =
    Support.connection_with_request_observer
      daemon
      principal
      ~observe_request:(fun command ->
        requests := P.Command.method_name command :: !requests)
  in
  Exn.protect
    ~finally:(fun () -> Agent_client.Connection.close connection)
    ~f:(fun () ->
      Support.initialize connection;
      requests := [];
      let authority =
        Authority.with_read_peer
          (Library_hosts.authority hosts limited ~current:live)
          ~clock:(Eio.Stdenv.clock env)
          connection
        |> ok
      in
      assert (not (Service.Selection.can_read_transcript authority));
      let query =
        Service.catalog_query
          ~organization:P.Session_organization.Query.default
          ~workspace_id:None
          ~archive:Active
      in
      let term = P.Search_term.create "catalog review" |> ok in
      let denied (error : P.Error.t) =
        P.Error.equal_code error.code Permission_denied
        && String.equal error.message "missing scope session.transcript.read"
      in
      let reject = function
        | Error error -> assert (denied error)
        | Ok _ -> failwith "A denied transcript principal received session data"
      in
      let passages = Service.Search.create authority query ~term |> ok in
      Service.sessions authority query |> reject;
      Service.Search.page passages None |> reject;
      Results.read authority query ~term |> reject;
      let sources = [ full; Aggregate.source (Named limited) (Some authority) ] in
      let is_limited source =
        String.equal (Aggregate.label source) (Profile.name limited)
      in
      let verify_unavailable = function
        | [ (source, error) ] -> assert (is_limited source && denied error)
        | _ -> failwith "Expected only the denied runtime to be unavailable"
      in
      let search =
        Search.capture sources ~workspace:Authorized_catalog ~filter:All ~current:live
        |> Search.first ~term
        |> Search.read
        |> Search.current
      in
      verify_unavailable search.unavailable;
      let full_hit = List.hd_exn search.items in
      assert (List.length search.items = 1);
      assert (not (String.equal (Search.origin full_hit) (Profile.name limited)));
      assert (Results.can_open (Search.result full_hit));
      let page =
        Aggregate.first sources ~workspace:Authorized_catalog ~filter:All
        |> Aggregate.read
        |> Aggregate.current
      in
      verify_unavailable page.unavailable;
      let visible = List.hd_exn page.rows in
      assert (List.length page.rows = 1 && not (is_limited visible.source));
      assert (Aggregate.can_open visible);
      assert (
        match page.total, page.needs_input with
        | At_least 1, At_least 0 -> true
        | _ -> false);
      assert (
        List.equal
          String.equal
          (List.rev !requests)
          [ "session.list"
          ; "session.search"
          ; "session.list"
          ; "session.list"
          ; "session.list"
          ]))
;;

let verify_read_only_catalog_attach env daemon row ~authority =
  let module Handle = Agent_client.Session_handle in
  let module Attach = P.Session_lifecycle.Observed_attach in
  assert (not (Authority.has_scope authority Send_messages));
  assert (Aggregate.can_open row);
  let admission = Aggregate.admit row ~still_selected:live |> ok in
  let expected =
    match admission.subject with
    | Retained { expected; _ } -> expected
    | New_session _ -> failwith "Expected the observed retained catalog row"
  in
  let principal =
    Support.principal_with_scopes
      "pri_catalog_fixture"
      (P.Scope.Set.singleton View_session_transcript)
  in
  let connection = Support.connection daemon principal in
  Exn.protect
    ~finally:(fun () -> Agent_client.Connection.close connection)
    ~f:(fun () ->
      ignore
        (Handle.initialize
           ~bounded_history:true
           ~observed_attachment:true
           connection
           ~implementation_name:"library-read-only-fixture"
           ~implementation_version:"dev"
         |> ok
         : P.Initialize.Response.t);
      let initialized =
        Agent_client.Connection.initialization connection |> Option.value_exn
      in
      assert (P.Id.Server.equal initialized.server_id admission.server_id);
      assert (P.Id.Principal.equal initialized.principal.id admission.principal_id);
      assert (not (P.Principal.has_scope initialized.principal Send_messages));
      assert (
        List.for_all
          [ P.History_budget.feature; Attach.feature ]
          ~f:(List.mem initialized.enabled_features ~equal:String.equal));
      let request =
        Attach.create
          ~expected
          ~mode:Read_only
          ~history_budget:(P.History_budget.create ~max_entries:8 ~max_bytes:16_384 |> ok)
          ~idempotency_key:(P.Idempotency_key.of_string "catalog-observed-reader" |> ok)
      in
      Eio.Switch.run (fun sw ->
        let handle =
          Handle.attach_observed
            ~sw
            ~clock:(Eio.Stdenv.clock env)
            ~connection
            ~initialized_as:initialized
            ~request
            ()
          |> ok
        in
        let attached = Handle.attachment handle in
        assert (P.Session.equal_attachment_mode attached.mode Read_only);
        assert (P.Id.Session.equal attached.session_id row.summary.session.id);
        Handle.detach handle |> ok))
;;

let verify_catalog_conflict peers ~current ~other ~other_initialized other_daemon =
  let authority profile = Peers.authority peers profile in
  let sources =
    List.map [ current; other ] ~f:(fun profile ->
      Aggregate.source (Named profile) (authority profile))
  in
  let first () =
    Aggregate.first sources ~workspace:Authorized_catalog ~filter:All |> Aggregate.read
  in
  let previous = first () in
  let prior = Aggregate.current previous in
  let prior_keys = List.map prior.rows ~f:Aggregate.row_key in
  let from profile (row : Aggregate.row) =
    String.equal (Aggregate.label row.source) (Profile.name profile)
  in
  assert (List.exists prior.rows ~f:(from current));
  assert (List.exists prior.rows ~f:(from other));
  let cursor = Option.value_exn prior.next in
  let next = Aggregate.read cursor |> Aggregate.current in
  assert (List.is_empty next.unavailable && List.exists next.rows ~f:(from other));
  let newest =
    seed ~key:"catalog-page-conflict" ~name:"catalog-page-conflict" other_daemon
  in
  let attempted = Aggregate.read cursor in
  let retained =
    Aggregate.preserve_on_conflict ~previous ~attempted |> Option.value_exn
  in
  let stale = Aggregate.current retained in
  assert (List.equal String.equal prior_keys (List.map stale.rows ~f:Aggregate.row_key));
  assert (Option.is_none stale.next);
  assert (
    match stale.unavailable with
    | [ (source, error) ] ->
      String.equal (Aggregate.label source) (Profile.name other)
      && P.Error.equal_code error.code Conflict
    | _ -> false);
  let refreshed = Aggregate.current (first ()) in
  assert (List.is_empty refreshed.unavailable && Option.is_some refreshed.next);
  assert (
    List.exists refreshed.rows ~f:(fun row ->
      P.Id.Session.equal row.summary.session.id newest.id));
  Peers.disconnect peers other other_initialized ~still_selecting:live |> ok;
  assert (
    List.equal
      String.equal
      (List.map (Aggregate.current retained).rows ~f:Aggregate.row_key)
      (List.filter_map prior.rows ~f:(fun row ->
         Option.some_if (from current row) (Aggregate.row_key row))));
  assert (Option.is_some (authority current))
;;

let verify_positions sources a b first second ~other_authority ~workspace ~term =
  let seed_page daemon index =
    let key = sprintf "detached-page-%02d" index in
    ignore (seed ~key daemon : P.Session.t)
  in
  (* The shorter, newer host and the longer host leave distinct positions in
     the merge. Always verify against fresh ordinary Next results. *)
  for index = 1 to 14 do
    seed_page first index
  done;
  for index = 1 to 3 do
    seed_page second index
  done;
  let next =
    Aggregate.first sources ~workspace:Authorized_catalog ~filter:All
    |> Aggregate.read
    |> Aggregate.current
    |> fun (view : Aggregate.presentation) -> Option.value_exn view.next
  in
  let saved = Aggregate.position next in
  let expected = Aggregate.read next |> Aggregate.current in
  let reopened = Aggregate.resume saved sources |> Aggregate.read |> Aggregate.current in
  let keys rows = List.map rows ~f:Aggregate.row_key in
  assert (not (List.is_empty expected.rows));
  assert (List.is_empty reopened.unavailable);
  assert (List.equal String.equal (keys expected.rows) (keys reopened.rows));
  let other_source = List.nth_exn sources 1 in
  let rebound =
    Aggregate.resume
      saved
      [ Aggregate.source (Named a) (Some other_authority); other_source ]
    |> Aggregate.read
    |> Aggregate.current
  in
  assert (not (List.is_empty rebound.rows));
  assert (
    List.for_all rebound.rows ~f:(fun row ->
      String.equal (Aggregate.label row.source) (Profile.name b)));
  assert (
    match rebound.unavailable with
    | [ (source, error) ] ->
      String.equal (Aggregate.label source) (Profile.name a)
      && P.Error.equal_code error.code Permission_denied
    | _ -> false);
  let first_restricted =
    Aggregate.first sources ~workspace:(Configured workspace) ~filter:All
    |> Aggregate.read
    |> Aggregate.current
  in
  let next_restricted = Option.value_exn first_restricted.next in
  let reopened =
    Aggregate.resume (Aggregate.position next_restricted) sources
    |> Aggregate.read
    |> Aggregate.current
  in
  assert (not (List.is_empty reopened.rows));
  assert (
    match reopened.unavailable with
    | [ (source, error) ] ->
      String.equal (Aggregate.label source) (Profile.name b)
      && P.Error.equal_code error.code Permission_denied
    | _ -> false);
  let scope sources =
    Search.capture sources ~workspace:Authorized_catalog ~filter:All ~current:live
  in
  let next =
    Search.first (scope sources) ~term
    |> Search.read
    |> Search.current
    |> fun (view : Search.presentation) -> Option.value_exn view.next
  in
  let search_position = Search.position next in
  let expected = Search.read next |> Search.current in
  let reopened =
    Search.resume (scope sources) search_position |> Search.read |> Search.current
  in
  let keys items = List.map items ~f:Search.key in
  assert (not (List.is_empty expected.items));
  assert (List.is_empty reopened.unavailable);
  assert (List.equal String.equal (keys expected.items) (keys reopened.items));
  let only_a = List.take sources 1 in
  let partial =
    Search.resume (scope only_a) search_position |> Search.read |> Search.current
  in
  assert (not (List.is_empty partial.items));
  assert (
    List.for_all partial.items ~f:(fun item ->
      String.equal (Search.origin item) (Profile.name a)));
  assert (
    match partial.unavailable with
    | [ (source, error) ] ->
      String.equal (Aggregate.label source) (Profile.name b)
      && P.Error.equal_code error.code Interrupted
    | _ -> false);
  seed_page first 15;
  let changed = Aggregate.resume saved sources |> Aggregate.read |> Aggregate.current in
  assert (
    match changed.unavailable with
    | [ (source, error) ] ->
      String.equal (Aggregate.label source) (Profile.name a)
      && P.Error.equal_code error.code Conflict
    | _ -> false)
;;

let await_inbox env ~inbox predicate =
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 4. (fun () ->
    let rec loop () =
      List.iter (Gpuio_eio.Inbox.take_turn inbox) ~f:(fun callback -> callback ());
      if not (predicate ())
      then (
        Gpuio_eio.Inbox.await inbox;
        loop ())
    in
    loop ())
;;

let verify_embedded_completion env ~root ~scope ~inbox ~named_scope ~session_id =
  let module Launch = Desktop_embedded_launch in
  let module Pool = Desktop_session_pool in
  let module Browser = Library_browser in
  let mount browser scope_authority ~label ~local =
    Browser.select_host
      browser
      ~app_scope:scope
      ~label
      ~local
      ~legacy_labels:None
      ~authority:(fun ~current -> Authority.restrict scope_authority ~current)
      ~changed:ignore
  in
  let named_catalog = Browser.create () in
  mount named_catalog named_scope ~label:"Synthetic named runtime" ~local:false;
  let named_ready () =
    Option.exists (Browser.view named_catalog) ~f:(fun view ->
      match view.sessions with
      | Ready page ->
        List.exists page.items ~f:(fun row ->
          P.Id.Session.equal row.session.id session_id)
      | _ -> false)
  in
  await_inbox env ~inbox named_ready;
  let named_view = Browser.id named_catalog |> Option.value_exn in
  let named_authority = Browser.authority named_catalog |> Option.value_exn in
  let { Authority.server_id; principal_id; authentication_kind; _ } =
    Authority.identity named_authority
  in
  let local_scope =
    Authority.create
      ~server_id
      ~principal_id
      ~authentication_kind
      ~approval:Embedded
      ~current:(fun () -> false)
      ~with_approval:(fun _ -> assert false)
      ~connect:(fun ~sw:_ -> assert false)
  in
  let local_catalog = Browser.create_sidebar () in
  mount local_catalog local_scope ~label:"This Mac" ~local:true;
  let pool = Pool.create ~capacity:3 in
  let reference = P.Session_ref.create ~server_id ~session_id in
  let local_origin = Pool.Origin.embedded in
  let named_origin = Pool.Origin.named_approval () in
  let local_owner = ref () in
  let named_owner = ref () in
  let install origin owner =
    match
      Pool.reserve
        pool
        ~origin
        ~principal:principal_id
        ~reference:(Some reference)
        ~is_busy:(fun _ -> true)
    with
    | Place { slot; reclaim = None } ->
      assert (Result.is_ok (Pool.commit pool slot reference owner))
    | Place _ | Full -> assert false
  in
  install local_origin local_owner;
  install named_origin named_owner;
  let launch = Launch.create () in
  let replacement = Launch.create () in
  let prove_named_unchanged () =
    assert (Option.exists (Browser.id named_catalog) ~f:(Browser.View_id.equal named_view));
    assert (
      Option.exists (Browser.authority named_catalog) ~f:(phys_equal named_authority));
    assert (Authority.is_current named_authority && named_ready ());
    assert (
      Option.exists
        (Pool.find pool ~origin:named_origin ~principal:principal_id reference)
        ~f:(phys_equal named_owner))
  in
  let workspace = Filename.concat root "alpha" in
  let source =
    Local_host.Source.create
      ~env
      ~workspace
      ~prompt_file:(Filename.concat workspace "agent.chatmd")
    |> Result.map_error ~f:Error.of_string
    |> Or_error.ok_exn
  in
  let startup : Local_host.startup =
    { catalog_path = None
    ; developer_policy_path = Some (Filename.concat workspace "absent-local-policy.json")
    }
  in
  let opened = ref None in
  let result = ref None in
  ignore
    (Scope.start
       scope
       ~f:(fun () ->
         Local_host.run_scoped ~scope ~env startup source ~on_open:(fun host ->
           opened := Some host))
       ~on_result:(fun outcome ->
         result := Some outcome;
         Bonsai.Effect.Ignore)
     |> Or_error.ok_exn
     : Scope.Task.t);
  await_inbox env ~inbox (fun () -> Option.is_some !result);
  (match Option.value_exn !result with
   | Ok (Error error) when P.Error.equal_code error.code Configuration_invalid -> ()
   | _ -> failwith "the real local launch should refuse the missing local policy");
  (match Launch.complete launch ~current:(Some launch) ~host:!opened with
   | Startup_failed -> prove_named_unchanged ()
   | _ -> failwith "a failed local launch should have no runtime to retire");
  (match Launch.complete launch ~current:(Some replacement) ~host:(Some local_owner) with
   | Superseded -> prove_named_unchanged ()
   | _ -> failwith "a late local completion should not retire the replacement");
  match Launch.complete launch ~current:(Some launch) ~host:(Some local_owner) with
  | Runtime_joined retired ->
    let uses_runtime = phys_equal retired in
    assert (not (Launch.retire_owners pool ~uses_runtime ~mounted:(Some named_owner)));
    assert (
      Option.is_none
        (Pool.find pool ~origin:local_origin ~principal:principal_id reference));
    assert (Launch.retire_owners pool ~uses_runtime ~mounted:(Some local_owner));
    Launch.retire_catalog named_catalog;
    Launch.retire_catalog local_catalog;
    assert (Option.is_none (Browser.id local_catalog));
    prove_named_unchanged ()
  | _ -> failwith "the current joined local runtime should retire its own owners"
;;

let verify_reviewed_creation env ~scope ~inbox ~authority ~profile =
  let module Chooser = Library_chooser in
  let module Setup = Desktop_setup in
  let module Effect = Bonsai.Effect in
  let wait = await_inbox env ~inbox in
  let new_form () =
    Setup.create ~intent:Create ~navigate:(fun _ -> Effect.Ignore) ~runtimes:None
  in
  let form = new_form () in
  let submission = Setup.submission form in
  let current () = Setup.current_submission form submission in
  let chooser =
    Chooser.create
      ~scope:authority
      ~app_scope:scope
      ~current
      ~changed:ignore
      ~initial_workspace:No_preference
  in
  Setup.use_catalog form ~named:{ profile; still_selected = current } chooser;
  let page = P.Page.Request.create ~limit:12 () |> ok in
  let workspace =
    (Library_service.workspaces authority page |> ok).items
    |> List.find_exn ~f:(fun offered ->
      Option.exists (Library_service.Offered.row offered) ~f:(fun row ->
        String.equal row.name "restart.workspace"))
  in
  Chooser.select_workspace chooser workspace |> Effect.Expert.handle;
  wait (fun () ->
    Option.exists (Chooser.workspaces chooser).selected ~f:(phys_equal workspace));
  let prompt () =
    (Library_service.prompts authority page |> ok).items
    |> List.find_exn ~f:(fun offered ->
      Option.exists (Library_service.Offered.row offered) ~f:(fun row ->
        String.equal row.name "restart.prompt"))
  in
  let choose_prompt row =
    Chooser.select_agent chooser row |> Effect.Expert.handle;
    wait (fun () -> Option.exists (Chooser.agents chooser).selected ~f:(phys_equal row))
  in
  let original = prompt () in
  choose_prompt original;
  let reviewed = Setup.review form in
  let _, review = Setup.reviewed_catalog reviewed |> Option.value_exn in
  ignore (Chooser.selection chooser review |> ok : Library_service.Selection.t);
  choose_prompt (prompt ());
  choose_prompt original;
  assert (not (Setup.current_review form reviewed));
  (match Chooser.selection chooser review with
   | Error error -> assert (P.Error.equal_code error.code Invalid_request)
   | Ok _ -> failwith "A superseded workspace and agent selection was accepted");
  let reviewed = Setup.review form in
  Chooser.move_agents chooser Refresh |> Effect.Expert.handle;
  assert (not (Setup.current_review form reviewed));
  choose_prompt original;
  ignore
    (Chooser.selection chooser (Chooser.review chooser) |> ok
     : Library_service.Selection.t);
  let reviewed = Setup.review form in
  let _, old_choices = Setup.reviewed_catalog reviewed |> Option.value_exn in
  assert (Setup.selection_available form && not (Setup.busy form));
  Setup.finish_creation form;
  Setup.set_busy form false;
  assert (Setup.busy form && not (Setup.selection_available form));
  assert (not (Setup.current_submission form submission));
  assert (not (Setup.current_review form reviewed));
  assert (not (Chooser.is_current chooser));
  assert (Result.is_error (Chooser.selection chooser old_choices));
  let fields =
    Setup.fields form ~selected:None ~selecting:false ~checking_creation:false
  in
  assert (fields.busy && not fields.selection_available);
  assert (
    Option.exists fields.error ~f:(fun message ->
      String.is_substring message ~substring:(Profile.name profile)
      && String.is_substring message ~substring:"Select the current session in Sessions."));
  assert (Setup.selection_available (new_form ()));
  print_endline "settled named Create invalidates stale form and catalog actions"
;;

let test_peers
      env
      sw
      ~root
      alpha
      beta
      (a_session : P.Session.t)
      (b_session : P.Session.t)
      ~alpha_daemon
      ~beta_daemon
  =
  let home = Some root in
  let store = Profiles.create ~home |> ok in
  let a = pair store ~env alpha in
  let b = pair store ~env beta in
  let inbox = Gpuio_eio.Inbox.create ~capacity:32 () in
  let scope = Scope.Expert.create ~sw ~inbox ~max_tasks:12 in
  let hosts = Library_hosts.create ~home ~env () in
  let approvals = Borrowed_runtimes.create ~home ~env ~scope () in
  let changed = Eio.Condition.create () in
  let peers =
    Peers.create
      ~env
      ~scope
      ~authority:(Library_hosts.authority hosts)
      ~observe:(fun profile -> Borrowed_runtimes.observe_approval approvals ~profile)
      ~changed:(fun () -> Eio.Condition.broadcast changed)
  in
  let rec await test =
    if not (test ())
    then (
      Eio.Condition.await_no_mutex changed;
      await test)
  in
  let connect profile =
    match Peers.connect peers profile ~still_selecting:live |> ok with
    | Verified initialized -> initialized
    | Mismatch _ -> failwith "ordinary profile did not provide its verified peer"
  in
  let read profile = Peers.authority peers profile |> Option.value_exn in
  let workspaces = P.Page.Request.create ~limit:2 () |> ok in
  let query =
    Library_service.catalog_query
      ~organization:P.Session_organization.Query.default
      ~workspace_id:None
      ~archive:Active
  in
  Exn.protect
    ~finally:(fun () -> Scope.cancel scope)
    ~f:(fun () ->
      Borrowed_runtimes.watch
        approvals
        ~revoked:ignore
        ~confirmed:ignore
        ~unavailable:ignore
        ~failed:(fun _ _ -> ());
      assert (Option.is_none (Peers.authority peers a) && !(alpha.opened) = 0);
      let a_initialized = connect a in
      let b_initialized = connect b in
      assert (not (P.Id.Server.equal a_initialized.server_id b_initialized.server_id));
      let a_scope = read a in
      let b_scope = read b in
      assert (Authority.has_scope a_scope List_workspaces);
      assert (not (Authority.has_scope b_scope List_workspaces));
      assert (Result.is_ok (Library_service.workspaces a_scope workspaces));
      assert (Result.is_error (Library_service.workspaces b_scope workspaces));
      ignore (Library_service.sessions b_scope query |> ok : P.Session_catalog.t P.Page.t);
      assert (!(alpha.opened) = 1 && !(beta.opened) = 1);
      verify_embedded_completion
        env
        ~root
        ~scope
        ~inbox
        ~named_scope:a_scope
        ~session_id:a_session.id;
      assert (Desktop_creation_hosts.eligible_principal a_initialized.principal);
      assert (not (Desktop_creation_hosts.eligible_principal b_initialized.principal));
      let restricted_initial =
        { Desktop_creation_hosts.scope = b_scope
        ; profile = Some b
        ; current = live
        ; initial_workspace = No_preference
        }
      in
      let rejected_initial =
        Desktop_creation_hosts.create
          ~revision:0
          ~current:live
          ~workspace:None
          ~embedded:None
          ~peers
          ~initial:(Some restricted_initial)
      in
      assert (Option.is_none (Desktop_creation_hosts.selected rejected_initial));
      let available = Desktop_creation_hosts.config rejected_initial ~busy:false in
      assert (
        match Gpuio.Choice.Collection.to_list (Gpuio.Choice.Config.options available) with
        | [ alpha ] -> String.equal (Gpuio.Choice.label alpha) (Profile.name a)
        | _ -> false);
      let runtime_choices =
        Desktop_creation_hosts.create
          ~revision:1
          ~current:live
          ~workspace:None
          ~embedded:None
          ~peers
          ~initial:None
      in
      let choices =
        Desktop_creation_hosts.config runtime_choices ~busy:false
        |> Gpuio.Choice.Config.options
        |> Gpuio.Choice.Collection.to_list
      in
      let alpha_choice =
        match choices with
        | [ alpha_choice ] ->
          assert (String.equal (Gpuio.Choice.label alpha_choice) (Profile.name a));
          Gpuio.Choice.id alpha_choice
        | _ -> failwith "Only the admitted Alpha principal can create a session"
      in
      assert (Option.is_none (Desktop_creation_hosts.selected runtime_choices));
      let chosen =
        Desktop_creation_hosts.select runtime_choices alpha_choice |> Option.value_exn
      in
      assert (phys_equal chosen.scope a_scope && chosen.current ());
      let workspaces = Library_service.workspaces chosen.scope workspaces |> ok in
      assert (not (List.is_empty workspaces.items));
      verify_reviewed_creation env ~scope ~inbox ~authority:chosen.scope ~profile:a;
      assert (!(alpha.opened) = 1 && !(beta.opened) = 1);
      let sources =
        [ Aggregate.source (Named a) (Some a_scope)
        ; Aggregate.source (Named b) (Some b_scope)
        ]
      in
      let catalog =
        Aggregate.first sources ~workspace:Authorized_catalog ~filter:All
        |> Aggregate.read
      in
      let listing = Aggregate.current catalog in
      let from profile =
        List.find_exn listing.rows ~f:(fun row ->
          String.equal (Aggregate.label row.source) (Profile.name profile))
      in
      let a_row = from a
      and b_row = from b in
      assert (List.length listing.rows = 2);
      assert (
        match listing.total with
        | Complete 2 -> true
        | _ -> false);
      assert (not (P.Session_ref.equal a_row.reference b_row.reference));
      assert (P.Id.Session.equal a_row.summary.session.id a_session.id);
      assert (P.Id.Session.equal b_row.summary.session.id b_session.id);
      assert (
        Option.equal
          String.equal
          (Aggregate.workspace_name a_row)
          (Some "restart.workspace"));
      assert (Option.is_none (Aggregate.workspace_name b_row));
      verify_read_only_catalog_attach env alpha_daemon a_row ~authority:a_scope;
      assert (
        String.equal
          (Option.value_exn a_row.summary.session.spec.display_name)
          session_name);
      assert (
        String.equal
          (Option.value_exn b_row.summary.session.spec.display_name)
          session_name);
      let workspace =
        Option.value_exn (Library_service.original_workspace_id a_session)
      in
      assert (
        Option.equal
          P.Id.Workspace_definition.equal
          (Some workspace)
          (Library_service.original_workspace_id b_session));
      let rollup = Desktop_library_rollup.create ~scope ~changed:ignore in
      Desktop_library_rollup.select_workspace
        rollup
        (Configured workspace)
        ~source:(Some a_scope);
      assert (
        Option.equal
          P.Id.Workspace_definition.equal
          (Some workspace)
          (Desktop_library_rollup.workspace_on rollup a_scope));
      assert (Option.is_none (Desktop_library_rollup.workspace_on rollup b_scope));
      let retired = Authority.restrict a_scope ~current:(fun () -> false) in
      assert (Option.is_none (Desktop_library_rollup.workspace_on rollup retired));
      let restricted =
        Aggregate.first sources ~workspace:(Configured workspace) ~filter:All
        |> Aggregate.read
        |> Aggregate.current
      in
      assert (
        match restricted.total with
        | At_least 1 -> true
        | _ -> false);
      assert (
        List.equal
          String.equal
          (List.map restricted.rows ~f:Aggregate.row_key)
          [ Aggregate.row_key a_row ]);
      assert (
        match restricted.unavailable with
        | [ (source, error) ] ->
          String.equal (Aggregate.label source) (Profile.name b)
          && P.Error.equal_code error.code Permission_denied
        | _ -> false);
      let term = P.Search_term.create "catalog review" |> ok in
      let search =
        Search.capture sources ~workspace:Authorized_catalog ~filter:All ~current:live
        |> Search.first ~term
        |> Search.read
      in
      let find_result name =
        List.find_exn (Search.current search).items ~f:(fun item ->
          String.equal (Search.origin item) name)
      in
      assert (List.length (Search.current search).items = 2);
      let a_result = find_result (Profile.name a)
      and b_result = find_result (Profile.name b) in
      assert (
        P.Session_ref.equal
          a_row.reference
          (Launcher_search_results.reference (Search.result a_result)));
      assert (
        P.Session_ref.equal
          b_row.reference
          (Launcher_search_results.reference (Search.result b_result)));
      verify_catalog_denial env beta_daemon ~hosts ~full:(List.hd_exn sources) ~limited:b;
      let replied, reply = Eio.Promise.create () in
      let released, release = Eio.Promise.create () in
      Eio.Fiber.both
        (fun () ->
           let old_reply =
             Authority.read a_scope (fun connection ->
               let page = Agent_client.Admin.list_sessions_page connection query |> ok in
               Eio.Promise.resolve reply ();
               Eio.Promise.await released;
               Ok page)
           in
           assert (Result.is_error old_reply))
        (fun () ->
           Exn.protect
             ~finally:(fun () -> Eio.Promise.resolve release ())
             ~f:(fun () ->
               Eio.Promise.await replied;
               Peers.disconnect peers a a_initialized ~still_selecting:live |> ok;
               assert (Option.is_none (Peers.authority peers a));
               assert (not (Authority.is_current a_scope));
               assert (not (chosen.current ()));
               assert (Option.is_some (Desktop_creation_hosts.notice runtime_choices));
               assert (
                 Option.is_none
                   (Desktop_creation_hosts.select runtime_choices alpha_choice));
               assert (
                 Desktop_creation_hosts.config runtime_choices ~busy:false
                 |> Gpuio.Choice.Config.is_disabled);
               assert (Option.is_none (Aggregate.workspace_name a_row));
               assert (Result.is_error (Aggregate.admit a_row ~still_selected:live));
               assert (Result.is_error (Search.admit a_result ~still_selected:live));
               assert (
                 List.equal
                   String.equal
                   (List.map (Aggregate.current catalog).rows ~f:Aggregate.row_key)
                   [ Aggregate.row_key b_row ]);
               assert (
                 List.equal
                   String.equal
                   (List.map (Search.current search).items ~f:Search.key)
                   [ Search.key b_result ]);
               Profiles.check_current store ~env a |> ok;
               while !(alpha.closed) = 0 do
                 Eio.Condition.await_no_mutex alpha.connections_changed
               done;
               assert (!(alpha.closed) = 1 && !(beta.closed) = 0);
               ignore
                 (Library_service.sessions b_scope query |> ok
                  : P.Session_catalog.t P.Page.t);
               assert (!(alpha.opened) = 1 && !(beta.opened) = 1);
               let reconnected = connect a in
               assert (not (phys_equal a_initialized reconnected));
               assert (!(alpha.opened) = 2 && !(beta.opened) = 1);
               assert (
                 Result.is_error
                   (Peers.disconnect peers a a_initialized ~still_selecting:live));
               assert (
                 Result.is_error
                   (Peers.disconnect
                      peers
                      a
                      reconnected
                      ~still_selecting:(Fn.const false)));
               assert (
                 Option.exists (Peers.initialization peers a) ~f:(phys_equal reconnected))));
      let before_disconnect = read a in
      (Option.value_exn !(alpha.disconnect)) ();
      await (fun () -> Option.is_none (Peers.authority peers a));
      assert (not (Authority.is_current before_disconnect));
      assert (!(alpha.opened) = 2 && !(beta.opened) = 1);
      let before_repair = connect a in
      let before_replacement = read a in
      let replacement = pair store ~env ~previous:a alpha in
      Borrowed_runtimes.request_refresh approvals;
      await (fun () -> Option.is_none (Peers.authority peers a));
      assert (not (Authority.is_current before_replacement));
      assert (Option.is_none (Peers.authority peers replacement));
      assert (!(alpha.opened) = 3 && !(beta.opened) = 1);
      ignore (Library_service.sessions b_scope query |> ok : P.Session_catalog.t P.Page.t);
      let repaired = connect replacement in
      assert (
        Result.is_error (Peers.disconnect peers a before_repair ~still_selecting:live));
      assert (
        Option.exists (Peers.initialization peers replacement) ~f:(phys_equal repaired));
      assert (!(alpha.opened) = 4 && !(beta.opened) = 1);
      let sources =
        [ Aggregate.source (Named replacement) (Some (read replacement))
        ; Aggregate.source (Named b) (Some b_scope)
        ]
      in
      verify_positions
        sources
        replacement
        b
        alpha_daemon
        beta_daemon
        ~other_authority:b_scope
        ~workspace
        ~term;
      verify_catalog_conflict
        peers
        ~current:b
        ~other:replacement
        ~other_initialized:repaired
        alpha_daemon)
;;

let report_duration clock phase f =
  let started = Eio.Time.Mono.now clock in
  let result = f () in
  let elapsed = Mtime.span started (Eio.Time.Mono.now clock) in
  printf
    "Library peer fixture %s completed in %.3fs\n%!"
    phase
    (Mtime.Span.to_float_ns elapsed /. 1e9);
  result
;;

let with_peer_host env sw ~clock ~root ~name scopes f =
  let host, daemon = start_host env sw ~root ~name scopes in
  Exn.protect
    ~f:(fun () -> f host daemon)
    ~finally:(fun () ->
      report_duration clock (name ^ " shutdown") (fun () -> Daemon.shutdown daemon |> ok))
;;

let test_library_appearance () =
  let open Gpuio in
  let open Ochat_desktop_ui in
  let module Wire = Gpuio_protocol.Wire in
  let rgb = Color.rgb_exn in
  let rgba ~red ~green ~blue ~alpha =
    Color.rgba ~red ~green ~blue ~alpha |> Or_error.ok_exn
  in
  let wire_color color =
    match Color.Expert.value color with
    | Rgba rgba -> Wire.Color.Rgba rgba
    | Token _ | Opacity _ -> assert false
  in
  let normal_backdrop = rgba ~red:11 ~green:12 ~blue:22 ~alpha:150 in
  let contrast_backdrop = rgba ~red:12 ~green:11 ~blue:24 ~alpha:232 in
  List.iter
    [ false, false, normal_backdrop, 0x515064, 0xc5baff
    ; true, false, contrast_backdrop, 0x999ead, 0xf4efff
    ; false, true, rgb 0x0b0c11, 0x515064, 0xc5baff
    ; true, true, rgb 0x0b0c11, 0x999ead, 0xf4efff
    ]
    ~f:(fun (increase_contrast, reduce_transparency, backdrop, outline, focus) ->
      let appearance = { Library_appearance.increase_contrast; reduce_transparency } in
      let sheet =
        Confirmation_sheet.create_with_content
          ~key:(Key.of_string_exn "library-appearance-fixture")
          ~title:"Organize sessions"
          ~library_appearance:appearance
          ~standard:true
          ~width:748.
          ~content:(View.text "Collections")
          ~cancel:ignore
          ~confirm_label:"Done"
          ~confirm:ignore
          ~confirm_enabled:true
          ~destructive:false
          ~compact:true
          ()
        |> View.Expert.describe
      in
      let overlay = Option.value_exn sheet.overlay in
      assert (Option.equal Color.equal overlay.backdrop (Some backdrop));
      let properties style =
        Style.Expert.to_wire style ~theme:Theme.default |> Or_error.ok_exn
      in
      let base =
        List.find_map_exn (properties sheet.style) ~f:(function
          | Wire.Style.Fields fields -> Some fields
          | _ -> None)
      in
      let member expected = List.mem base expected ~equal:Wire.Field.equal in
      assert (member (Border_color (wire_color (rgb outline))));
      let flat = increase_contrast || reduce_transparency in
      assert (
        member
          (Background
             (if flat
              then Solid (wire_color (rgb 0x1d1f2b))
              else
                Linear_gradient
                  (145., wire_color (rgb 0x292a3a), 0., wire_color (rgb 0x20212e), 1.))));
      let rec find_confirm children =
        List.find_map children ~f:(fun child ->
          let node = View.Expert.describe child in
          if Option.equal Key.equal node.key (Some (Key.of_string_exn "confirm"))
          then Some node.style
          else find_confirm node.children)
      in
      let confirm_style = find_confirm sheet.children |> Option.value_exn in
      let focused =
        Style.with_state_exn (Style.create_exn []) Focused [ Border_width 1. ]
        |> properties
        |> List.find_map_exn ~f:(function
          | Wire.Style.State (state, _) -> Some state
          | _ -> None)
      in
      assert (
        List.exists (properties confirm_style) ~f:(function
          | Wire.Style.State (state, fields) when Int64.equal state focused ->
            List.mem
              fields
              (Border_color (wire_color (rgb focus)))
              ~equal:Wire.Field.equal
          | _ -> false));
      let gradient = Desktop_theme.gradient ~angle:110. 0x34273a 0x292539 in
      let expected = if flat then Background.solid (rgb 0x251f32) else gradient in
      assert (Background.equal (Library_appearance.request appearance gradient) expected))
;;

let () =
  test_library_appearance ();
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run (fun env ->
    let clock = Eio.Stdenv.mono_clock env in
    let suffix = P.Id.Transaction.(create () |> to_string) in
    let root = Filename.concat "/tmp" ("och-catalog-" ^ suffix) in
    let directory = Eio.Path.(Eio.Stdenv.fs env / root) in
    Eio.Path.mkdir ~perm:0o700 directory;
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true directory)
      ~f:(fun () ->
        let open Eio.Time.Timeout in
        run_exn (seconds clock 60.) (fun () ->
          Eio.Switch.run (fun host_sw ->
            with_peer_host
              env
              host_sw
              ~clock
              ~root
              ~name:"alpha"
              [ List_workspaces; List_prompts; Create_sessions; View_session_transcript ]
              (fun alpha first ->
                 with_peer_host
                   env
                   host_sw
                   ~clock
                   ~root
                   ~name:"beta"
                   [ View_session_transcript ]
                   (fun beta second ->
                      let a_session, b_session =
                        report_duration clock "seed" (fun () -> seed first, seed second)
                      in
                      (* The interaction timer owns the clients only. Hosts must still be
                       live to checkpoint and close sessions after a timed-out client. *)
                      report_duration clock "interactions" (fun () ->
                        match
                          run (seconds clock 20.) (fun () ->
                            Ok
                              (Eio.Switch.run (fun peer_sw ->
                                 test_peers
                                   env
                                   peer_sw
                                   ~root
                                   alpha
                                   beta
                                   a_session
                                   b_session
                                   ~alpha_daemon:first
                                   ~beta_daemon:second)))
                        with
                        | Ok () -> ()
                        | Error `Timeout ->
                          failwith "Library peer fixture interaction deadline"))))));
    print_endline
      "Two stock peers kept exact grants; disconnect, late reply and re-pair never \
       redialed or retired the other peer. An authenticated conflicting catalog cursor \
       retained the authorized page until refresh; disconnect withdrew its rows.";
    print_endline
      "Detached Catalog and Search resumed the same next page; an unavailable or changed \
       runtime recovered independently.";
    print_endline
      "The named catalog and owner survived a refused local launch, a stale completion, \
       and a joined local runtime.")
;;
