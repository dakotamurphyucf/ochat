open! Core
module P = Agent_protocol
module Profile = Ochat_desktop_hosts.Runtime_profile
module Profiles = Ochat_desktop_hosts.Runtime_profiles
module Authority = Library_service.Scope
module Peers = Library_read_peers
module Daemon = Agent_server.Daemon
module Scope = Gpuio_eio.Scope

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let live () = true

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
    disconnect := Some (fun () -> Eio.Flow.close flow);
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

let test_peers env sw ~root alpha beta =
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
      assert (!(alpha.opened) = 4 && !(beta.opened) = 1))
;;

let () =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run (fun env ->
    let suffix = P.Id.Transaction.(create () |> to_string) in
    let root = Filename.concat "/tmp" ("och-catalog-" ^ suffix) in
    let directory = Eio.Path.(Eio.Stdenv.fs env / root) in
    Eio.Path.mkdir ~perm:0o700 directory;
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true directory)
      ~f:(fun () ->
        Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 20. (fun () ->
          Eio.Switch.run (fun sw ->
            let alpha, first =
              start_host
                env
                sw
                ~root
                ~name:"alpha"
                [ List_workspaces; View_session_transcript ]
            in
            Exn.protect
              ~finally:(fun () -> Daemon.shutdown first |> ok)
              ~f:(fun () ->
                let beta, second =
                  start_host env sw ~root ~name:"beta" [ View_session_transcript ]
                in
                Exn.protect
                  ~finally:(fun () -> Daemon.shutdown second |> ok)
                  ~f:(fun () -> test_peers env sw ~root alpha beta)))));
    print_endline
      "Two stock peers kept exact grants; disconnect, late reply and re-pair never \
       redialed or retired the other peer.")
;;
