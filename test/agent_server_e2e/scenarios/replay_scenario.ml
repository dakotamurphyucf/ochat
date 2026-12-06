open Core
module Config_fixture = Support.Config_fixture
module Daemon_process = Support.Daemon_process
module Http_driver = Support.Http_driver
module Port_reservation = Support.Port_reservation
module Temporary_environment = Support.Temporary_environment

type session =
  { summary : Agent_protocol.Session.t
  ; attachment : Agent_protocol.Session.Attachment.t
  }

let fail message = raise_s [%sexp "E2E assertion failed", (message : string)]
let require condition message = if not condition then fail message

let protocol_ok = function
  | Ok value -> value
  | Error error ->
    raise_s [%sexp "protocol operation failed", (error : Agent_protocol.Error.t)]
;;

let result_ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp "HTTP operation failed", (error : string)]
;;

let idempotency_key value = Agent_protocol.Idempotency_key.of_string value |> protocol_ok

let reserve_port env =
  Eio.Switch.run (fun sw ->
    let reservation = Port_reservation.create ~sw ~env in
    let port = Port_reservation.port reservation in
    Port_reservation.release reservation;
    port)
;;

let prompt =
  {|
<developer>Provide deterministic lifecycle events without a model.</developer>
<script language="chatml" kind="moderator">
  type state = int
  type event =
    [ `Session_start | `Session_resume | `Item_appended(item) | `Turn_start | `Turn_end ]

  let initial_state = 0

  let on_event : context -> state -> event -> state task =
    fun ctx state event ->
      match event with
      | `Session_start -> Task.pure(state + 1)
      | `Session_resume -> Task.pure(state + 1)
      | `Item_appended(_) -> Task.pure(state)
      | `Turn_start -> Task.pure(state + 1)
      | `Turn_end -> Task.pure(state)
</script>
|}
;;

let fixture ?subscriber_capacity env environment name ~retained_events =
  let fixture = Config_fixture.create environment ~name ~http_port:(reserve_port env) in
  Eio.Path.save
    ~create:(`Or_truncate 0o600)
    (Temporary_environment.path environment (Config_fixture.prompt_path fixture))
    prompt;
  let configuration =
    Config_fixture.configuration fixture ()
    |> String.substr_replace_first
         ~pattern:"(max_events_per_session 1000)"
         ~with_:(sprintf "(max_events_per_session %d)" retained_events)
    |> fun configuration ->
    Option.value_map subscriber_capacity ~default:configuration ~f:(fun capacity ->
      String.substr_replace_first
        configuration
        ~pattern:"(subscriber_queue_capacity 16)"
        ~with_:(sprintf "(subscriber_queue_capacity %d)" capacity))
  in
  Eio.Path.save
    ~create:(`Or_truncate 0o600)
    (Temporary_environment.path environment (Config_fixture.config_path fixture))
    configuration;
  fixture
;;

let stop_daemon env daemon =
  match Daemon_process.result daemon with
  | Some _ -> ()
  | None -> ignore (Daemon_process.stop daemon ~env ~grace_seconds:1.)
;;

let wait_ready env daemon =
  match Daemon_process.wait_ready daemon ~env ~timeout_seconds:5. with
  | Ok _ -> ()
  | Error error ->
    raise_s
      [%sexp
        "daemon did not become ready"
      , (error : Daemon_process.readiness_error)
      , ((Daemon_process.stderr daemon).contents : string)]
;;

let with_daemon env fixture f =
  Eio.Switch.run (fun sw ->
    let daemon =
      Daemon_process.start
        ~sw
        ~env
        ~fixture
        ~config_path:(Config_fixture.config_path fixture)
    in
    Exn.protect
      ~f:(fun () ->
        wait_ready env daemon;
        f sw)
      ~finally:(fun () -> stop_daemon env daemon))
;;

let with_client ~sw env fixture f =
  let client =
    Http_driver.create
      ~sw
      ~env
      ~port:(Config_fixture.http_port fixture)
      ~token:(Some (Config_fixture.admin_token fixture))
    |> result_ok
  in
  Exn.protect
    ~f:(fun () ->
      ignore (Http_driver.initialize client |> protocol_ok : _);
      f client)
    ~finally:(fun () -> Http_driver.shutdown client)
;;

let page_request () = Agent_protocol.Page.Request.create ~limit:100 () |> protocol_ok

let catalog client =
  let prompts =
    Agent_protocol.Prompt.List_request.
      { page = page_request (); enabled = Some true; available = Some true }
  in
  let workspaces =
    Agent_protocol.Workspace.List_request.
      { page = page_request (); kind = None; access = None; available = Some true }
  in
  let prompt =
    match
      (Http_driver.request client (Prompt_list prompts) |> protocol_ok).result
      |> Support.Public_view.non_history
    with
    | Prompt_list page -> List.hd_exn page.items
    | _ -> fail "prompt.list returned the wrong result"
  in
  let workspace =
    match
      (Http_driver.request client (Workspace_list workspaces) |> protocol_ok).result
      |> Support.Public_view.non_history
    with
    | Workspace_list page -> List.hd_exn page.items
    | _ -> fail "workspace.list returned the wrong result"
  in
  prompt, workspace
;;

let session_spec
      ?(liveness = Agent_protocol.Session.Detached)
      ?(labels = [ "suite", "replay" ])
      client
  =
  let prompt, workspace = catalog client in
  Agent_protocol.Session.Spec.create
    ~execution_host:Daemon
    ~prompt:(Catalog prompt.id)
    ~workspace:(Configured workspace.id)
    ~liveness
    ~persistence:Durable
    ~permission_profile:"unattended"
    ~start_immediately:false
    ~labels
    ()
  |> protocol_ok
;;

let create_session client key =
  let request =
    Agent_protocol.Session.Create_request.
      { spec = session_spec client
      ; requested_mode = Some Read_write
      ; subscribe = false
      ; idempotency_key = idempotency_key key
      }
  in
  match (Http_driver.request client (Session_create request) |> protocol_ok).result with
  | Session_create created ->
    { summary = created.session
    ; attachment = (Option.value_exn created.attachment).attachment
    }
  | _ -> fail "session.create returned the wrong result"
;;

let lifecycle_command session start key =
  if start
  then
    Agent_protocol.Command.Session_start
      { session_id = session.summary.id
      ; attachment_id = session.attachment.id
      ; queue_if_limited = false
      ; idempotency_key = idempotency_key key
      }
  else
    Session_stop
      { session_id = session.summary.id
      ; attachment_id = session.attachment.id
      ; mode = Graceful
      ; idempotency_key = idempotency_key key
      }
;;

let change_lifecycle client session start key =
  let result = Http_driver.request client (lifecycle_command session start key) in
  match (result |> protocol_ok).result |> Support.Public_view.non_history with
  | Session_start mutation | Session_stop mutation ->
    { session with summary = mutation.session }
  | _ -> fail "lifecycle command returned the wrong result"
;;

let generate_events ?(prefix = "cycle") client session cycles =
  List.range 0 cycles
  |> List.fold ~init:session ~f:(fun session index ->
    let key action = sprintf "%s:%s:%d" prefix action index in
    let session = change_lifecycle client session true (key "start") in
    change_lifecycle client session false (key "stop"))
;;

let durable_event env stream =
  let frame =
    Http_driver.Sse.next stream ~clock:(Eio.Stdenv.clock env) ~timeout_seconds:5.
    |> result_ok
  in
  let json = Jsonaf.of_string frame.data in
  Agent_protocol.Public.Durable.of_json json |> protocol_ok
;;

let rec collect_through env stream previous through events =
  if Int64.(previous >= through)
  then List.rev events
  else (
    let event = durable_event env stream in
    require Int64.(event.sequence = previous + 1L) "replay event gap";
    collect_through env stream event.sequence through (event :: events))
;;

let open_events client ~sw session_id cursor =
  Http_driver.open_session_events client ~sw ~session_id ~after_sequence:cursor ()
  |> result_ok
  |> fst
;;

let connect_typed ?(notification_capacity = 128) ~sw env fixture =
  let uri =
    Uri.of_string (sprintf "http://127.0.0.1:%d" (Config_fixture.http_port fixture))
  in
  let connection =
    Agent_transport_http.Client.connect
      ~sw
      ~env
      ~uri
      ~bearer_token:(Some (Config_fixture.admin_token fixture))
      ~notification_capacity
    |> protocol_ok
  in
  ignore
    (Agent_client.Session_handle.initialize
       connection
       ~implementation_name:"replay-e2e"
       ~implementation_version:"dev"
     |> protocol_ok
     : Agent_protocol.Initialize.Response.t);
  connection
;;

let snapshots_equal left right =
  String.equal
    (Support.Public_view.snapshot_to_json left |> Jsonaf.to_string)
    (Support.Public_view.snapshot_to_json right |> Jsonaf.to_string)
;;

let send_message client session text key =
  let request =
    Agent_protocol.Session.Send_message_request.
      { session_id = session.summary.id
      ; attachment_id = session.attachment.id
      ; timing = Agent_protocol.Pending_input.Timing.Safe_boundary
      ; content = { kind = Plain_text; text; attachments = [] }
      ; idempotency_key = idempotency_key key
      }
  in
  match
    (Http_driver.request client (Session_send_message request) |> protocol_ok).result
    |> Support.Public_view.non_history
  with
  | Session_send_message sent -> sent
  | _ -> fail "session.send_message returned the wrong result"
;;

let await_stopped env client session =
  let rec wait () =
    let snapshot, _ = Http_driver.get_snapshot client session.summary.id |> result_ok in
    match snapshot.session.observed_state, snapshot.session.active_operation with
    | Stopped, None -> { session with summary = snapshot.session }
    | _ ->
      Eio.Time.sleep (Eio.Stdenv.clock env) 0.01;
      wait ()
  in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 5. wait
;;

let require_submitted_content
      client
      session
      (sent : Agent_protocol.Method_result.Send_message.t)
      text
  =
  let snapshot, _ = Http_driver.get_snapshot client session.summary.id |> result_ok in
  let actual =
    List.filter snapshot.canonical_history.entries ~f:(fun entry ->
      Agent_protocol.History.Id.compare entry.id sent.history_id = 0)
  in
  require
    (match actual with
     | [ entry ] ->
       let payload = Support.Public_view.full_payload entry in
       Support.Public_view.has_header entry (Message User)
       && Agent_protocol.History.equal_provenance entry.provenance Canonical
       &&
         (match
            History_entry.Payload.semantic payload |> History_entry.Payload.Semantic.view
          with
         | Message
             { form = Input
             ; role = User
             ; content = [ Text { text = actual; annotations = []; logprobs = Absent } ]
             ; phase = Absent
             } -> String.equal actual text
         | _ -> false)
     | [] | _ :: _ :: _ -> false)
    "replay fixture lost, duplicated, or altered its submitted content"
;;

let generate_content ?text env client session key =
  let text = Option.value text ~default:key in
  let session = change_lifecycle client session true (key ^ ":start") in
  let sent = send_message client session text (key ^ ":message") in
  ignore
    (Http_driver.request
       client
       (Session_stop
          { session_id = session.summary.id
          ; attachment_id = session.attachment.id
          ; mode = Cancel
          ; idempotency_key = idempotency_key (key ^ ":stop")
          })
     |> protocol_ok
     : Http_driver.rpc_response);
  let session = await_stopped env client session in
  require_submitted_content client session sent text;
  session
;;

let require_projection_matches writer session projected =
  let authoritative, _ =
    Http_driver.get_snapshot writer session.summary.id |> result_ok
  in
  if not (snapshots_equal projected authoritative)
  then
    raise_s
      [%sexp
        "client projection differs from authoritative snapshot"
      , (projected : Agent_protocol.Public.Snapshot.Fields.t)
      , (authoritative : Agent_protocol.Public.Snapshot.Fields.t)]
;;

let pressure_payload index =
  (* Thirty-two messages still overflow the deliberately stalled subscriber's
     transport/queue buffers. Keep retained history below the journal frame
     bound too: moderator snapshots can repeat that history within one commit. *)
  sprintf "pressure-%02d:%s" index (String.make (64 * 1024) (Char.of_int_exn 120))
;;

let send_pressure_messages client session ~count =
  List.range 0 count
  |> List.fold ~init:session.summary.latest_event_sequence ~f:(fun sequence index ->
    let sent =
      send_message
        client
        session
        (pressure_payload index)
        (sprintf "backpressure:message:%d" index)
    in
    Int64.max sequence sent.mutation.latest_event_sequence)
;;

let rec await_snapshot_required env stream attempts =
  if attempts = 0
  then false
  else (
    match
      Http_driver.Sse.next stream ~clock:(Eio.Stdenv.clock env) ~timeout_seconds:5.
    with
    | Error _ -> false
    | Ok frame ->
      if Option.value_map frame.event ~default:false ~f:(String.equal "snapshot.required")
      then true
      else await_snapshot_required env stream (attempts - 1))
;;

type backpressure_observation =
  { slow_snapshot_required : bool
  ; healthy_reached_latest : bool
  ; writer_completed : bool
  }

let rec await_projection env projection target attempts =
  let snapshot =
    projection ()
    |> Agent_client.Projection.snapshot
    |> Agent_protocol.Public.Snapshot.fields
  in
  if Int64.(snapshot.latest_event_sequence >= target)
  then snapshot
  else if attempts = 0
  then fail "client projection did not reach the durable target"
  else (
    Eio.Time.sleep (Eio.Stdenv.clock env) 0.01;
    await_projection env projection target (attempts - 1))
;;

let attach_healthy ~sw env fixture writer session =
  let previous, _ = Http_driver.get_snapshot writer session.summary.id |> result_ok in
  let connection = connect_typed ~notification_capacity:2048 ~sw env fixture in
  let handle =
    Agent_client.Session_handle.attach
      ~sw
      ~clock:(Eio.Stdenv.clock env)
      ~connection
      ~session_id:session.summary.id
      ~mode:Read_only
      ~subscribe:true
      ~after_sequence:previous.latest_event_sequence
      ~previous_projection:
        (Agent_client.Projection.install_snapshot
           (Agent_protocol.Public.Snapshot.create previous |> protocol_ok))
      ()
    |> protocol_ok
  in
  let snapshot, _ = Http_driver.get_snapshot writer session.summary.id |> result_ok in
  connection, handle, snapshot.latest_event_sequence
;;

let open_slow_stream ~sw writer session =
  let initial, _ = Http_driver.get_snapshot writer session.summary.id |> result_ok in
  Http_driver.open_session_events
    writer
    ~sw
    ~session_id:session.summary.id
    ~buffer_capacity:1
    ~after_sequence:initial.latest_event_sequence
    ()
  |> result_ok
  |> fst
;;

let with_pressure_clients ~sw env fixture writer session f =
  let stream = open_slow_stream ~sw writer session in
  Exn.protect
    ~f:(fun () ->
      let connection, handle, cursor = attach_healthy ~sw env fixture writer session in
      Exn.protect
        ~f:(fun () -> f stream handle cursor)
        ~finally:(fun () ->
          Agent_client.Session_handle.close handle;
          Agent_client.Connection.close connection))
    ~finally:(fun () -> Http_driver.Sse.close stream)
;;

let observe_pressure env writer session stream handle cursor =
  let latest = send_pressure_messages writer session ~count:32 in
  let projected =
    await_projection
      env
      (fun () -> Agent_client.Session_handle.projection handle)
      latest
      500
  in
  { slow_snapshot_required = await_snapshot_required env stream 64
  ; healthy_reached_latest = Int64.(projected.latest_event_sequence >= latest)
  ; writer_completed = Int64.(latest > cursor)
  }
;;

let observe_backpressure ~sw env fixture writer session =
  with_pressure_clients ~sw env fixture writer session (fun stream handle cursor ->
    observe_pressure env writer session stream handle cursor)
;;

let with_backpressure_observation env environment name f =
  let fixture =
    fixture ~subscriber_capacity:16 env environment name ~retained_events:1024
  in
  (* Isolate queue overflow from the independent stalled-socket idle cutoff.
     Durable writes for the pressure batch can exceed the default 7.5-second
     cutoff; retain a finite 45-second cutoff for this scenario. *)
  let config_path =
    Temporary_environment.path environment (Config_fixture.config_path fixture)
  in
  let configuration = Eio.Path.load config_path in
  Eio.Path.save
    ~create:(`Or_truncate 0o600)
    config_path
    (String.substr_replace_first
       configuration
       ~pattern:"(idle_connection_timeout_ms 5000)"
       ~with_:"(idle_connection_timeout_ms 30000)");
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun writer ->
      let created = create_session writer (name ^ ":create") in
      let session = change_lifecycle writer created true (name ^ ":start") in
      f (observe_backpressure ~sw env fixture writer session)))
;;

let test_slow_subscriber_disconnect env environment =
  with_backpressure_observation env environment "backpressure-slow" (fun observation ->
    require
      observation.slow_snapshot_required
      "slow subscriber was not detached with snapshot.required")
;;

let test_healthy_client_progress env environment =
  with_backpressure_observation env environment "backpressure-healthy" (fun observation ->
    require
      observation.writer_completed
      "writer commands stalled behind the slow subscriber";
    require
      observation.healthy_reached_latest
      "healthy subscriber did not reach the writer's latest durable event")
;;

let test_contiguous_cursor env environment =
  let fixture = fixture env environment "replay-contiguous" ~retained_events:64 in
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun client ->
      let created = create_session client "contiguous:create" in
      let cursor = created.summary.latest_event_sequence in
      let session = generate_events client created 3 in
      let stream = open_events client ~sw session.summary.id cursor in
      let events =
        collect_through env stream cursor session.summary.latest_event_sequence []
      in
      require (not (List.is_empty events)) "retained cursor replay was empty";
      Http_driver.Sse.close stream))
;;

let rec take_events env stream count events =
  if count = 0
  then List.rev events
  else take_events env stream (count - 1) (durable_event env stream :: events)
;;

let sequences events =
  List.map events ~f:(fun (event : Agent_protocol.Public.Durable.t) -> event.sequence)
;;

let test_no_duplicates env environment =
  let fixture = fixture env environment "replay-no-duplicates" ~retained_events:64 in
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun client ->
      let session =
        create_session client "duplicates:create" |> Fn.flip (generate_events client) 4
      in
      let first_stream = open_events client ~sw session.summary.id 0L in
      let first = take_events env first_stream 3 [] in
      Http_driver.Sse.close first_stream;
      let cursor = (List.last_exn first).sequence in
      let replay = open_events client ~sw session.summary.id cursor in
      let rest =
        collect_through env replay cursor session.summary.latest_event_sequence []
      in
      let combined = sequences (first @ rest) in
      require
        (Option.is_none (List.find_a_dup combined ~compare:Int64.compare))
        "replay duplicated an event";
      require
        Int64.(List.last_exn combined = session.summary.latest_event_sequence)
        "replay lost terminal events";
      Http_driver.Sse.close replay))
;;

let require_expired_cursor = function
  | Error message ->
    require
      (String.is_substring message ~substring:"HTTP 409")
      "expired cursor returned the wrong HTTP status"
  | Ok (stream, _) ->
    Http_driver.Sse.close stream;
    fail "expired cursor unexpectedly opened an event stream"
;;

let require_snapshot_current client session =
  let snapshot, _ = Http_driver.get_snapshot client session.summary.id |> result_ok in
  require
    Int64.(snapshot.latest_event_sequence = session.summary.latest_event_sequence)
    "snapshot did not cover the expired cursor"
;;

let test_expired_cursor env environment =
  let fixture = fixture env environment "replay-expired" ~retained_events:4 in
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun client ->
      let session =
        create_session client "expired:create" |> Fn.flip (generate_events client) 4
      in
      let result =
        Http_driver.open_session_events
          client
          ~sw
          ~session_id:session.summary.id
          ~after_sequence:0L
          ()
      in
      require_expired_cursor result;
      require_snapshot_current client session))
;;

let attach_from_snapshot ~sw env connection session_id snapshot ~subscribe =
  Agent_client.Session_handle.attach
    ~sw
    ~clock:(Eio.Stdenv.clock env)
    ~connection
    ~session_id
    ~mode:Read_only
    ~subscribe
    ~after_sequence:snapshot.Agent_protocol.Public.Snapshot.Fields.latest_event_sequence
    ~previous_projection:
      (Agent_client.Projection.install_snapshot
         (Agent_protocol.Public.Snapshot.create snapshot |> protocol_ok))
    ()
  |> protocol_ok
;;

let require_snapshot_replaced writer session handle =
  let authoritative, _ =
    Http_driver.get_snapshot writer session.summary.id |> result_ok
  in
  let replaced =
    Agent_client.Session_handle.projection handle
    |> Agent_client.Projection.snapshot
    |> Agent_protocol.Public.Snapshot.fields
  in
  require
    (snapshots_equal replaced authoritative)
    "expired replay did not replace the client snapshot"
;;

let test_snapshot_replacement env environment =
  let fixture = fixture env environment "replay-snapshot" ~retained_events:4 in
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun writer ->
      let created = create_session writer "snapshot:create" in
      let stale, _ = Http_driver.get_snapshot writer created.summary.id |> result_ok in
      let session = generate_events writer created 4 in
      let connection = connect_typed ~sw env fixture in
      let handle =
        attach_from_snapshot ~sw env connection session.summary.id stale ~subscribe:false
      in
      require_snapshot_replaced writer session handle;
      Agent_client.Session_handle.close handle;
      Agent_client.Connection.close connection))
;;

let reconnect_status_connected client =
  match Agent_client.Reconnect.status client with
  | Connected -> true
  | Reconnecting _ | Disconnected | Failed _ -> false
;;

let make_reconnect_client ~sw env fixture session_id =
  let current = ref (connect_typed ~sw env fixture) in
  let reconnect () =
    let connection = connect_typed ~sw env fixture in
    current := connection;
    Ok connection
  in
  let client =
    Agent_client.Reconnect.attach
      ~sw
      ~clock:(Eio.Stdenv.clock env)
      ~connection:!current
      ~reconnect:(Some reconnect)
      ~session_id
      ~mode:Read_only
      ()
    |> protocol_ok
  in
  current, client
;;

let reconnect_once env writer current client session iteration =
  Agent_client.Connection.close !current;
  let session = generate_content env writer session (sprintf "reconnect:%d" iteration) in
  ignore
    (await_projection
       env
       (fun () -> Agent_client.Reconnect.projection client)
       session.summary.latest_event_sequence
       300
     : Agent_protocol.Public.Snapshot.Fields.t);
  require (reconnect_status_connected client) "reconnect client did not recover";
  let session =
    generate_events ~prefix:(sprintf "reconnected:%d" iteration) writer session 1
  in
  let projected =
    await_projection
      env
      (fun () -> Agent_client.Reconnect.projection client)
      session.summary.latest_event_sequence
      300
  in
  require_projection_matches writer session projected;
  session
;;

let test_repeated_reconnect env environment =
  let fixture = fixture env environment "replay-reconnect" ~retained_events:64 in
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun writer ->
      let created = create_session writer "reconnect:create" in
      let current, client = make_reconnect_client ~sw env fixture created.summary.id in
      Exn.protect
        ~f:(fun () ->
          let session =
            List.range 0 3
            |> List.fold ~init:created ~f:(reconnect_once env writer current client)
          in
          require
            Int64.(
              session.summary.latest_event_sequence
              > created.summary.latest_event_sequence)
            "reconnect fixture produced no durable progress")
        ~finally:(fun () -> Agent_client.Reconnect.close client)))
;;

let race_live_boundary ~sw env connection writer created stale =
  let selected, selected_resolver = Eio.Promise.create () in
  let release, release_resolver = Eio.Promise.create () in
  let request command =
    let response = Agent_client.Connection.request connection command in
    (match command, response with
     | Session_attach _, Ok (Session_attach attached) ->
       require
         (match attached.replay with
          | Events (_ :: _) -> true
          | _ -> false)
         "boundary fixture did not select retained replay events";
       Eio.Promise.resolve selected_resolver attached.latest_event_sequence;
       Eio.Promise.await release
     | _ -> ());
    response
  in
  let gated =
    Agent_client.Transport.create
      ~request
      ~next_notification:(fun () -> Agent_client.Connection.next_notification connection)
      ~close:(fun () -> Agent_client.Connection.close connection)
    |> Agent_client.Connection.create
  in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. (fun () ->
    Eio.Fiber.pair
      (fun () ->
         attach_from_snapshot ~sw env gated created.summary.id stale ~subscribe:true)
      (fun () ->
         let replay_end = Eio.Promise.await selected in
         let session = generate_content env writer created "boundary:live" in
         require
           Int64.(session.summary.latest_event_sequence > replay_end)
           "no mutation committed during the replay/live handoff";
         Eio.Promise.resolve release_resolver ();
         session))
;;

let require_boundary_current env writer handle session =
  let projected =
    await_projection
      env
      (fun () -> Agent_client.Session_handle.projection handle)
      session.summary.latest_event_sequence
      300
  in
  require
    Int64.(projected.latest_event_sequence = session.summary.latest_event_sequence)
    "live boundary duplicated or skipped durable events";
  require
    (Option.is_none (Agent_client.Session_handle.last_error handle))
    "live boundary produced a projection error";
  require_projection_matches writer session projected
;;

let test_live_boundary_race env environment =
  let fixture = fixture env environment "replay-live-boundary" ~retained_events:64 in
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun writer ->
      let created = create_session writer "boundary:create" in
      let stale, _ = Http_driver.get_snapshot writer created.summary.id |> result_ok in
      let created = generate_content env writer created "boundary:replay" in
      let connection = connect_typed ~sw env fixture in
      let handle, session = race_live_boundary ~sw env connection writer created stale in
      require_boundary_current env writer handle session;
      Agent_client.Session_handle.close handle;
      Agent_client.Connection.close connection))
;;

let bounded_http_client ?token ~sw env fixture ~cap =
  let client =
    Http_driver.create
      ~sw
      ~env
      ~port:(Config_fixture.http_port fixture)
      ~token:(Some (Option.value token ~default:(Config_fixture.admin_token fixture)))
    |> result_ok
  in
  let initialized, _ =
    Http_driver.initialize
      ~features:[ Agent_protocol.History_budget.feature ]
      ~max_inbound_event_bytes:cap
      client
    |> protocol_ok
  in
  require (initialized.limits.max_event_bytes = cap) "raw bounded frame was not selected";
  client
;;

let raw_attach
      ~session_id
      ~mode
      ~subscribe
      ?history_budget
      ?after_sequence
      ?reclaim_token
      key
  =
  Agent_protocol.Command.Session_attach
    { session_id
    ; requested_mode = mode
    ; subscribe
    ; history_budget
    ; after_sequence
    ; reclaim_token
    ; idempotency_key = idempotency_key key
    }
;;

let attach_on_wire raw session_id budget ~cap =
  let command =
    raw_attach
      ~session_id
      ~mode:Read_only
      ~subscribe:true
      ~history_budget:budget
      ~after_sequence:0L
      "bound:raw"
  in
  let response = Http_driver.request raw command |> protocol_ok in
  require
    (String.length response.response.body <= cap)
    "bounded attach RPC exceeded wire cap";
  match response.result with
  | Session_attach { attachment; replay = Bounded_snapshot { budget; _ }; _ } ->
    let history =
      Agent_protocol.History.Window_request.subscribed
        ~attachment_id:attachment.id
        ~budget
        ~position:Latest
    in
    let page =
      Http_driver.request raw (Session_get { session_id; history = Some history })
      |> protocol_ok
    in
    require (String.length page.response.body <= cap) "bounded page RPC exceeded wire cap";
    let request = raw_attach ~session_id ~mode:Read_only ~subscribe:true "bound:mixed" in
    (match Http_driver.request raw request with
     | Error { code = Conflict; _ } -> ()
     | Ok _ | Error _ -> fail "legacy subscription joined bounded notification lane");
    (match Http_driver.initialize raw with
     | Error { code = Conflict; _ } -> ()
     | Ok _ | Error _ -> fail "reinitialize changed an active bounded frame");
    attachment.id
  | _ -> fail "raw bounded attach did not select bounded snapshot disposition"
;;

let check_wire_events env stream ~session_id ~through_sequence ~cap =
  let module P = Agent_protocol in
  let rec read remaining =
    if remaining <= 0 then fail "no bounded durable wire event reached expected sequence";
    let frame =
      Http_driver.Sse.next stream ~clock:(Eio.Stdenv.clock env) ~timeout_seconds:5.
      |> result_ok
    in
    require
      (String.length frame.data <= cap)
      "bounded SSE JSON envelope exceeded wire cap";
    match Jsonaf.of_string frame.data |> P.Envelope.of_json |> protocol_ok with
    | Notification { method_ = "session.event"; params } ->
      let event = P.Public.Durable.of_json params |> protocol_ok in
      require
        (P.Id.Session.equal event.session_id session_id)
        "foreign event on bounded wire";
      if Int64.(event.sequence < through_sequence) then read (remaining - 1)
    | Notification _ -> read (remaining - 1)
    | Request _ | Response _ -> fail "unexpected envelope on bounded notification lane"
  in
  read 64
;;

let require_history_read_floor ~sw ~clock ~initialized ~attachment ~budget ~before ~after =
  let module P = Agent_protocol in
  let module Client = Agent_client in
  let fields = P.Public.Snapshot.fields after in
  let reply = ref before in
  let notifications = Eio.Stream.create 1 in
  let non_history response =
    P.Public.Result.Non_history.of_internal response
    |> Result.map ~f:(fun value -> P.Public.Result.Non_history value)
  in
  let request = function
    | P.Command.Protocol_initialize _ -> non_history (Protocol_initialize initialized)
    | Session_attach _ ->
      Ok
        (P.Public.Result.Session_attach
           { attachment
           ; replay = Bounded_snapshot { snapshot = after; budget }
           ; latest_event_sequence = fields.latest_event_sequence
           ; reclaim_token = None
           })
    | Session_get _ -> Ok (P.Public.Result.Session_get !reply)
    | Session_detach _ ->
      non_history
        (Session_detach
           { revision = fields.revision
           ; latest_event_sequence = fields.latest_event_sequence
           })
    | _ -> Error (P.Error.invalid_request "unexpected history floor fixture request")
  in
  let connection =
    Client.Transport.create
      ~request
      ~next_notification:(fun () -> Eio.Stream.take notifications)
      ~close:Fn.ignore
    |> Client.Connection.create
  in
  ignore
    (Client.Session_handle.initialize_with_features
       connection
       ~implementation_name:"bounded-history-floor"
       ~implementation_version:"dev"
       ~features:[ P.History_budget.feature ]
     |> protocol_ok
     : P.Initialize.Response.t);
  let handle =
    Client.Session_handle.attach
      ~sw
      ~clock
      ~connection
      ~session_id:fields.session.id
      ~mode:Read_only
      ~history_budget:budget
      ()
    |> protocol_ok
  in
  Exn.protect
    ~finally:(fun () ->
      Client.Session_handle.close handle;
      Client.Connection.close connection)
    ~f:(fun () ->
      (match Client.Session_handle.history_page handle ~position:Latest with
       | Error { code = Cursor_expired; _ } -> ()
       | Ok _ | Error _ -> fail "a regressing page acquired the post-replacement basis");
      reply := after;
      let fresh =
        Client.Session_handle.history_page handle ~position:Latest |> protocol_ok
      in
      match
        Client.Session_handle.history_page_status
          fresh
          ~projection:(Client.Session_handle.projection handle)
      with
      | Current -> ()
      | Awaiting_projection | Stale ->
        fail "a page at the admitted read floor was rejected")
;;

let test_bounded_history env environment =
  let module P = Agent_protocol in
  let module Handle = Agent_client.Session_handle in
  let module Projection = Agent_client.Projection in
  let fixture = fixture env environment "bounded-history" ~retained_events:4 in
  let cap = 8_192 in
  let requested =
    P.History_budget.create ~max_entries:3 ~max_bytes:1_400 |> protocol_ok
  in
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun writer ->
      let created = create_session writer "bound:create" in
      let session =
        List.fold (List.range 0 7) ~init:created ~f:(fun session i ->
          generate_content
            ~text:(String.make 2_500 (Char.of_int_exn (65 + i)))
            env
            writer
            session
            (sprintf "bound:%d" i))
      in
      let initial, legacy =
        Http_driver.get_snapshot writer session.summary.id |> result_ok
      in
      require
        (String.length legacy.body > cap)
        "legacy history did not exceed the negotiated bound";
      let raw = bounded_http_client ~sw env fixture ~cap in
      let raw_attachment = attach_on_wire raw session.summary.id requested ~cap in
      let wire, _ = Http_driver.open_connection_events raw ~sw |> result_ok in
      let connection = connect_typed ~sw env fixture in
      let attach ?after_sequence connection =
        Agent_client.Session_handle.attach
          ~sw
          ~clock:(Eio.Stdenv.clock env)
          ~connection
          ~session_id:session.summary.id
          ~mode:Read_only
          ~history_budget:requested
          ?after_sequence
          ()
      in
      (match attach connection with
       | Error { code = Incompatible_protocol; _ } -> ()
       | Ok _ | Error _ -> fail "unnegotiated bounded attach did not fail explicitly");
      let negotiate connection =
        let initialized =
          Agent_client.Session_handle.initialize_with_features
            ~max_inbound_event_bytes:cap
            connection
            ~implementation_name:"bounded-e2e"
            ~implementation_version:"dev"
            ~features:[ P.History_budget.feature ]
          |> protocol_ok
        in
        require
          (initialized.limits.max_event_bytes = cap)
          "bounded frame cap was not negotiated";
        initialized
      in
      let initialized = negotiate connection in
      let handle = attach connection |> protocol_ok in
      let projection () = Agent_client.Session_handle.projection handle in
      let projection_through (page : Handle.history_page) =
        ignore
          (await_projection env projection page.latest_event_sequence 500
           : P.Public.Snapshot.Fields.t);
        projection ()
      in
      let current () =
        P.Public.Snapshot.fields (Agent_client.Projection.snapshot (projection ()))
      in
      let budget =
        Agent_client.Projection.history_budget (projection ()) |> Option.value_exn
      in
      let check entries =
        let open P.Public.History in
        require (List.length entries <= budget.max_entries) "history count bound exceeded";
        require
          (Result.is_ok (P.Bounded_history.validate_entries budget entries))
          "history byte bound exceeded";
        require
          (List.exists entries ~f:(fun entry ->
             match entry.body with
             | Oversized _ -> true
             | Full _ | Visible _ | Redacted _ -> false))
          "oversized history identity was omitted"
      in
      check (current ()).canonical_history.entries;
      require
        (not (current ()).canonical_history.reached_start)
        "tail claimed complete history";
      let initial_page =
        Agent_client.Session_handle.history_page handle ~position:Latest |> protocol_ok
      in
      let cursor =
        match initial_page.window.previous_cursor with
        | Some value -> value
        | None -> fail "bounded latest page omitted an available preceding page cursor"
      in
      let older =
        Agent_client.Session_handle.history_page handle ~position:(Continue cursor)
        |> protocol_ok
      in
      check older.window.entries;
      let before_append = projection_through older in
      (match Handle.history_page_status older ~projection:before_append with
       | Current -> ()
       | Awaiting_projection | Stale -> fail "older page did not match its attachment");
      let item = List.last_exn older.window.entries in
      let anchor =
        P.History.Window_request.
          { id = item.id
          ; content_revision = item.content_revision
          ; generation = older.generation
          }
      in
      let session, concurrent_page =
        Eio.Fiber.pair
          (fun () -> generate_content env writer session "bound:live")
          (fun () ->
             Agent_client.Session_handle.history_page handle ~position:(At anchor)
             |> protocol_ok)
      in
      require
        (Int64.(concurrent_page.latest_event_sequence >= older.latest_event_sequence)
         && List.exists concurrent_page.window.entries ~f:(fun entry ->
           P.History.Id.equal entry.id anchor.id
           && P.History.Content_revision.equal
                entry.content_revision
                anchor.content_revision))
        "concurrent read did not preserve the exact history basis";
      let live =
        await_projection env projection session.summary.latest_event_sequence 500
      in
      check live.canonical_history.entries;
      (match Handle.history_page_status older ~projection:(projection ()) with
       | Current -> ()
       | Awaiting_projection | Stale -> fail "ordinary append interrupted earlier reading");
      (match
         Agent_client.Session_handle.history_page handle ~position:(Continue cursor)
       with
       | Error { code = Cursor_expired; _ } -> ()
       | Ok _ | Error _ -> fail "changed history did not expire the page cursor");
      let anchored =
        Agent_client.Session_handle.history_page handle ~position:(At anchor)
        |> protocol_ok
      in
      require
        (List.exists anchored.window.entries ~f:(fun entry ->
           P.History.Id.equal entry.id anchor.id))
        "an append displaced an exact older reading anchor";
      (match Handle.history_page_status anchored ~projection:before_append with
       | Awaiting_projection -> ()
       | Current | Stale -> fail "a newer page was visible before its durable basis");
      let before_edit = projection_through anchored in
      (match Handle.history_page_status anchored ~projection:before_edit with
       | Current -> ()
       | Awaiting_projection | Stale -> fail "known append did not unlock the newer page");
      let reattached =
        Projection.install_bounded_snapshot budget (Projection.snapshot before_edit)
        |> protocol_ok
      in
      (match Handle.history_page_status anchored ~projection:reattached with
       | Stale -> ()
       | Current | Awaiting_projection ->
         fail "identical snapshot counters reused another projection's page");
      let last_observed = Projection.snapshot before_edit |> P.Public.Snapshot.fields in
      let require_invalidated ~kind ~visibility ~body =
        let envelope =
          P.Event.Durable.
            { session_id = last_observed.session.id
            ; sequence = Int64.succ last_observed.latest_event_sequence
            ; revision = Int64.succ last_observed.revision
            ; timestamp = last_observed.session.updated_at
            ; kind
            ; visibility
            ; payload = `Null
            }
        in
        let event =
          P.Public.Durable.of_internal_envelope
            envelope
            ~body
            ~instruction_status:None
            ~extension_status:None
            ~replacement_snapshot:None
          |> protocol_ok
        in
        let changed = Projection.apply_event before_edit event |> protocol_ok in
        match Handle.history_page_status anchored ~projection:changed with
        | Stale -> ()
        | Current | Awaiting_projection ->
          raise_s
            [%sexp
              "authority change left old history visible", (kind : P.Event.Durable.kind)]
      in
      require_invalidated ~kind:Grant_revoked ~visibility:Hidden ~body:Hidden;
      let other_creator =
        P.Id.Principal.of_string "pri_bounded_new_creator" |> protocol_ok
      in
      let authority_update =
        P.Public.Durable.Shared_payload.of_internal
          (Session_updated { last_observed.session with creator = Some other_creator })
        |> protocol_ok
      in
      require_invalidated
        ~kind:Session_updated
        ~visibility:Full
        ~body:(Full (Shared authority_update));
      let foreign = connect_typed ~sw env fixture in
      ignore (negotiate foreign : P.Initialize.Response.t);
      let attachment_id = (Agent_client.Session_handle.attachment handle).id in
      let history =
        P.History.Window_request.subscribed ~attachment_id ~budget ~position:(At anchor)
      in
      (match
         Agent_client.Connection.request
           foreign
           (Session_get { session_id = session.summary.id; history = Some history })
       with
       | Error { code = Permission_denied; _ } -> ()
       | Ok _ | Error _ -> fail "independent connection reused another attachment");
      Agent_client.Connection.close foreign;
      let edit =
        P.History_edit.create
          ~history_id:anchor.id
          ~expected_content_revision:anchor.content_revision
          ~text:"bounded saved edit"
          ~mode:Save_only
        |> protocol_ok
      in
      ignore
        (Http_driver.request
           writer
           (Session_edit_history
              { session_id = session.summary.id
              ; attachment_id = session.attachment.id
              ; expected_generation = session.summary.generation
              ; expected_revision = session.summary.revision
              ; edit
              ; idempotency_key = idempotency_key "bound:replace"
              })
         |> protocol_ok
         : Http_driver.rpc_response);
      let after_edit, _ =
        Http_driver.get_snapshot writer session.summary.id |> result_ok
      in
      let replaced =
        await_projection env projection after_edit.latest_event_sequence 500
      in
      require
        (Int.equal anchored.generation replaced.session.generation)
        "editing earlier history unexpectedly changed the generation";
      (match Handle.history_page_status anchored ~projection:(projection ()) with
       | Stale -> ()
       | Current | Awaiting_projection ->
         fail "an earlier page survived a same-generation history replacement");
      check_wire_events
        env
        wire
        ~session_id:session.summary.id
        ~through_sequence:after_edit.latest_event_sequence
        ~cap;
      ignore
        (Http_driver.request
           raw
           (Session_detach
              { session_id = session.summary.id
              ; attachment_id = raw_attachment
              ; idempotency_key = idempotency_key "bound:raw-detach"
              })
         |> protocol_ok
         : Http_driver.rpc_response);
      let again =
        raw_attach
          ~session_id:session.summary.id
          ~mode:Read_only
          ~subscribe:true
          ~history_budget:requested
          "bound:used-connection"
      in
      (match Http_driver.request raw again with
       | Error { code = Conflict; _ } -> ()
       | Ok _ | Error _ -> fail "a new attachment reused a physical bounded stream");
      Http_driver.Sse.close wire;
      Http_driver.shutdown raw;
      require
        (Result.is_ok
           (P.Bounded_history.validate_entries budget replaced.canonical_history.entries))
        "replacement exceeded the bounded projection";
      let last = List.last_exn replaced.canonical_history.entries in
      require
        (P.History.Id.equal last.id anchor.id)
        "live replacement lost the edited history identity";
      require
        (not
           (P.History.Content_revision.equal
              last.content_revision
              anchor.content_revision))
        "live replacement did not advance the edited content revision";
      let fresh = Handle.history_page handle ~position:Latest |> protocol_ok in
      let after_replacement = projection_through fresh in
      let observed = Projection.snapshot after_replacement |> P.Public.Snapshot.fields in
      require
        (Int64.equal fresh.latest_event_sequence observed.latest_event_sequence
         && Int64.(fresh.revision > observed.revision))
        "raw detach did not advance revision without a durable notification";
      (match Handle.history_page_status fresh ~projection:after_replacement with
       | Current -> ()
       | Awaiting_projection | Stale ->
         fail "a notification-free revision hid a freshly authorized page");
      (match Handle.history_page_status fresh ~projection:before_edit with
       | Stale -> ()
       | Current | Awaiting_projection ->
         fail "a page from after the replacement appeared in the old projection lineage");
      require_history_read_floor
        ~sw
        ~clock:(Eio.Stdenv.clock env)
        ~initialized
        ~attachment:(Handle.attachment handle)
        ~budget
        ~before:(Projection.snapshot before_edit)
        ~after:(Projection.snapshot after_replacement);
      (match Agent_client.Session_handle.history_page handle ~position:(At anchor) with
       | Error { code = Cursor_expired; _ } -> ()
       | Ok _ | Error _ -> fail "replaced anchor did not require refresh");
      Agent_client.Session_handle.close handle;
      Agent_client.Connection.close connection;
      let session =
        generate_events writer { session with summary = after_edit.session } 5
      in
      let recovered = connect_typed ~sw env fixture in
      ignore (negotiate recovered : P.Initialize.Response.t);
      let handle =
        attach recovered ~after_sequence:initial.latest_event_sequence |> protocol_ok
      in
      let projection = Agent_client.Session_handle.projection handle in
      let fields =
        P.Public.Snapshot.fields (Agent_client.Projection.snapshot projection)
      in
      require
        Int64.(fields.latest_event_sequence = session.summary.latest_event_sequence)
        "bounded replay fallback did not install the latest actor anchor";
      require
        (Result.is_ok
           (P.Bounded_history.validate_entries budget fields.canonical_history.entries))
        "bounded replay fallback exceeded its admission";
      require
        (List.equal
           P.Public.History.equal
           fields.canonical_history.entries
           replaced.canonical_history.entries)
        "bounded recovery did not converge on the live replacement";
      Agent_client.Session_handle.close handle;
      Agent_client.Connection.close recovered;
      let current = ref (connect_typed ~sw env fixture) in
      ignore (negotiate !current : P.Initialize.Response.t);
      let ready, allow_reconnect = Eio.Promise.create () in
      let reconnect () =
        Eio.Promise.await ready;
        let connection = connect_typed ~sw env fixture in
        current := connection;
        Ok connection
      in
      let client =
        Agent_client.Reconnect.attach
          ~sw
          ~clock:(Eio.Stdenv.clock env)
          ~connection:!current
          ~reconnect:(Some reconnect)
          ~session_id:session.summary.id
          ~mode:Read_only
          ~history_budget:requested
          ()
        |> protocol_ok
      in
      Agent_client.Connection.close !current;
      let session = generate_events ~prefix:"bound:offline" writer session 4 in
      Eio.Promise.resolve allow_reconnect ();
      let projection () = Agent_client.Reconnect.projection client in
      let recovered =
        await_projection env projection session.summary.latest_event_sequence 500
      in
      let authoritative, _ =
        Http_driver.get_snapshot writer session.summary.id |> result_ok
      in
      let budget =
        match Agent_client.Projection.history_budget (projection ()) with
        | Some budget -> budget
        | None -> fail "reconnect discarded bounded history admission"
      in
      let expected, _ =
        P.Bounded_history.take_tail
          budget
          (List.rev authoritative.canonical_history.entries)
          ~project:Result.return
        |> protocol_ok
      in
      require
        (Int64.equal recovered.latest_event_sequence authoritative.latest_event_sequence
         && List.equal P.Public.History.equal recovered.canonical_history.entries expected
        )
        "automatic bounded reconnect did not converge on the authoritative history";
      let page =
        Agent_client.Reconnect.history_page client ~position:Latest |> protocol_ok
      in
      require
        (Int64.equal recovered.latest_event_sequence page.latest_event_sequence
         && List.equal P.Public.History.equal page.window.entries expected)
        "bounded history read after reconnect did not match the current tail";
      let initialization =
        match Agent_client.Connection.initialization !current with
        | Some initialization -> initialization
        | None -> fail "bounded reconnect did not install a fresh initialized connection"
      in
      require
        (initialization.limits.max_event_bytes = cap)
        "automatic reconnect did not keep the client frame cap";
      Agent_client.Reconnect.close client))
;;

let test_bounded_owner_preflight env environment =
  let module P = Agent_protocol in
  let fixture = fixture env environment "bounded-owner-preflight" ~retained_events:8 in
  Config_fixture.grant_public_all_scopes fixture;
  with_daemon env fixture (fun sw ->
    with_client ~sw env fixture (fun owner ->
      let spec =
        session_spec
          owner
          ~liveness:(Owner_bound { disconnect_grace_ms = 10_000; stop_mode = Graceful })
          ~labels:[ "large-label", String.make 4_000 'm' ]
      in
      let created =
        Http_driver.request
          owner
          (Session_create
             { spec
             ; requested_mode = Some Owner_read_write
             ; subscribe = false
             ; idempotency_key = idempotency_key "bound-owner:create"
             })
        |> protocol_ok
      in
      let session, lease =
        match created.result with
        | Session_create { session; attachment = Some attachment; _ } ->
          session, attachment
        | _ -> fail "owner-bound session creation omitted its owner lease"
      in
      let token = Option.value_exn lease.reclaim_token in
      ignore (Http_driver.close_connection owner |> result_ok : Http_driver.response);
      with_client ~sw env fixture (fun reader ->
        let before, _ = Http_driver.get_snapshot reader session.id |> result_ok in
        let cap = 2_048 in
        let raw =
          bounded_http_client
            ~token:(Config_fixture.public_token fixture)
            ~sw
            env
            fixture
            ~cap
        in
        let budget =
          P.History_budget.create ~max_entries:3 ~max_bytes:512 |> protocol_ok
        in
        let request =
          raw_attach
            ~session_id:session.id
            ~mode:Owner_read_write
            ~subscribe:true
            ~history_budget:budget
            ~reclaim_token:token
            "bound-owner:rejected"
        in
        (match Http_driver.request raw request with
         | Error { code = Resource_limit; _ } -> ()
         | Error error ->
           raise_s [%sexp "wrong owner preflight rejection", (error : P.Error.t)]
         | Ok _ -> fail "owner preflight accepted an impossible frame");
        let after, _ = Http_driver.get_snapshot reader session.id |> result_ok in
        require (snapshots_equal before after) "failed owner preflight mutated the actor";
        let request =
          raw_attach
            ~session_id:session.id
            ~mode:Owner_read_write
            ~subscribe:false
            ~reclaim_token:token
            "bound-owner:legacy-reclaim"
        in
        let reclaimed = Http_driver.request raw request |> protocol_ok in
        (match reclaimed.result with
         | Session_attach { attachment; reclaim_token = Some successor; _ } ->
           let old_lease = Option.value_exn lease.attachment.owner_lease in
           let new_lease = Option.value_exn attachment.owner_lease in
           require
             (not (String.equal successor token))
             "successful owner reclaim did not rotate";
           require
             Int64.(new_lease.generation > old_lease.generation)
             "successful reclaim did not advance the owner generation"
         | _ ->
           fail
             "original owner token failed legacy reclaim after rejected bounded request");
        Http_driver.shutdown raw)))
;;

let cases =
  [ "replay.contiguous-cursor", test_contiguous_cursor
  ; "replay.no-duplicates", test_no_duplicates
  ; "replay.expired-cursor", test_expired_cursor
  ; "snapshot.replacement", test_snapshot_replacement
  ; "snapshot.bounded-history", test_bounded_history
  ; "snapshot.bounded-owner-preflight", test_bounded_owner_preflight
  ; "snapshot.live-boundary-race", test_live_boundary_race
  ; "reconnect.repeated", test_repeated_reconnect
  ; "backpressure.slow-subscriber-disconnect", test_slow_subscriber_disconnect
  ; "backpressure.healthy-client-progress", test_healthy_client_progress
  ]
;;

let select case =
  match case with
  | None -> cases
  | Some name ->
    (match List.Assoc.find cases name ~equal:String.equal with
     | Some test -> [ name, test ]
     | None -> raise_s [%sexp "unknown replay case", (name : string)])
;;

let run env ~case =
  Temporary_environment.with_ ~scenario:"replay-backpressure" ~env (fun environment ->
    let selected = select case in
    List.iter selected ~f:(fun (name, test) ->
      try test env environment with
      | exn -> raise_s [%sexp "replay E2E case failed", (name : string), (exn : Exn.t)]);
    print_s
      [%sexp
        { scenario = ("replay-backpressure" : string)
        ; selected_case = (case : string option)
        ; passed_cases = (List.map selected ~f:fst : string list)
        }])
;;
