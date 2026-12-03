open! Core
module P = Agent_protocol
module C = Agent_client
module Server = Agent_server
module Daemon = Server.Daemon

let token = "fixture-daemon-schedules"
let name = "Review scheduled work"

let scopes =
  [ P.Scope.List_prompts
  ; List_workspaces
  ; Create_sessions
  ; View_session_transcript
  ; Send_messages
  ; Stop_sessions
  ; Delete_sessions
  ; View_security_state
  ]
;;

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let principal_id = P.Id.Principal.of_string "pri_named_fixture" |> ok

let seed_scopes =
  P.Scope.Set.of_list
    [ List_prompts
    ; List_workspaces
    ; Create_sessions
    ; View_session_transcript
    ; Send_messages
    ; Own_sessions
    ]
;;

let prompt =
  {|<developer>Review the scheduled offline fixture and report completion.</developer>
<tool name="review_worker" agent="worker.chatmd" local persistence="persistent"/>
<script id="scheduled_review" language="chatml" kind="moderator" api="extensibility-v1">
let initial_state = 0
let complete = `Object([
  {key = "kind"; value = `String("finish")},
  {key = "terminal"; value = `Object([{key = "kind"; value = `String("completed")}])},
  {key = "relinquish"; value = `Array([])}])
let on_event ctx state event = match (|state, event|) with
  | (|0, `Turn_end|) -> Task.pure(1)
  | (|1, `Turn_end|) -> Task.map(Run.finish(complete), fun ignored -> 2)
  | _ -> Task.pure(state)
</script>|}
;;

let worker_prompt =
  {|<developer>Review the offline schedule.</developer>
<script id="scheduled_worker" language="chatml" kind="moderator" api="extensibility-v1">
type state = [ `Ready | `Reviewing | `Finish_staged ]
let initial_state : state = `Ready
let complete = `Object([
  {key = "kind"; value = `String("finish")},
  {key = "terminal"; value = `Object([{key = "kind"; value = `String("completed")}])},
  {key = "relinquish"; value = `Array([])}])
let on_event ctx state event = match (|state, event|) with
  | (|`Ready, `Session_start|) -> Task.map(Run.continue(), fun ignored -> `Reviewing)
  | (|`Reviewing, `Turn_end|) -> Task.map(Run.finish(complete), fun ignored -> `Finish_staged)
  | _ -> Task.pure(state)
</script>|}
;;

let prepare env ~sw daemon =
  let principal =
    P.Principal.create
      ~id:principal_id
      ~authentication_kind:"synthetic.bearer"
      ~scopes:seed_scopes
      ~attributes:[]
    |> ok
  in
  let notifications = Eio.Stream.create 64 in
  let context =
    Server.Connection_context.create_authenticated
      ~actor:(Operator_authorization.trusted_local principal)
      ~connection_id:"seed-scheduled-conversation"
      ~transport:In_memory
      ~publish_notification:(Eio.Stream.add notifications)
      ~max_attachments:4
  in
  let connection =
    C.In_memory.create
      ~notifications
      ~request:(Server.Dispatcher.dispatch_command (Daemon.dispatcher daemon) ~context)
      ~close:(fun () -> Daemon.close_connection daemon context)
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close connection)
    ~f:(fun () ->
      ignore
        (C.Session_handle.initialize
           connection
           ~implementation_name:"schedule-fixture-seed"
           ~implementation_version:"1"
         |> ok
         : P.Initialize.Response.t);
      let prompt = C.Catalog.resolve_prompt connection ~name:"restart.prompt" |> ok in
      let workspace =
        C.Catalog.resolve_workspace connection ~name:"restart.workspace" |> ok
      in
      let spec =
        P.Session.Spec.create
          ~execution_host:Daemon
          ~prompt:(Catalog prompt.id)
          ~workspace:(Configured workspace.id)
          ~liveness:Detached
          ~persistence:Durable
          ~display_name:name
          ~start_immediately:false
          ~labels:[]
          ()
        |> ok
      in
      let handle =
        C.Session_handle.create
          ~sw
          ~clock:env#clock
          ~connection
          ~spec
          ~mode:Owner_read_write
          ~subscribe:false
          ()
        |> ok
      in
      let id = C.Session_handle.session_id handle in
      C.Session_handle.close handle;
      id)
;;

let time value = P.Timestamp.of_string value |> ok |> P.Timestamp.to_time_ns

let configure env root session_id (config : Server.Config.t) =
  let zone_root = Filename.concat root "zones" in
  let directory = Eio.Path.(env#fs / zone_root / "America") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 directory;
  let tzif = Eio.Path.load Eio.Path.(env#fs / "/usr/share/zoneinfo/America/Chicago") in
  Eio.Path.save ~create:(`Exclusive 0o600) Eio.Path.(directory / "Chicago") tzif;
  let module Automation = Server.Recurrence_automation_configuration in
  let module Execution = Server.Recurrence_execution_configuration in
  let zone_directory =
    Automation.Zone_directory.create
      ~directory:zone_root
      ~source:"system-tzif-fixture"
      ~from:(time "2028-01-01T00:00:00Z")
      ~until:(time "2032-01-01T00:00:00Z")
    |> ok
  in
  let automation =
    Automation.create
      ~principal_id
      ~controllers:[ session_id ]
      ~expires_at:None
      ~zone_directory:(Some zone_directory)
    |> ok
  in
  let grant =
    Execution.Controller.create
      ~session_id
      ~existing_targets:[ session_id ]
      ~captured_children:true
    |> ok
  in
  let execution =
    Execution.create ~principal_id ~controllers:[ grant ] ~expires_at:None |> ok
  in
  { config with
    server =
      { config.server with
        recurrence_automation = Some automation
      ; recurrence_execution = Some execution
      }
  }
;;

(* The test advances through several days of host time while its client runs in
   real time. Keep the fixture's ordinary writer lease valid across those advances. *)
let daemon_options =
  let options = Daemon.default_options in
  let owner_lease_duration_ms = 7 * 24 * 60 * 60 * 1_000 in
  { options with
    timing = { options.timing with owner_lease_duration_ms }
  ; factory_limits = { options.factory_limits with owner_lease_duration_ms }
  }
;;

let clock (env : Eio_unix.Stdenv.base) =
  let base =
    time "2030-01-01T00:00:00Z" |> Time_ns.to_span_since_epoch |> Time_ns.Span.to_sec
  in
  let real_start = Eio.Time.now env#clock in
  let offset = ref 0. in
  let module Wall = struct
    type t = unit
    type time = float

    let now () = base +. !offset +. (Eio.Time.now env#clock -. real_start)

    let rec sleep_until () deadline =
      let remaining = deadline -. now () in
      if Float.(remaining > 0.)
      then (
        Eio.Time.sleep env#clock (Float.min 0.020 remaining);
        sleep_until () deadline)
    ;;
  end
  in
  let module Mono = struct
    type t = unit
    type time = Mtime.t

    let now () =
      let offset = Int64.of_float (!offset *. 1e9) |> Mtime.Span.of_uint64_ns in
      Option.value_exn (Mtime.add_span (Eio.Time.Mono.now env#mono_clock) offset)
    ;;

    let rec sleep_until () deadline =
      let current = now () in
      if Mtime.compare deadline current > 0
      then (
        let remaining = Mtime.span current deadline |> Mtime.Span.to_float_ns in
        Eio.Time.sleep env#clock (Float.min 0.020 (remaining /. 1e9));
        sleep_until () deadline)
    ;;
  end
  in
  let clock = Eio.Resource.T ((), Eio.Time.Pi.clock (module Wall)) in
  let mono_clock = Eio.Resource.T ((), Eio.Time.Pi.clock (module Mono)) in
  let clocked : Eio_unix.Stdenv.base =
    object
      method clock = clock
      method mono_clock = mono_clock
      method domain_mgr = env#domain_mgr
      method stdin = env#stdin
      method stdout = env#stdout
      method stderr = env#stderr
      method net = env#net
      method process_mgr = env#process_mgr
      method fs = env#fs
      method cwd = env#cwd
      method secure_random = env#secure_random
      method debug = env#debug
      method backend_id = env#backend_id
    end
  in
  let advance value =
    let time = time value |> Time_ns.to_span_since_epoch |> Time_ns.Span.to_sec in
    let shift = time -. Wall.now () in
    if Float.(shift < 0.) then failwith "fixture clock cannot go backwards";
    offset := !offset +. shift
  in
  clocked, advance
;;
