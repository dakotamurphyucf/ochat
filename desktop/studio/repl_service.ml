open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_repl_wire
module Developer = Protocol.Developer_common
module Capture = Studio_testing.Run_capture
module Context = Protocol.Authoring.Context
module Connection = Agent_client.Connection
module Authoring = Agent_client.Authoring
module Client = Agent_client.Developer_repl_connection
module Transcript = Repl_transcript
module Call = Repl_call
module Endpoint = Repl_endpoint

module Selection = struct
  type t =
    { capture : Capture.t
    ; prompt : Protocol.Id.Prompt_definition.t
    ; workspace : Protocol.Id.Workspace_definition.t
    }

  let create capture ~prompt ~workspace = { capture; prompt; workspace }
  let capture t = Capture.summary t.capture
  let uses_capture t capture = Capture.equal t.capture capture

  let uses_target t ~prompt ~workspace =
    Protocol.Id.Prompt_definition.equal t.prompt prompt
    && Protocol.Id.Workspace_definition.equal t.workspace workspace
  ;;
end

module Instance = struct
  type t =
    { captured : Capture.Summary.t
    ; wire : Wire.View.t
    ; revision : Wire.Wire_id.Revision.t
    }

  let captured t = t.captured
  let wire t = t.wire
  let revision t = t.revision
  let create captured wire = { captured; wire; revision = Wire.View.revision wire }

  let same_epoch t other =
    Wire.Wire_id.Instance.equal
      (Wire.View.instance t.wire)
      (Wire.View.instance other.wire)
    && Wire.Wire_id.Epoch.equal (Wire.View.epoch t.wire) (Wire.View.epoch other.wire)
  ;;

  let equal t other =
    same_epoch t other && Wire.Wire_id.Revision.equal t.revision other.revision
  ;;
end

module Operation = struct
  type kind = Call.kind =
    | Create
    | Statement
    | Run_task
    | Reset
    | Close
  [@@deriving equal]

  type t =
    | Idle
    | Sending of kind
    | Uncertain of kind * Protocol.Error.t
end

module Task = struct
  type t =
    { reference : Transcript.Task.t
    ; view : Wire.Task_view.t
    ; observation_available : bool
    }

  let reference t = t.reference
  let view t = t.view
  let observation_available t = t.observation_available

  let lookup t =
    Developer.Lookup.create
      ~run_id:(Wire.Task_view.owner t.view).run_id
      ~key:(Wire.Task_view.key t.view)
  ;;

  let active t =
    match Wire.Task_view.phase t.view with
    | Reserved | Waiting_permission | Execution_started -> true
    | Terminal _ -> false
  ;;
end

module Snapshot = struct
  type access =
    | Verified
    | Reconciling of string
    | Unverified of string

  type t =
    { online : bool
    ; instance : Instance.t option
    ; transcript : Transcript.t
    ; continuation : string option
    ; statement_target : Wire.Lookup.t option
    ; task_target : Developer.Lookup.t option
    ; access : access
    ; operation : Operation.t
    ; tasks : Task.t list
    ; notice : string option
    }

  let online t = t.online

  let verified t =
    match t.access with
    | Verified -> true
    | Reconciling _ | Unverified _ -> false
  ;;

  let withheld t =
    match t.access with
    | Verified -> None
    | Reconciling message | Unverified message -> Some message
  ;;

  let instance t = if verified t then t.instance else None
  let transcript t = if verified t then t.transcript else Transcript.empty
  let continuation t = if verified t then t.continuation else None

  let operation t : Operation.t =
    match t.access, t.operation with
    | Reconciling _, Uncertain (kind, _) when t.online ->
      Uncertain
        ( kind
        , Protocol.Error.create
            Lease_stale
            ~message:"Original receipt pending"
            ~retryable:true
            () )
    | Reconciling _, Sending kind when t.online -> Sending kind
    | (Reconciling _ | Unverified _), _ -> Idle
    | Verified, operation -> operation
  ;;

  let tasks t = if verified t then t.tasks else []
  let notice t = Option.first_some (withheld t) t.notice

  let create =
    { online = true
    ; instance = None
    ; transcript = Transcript.empty
    ; continuation = None
    ; statement_target = None
    ; task_target = None
    ; access = Verified
    ; operation = Idle
    ; tasks = []
    ; notice = None
    }
  ;;

  let unavailable message = { create with online = false; access = Unverified message }
end

module Action = struct
  type t =
    | Create of Selection.t
    | Submit of
        { instance : Instance.t
        ; source : string
        }
    | Run_task of Transcript.Task.t
    | Reset of Instance.t
    | Close of Instance.t
end

type acknowledgement =
  | Applied
  | Statement of { clear_draft : bool }

type state =
  | Idle
  | In_flight of Call.t
  | Pending of Call.t

type t =
  { mutable endpoint : Endpoint.t
  ; mutable watched_task : Developer.Lookup.t option
  ; mutable snapshot : Snapshot.t
  ; mutable state : state
  ; mutable reconnecting : bool
  ; mutable changed : unit Eio.Promise.t * unit Eio.Promise.u
  ; mutable wake : unit Eio.Promise.t * unit Eio.Promise.u
  ; mutable observing : bool
  }

let error code message = Protocol.Error.create code ~message ~retryable:false ()
let unavailable message = error Invalid_state message
let stale message = error Lease_stale message
let interruption = error Interrupted "Stopped waiting for the original REPL request"

let create ?authoring connection =
  let open Result.Let_syntax in
  let%bind endpoint = Endpoint.create ?authoring connection in
  if not (Endpoint.has_repl_grant endpoint.initialization)
  then Error (error Permission_denied "The host has no active REPL grant")
  else
    Ok
      { endpoint
      ; watched_task = None
      ; snapshot = Snapshot.create
      ; state = Idle
      ; reconnecting = false
      ; changed = Eio.Promise.create ()
      ; wake = Eio.Promise.create ()
      ; observing = false
      }
;;

let signal (_, wake) = ignore (Eio.Promise.try_resolve wake () : bool)

let publish t (value : Snapshot.t) =
  let previous = t.changed in
  let statement_target, pending_task =
    match t.state with
    | Idle -> None, None
    | In_flight call | Pending call ->
      (match Call.target call with
       | None -> None, None
       | Some (Statement lookup) -> Some lookup, None
       | Some (Task lookup) -> None, Some lookup)
  in
  let task_target =
    match pending_task with
    | Some _ -> pending_task
    | None -> List.find value.tasks ~f:Task.active |> Option.map ~f:Task.lookup
  in
  t.snapshot <- { value with statement_target; task_target };
  t.changed <- Eio.Promise.create ();
  signal previous
;;

let snapshot t = t.snapshot
let receipt_origin t = t.endpoint.initialization

let await_after t previous =
  if phys_equal t.snapshot previous then Eio.Promise.await (fst t.changed)
;;

let rec await_retired_request t =
  match t.state with
  | Idle | Pending _ -> Ok ()
  | In_flight _ ->
    if Option.is_some (Connection.initialization t.endpoint.connection)
    then Error (unavailable "The original REPL connection has not closed")
    else (
      await_after t (snapshot t);
      await_retired_request t)
;;

let current t = t.snapshot.online && Endpoint.current t.endpoint

let withhold t =
  publish
    t
    { t.snapshot with
      online = false
    ; access = Unverified "Access to the original REPL capture is no longer verified"
    };
  signal t.wake
;;

let verify_instance endpoint instance =
  Endpoint.verify_revision
    endpoint
    ~view:(Instance.wire instance)
    ~revision:(Instance.revision instance)
;;

let reconnect_access t endpoint =
  let open Result.Let_syntax in
  match t.snapshot.instance with
  | None -> Ok Snapshot.Verified
  | Some instance ->
    let pending_close =
      match t.state with
      | Pending call -> Operation.equal_kind (Call.kind call) Close
      | Idle | In_flight _ -> false
    in
    let authorize = Endpoint.authorize_instance endpoint (Instance.wire instance) in
    let is_stale (error : Protocol.Error.t) =
      Protocol.Error.equal_code error.code Lease_stale
    in
    let reconcile message =
      let message =
        if pending_close && not (Client.supports_close_observed_epoch endpoint.client)
        then "This host cannot reconcile the original Close."
        else message
      in
      Snapshot.Reconciling message
    in
    (match authorize with
     | Error error when pending_close && is_stale error ->
       (* The instance may be gone because the original Close committed.
          Replay on the same key can only reconcile that instance. *)
       Ok (reconcile "The original instance is unverified. Retry its Close receipt.")
     | _ ->
       let%bind () = authorize in
       (match verify_instance endpoint instance with
        | Ok () -> Ok Snapshot.Verified
        | Error error when is_stale error ->
          (match t.state with
           | Pending _ ->
             Ok
               (reconcile
                  "The original REPL revision is unverified. Reconcile its receipt.")
           | _ ->
             Ok
               (Snapshot.Unverified
                  "The original REPL epoch or revision could not be verified."))
        | Error error -> Error error))
;;

let reconnect ?authoring t ~connection =
  match t.state with
  | In_flight _ ->
    Error (unavailable "Stop waiting on the retired connection before reconnecting")
  | Idle | Pending _ ->
    let open Result.Let_syntax in
    let original = t.endpoint in
    let%bind initialization = Endpoint.initialized connection in
    if t.reconnecting || phys_equal connection original.connection
    then Error (unavailable "REPL reconnect requires a fresh physical connection")
    else if not (Endpoint.same_origin original initialization)
    then (
      let error =
        error Permission_denied "REPL reconnect changed the host or principal"
      in
      if not (current t) then withhold t;
      Error error)
    else (
      t.reconnecting <- true;
      Exn.protect
        ~finally:(fun () -> t.reconnecting <- false)
        ~f:(fun () ->
          let verified =
            let%bind () =
              if Endpoint.has_repl_grant initialization
              then Ok ()
              else Error (error Permission_denied "The host removed the REPL grant")
            in
            let%bind endpoint = Endpoint.create ?authoring connection in
            let%bind () =
              if phys_equal endpoint.initialization initialization
              then Ok ()
              else Error (stale "Developer initialization changed during REPL reconnect")
            in
            let%bind access = reconnect_access t endpoint in
            let%map () =
              Client.adopt_pending endpoint.client (Client.pending original.client)
            in
            endpoint, access
          in
          match verified with
          | Error error ->
            if not (Protocol.Error.equal_code error.code Interrupted) then withhold t;
            Error error
          | Ok (endpoint, access) ->
            t.endpoint <- endpoint;
            t.watched_task <- None;
            publish t { t.snapshot with online = true; access };
            signal t.wake;
            Ok ()))
;;

let disconnected t ~connection =
  if phys_equal t.endpoint.connection connection && t.snapshot.online
  then (
    publish t { t.snapshot with online = false };
    signal t.wake)
;;

let open_capture t ~request ~selection ~target ~entrypoint =
  let open Result.Let_syntax in
  if (not (current t)) || t.reconnecting || not (Snapshot.verified t.snapshot)
  then Error (unavailable "Connect the Developer host before selecting a REPL capture")
  else (
    let endpoint = t.endpoint in
    let%bind context = Authoring.open_context endpoint.authoring request in
    let result =
      if phys_equal endpoint t.endpoint && current t
      then
        Capture.create
          ~authoring:endpoint.authoring
          ~context
          ~selection
          ~target
          ~entrypoint
      else Error (stale "The Developer endpoint changed while opening the capture")
    in
    match result with
    | Ok _ -> result
    | Error _ ->
      ignore
        (Authoring.close_context
           endpoint.authoring
           (Context.Close_request.create ~expected:(Context.Expected.of_view context))
         : (_, _) result);
      result)
;;

let supports (endpoint : Endpoint.t) request =
  Wire.Capabilities.supports
    (Client.capabilities endpoint.client)
    (Wire.Request.method_name request)
;;

let endpoint_authorized t =
  current t && (not t.reconnecting) && Endpoint.has_repl_grant t.endpoint.initialization
;;

let permitted t = endpoint_authorized t && Snapshot.verified t.snapshot
let authorized = permitted
let close_supported t = Client.supports_close_observed_epoch t.endpoint.client

let can_create t =
  permitted t
  && Option.is_none t.snapshot.instance
  &&
  match t.snapshot.operation with
  | Idle -> true
  | Sending _ | Uncertain _ -> false
;;

let blocks_replacement t =
  match t.state with
  | In_flight _ | Pending _ -> true
  | Idle -> List.exists t.snapshot.tasks ~f:Task.active
;;

let owns_console t = Option.is_some t.snapshot.instance || blocks_replacement t

let unresolved_keys t =
  let pending =
    match t.state with
    | Idle -> []
    | In_flight call | Pending call -> [ Call.key call ]
  in
  let tasks =
    List.filter_map t.snapshot.tasks ~f:(fun task ->
      Option.some_if (Task.active task) (Wire.Task_view.key (Task.view task)))
  in
  List.dedup_and_sort (pending @ tasks) ~compare:Protocol.Idempotency_key.compare
;;

let retains_capture t capture =
  match t.state with
  | Idle -> false
  | In_flight call | Pending call ->
    Option.exists (Call.capture call) ~f:(Capture.equal capture)
;;

let limits (endpoint : Endpoint.t) =
  Wire.Capabilities.limits (Client.capabilities endpoint.client)
;;

let live t =
  t.snapshot.instance
  |> Result.of_option ~error:(unavailable "Create a REPL instance first")
;;

let coordinates instance =
  let view = Instance.wire instance in
  Wire.View.instance view, Wire.View.epoch view
;;

let epoch_request instance ~key =
  let instance, epoch = coordinates instance in
  Wire.Current_epoch.create ~instance ~epoch ~key
;;

let active_task t = List.find t.snapshot.tasks ~f:Task.active

let build t action =
  let open Result.Let_syntax in
  let endpoint = t.endpoint in
  let limits = limits endpoint in
  let%bind key = Endpoint.key () in
  match (action : Action.t) with
  | Create selection ->
    if Option.is_some t.snapshot.instance
    then Error (unavailable "Close the current REPL before creating a new capture")
    else (
      let%bind route =
        Capture.route
          selection.capture
          ~authoring:endpoint.authoring
          ~limits:(Wire.Limits.request limits)
      in
      let capture = Selection.capture selection in
      let%map request =
        Wire.Create.create
          ~limits
          ~run_id:(Protocol.Id.Developer_run.create ())
          ~key
          ~route
          ~target:capture.target
          ~prompt:selection.prompt
          ~workspace:selection.workspace
          ~requested_execution:None
          ~requested_max_output_bytes:None
      in
      Call.create ~capture:selection.capture request)
  | Submit { instance; source } ->
    let%bind active = live t in
    if not (Instance.equal active instance)
    then Error (stale "The expression belongs to an earlier REPL revision")
    else if String.is_empty (String.strip source)
    then Error (Protocol.Error.invalid_request "Enter a ChatML expression")
    else (
      let prefix_bytes, source =
        match t.snapshot.continuation with
        | None -> 0, source
        | Some prefix -> String.length prefix, "\n" ^ source
      in
      let maximum = Int.min 16_384 (Wire.Limits.max_source_bytes limits) in
      if String.length source > maximum - prefix_bytes
      then
        Error
          (error Resource_limit "The expression exceeds the remaining REPL input limit")
      else (
        let wire_instance, epoch = coordinates active in
        let%map request =
          Wire.Submit.create
            ~limits
            ~instance:wire_instance
            ~epoch
            ~expected_revision:(Instance.revision active)
            ~key
            ~source
        in
        Call.submit request))
  | Run_task task ->
    let%bind active = live t in
    if not (Transcript.has_task t.snapshot.transcript task)
    then Error (stale "This Task reference is outside the current REPL transcript")
    else if
      Option.is_some (active_task t)
      || List.exists t.snapshot.tasks ~f:(fun row ->
        Transcript.Task.equal task (Task.reference row))
    then Error (unavailable "A Task already owns this REPL action")
    else (
      let%map request =
        Wire.Task_submit.create
          ~limits
          ~key
          ~reference:(Transcript.Task.reference task)
          ~requested_execution:None
          ~requested_max_output_bytes:None
          ~fresh_epoch:(Some (coordinates active))
      in
      Call.run_task ~view:(Instance.wire active) ~task request)
  | Reset expected ->
    let%bind active = live t in
    if Instance.same_epoch active expected
    then Ok (Call.reset (epoch_request active ~key))
    else Error (stale "Reset belongs to an earlier REPL epoch")
  | Close expected ->
    let%bind active = live t in
    if not (Instance.same_epoch active expected)
    then Error (stale "Close belongs to an earlier REPL epoch")
    else if not (close_supported t)
    then
      Error
        (error
           Incompatible_protocol
           "This host does not support closing the observed REPL epoch")
    else Ok (Call.close (epoch_request active ~key))
;;

let idle t = { t.snapshot with operation = Idle; notice = None }

let without_instance (snapshot : Snapshot.t) =
  { snapshot with
    instance = None
  ; transcript = Transcript.empty
  ; continuation = None
  ; tasks = []
  }
;;

let keep_tasks transcript tasks =
  List.filter tasks ~f:(fun task ->
    Task.active task || Transcript.has_task transcript (Task.reference task))
;;

let apply t (reply : Call.reply) =
  let snapshot = { (idle t) with Snapshot.access = Verified } in
  let open Result.Let_syntax in
  match reply with
  | Created (captured, view) ->
    publish t { snapshot with instance = Some (Instance.create captured view) };
    Ok Applied
  | Reset_done view ->
    let%bind active = live t in
    let previous = Instance.wire active in
    if
      (not
         (Protocol.Id.Developer_run.equal
            (Wire.View.run_id previous)
            (Wire.View.run_id view)))
      || (not
            (Chatml_source.Digest.equal
               (Wire.View.capture_fingerprint previous)
               (Wire.View.capture_fingerprint view)))
      || Wire.Wire_id.Epoch.equal (Wire.View.epoch previous) (Wire.View.epoch view)
    then Error (stale "Reset did not acknowledge a new epoch on this capture")
    else (
      publish
        t
        { snapshot with
          instance = Some (Instance.create (Instance.captured active) view)
        ; transcript = Transcript.empty
        ; continuation = None
        ; tasks = []
        };
      Ok Applied)
  | Closed ->
    publish t (without_instance snapshot);
    Ok Applied
  | Submitted (request, reply) ->
    let%map active = live t in
    let revision = Wire.Submission.revision reply in
    let instance = { active with Instance.revision } in
    let source =
      Option.value snapshot.continuation ~default:"" ^ Wire.Submit.source request
    in
    let finish ~continuation ~clear_draft =
      let transcript =
        Transcript.append snapshot.transcript ~key:(Wire.Submit.key request) ~source reply
      in
      publish
        t
        { snapshot with
          instance = Some instance
        ; transcript
        ; continuation
        ; tasks = keep_tasks transcript snapshot.tasks
        };
      Statement { clear_draft }
    in
    (match Wire.Submission.status reply with
     | Need_more _ ->
       publish t { snapshot with instance = Some instance; continuation = Some source };
       Statement { clear_draft = true }
     | Finished -> finish ~continuation:None ~clear_draft:true
     | Rejected _ -> finish ~continuation:None ~clear_draft:false
     | Stopped _ ->
       let continuation =
         if Wire.Wire_id.Revision.equal revision (Instance.revision active)
         then snapshot.continuation
         else None
       in
       finish ~continuation ~clear_draft:(Wire.Submission.completed_statements reply > 0))
  | Task_admitted (reference, view) ->
    let%bind active = live t in
    if
      not
        (Chatml_source.Digest.equal
           (Wire.View.capture_fingerprint (Instance.wire active))
           (Wire.Task_view.capture_fingerprint view))
    then Error (stale "The Task receipt belongs to another capture")
    else (
      publish
        t
        { snapshot with
          tasks = { Task.reference; view; observation_available = true } :: snapshot.tasks
        };
      Ok Applied)
;;

let finish_error t call error =
  let client = t.endpoint.client in
  let operation =
    match Call.retry call client with
    | Some _ ->
      t.state <- Pending call;
      Operation.Uncertain (Call.kind call, error)
    | None ->
      t.state <- Idle;
      Operation.Idle
  in
  let notice = Some (Transcript.preview error.Protocol.Error.message) in
  let access =
    match t.snapshot.access, t.state with
    | Reconciling _, Idle ->
      Snapshot.Unverified "The original REPL epoch or revision could not be confirmed."
    | access, _ -> access
  in
  publish t { t.snapshot with access; operation; notice };
  Error error
;;

let verify_reconciled_reply t (reply : Call.reply) =
  let endpoint = t.endpoint in
  let open Result.Let_syntax in
  let verify view revision = Endpoint.verify_revision endpoint ~view ~revision in
  match reply with
  | Closed -> Ok ()
  | Created (_, view) | Reset_done view -> verify view (Wire.View.revision view)
  | Submitted (_, submission) ->
    let%bind instance = live t in
    verify (Instance.wire instance) (Wire.Submission.revision submission)
  | Task_admitted _ ->
    let%bind instance = live t in
    verify_instance endpoint instance
;;

let settle_rejected_close t endpoint call (error : Protocol.Error.t) =
  if Wire.Observed_close_rejection.is_epoch_changed error && Endpoint.current endpoint
  then (
    match Call.abandon_close call endpoint.client with
    | Some (Ok ()) ->
      let message =
        "The observed REPL epoch is no longer current. Open the capture again."
      in
      t.state <- Idle;
      let snapshot = without_instance (idle t) in
      publish t { snapshot with access = Verified; notice = Some message };
      Error { error with message }
    | None | Some (Error _) -> finish_error t call error)
  else finish_error t call error
;;

let run t call invoke =
  let endpoint = t.endpoint in
  t.state <- In_flight call;
  publish t { t.snapshot with operation = Sending (Call.kind call); notice = None };
  signal t.wake;
  let invoke_and_verify () =
    let open Result.Let_syntax in
    let%bind reply = invoke () in
    let verify =
      match t.snapshot.access with
      | Reconciling _ -> verify_reconciled_reply t reply
      | Verified | Unverified _ -> Ok ()
    in
    let%map () = verify in
    reply
  in
  match invoke_and_verify () with
  | Ok reply ->
    t.state <- Idle;
    let result =
      match Connection.initialization endpoint.connection with
      | Some initialization when not (phys_equal initialization endpoint.initialization)
        ->
        let error = stale "Developer authorization changed before the receipt arrived" in
        publish t (idle t);
        withhold t;
        Error error
      | None | Some _ ->
        (match apply t reply with
         | Ok _ as result -> result
         | Error error -> finish_error t call error)
    in
    signal t.wake;
    result
  | Error error ->
    let result = settle_rejected_close t endpoint call error in
    signal t.wake;
    result
  | exception (Eio.Cancel.Cancelled _ as exn) ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    Eio.Cancel.protect (fun () ->
      ignore (finish_error t call interruption : (_, _) result));
    signal t.wake;
    Exn.raise_with_original_backtrace exn backtrace
;;

let ensure_ready t =
  if permitted t
  then Ok ()
  else Error (error Permission_denied "The host has no active REPL grant")
;;

let perform ?(admit = fun () -> true) t action =
  let open Result.Let_syntax in
  let%bind () = ensure_ready t in
  match t.state with
  | In_flight _ | Pending _ ->
    Error (unavailable "Resolve the current REPL action before starting another")
  | Idle ->
    let endpoint = t.endpoint in
    let%bind call = build t action in
    let%bind () = ensure_ready t in
    if
      phys_equal t.endpoint endpoint
      && (match t.state with
          | Idle -> true
          | In_flight _ | Pending _ -> false)
      && admit ()
    then run t call (fun () -> Call.send call endpoint.client)
    else Error (stale "The selected REPL changed before admitting this action")
;;

let can_retry t =
  endpoint_authorized t
  &&
  match t.state, t.snapshot.access with
  | Pending call, (Verified | Reconciling _) ->
    (not (Operation.equal_kind (Call.kind call) Close)) || close_supported t
  | _ -> false
;;

let retry t =
  let open Result.Let_syntax in
  let%bind () =
    if can_retry t
    then Ok ()
    else Error (unavailable "The original REPL request is unavailable")
  in
  match t.state with
  | Idle | In_flight _ -> Error (unavailable "There is no retained REPL request to retry")
  | Pending call ->
    let%bind invoke =
      Call.retry call t.endpoint.client
      |> Result.of_option ~error:(unavailable "The original REPL request is unavailable")
    in
    run t call invoke
;;

let same_statement (a : Wire.Lookup.t) b =
  Wire.Wire_id.Instance.equal (Wire.Lookup.instance a) (Wire.Lookup.instance b)
  && Protocol.Idempotency_key.equal (Wire.Lookup.key a) (Wire.Lookup.key b)
;;

let same_lookup (a : Developer.Lookup.t) (b : Developer.Lookup.t) =
  Protocol.Id.Developer_run.equal a.run_id b.run_id
  && Protocol.Idempotency_key.equal a.key b.key
;;

let current_target ~equal ~requested ~current ~name =
  match requested, current with
  | Some target, Some active when equal target active -> Ok target
  | _ -> Error (stale ("There is no matching " ^ name ^ " to cancel"))
;;

let cancel_statement t ~(observed : Snapshot.t) =
  let open Result.Let_syntax in
  let%bind () = ensure_ready t in
  let%bind lookup =
    current_target
      ~equal:same_statement
      ~requested:observed.statement_target
      ~current:t.snapshot.statement_target
      ~name:"statement"
  in
  Client.cancel_submission t.endpoint.client lookup |> Result.map ~f:ignore
;;

let task_progress view =
  match Wire.Task_view.phase view with
  | Reserved -> 0
  | Waiting_permission -> 1
  | Execution_started -> 2
  | Terminal _ -> 3
;;

let accept_task t ~endpoint ~lookup view =
  if phys_equal endpoint t.endpoint && permitted t
  then (
    match active_task t with
    | Some active when same_lookup (Task.lookup active) lookup ->
      if
        Protocol.Developer_command_id.equal
          (Wire.Task_view.command_id (Task.view active))
          (Wire.Task_view.command_id view)
        && Chatml_source.Digest.equal
             (Wire.Task_view.capture_fingerprint (Task.view active))
             (Wire.Task_view.capture_fingerprint view)
      then (
        let advanced = task_progress view > task_progress (Task.view active) in
        if advanced || not (Task.observation_available active)
        then (
          let view = if advanced then view else Task.view active in
          let tasks =
            List.map t.snapshot.tasks ~f:(fun task ->
              if phys_equal task active
              then { task with Task.view; observation_available = true }
              else task)
          in
          publish t { t.snapshot with tasks }))
    | None | Some _ -> ())
;;

let cancel_task t ~(observed : Snapshot.t) =
  let open Result.Let_syntax in
  let%bind () = ensure_ready t in
  let%bind lookup =
    current_target
      ~equal:same_lookup
      ~requested:observed.task_target
      ~current:t.snapshot.task_target
      ~name:"Task"
  in
  let endpoint = t.endpoint in
  let%map view = Client.task_cancel_and_wait endpoint.client lookup in
  accept_task t ~endpoint ~lookup view;
  signal t.wake
;;

let inspect t entry ~statement_index ~selector =
  let open Result.Let_syntax in
  let%bind () = ensure_ready t in
  let%bind instance = live t in
  if not (Transcript.has_entry t.snapshot.transcript entry)
  then Error (stale "The statement's type receipt left the current transcript")
  else (
    let endpoint = t.endpoint in
    let limits = limits endpoint in
    let%bind request =
      Wire.Inspect.create
        ~limits
        ~current:(epoch_request instance ~key:(Transcript.Entry.key entry))
        ~statement_index
        ~selector
        ~max_bytes:(Int.min 1024 (Wire.Limits.max_output_bytes limits))
    in
    let%bind answer = Client.inspect_type endpoint.client request in
    let%bind active = live t in
    if
      permitted t && phys_equal t.endpoint endpoint && Instance.same_epoch active instance
    then Ok answer
    else Error (stale "The REPL changed while inspecting this statement"))
;;

let complete t ~instance ~path ~prefix =
  let open Result.Let_syntax in
  let%bind () = ensure_ready t in
  let%bind active = live t in
  let endpoint = t.endpoint in
  if not (Instance.equal active instance)
  then Error (stale "The REPL revision changed before completion")
  else (
    let wire_instance, epoch = coordinates active in
    let%bind request =
      Wire.Completion_request.create
        ~limits:(limits endpoint)
        ~instance:wire_instance
        ~epoch
        ~expected_revision:(Instance.revision active)
        ~path
        ~prefix
        ~limit:(Int.min 12 (Wire.Limits.max_page_items (limits endpoint)))
    in
    let%bind page = Client.complete endpoint.client request in
    let%bind latest = live t in
    if permitted t && phys_equal t.endpoint endpoint && Instance.equal latest instance
    then Ok page
    else Error (stale "The REPL revision changed while completing"))
;;

let notify t ~connection envelope =
  if not (phys_equal t.endpoint.connection connection && permitted t)
  then Ok ()
  else
    let open Result.Let_syntax in
    let%map hint = Client.change_of_notification t.endpoint.client envelope in
    match Option.map hint ~f:Wire.Change.key, active_task t with
    | Some (Task lookup), Some task when same_lookup (Task.lookup task) lookup ->
      signal t.wake
    | _ -> ()
;;

let events (endpoint : Endpoint.t) lookup =
  List.mem
    endpoint.initialization.enabled_features
    Wire.Features.events
    ~equal:String.equal
  && supports endpoint (Watch (Task lookup))
;;

let task_observation_unavailable t ~endpoint lookup =
  if phys_equal endpoint t.endpoint
  then (
    match active_task t with
    | Some active
      when same_lookup (Task.lookup active) lookup && Task.observation_available active ->
      let tasks =
        List.map t.snapshot.tasks ~f:(fun task ->
          if phys_equal task active
          then { task with Task.observation_available = false }
          else task)
      in
      publish t { t.snapshot with tasks }
    | None | Some _ -> ())
;;

let refresh_task t =
  if permitted t
  then (
    let endpoint = t.endpoint in
    let active = Option.map (active_task t) ~f:Task.lookup in
    (match t.watched_task with
     | Some lookup when not (Option.exists active ~f:(same_lookup lookup)) ->
       t.watched_task <- None;
       ignore (Client.unwatch endpoint.client (Task lookup) : (_, _) result)
     | None | Some _ -> ());
    Option.iter active ~f:(fun lookup ->
      let answer =
        if Option.is_none t.watched_task && events endpoint lookup
        then (
          t.watched_task <- Some lookup;
          Client.watch_and_observe_task endpoint.client lookup)
        else Client.task_observe endpoint.client lookup
      in
      match answer with
      | Ok (Some view) -> accept_task t ~endpoint ~lookup view
      | Ok None | Error _ -> task_observation_unavailable t ~endpoint lookup))
;;

let run_observer t ~clock =
  if t.observing then invalid_arg "REPL already has an observer";
  t.observing <- true;
  Exn.protect
    ~finally:(fun () -> t.observing <- false)
    ~f:(fun () ->
      while true do
        let wake = fst t.wake in
        refresh_task t;
        if permitted t && Option.is_some (active_task t)
        then
          Eio.Fiber.first
            (fun () -> Eio.Promise.await wake)
            (fun () -> Eio.Time.sleep clock 0.5)
        else if not (Option.is_some t.watched_task && permitted t)
        then Eio.Promise.await wake;
        t.wake <- Eio.Promise.create ()
      done)
;;
