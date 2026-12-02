open! Core

type t =
  { sleep : float -> unit
  ; now : unit -> Time_ns.t
  ; connection : Connection.t
  ; notification_lease : Connection.notification_lease option
  ; session_id : Agent_protocol.Id.Session.t
  ; mutex : Eio.Mutex.t
  ; on_update : (Projection.t -> unit) option
  ; on_error : (Agent_protocol.Error.t -> unit) option
  ; mutable attachment : Agent_protocol.Session.Attachment.t
  ; reclaim_token : string option
  ; mutable projection : Projection.t
  ; mutable last_error : Agent_protocol.Error.t option
  ; mutable closed : bool
  ; mutable release_hook : Eio.Switch.hook
  ; mutable detached : bool
  ; detach_key : Agent_protocol.Idempotency_key.t
  ; mutable detach_attempted : bool
  ; closed_signal : unit Eio.Promise.t
  ; closed_resolver : unit Eio.Promise.u
  }

let key () =
  Agent_protocol.Id.Transaction.create ()
  |> Agent_protocol.Id.Transaction.to_string
  |> Agent_protocol.Idempotency_key.of_string
;;

let interrupted message =
  Agent_protocol.Error.create Interrupted ~message ~retryable:true ()
;;

let initialize_with_features
      ?(max_inbound_event_bytes = 16 * 1024 * 1024)
      connection
      ~implementation_name
      ~implementation_version
      ~features
  =
  let open Result.Let_syntax in
  let%bind implementation =
    Agent_protocol.Initialize.Implementation.create
      ~name:implementation_name
      ~version:implementation_version
  in
  let%bind request =
    Agent_protocol.Initialize.Request.create
      ~implementation
      ~protocol_min:Agent_protocol.Version.current
      ~protocol_max:Agent_protocol.Version.current
      ~features
      ~event_encodings:[ Json ]
      ~max_inbound_event_bytes
      ()
  in
  match Connection.request_without_history connection (Protocol_initialize request) with
  | Ok (Protocol_initialize response) -> Ok response
  | Ok _ -> Error (Agent_protocol.Error.invalid_request "unexpected initialize result")
  | Error _ as failure -> failure
;;

let initialize
      ?(bounded_history = false)
      ?max_inbound_event_bytes
      connection
      ~implementation_name
      ~implementation_version
  =
  initialize_with_features
    ?max_inbound_event_bytes
    connection
    ~implementation_name
    ~implementation_version
    ~features:
      (Agent_protocol.Inference_query.Features.all
       @ [ Agent_protocol.Recovery_query.Features.windows
         ; Agent_protocol.Recovery_history_request.feature
         ; Agent_protocol.Recovery_text_range.feature
         ; Agent_protocol.Recovery_asset_read.feature
         ; Agent_protocol.Recovery_rollover_control.feature
         ; Agent_protocol.Recovery_followup.feature
         ; Agent_protocol.Recovery_note_share_control.feature
         ; Agent_protocol.Goal_query.Features.inspect
         ; Agent_protocol.Goal_control.Features.control
         ; Agent_protocol.Recurrence_query.Features.inspect
         ; Agent_protocol.Recurrence_control.Features.control
         ]
       @ List.filter_opt
           [ Option.some_if bounded_history Agent_protocol.History_budget.feature ])
;;

let history_unavailable () =
  Agent_protocol.Error.create
    Incompatible_protocol
    ~message:"bounded session history was not negotiated"
    ~retryable:false
    ()
;;

let check_history_negotiation connection =
  match Connection.initialization connection with
  | Some initialized
    when List.mem
           initialized.enabled_features
           Agent_protocol.History_budget.feature
           ~equal:String.equal -> Ok ()
  | Some _ | None -> Error (history_unavailable ())
;;

let initial_projection
      connection
      session_id
      replay
      previous_projection
      requested_history_budget
  =
  let open Result.Let_syntax in
  let%bind () =
    match requested_history_budget, replay with
    | Some _, Agent_protocol.Public.Result.Attach.Bounded_snapshot _ -> Ok ()
    | Some _, (Snapshot _ | Current | Events _) -> Error (history_unavailable ())
    | None, Bounded_snapshot _ ->
      Error
        (Agent_protocol.Error.invalid_request "unsolicited bounded attachment snapshot")
    | None, (Snapshot _ | Current | Events _) -> Ok ()
  in
  let%bind () =
    match previous_projection, replay with
    | _, (Agent_protocol.Public.Result.Attach.Snapshot _ | Bounded_snapshot _)
    | None, (Current | Events _) -> Ok ()
    | Some projection, (Current | Events _) ->
      let fields =
        Agent_protocol.Public.Snapshot.fields (Projection.snapshot projection)
      in
      if Agent_protocol.Id.Session.equal fields.session.id session_id
      then (
        match Projection.synchronization projection with
        | Current -> Ok ()
        | Snapshot_required failure -> Error failure)
      else
        Error
          (Agent_protocol.Error.invalid_request
             "previous projection belongs to another session")
  in
  match replay with
  | Agent_protocol.Public.Result.Attach.Snapshot snapshot ->
    Ok (Projection.install_snapshot snapshot)
  | Bounded_snapshot { snapshot; budget } ->
    (match requested_history_budget with
     | Some (requested : Agent_protocol.History_budget.t)
       when budget.max_bytes <= requested.max_bytes
            && budget.max_entries <= requested.max_entries ->
       Projection.install_bounded_snapshot budget snapshot
     | Some _ | None ->
       Error
         (Agent_protocol.Error.invalid_request
            "bounded snapshot exceeded the requested history budget"))
  | Current ->
    (match previous_projection with
     | Some projection -> Ok projection
     | None ->
       (match
          Connection.request connection (Session_get { session_id; history = None })
        with
        | Ok (Session_get snapshot) -> Ok (Projection.install_snapshot snapshot)
        | Ok _ ->
          Error (Agent_protocol.Error.invalid_request "unexpected session.get result")
        | Error _ as failure -> failure))
  | Events events ->
    (match previous_projection with
     | Some projection ->
       List.fold_result events ~init:projection ~f:Projection.apply_event
     | None ->
       Error
         (Agent_protocol.Error.create
            Snapshot_required
            ~message:"event replay requires the projection that produced its cursor"
            ~retryable:true
            ()))
;;

let notify t projection =
  Option.iter t.on_update ~f:(fun callback ->
    try callback projection with
    | _ -> ())
;;

let mark_closed t =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    if not t.closed
    then (
      t.closed <- true;
      Eio.Switch.remove_hook t.release_hook;
      t.release_hook <- Eio.Switch.null_hook;
      Option.iter t.notification_lease ~f:Connection.release_notifications;
      Eio.Promise.resolve t.closed_resolver ()))
;;

let install_projection t result =
  let accepted =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      if t.closed
      then false
      else (
        (match result with
         | Error failure ->
           t.last_error <- Some failure;
           t.projection <- Projection.mark_stale t.projection failure
         | Ok projection -> t.projection <- projection);
        true))
  in
  if accepted
  then (
    match result with
    | Error failure ->
      Exn.protect
        ~finally:(fun () -> mark_closed t)
        ~f:(fun () -> Option.iter t.on_error ~f:(fun callback -> callback failure))
    | Ok projection -> notify t projection)
;;

let apply_notification t = function
  | Agent_protocol.Envelope.Notification { method_ = "session.event"; params } ->
    (match Agent_protocol.Public.Durable.of_json params with
     | Error failure -> install_projection t (Error failure)
     | Ok event ->
       if Agent_protocol.Id.Session.compare event.session_id t.session_id = 0
       then
         Eio.Mutex.use_ro t.mutex (fun () -> Projection.apply_event t.projection event)
         |> install_projection t)
  | Notification { method_ = "session.live_event"; params } ->
    (match Agent_protocol.Event.Recoverable.of_json params with
     | Error failure -> install_projection t (Error failure)
     | Ok event ->
       if Agent_protocol.Id.Session.compare event.session_id t.session_id = 0
       then
         Eio.Mutex.use_ro t.mutex (fun () ->
           Projection.apply_live_event t.projection event)
         |> install_projection t)
  | Notification { method_ = "session.stream_error"; params } ->
    (match Agent_protocol.Stream_error.of_json params with
     | Error failure -> install_projection t (Error failure)
     | Ok failure ->
       if
         Agent_protocol.Id.Session.equal failure.session_id t.session_id
         && Agent_protocol.Id.Attachment.equal failure.attachment_id t.attachment.id
       then install_projection t (Error failure.error))
  | Notification _ | Request _ | Response _ -> ()
;;

let rec read_notifications t lease =
  if not (Eio.Mutex.use_ro t.mutex (fun () -> t.closed))
  then (
    match Connection.next_owned_notification lease with
    | Error failure -> install_projection t (Error failure)
    | Ok None ->
      install_projection t (Error (interrupted "session notification stream closed"))
    | Ok (Some envelope) ->
      apply_notification t envelope;
      read_notifications t lease)
;;

let renew_delay t lease =
  let now = t.now () in
  let expires =
    Agent_protocol.Timestamp.to_time_ns
      lease.Agent_protocol.Session.Owner_lease.expires_at
  in
  Float.max 0.1 (Time_ns.Span.to_sec (Time_ns.diff expires now) /. 2.)
;;

let rec renew_owner t lease =
  let closed =
    Eio.Fiber.first
      (fun () ->
         t.sleep (renew_delay t lease);
         false)
      (fun () ->
         Eio.Promise.await t.closed_signal;
         true)
  in
  if not closed
  then (
    match key () with
    | Error failure -> install_projection t (Error failure)
    | Ok idempotency_key ->
      let request =
        Agent_protocol.Session.Renew_owner_request.
          { session_id = t.session_id
          ; attachment_id = t.attachment.id
          ; lease_generation = lease.generation
          ; idempotency_key
          }
      in
      (match
         Connection.request_without_history t.connection (Session_renew_owner request)
       with
       | Ok (Session_renew_owner (lease, _)) ->
         Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
           t.attachment <- { t.attachment with owner_lease = Some lease });
         renew_owner t lease
       | Ok _ ->
         install_projection
           t
           (Error (Agent_protocol.Error.invalid_request "unexpected owner renewal result"))
       | Error failure -> install_projection t (Error failure)))
;;

let make_handle
      ~notification_lease
      ~sw
      ~clock
      ~connection
      ~session_id
      ~attachment
      ~reclaim_token
      ~replay
      ~latest_event_sequence
      ?previous_projection
      ?history_budget
      ?on_update
      ?on_error
      ()
  =
  Result.bind
    (initial_projection connection session_id replay previous_projection history_budget)
    ~f:(fun projection ->
      let fields =
        Agent_protocol.Public.Snapshot.fields (Projection.snapshot projection)
      in
      if
        (not (Agent_protocol.Id.Session.equal fields.session.id session_id))
        || not (Int64.equal fields.latest_event_sequence latest_event_sequence)
      then
        Error
          (Agent_protocol.Error.invalid_request "attachment projection anchor mismatch")
      else
        let open Result.Let_syntax in
        let%bind detach_key = key () in
        let closed_signal, closed_resolver = Eio.Promise.create () in
        let t =
          { sleep = Eio.Time.sleep clock
          ; now =
              (fun () ->
                Eio.Time.now clock |> Time_ns.Span.of_sec |> Time_ns.of_span_since_epoch)
          ; connection
          ; notification_lease
          ; session_id
          ; mutex = Eio.Mutex.create ()
          ; on_update
          ; on_error
          ; attachment
          ; reclaim_token
          ; projection
          ; last_error = None
          ; closed = false
          ; release_hook = Eio.Switch.null_hook
          ; detached = false
          ; detach_key
          ; detach_attempted = false
          ; closed_signal
          ; closed_resolver
          }
        in
        t.release_hook <- Eio.Switch.on_release_cancellable sw (fun () -> mark_closed t);
        Option.iter notification_lease ~f:(fun lease ->
          Eio.Fiber.fork ~sw (fun () -> read_notifications t lease));
        Option.iter attachment.owner_lease ~f:(fun lease ->
          Eio.Fiber.fork ~sw (fun () -> renew_owner t lease));
        Ok t)
;;

let attach_with_lease
      ~notification_lease
      ~sw
      ~clock
      ~connection
      ?initialized_as
      ~session_id
      ~mode
      ?(subscribe = true)
      ?after_sequence
      ?reclaim_token
      ?previous_projection
      ?history_budget
      ?on_update
      ?on_error
      ()
  =
  let open Result.Let_syntax in
  let%bind () =
    match history_budget with
    | None -> Ok ()
    | Some _ when subscribe -> check_history_negotiation connection
    | Some _ ->
      Error (Agent_protocol.Error.invalid_request "bounded history requires subscription")
  in
  let%bind idempotency_key = key () in
  let request =
    Agent_protocol.Session.Attach_request.
      { session_id
      ; requested_mode = mode
      ; subscribe
      ; after_sequence
      ; history_budget
      ; reclaim_token
      ; idempotency_key
      }
  in
  let%bind response = Connection.attach_session connection ?initialized_as request in
  make_handle
    ~notification_lease
    ~sw
    ~clock
    ~connection
    ~session_id
    ~attachment:response.attachment
    ~reclaim_token:response.reclaim_token
    ~replay:response.replay
    ~latest_event_sequence:response.latest_event_sequence
    ?previous_projection
    ?history_budget
    ?on_update
    ?on_error
    ()
;;

let create_with_lease
      ~notification_lease
      ~sw
      ~clock
      ~connection
      ~spec
      ~mode
      ~subscribe
      ?on_update
      ?on_error
      ()
  =
  let open Result.Let_syntax in
  let%bind idempotency_key = key () in
  let request =
    Agent_protocol.Session.Create_request.
      { spec; requested_mode = Some mode; subscribe; idempotency_key }
  in
  match Connection.request connection (Session_create request) with
  | Error _ as failure -> failure
  | Ok (Session_create { session; attachment = Some response; _ }) ->
    make_handle
      ~notification_lease
      ~sw
      ~clock
      ~connection
      ~session_id:session.id
      ~attachment:response.attachment
      ~reclaim_token:response.reclaim_token
      ~replay:response.replay
      ~latest_event_sequence:response.latest_event_sequence
      ?on_update
      ?on_error
      ()
  | Ok (Session_create { attachment = None; _ }) ->
    Error (Agent_protocol.Error.invalid_request "session.create omitted its attachment")
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected session.create result")
;;

let with_notification_lease connection f =
  Result.bind (Connection.claim_notifications connection) ~f:(fun notification_lease ->
    let retained = ref false in
    Exn.protect
      ~finally:(fun () ->
        if not !retained then Connection.release_notifications notification_lease)
      ~f:(fun () ->
        let result = f notification_lease in
        retained := Result.is_ok result;
        result))
;;

let attach
      ~sw
      ~clock
      ~connection
      ?initialized_as
      ~session_id
      ~mode
      ?(subscribe = true)
      ?after_sequence
      ?reclaim_token
      ?previous_projection
      ?history_budget
      ?on_update
      ?on_error
      ()
  =
  let attach notification_lease =
    attach_with_lease
      ~notification_lease
      ~sw
      ~clock
      ~connection
      ?initialized_as
      ~session_id
      ~mode
      ~subscribe
      ?after_sequence
      ?reclaim_token
      ?previous_projection
      ?history_budget
      ?on_update
      ?on_error
      ()
  in
  if subscribe
  then with_notification_lease connection (fun lease -> attach (Some lease))
  else attach None
;;

let create ~sw ~clock ~connection ~spec ~mode ?(subscribe = true) ?on_update ?on_error () =
  let create notification_lease =
    create_with_lease
      ~notification_lease
      ~sw
      ~clock
      ~connection
      ~spec
      ~mode
      ~subscribe
      ?on_update
      ?on_error
      ()
  in
  if subscribe
  then with_notification_lease connection (fun lease -> create (Some lease))
  else create None
;;

let seed connection request =
  match Connection.request_without_history connection (Session_seed request) with
  | Error failure -> Error failure
  | Ok (Session_seed result) -> Ok result
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected session.seed response")
;;

let session_id t = t.session_id
let attachment t = Eio.Mutex.use_ro t.mutex (fun () -> t.attachment)
let reclaim_token t = t.reclaim_token
let projection t = Eio.Mutex.use_ro t.mutex (fun () -> t.projection)

type history_page =
  { window : Agent_protocol.Public.History.Window.t
  ; generation : int
  ; revision : int64
  ; latest_event_sequence : int64
  ; basis : Projection.history_basis
  }

type history_page_status =
  | Current
  | Awaiting_projection
  | Stale

let history_page_status page ~projection =
  let open Agent_protocol in
  let fields = Public.Snapshot.fields (Projection.snapshot projection) in
  match Projection.synchronization projection with
  | Snapshot_required _ -> Stale
  | Current ->
    if
      (not (Projection.same_history_basis projection page.basis))
      || not (Int.equal page.generation fields.session.generation)
    then
      Stale
      (* Commits without a durable event can advance the revision at the
       same sequence. Only a newer sequence has notifications to await. *)
    else if Int64.(page.latest_event_sequence > fields.latest_event_sequence)
    then Awaiting_projection
    else Current
;;

let expired_history_read () =
  Agent_protocol.Error.create
    Cursor_expired
    ~message:"history changed while reading this page"
    ~retryable:true
    ()
;;

let history_page t ~position =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let%bind budget, attachment, basis, floor_revision, floor_sequence =
    Eio.Mutex.use_ro t.mutex (fun () ->
      if t.closed
      then Error (interrupted "session attachment is unavailable")
      else (
        match
          Projection.synchronization t.projection, Projection.history_budget t.projection
        with
        | Current, Some budget ->
          let fields = P.Public.Snapshot.fields (Projection.snapshot t.projection) in
          Ok
            ( budget
            , t.attachment
            , Projection.history_basis t.projection
            , fields.revision
            , fields.latest_event_sequence )
        | Current, None -> Error (history_unavailable ())
        | Snapshot_required failure, _ -> Error failure))
  in
  let history =
    P.History.Window_request.subscribed ~attachment_id:attachment.id ~budget ~position
  in
  let%bind result =
    Connection.request
      t.connection
      (Session_get { session_id = t.session_id; history = Some history })
  in
  match result with
  | Session_get snapshot ->
    let%bind () = P.Bounded_history.validate_snapshot budget snapshot in
    let fields = P.Public.Snapshot.fields snapshot in
    if not (P.Id.Session.equal fields.session.id t.session_id)
    then Error (P.Error.invalid_request "bounded history page belongs to another session")
    else if
      Int64.(
        fields.revision < floor_revision || fields.latest_event_sequence < floor_sequence)
    then Error (expired_history_read ())
    else
      Eio.Mutex.use_ro t.mutex (fun () ->
        if t.closed
        then Error (interrupted "session attachment closed during history read")
        else (
          let page =
            { window = fields.canonical_history
            ; generation = fields.session.generation
            ; revision = fields.revision
            ; latest_event_sequence = fields.latest_event_sequence
            ; basis
            }
          in
          match history_page_status page ~projection:t.projection with
          | Current | Awaiting_projection -> Ok page
          | Stale -> Error (expired_history_read ())))
  | _ -> Error (P.Error.invalid_request "unexpected bounded history page result")
;;

let last_error t = Eio.Mutex.use_ro t.mutex (fun () -> t.last_error)
let await_closed t = Eio.Promise.await t.closed_signal
let is_closed t = Eio.Mutex.use_ro t.mutex (fun () -> t.closed)

let mutation_command t ?guard make extract =
  let open Result.Let_syntax in
  let%bind idempotency_key = key () in
  let command = make idempotency_key in
  let response =
    match guard with
    | None -> Connection.request_without_history t.connection command
    | Some guard -> Connection.request_selected_control t.connection ~guard command
  in
  match response with
  | Ok result -> extract result
  | Error _ as failure -> failure
;;

let start t ~queue_if_limited =
  mutation_command
    t
    (fun idempotency_key ->
       Session_start
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; queue_if_limited
         ; idempotency_key
         })
    (function
      | Session_start result -> Ok result.session
      | _ ->
        Error (Agent_protocol.Error.invalid_request "unexpected session.start result"))
;;

let stop t ~mode =
  mutation_command
    t
    (fun idempotency_key ->
       Session_stop
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; mode
         ; idempotency_key
         })
    (function
      | Session_stop result -> Ok result.session
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected session.stop result"))
;;

let send_message t ?(timing = Agent_protocol.Pending_input.Timing.Safe_boundary) content =
  mutation_command
    t
    (fun idempotency_key ->
       Session_send_message
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; content
         ; timing
         ; idempotency_key
         })
    (function
      | Session_send_message result -> Ok result
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected send result"))
;;

let pending_inputs t page =
  let open Result.Let_syntax in
  let%bind request =
    Agent_protocol.Pending_query.Request.create ~session_id:t.session_id ~page
  in
  match
    Connection.request_without_history t.connection (Session_pending_inputs request)
  with
  | Ok (Session_pending_inputs view) -> Ok view
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected pending inputs result")
  | Error _ as failure -> failure
;;

let pending_input t history_id =
  match
    Connection.request_without_history
      t.connection
      (Session_pending_input { session_id = t.session_id; history_id })
  with
  | Ok (Session_pending_input outcome) -> Ok outcome
  | Ok _ -> Error (Agent_protocol.Error.invalid_request "unexpected pending input result")
  | Error _ as failure -> failure
;;

let pending_target
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  =
  let open Result.Let_syntax in
  let%bind idempotency_key = key () in
  Agent_protocol.Pending_control.Cancel_request.create
    ~session_id:t.session_id
    ~attachment_id:(attachment t).id
    ~expected_generation
    ~expected_pending_revision
    ~history_id
    ~expected_content_revision
    ~idempotency_key
;;

let cancel_pending_input
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  =
  let open Result.Let_syntax in
  let%bind target =
    pending_target
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  in
  match
    Connection.request_without_history t.connection (Session_cancel_pending_input target)
  with
  | Ok (Session_cancel_pending_input result) -> Ok result
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected pending cancellation result")
  | Error _ as failure -> failure
;;

let replace_pending_input
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
      ~text
  =
  let open Result.Let_syntax in
  let%bind target =
    pending_target
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  in
  let%bind request =
    Agent_protocol.Pending_control.Replace_request.create ~target ~text
  in
  match
    Connection.request_without_history
      t.connection
      (Session_replace_pending_input request)
  with
  | Ok (Session_replace_pending_input result) -> Ok result
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected pending replacement result")
  | Error _ as failure -> failure
;;

let start_run t ~generation ~expected_revision ~mode ~input =
  let open Result.Let_syntax in
  let%bind key = key () in
  let%bind request =
    Agent_protocol.Run_start.create
      ~session_id:t.session_id
      ~attachment_id:(attachment t).id
      ~generation
      ~expected_revision
      ~mode
      ~input
      ~key
  in
  match Connection.request_without_history t.connection (Session_run_start request) with
  | Ok (Session_run_start receipt) -> Ok receipt
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected session.run.start result")
  | Error _ as failure -> failure
;;

let edit_history t ~expected_generation ~expected_revision edit =
  mutation_command
    t
    (fun idempotency_key ->
       Session_edit_history
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_generation
         ; expected_revision
         ; edit
         ; idempotency_key
         })
    (function
      | Session_edit_history result -> Ok result
      | _ ->
        Error
          (Agent_protocol.Error.invalid_request "unexpected session.edit_history result"))
;;

let continue_history_with_guard t ~guard ~expected_generation ~expected_revision =
  mutation_command
    t
    ?guard
    (fun idempotency_key ->
       Session_continue_history
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_generation
         ; expected_revision
         ; idempotency_key
         })
    (function
      | Session_continue_history result -> Ok result
      | _ ->
        Error
          (Agent_protocol.Error.invalid_request
             "unexpected session.continue_history result"))
;;

let delete_history t ~expected_revision history_id =
  mutation_command
    t
    (fun idempotency_key ->
       Session_delete_history
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_revision
         ; history_id
         ; idempotency_key
         })
    (function
      | Session_delete_history result -> Ok result.session
      | _ ->
        Error (Agent_protocol.Error.invalid_request "unexpected history deletion result"))
;;

let compact_with_guard t ~guard ~expected_revision =
  mutation_command
    t
    ?guard
    (fun idempotency_key ->
       Session_compact
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_revision
         ; idempotency_key
         })
    (function
      | Session_compact result -> Ok result.session
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected compact result"))
;;

let cancel_operation_with_guard t ~guard operation_id =
  mutation_command
    t
    ?guard
    (fun idempotency_key ->
       Session_cancel_operation
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; operation_id
         ; idempotency_key
         })
    (function
      | Session_cancel_operation result -> Ok result.session
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected cancel result"))
;;

let continue_history t ~expected_generation ~expected_revision =
  continue_history_with_guard t ~guard:None ~expected_generation ~expected_revision
;;

let compact t ~expected_revision = compact_with_guard t ~guard:None ~expected_revision

let cancel_operation t operation_id =
  cancel_operation_with_guard t ~guard:None operation_id
;;

module Selected_control = struct
  module Request = struct
    type t =
      | Continue of
          { generation : int
          ; revision : int64
          }
      | Cancel of Agent_protocol.Id.Operation.t
      | Compact of { revision : int64 }
    [@@deriving equal]
  end

  module Outcome = struct
    type t =
      | Continued of Agent_protocol.Method_result.History_continue.t
      | Cancellation_requested of Agent_protocol.Session.t
      | Compacted of Agent_protocol.Session.t
  end

  let execute t ~guard ~attachment_id request =
    if not (Agent_protocol.Id.Attachment.equal (attachment t).id attachment_id)
    then
      Error
        (Agent_protocol.Error.invalid_request
           "session command requires the selected attachment")
    else (
      let guard = Some guard in
      let open Result.Let_syntax in
      match (request : Request.t) with
      | Continue { generation; revision } ->
        let%map receipt =
          continue_history_with_guard
            t
            ~guard
            ~expected_generation:generation
            ~expected_revision:revision
        in
        Outcome.Continued receipt
      | Cancel operation ->
        let%map session = cancel_operation_with_guard t ~guard operation in
        Outcome.Cancellation_requested session
      | Compact { revision } ->
        let%map session =
          compact_with_guard t ~guard ~expected_revision:(Some revision)
        in
        Outcome.Compacted session)
  ;;
end

let respond_permission t ~permission_id ~permission_generation ~choice ~reason =
  mutation_command
    t
    (fun idempotency_key ->
       Permission_respond
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; permission_id
         ; permission_generation
         ; choice
         ; reason
         ; idempotency_key
         })
    (function
      | Permission_respond result -> Ok result.permission
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected permission result"))
;;

let revoke_grant t ~grant_id ~reason =
  mutation_command
    t
    (fun idempotency_key ->
       Grant_revoke
         { grant_id
         ; session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; reason
         ; idempotency_key
         })
    (function
      | Grant_revoke result -> Ok result.grant
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected grant result"))
;;

let read_audit (t : t) ~limit =
  let open Result.Let_syntax in
  let%bind page = Agent_protocol.Page.Request.create ~limit () in
  let request =
    Agent_protocol.Audit.Read_request.
      { page
      ; session_id = Some t.session_id
      ; principal_id = None
      ; minimum_level = None
      ; name_prefix = None
      }
  in
  match Connection.request_without_history t.connection (Audit_read request) with
  | Ok (Audit_read page) -> Ok page
  | Ok _ -> Error (Agent_protocol.Error.invalid_request "unexpected audit result")
  | Error _ as failure -> failure
;;

let reset
      t
      ~expected_revision
      ~keep_history
      ~keep_tasks
      ~keep_cache
      ~keep_workspace
      ~keep_grants
      ~keep_labels
  =
  mutation_command
    t
    (fun idempotency_key ->
       Session_reset
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_revision
         ; keep_history
         ; keep_tasks
         ; keep_cache
         ; keep_workspace
         ; keep_grants
         ; keep_labels
         ; idempotency_key
         })
    (function
      | Session_reset result -> Ok result.session
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected reset result"))
;;

let rebuild t ~expected_revision ~prompt_choice =
  mutation_command
    t
    (fun idempotency_key ->
       Session_rebuild
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_revision
         ; prompt_choice
         ; idempotency_key
         })
    (function
      | Session_rebuild result -> Ok result.session
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected rebuild result"))
;;

let export t ~format ~revision =
  match
    Connection.request_without_history
      t.connection
      (Session_export
         { session_id = t.session_id
         ; attachment_id = Some t.attachment.id
         ; format
         ; revision
         ; history = None
         })
  with
  | Ok (Session_export result) -> Ok result
  | Ok _ -> Error (Agent_protocol.Error.invalid_request "unexpected export result")
  | Error _ as failure -> failure
;;

let download_blob t ~blob ~output =
  Blob_download.download
    ~connection:t.connection
    ~session_id:t.session_id
    ~attachment_id:(Some t.attachment.id)
    ~blob
    ~output
;;

let delete t ~expected_revision ~policy ~confirmation =
  mutation_command
    t
    (fun idempotency_key ->
       Session_delete
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_revision
         ; policy
         ; confirmation
         ; idempotency_key
         })
    (function
      | Session_delete result -> Ok result
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected delete result"))
;;

let detach t =
  Result.bind
    (Connection.request_without_history
       t.connection
       (Session_detach
          { session_id = t.session_id
          ; attachment_id = t.attachment.id
          ; idempotency_key = t.detach_key
          }))
    ~f:(function
      | Session_detach _ ->
        Eio.Mutex.use_rw ~protect:true t.mutex (fun () -> t.detached <- true);
        mark_closed t;
        Ok ()
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected detach result"))
;;

let close t =
  let attempt =
    Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
      if t.detached || t.detach_attempted
      then false
      else (
        t.detach_attempted <- true;
        true))
  in
  Exn.protect
    ~finally:(fun () -> mark_closed t)
    ~f:(fun () ->
      if attempt then ignore (detach t : (unit, Agent_protocol.Error.t) result))
;;

let update_organization t ~host_id ~expected_metadata_revision ~patch =
  mutation_command
    t
    (fun idempotency_key ->
       Session_update_organization
         { host_id
         ; session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_metadata_revision
         ; patch
         ; idempotency_key
         })
    (function
      | Session_update_organization result -> Ok result.session
      | _ ->
        Error
          (Agent_protocol.Error.invalid_request
             "unexpected session.update_organization result"))
;;

let update_metadata t ~expected_metadata_revision ~patch =
  mutation_command
    t
    (fun idempotency_key ->
       Session_update_metadata
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_metadata_revision
         ; patch
         ; idempotency_key
         })
    (function
      | Session_update_metadata result -> Ok result.session
      | _ ->
        Error
          (Agent_protocol.Error.invalid_request
             "unexpected session.update_metadata result"))
;;

let configuration t =
  let open Result.Let_syntax in
  let%bind result =
    Connection.request_without_history
      t.connection
      (Session_configuration_get { session_id = t.session_id })
  in
  match result with
  | Session_configuration_get view -> Ok view
  | _ -> Error (Agent_protocol.Error.invalid_request "unexpected configuration result")
;;

let instructions t =
  Instruction_controls.create
    ~connection:t.connection
    ~session_id:t.session_id
    ~attachment:(fun () -> (attachment t).id)
;;

let goals t =
  let module P = Agent_protocol in
  match Connection.initialization t.connection with
  | None ->
    Error (P.Error.invalid_request "Goal controls require an initialized connection")
  | Some initialized ->
    let session =
      P.Session_ref.create ~server_id:initialized.server_id ~session_id:t.session_id
    in
    Ok
      (Goal_controls.create
         t.connection
         ~session
         ~attachment:(fun () -> (attachment t).id)
         ())
;;

let recurrences t =
  let module P = Agent_protocol in
  match Connection.initialization t.connection with
  | None ->
    Error
      (P.Error.invalid_request "recurrence controls require an initialized connection")
  | Some initialized ->
    let session =
      P.Session_ref.create ~server_id:initialized.server_id ~session_id:t.session_id
    in
    Ok
      (Recurrence_controls.create
         t.connection
         ~session
         ~attachment:(fun () -> (attachment t).id)
         ())
;;

let update_configuration t ~expected_generation ~expected_revision patch =
  mutation_command
    t
    (fun idempotency_key ->
       Session_configuration_update
         { session_id = t.session_id
         ; attachment_id = t.attachment.id
         ; expected_generation
         ; expected_revision
         ; patch
         ; idempotency_key
         })
    (function
      | Session_configuration_update view -> Ok view
      | _ ->
        Error
          (Agent_protocol.Error.invalid_request "unexpected configuration update result"))
;;
