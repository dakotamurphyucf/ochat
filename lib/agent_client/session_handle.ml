open! Core

type t =
  { sleep : float -> unit
  ; now : unit -> Time_ns.t
  ; connection : Connection.t
  ; initialized_as : Agent_protocol.Initialize.Response.t option
  ; notification_lease : Connection.notification_lease option
  ; session_id : Agent_protocol.Id.Session.t
  ; mutex : Eio.Mutex.t
  ; on_update : (Projection.t -> unit) option
  ; on_error : (Agent_protocol.Error.t -> unit) option
  ; mutable attachment : Agent_protocol.Session.Attachment.t
  ; reclaim_token : string option
  ; mutable projection : Projection.t
  ; selected_generation : int option Atomic.t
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
      ?(observed_attachment = false)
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
       @ [ Agent_protocol.Session_configuration_options.feature
         ; Agent_protocol.Session.Upgrade_prompt_request.current_catalog_feature
         ; Agent_protocol.Recovery_query.Features.windows
         ; Agent_protocol.Recovery_history_request.feature
         ; Agent_protocol.Recovery_text_range.feature
         ; Agent_protocol.Recovery_asset_read.feature
         ; Agent_protocol.Recovery_rollover_control.feature
         ; Agent_protocol.Recovery_rollover_control.checkpoint_feature
         ; Agent_protocol.Recovery_context_facts.feature
         ; Agent_protocol.Recovery_followup.feature
         ; Agent_protocol.Recovery_note_read.feature
         ; Agent_protocol.Recovery_note_shared_read.feature
         ; Agent_protocol.Recovery_note_share_control.feature
         ; Agent_protocol.Recovery_note_delivery_control.feature
         ; Agent_protocol.Run_wake.Operator_input.feature
         ; Agent_protocol.Fresh_run.feature
         ; Agent_protocol.Goal_query.Features.inspect
         ; Agent_protocol.Goal_control.Features.control
         ; Agent_protocol.Goal_operator_input.feature
         ; Agent_protocol.Recurrence_query.Features.inspect
         ; Agent_protocol.Recurrence_control.Features.control
         ; Agent_protocol.Recurrence_control.Features.acknowledgement
         ]
       @ List.filter_opt
           [ Option.some_if bounded_history Agent_protocol.History_budget.feature
           ; Option.some_if
               observed_attachment
               Agent_protocol.Session_lifecycle.Observed_attach.feature
           ])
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
      Atomic.set t.selected_generation None;
      Eio.Switch.remove_hook t.release_hook;
      t.release_hook <- Eio.Switch.null_hook;
      Option.iter t.notification_lease ~f:Connection.release_notifications;
      Eio.Promise.resolve t.closed_resolver ()))
;;

let current_generation projection =
  match Projection.synchronization projection with
  | Snapshot_required _ -> None
  | Current ->
    Some
      (Agent_protocol.Public.Snapshot.fields (Projection.snapshot projection)).session
        .generation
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
        Atomic.set t.selected_generation (current_generation t.projection);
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
      ~initialized_as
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
          ; initialized_as
          ; notification_lease
          ; session_id
          ; mutex = Eio.Mutex.create ()
          ; on_update
          ; on_error
          ; attachment
          ; reclaim_token
          ; projection
          ; selected_generation = Atomic.make (current_generation projection)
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
  let%bind response, initialized_as =
    Connection.attach_session_with_identity connection ?initialized_as request
  in
  make_handle
    ~notification_lease
    ~sw
    ~clock
    ~connection
    ~initialized_as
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
  match Connection.create_session_with_identity connection request with
  | Error _ as failure -> failure
  | Ok ({ session; attachment = Some response; _ }, initialized_as) ->
    make_handle
      ~notification_lease
      ~sw
      ~clock
      ~connection
      ~initialized_as
      ~session_id:session.id
      ~attachment:response.attachment
      ~reclaim_token:response.reclaim_token
      ~replay:response.replay
      ~latest_event_sequence:response.latest_event_sequence
      ?on_update
      ?on_error
      ()
  | Ok ({ attachment = None; _ }, _) ->
    Error (Agent_protocol.Error.invalid_request "session.create omitted its attachment")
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

let attach_observed
      ~sw
      ~clock
      ~connection
      ~(initialized_as : Agent_protocol.Initialize.Response.t)
      ~(request : Agent_protocol.Session_lifecycle.Observed_attach.t)
      ?on_update
      ?on_error
      ()
  =
  let module P = Agent_protocol in
  let open Result.Let_syntax in
  let session_id =
    P.Session_ref.session_id (P.Session_lifecycle.Observed_attach.reference request)
  in
  with_notification_lease connection (fun notification_lease ->
    let%bind response =
      Connection.attach_observed_session connection ~initialized_as request
    in
    make_handle
      ~notification_lease:(Some notification_lease)
      ~sw
      ~clock
      ~connection
      ~initialized_as:(Some initialized_as)
      ~session_id
      ~attachment:response.attachment
      ~reclaim_token:None
      ~replay:response.replay
      ~latest_event_sequence:response.latest_event_sequence
      ~history_budget:request.history_budget
      ?on_update
      ?on_error
      ())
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

module Command_observation = struct
  type t =
    { initialized_as : Agent_protocol.Initialize.Response.t
    ; attachment : Agent_protocol.Session.Attachment.t
    }
end

let command_observation t =
  if Eio.Mutex.try_lock t.mutex
  then
    Exn.protect
      ~finally:(fun () -> Eio.Mutex.unlock t.mutex)
      ~f:(fun () ->
        if t.closed || t.detached
        then None
        else
          Option.bind t.initialized_as ~f:(fun initialized_as ->
            Option.some_if
              (Option.exists
                 (Connection.initialization t.connection)
                 ~f:(phys_equal initialized_as))
              { Command_observation.initialized_as; attachment = t.attachment }))
  else None
;;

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

type request_on =
  Agent_protocol.Command.t
  -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

let request t = Connection.request_without_history t.connection

let key_for = function
  | Some key -> Ok key
  | None -> key ()
;;

let mutation_command t ?guard ?request_on ?idempotency_key make extract =
  let open Result.Let_syntax in
  let%bind idempotency_key = key_for idempotency_key in
  let command = make idempotency_key in
  let response =
    match request_on, guard with
    | Some request_on, _ -> request_on command
    | None, None -> request t command
    | None, Some guard -> Connection.request_selected_control t.connection ~guard command
  in
  match response with
  | Ok result -> extract result
  | Error _ as failure -> failure
;;

let start_on t ~request_on ?idempotency_key ~queue_if_limited () =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let start t ~queue_if_limited = start_on t ~request_on:(request t) ~queue_if_limited ()

let stop_on t ~request_on ?idempotency_key ~mode () =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let stop t ~mode = stop_on t ~request_on:(request t) ~mode ()

let send_message_on
      ?idempotency_key
      t
      ~request_on
      ?(timing = Agent_protocol.Pending_input.Timing.Safe_boundary)
      content
  =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let send_message t = send_message_on t ~request_on:(request t)

let pending_inputs_on t ~(request_on : request_on) page =
  let open Result.Let_syntax in
  let%bind request =
    Agent_protocol.Pending_query.Request.create ~session_id:t.session_id ~page
  in
  match request_on (Session_pending_inputs request) with
  | Ok (Session_pending_inputs view) -> Ok view
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected pending inputs result")
  | Error _ as failure -> failure
;;

let pending_inputs t = pending_inputs_on t ~request_on:(request t)

let pending_input_on t ~(request_on : request_on) history_id =
  match request_on (Session_pending_input { session_id = t.session_id; history_id }) with
  | Ok (Session_pending_input outcome) -> Ok outcome
  | Ok _ -> Error (Agent_protocol.Error.invalid_request "unexpected pending input result")
  | Error _ as failure -> failure
;;

let pending_input t = pending_input_on t ~request_on:(request t)

let pending_target
      ?idempotency_key
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  =
  let open Result.Let_syntax in
  let%bind idempotency_key = key_for idempotency_key in
  Agent_protocol.Pending_control.Cancel_request.create
    ~session_id:t.session_id
    ~attachment_id:(attachment t).id
    ~expected_generation
    ~expected_pending_revision
    ~history_id
    ~expected_content_revision
    ~idempotency_key
;;

let cancel_pending_input_on
      ?idempotency_key
      t
      ~(request_on : request_on)
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  =
  let open Result.Let_syntax in
  let%bind target =
    pending_target
      ?idempotency_key
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  in
  match request_on (Session_cancel_pending_input target) with
  | Ok (Session_cancel_pending_input result) -> Ok result
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected pending cancellation result")
  | Error _ as failure -> failure
;;

let cancel_pending_input t = cancel_pending_input_on t ~request_on:(request t)

let replace_pending_input_on
      ?idempotency_key
      t
      ~(request_on : request_on)
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
      ~text
  =
  let open Result.Let_syntax in
  let%bind target =
    pending_target
      ?idempotency_key
      t
      ~expected_generation
      ~expected_pending_revision
      ~history_id
      ~expected_content_revision
  in
  let%bind request =
    Agent_protocol.Pending_control.Replace_request.create ~target ~text
  in
  match request_on (Session_replace_pending_input request) with
  | Ok (Session_replace_pending_input result) -> Ok result
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected pending replacement result")
  | Error _ as failure -> failure
;;

let replace_pending_input t = replace_pending_input_on t ~request_on:(request t)

let start_run_on
      ?idempotency_key
      t
      ~(request_on : request_on)
      ~generation
      ~expected_revision
      ~mode
      ~input
  =
  let open Result.Let_syntax in
  let%bind key = key_for idempotency_key in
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
  match request_on (Session_run_start request) with
  | Ok (Session_run_start receipt) -> Ok receipt
  | Ok _ ->
    Error (Agent_protocol.Error.invalid_request "unexpected session.run.start result")
  | Error _ as failure -> failure
;;

let start_run t = start_run_on t ~request_on:(request t)

let edit_history_on
      ?idempotency_key
      t
      ~request_on
      ~expected_generation
      ~expected_revision
      edit
  =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let edit_history t = edit_history_on t ~request_on:(request t)

let continue_history_with_guard
      ?request_on
      ?idempotency_key
      t
      ~guard
      ~expected_generation
      ~expected_revision
  =
  mutation_command
    t
    ?guard
    ?request_on
    ?idempotency_key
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

let cancel_operation_with_guard t ?request_on ?idempotency_key ~guard operation_id =
  mutation_command
    t
    ?guard
    ?request_on
    ?idempotency_key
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

let respond_permission_on
      ?idempotency_key
      t
      ~request_on
      ~permission_id
      ~permission_generation
      ~choice
      ~reason
  =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let respond_permission t = respond_permission_on t ~request_on:(request t)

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

let delete_on t ~request_on ~expected_revision ~policy ~confirmation =
  mutation_command
    t
    ~request_on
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

let delete t = delete_on t ~request_on:(request t)

let detach_on t ~request_on =
  Result.bind
    (request_on
       (Agent_protocol.Command.Session_detach
          { session_id = t.session_id
          ; attachment_id = t.attachment.id
          ; idempotency_key = t.detach_key
          }))
    ~f:(function
      | Agent_protocol.Method_result.Session_detach _ ->
        Eio.Mutex.use_rw ~protect:true t.mutex (fun () -> t.detached <- true);
        mark_closed t;
        Ok ()
      | _ -> Error (Agent_protocol.Error.invalid_request "unexpected detach result"))
;;

let detach t = detach_on t ~request_on:(Connection.request_without_history t.connection)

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

let update_organization_on
      ?idempotency_key
      t
      ~request_on
      ~host_id
      ~expected_metadata_revision
      ~patch
  =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let update_organization t = update_organization_on t ~request_on:(request t)

let update_metadata_on ?idempotency_key t ~request_on ~expected_metadata_revision ~patch =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let update_metadata t = update_metadata_on t ~request_on:(request t)

let configuration_on t ~(request_on : request_on) =
  let open Result.Let_syntax in
  let%bind result =
    request_on (Session_configuration_get { session_id = t.session_id })
  in
  match result with
  | Session_configuration_get view -> Ok view
  | _ -> Error (Agent_protocol.Error.invalid_request "unexpected configuration result")
;;

let configuration t = configuration_on t ~request_on:(request t)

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

let fresh_runs t =
  let module P = Agent_protocol in
  match Connection.initialization t.connection with
  | None -> Error (P.Error.invalid_request "fresh Runs require an initialized connection")
  | Some initialized ->
    let session =
      P.Session_ref.create ~server_id:initialized.server_id ~session_id:t.session_id
    in
    Ok (Fresh_runs.create t.connection ~session ~attachment:(fun () -> (attachment t).id))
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

let update_configuration_on
      ?idempotency_key
      t
      ~request_on
      ~expected_generation
      ~expected_revision
      patch
  =
  mutation_command
    t
    ~request_on
    ?idempotency_key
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

let update_configuration t = update_configuration_on t ~request_on:(request t)

module Selected = struct
  include Selected_session_request
  module Lane = Connection.Selected_session

  type handle = t

  type t =
    { handle : handle
    ; lane : Lane.t
    ; reference : P.Session_ref.t
    ; attachment_id : P.Id.Attachment.t
    ; generation : int
    }

  let create handle ~still_selected =
    let unavailable () =
      Error
        (P.Error.create
           Interrupted
           ~message:"a current initialized session attachment is required"
           ~retryable:false
           ())
    in
    match handle.initialized_as, Atomic.get handle.selected_generation with
    | Some initialized_as, Some generation ->
      let { P.Session.Attachment.id = attachment_id; mode; _ } = attachment handle in
      let reference =
        P.Session_ref.create
          ~server_id:initialized_as.server_id
          ~session_id:handle.session_id
      in
      let still_selected () =
        Option.equal Int.equal (Atomic.get handle.selected_generation) (Some generation)
        && still_selected ()
      in
      let guard = Connection.Selection_guard.create ~initialized_as ~still_selected in
      let lane =
        Lane.create handle.connection ~guard ~mode ~session:reference ~attachment_id
      in
      let%map.Result () = Lane.require lane (Lane.read ()) in
      { handle; lane; reference; attachment_id; generation }
    | Some _, None | None, _ -> unavailable ()
  ;;

  let with_dispatch_verification t ~verify =
    { t with lane = Lane.with_dispatch_verification t.lane ~verify }
  ;;

  let reference t = t.reference
  let generation t = t.generation
  let attachment_id t = t.attachment_id
  let is_current t = Lane.is_current t.lane
  let pending_commands t = Lane.pending_commands t.lane
  let detach t = detach_on t.handle ~request_on:(Lane.request t.lane)

  let delete t ~expected_revision ~policy =
    delete_on
      t.handle
      ~request_on:(Lane.request t.lane)
      ~expected_revision
      ~policy
      ~confirmation:
        (Agent_protocol.Id.Session.to_string
           (Agent_protocol.Session_ref.session_id t.reference))
  ;;

  let archive t ~expected_revision = delete t ~expected_revision ~policy:Archive
  let can_read t = Lane.require t.lane (Lane.read ())
  let can_review_prompt_upgrade t = Lane.require t.lane Lane.prompt_catalog

  let prompt_upgrade_target t prompt_id =
    let open Result.Let_syntax in
    let%bind response = Lane.request t.lane (Prompt_get { prompt_id }) in
    match response with
    | Prompt_get prompt when P.Id.Prompt_definition.equal prompt.id prompt_id -> Ok prompt
    | _ -> Error (P.Error.invalid_request "unexpected prompt upgrade catalog result")
  ;;

  let can_inspect_full_history t =
    Result.is_ok (can_read t)
    && P.Principal.has_scope (Lane.admitted_as t.lane).principal View_security_state
  ;;

  let can_write (type a) t (command : a write) =
    let open Result.Let_syntax in
    let%bind () =
      match command with
      | (Stop_gracefully { generation } | Cancel_operation { generation; _ })
        when not (Int.equal generation t.generation) ->
        Error
          (P.Error.create
             Conflict
             ~message:"the selected operation belongs to a different generation"
             ~retryable:true
             ())
      | Upgrade_prompt { generation; _ } when not (Int.equal generation t.generation) ->
        Error
          (P.Error.invalid_request "the prompt upgrade belongs to a different generation")
      | _ -> Ok ()
    in
    let access =
      match command with
      | Stop_gracefully _ -> Lane.stop
      | Respond_permission _ -> Lane.permission
      | Update_organization _ -> Lane.organize
      | Upgrade_prompt _ -> Lane.prompt_upgrade
      | Start _
      | Cancel_operation _
      | Send _
      | Cancel_pending _
      | Replace_pending _
      | Edit_history _
      | Continue_history _
      | Update_configuration _
      | Update_metadata _
      | Start_run _ -> Lane.write ()
    in
    Lane.require t.lane access
  ;;

  let read (type a) t (command : a read) : (a, P.Error.t) result =
    let request_on = Lane.request t.lane in
    match command with
    | Pending_inputs page -> pending_inputs_on t.handle ~request_on page
    | Pending_input id -> pending_input_on t.handle ~request_on id
    | Configuration -> configuration_on t.handle ~request_on
    | Prompt_upgrade_target prompt_id -> prompt_upgrade_target t prompt_id
    | Configuration_options { generation; revision } ->
      let open Result.Let_syntax in
      let conflict =
        P.Error.create
          Conflict
          ~message:"configuration options belong to a different observation"
          ~retryable:false
          ()
      in
      let%bind () = if Int.equal generation t.generation then Ok () else Error conflict in
      let%bind result =
        request_on
          (Session_configuration_options
             { session_id = t.handle.session_id
             ; attachment_id = t.attachment_id
             ; generation
             ; revision
             })
      in
      (match result with
       | Session_configuration_options options ->
         if
           Int.equal options.generation generation
           && Int64.equal options.revision revision
         then Ok options
         else Error conflict
       | _ -> Error (P.Error.invalid_request "unexpected configuration options result"))
  ;;

  type 'a prepared =
    { selection : t
    ; command : 'a write
    ; key : P.Idempotency_key.t
    }

  let prepare t command =
    let open Result.Let_syntax in
    let%bind () = can_write t command in
    let%map key = key () in
    { selection = t; command; key }
  ;;

  let key t = t.key

  let execute (type a) ({ selection = t; command; key = idempotency_key } : a prepared)
    : (a, P.Error.t) result
    =
    let request_on = Lane.request t.lane in
    match command with
    | Start { queue_if_limited } ->
      start_on t.handle ~request_on ~idempotency_key ~queue_if_limited ()
    | Stop_gracefully { generation } ->
      let%bind.Result session =
        stop_on t.handle ~request_on ~idempotency_key ~mode:Graceful ()
      in
      if
        P.Id.Session.equal session.id (P.Session_ref.session_id t.reference)
        && Int.equal session.generation generation
        && P.Session.equal_desired_state session.desired_state Stopped
      then Ok session
      else Error (P.Error.invalid_request "unexpected graceful stop result")
    | Cancel_operation { operation_id; _ } ->
      cancel_operation_with_guard
        t.handle
        ~request_on
        ~idempotency_key
        ~guard:None
        operation_id
    | Send (timing, content) ->
      send_message_on ~idempotency_key t.handle ~request_on ~timing content
    | Cancel_pending
        { expected_generation
        ; expected_pending_revision
        ; history_id
        ; expected_content_revision
        } ->
      cancel_pending_input_on
        ~idempotency_key
        t.handle
        ~request_on
        ~expected_generation
        ~expected_pending_revision
        ~history_id
        ~expected_content_revision
    | Replace_pending
        ( { expected_generation
          ; expected_pending_revision
          ; history_id
          ; expected_content_revision
          }
        , text ) ->
      replace_pending_input_on
        ~idempotency_key
        t.handle
        ~request_on
        ~expected_generation
        ~expected_pending_revision
        ~history_id
        ~expected_content_revision
        ~text
    | Edit_history { generation; revision; edit } ->
      edit_history_on
        ~idempotency_key
        t.handle
        ~request_on
        ~expected_generation:generation
        ~expected_revision:revision
        edit
    | Continue_history { generation; revision } ->
      continue_history_with_guard
        ~idempotency_key
        t.handle
        ~request_on
        ~guard:None
        ~expected_generation:generation
        ~expected_revision:revision
    | Update_configuration { generation; revision; patch } ->
      update_configuration_on
        ~idempotency_key
        t.handle
        ~request_on
        ~expected_generation:generation
        ~expected_revision:revision
        patch
    | Upgrade_prompt { generation; revision; prompt_id; target_revision; allow_migration }
      ->
      let open Result.Let_syntax in
      let session_id = P.Session_ref.session_id t.reference in
      let%bind response =
        request_on
          (Session_upgrade_prompt
             { session_id
             ; attachment_id = t.attachment_id
             ; expected_revision = revision
             ; target_revision
             ; allow_migration
             ; require_current_catalog = true
             ; idempotency_key
             })
      in
      (match response with
       | Session_upgrade_prompt { session; mutation } ->
         let same_definition =
           match session.spec.prompt with
           | Catalog id -> P.Id.Prompt_definition.equal prompt_id id
           | Local_path _ | Generated _ -> false
         in
         let stopped =
           match session.desired_state, session.observed_state with
           | Stopped, Stopped -> true
           | _ -> false
         in
         if
           P.Id.Session.equal session_id session.id
           && Int.equal generation session.generation
           && same_definition
           && Option.exists
                session.prompt_revision
                ~f:(P.Id.Prompt_revision.equal target_revision)
           && stopped
           && Option.is_none session.active_operation
           && Int64.(session.revision > revision)
           && Int64.equal mutation.revision session.revision
           && Int64.equal mutation.latest_event_sequence session.latest_event_sequence
         then Ok session
         else
           Error
             (P.Error.invalid_request "prompt upgrade returned a different session basis")
       | _ -> Error (P.Error.invalid_request "unexpected prompt upgrade result"))
    | Update_metadata { metadata_revision; patch } ->
      update_metadata_on
        ~idempotency_key
        t.handle
        ~request_on
        ~expected_metadata_revision:metadata_revision
        ~patch
    | Update_organization { metadata_revision; patch } ->
      update_organization_on
        ~idempotency_key
        t.handle
        ~request_on
        ~host_id:(P.Session_ref.server_id t.reference)
        ~expected_metadata_revision:metadata_revision
        ~patch
    | Respond_permission { id; generation; choice; reason } ->
      respond_permission_on
        ~idempotency_key
        t.handle
        ~request_on
        ~permission_id:id
        ~permission_generation:generation
        ~choice
        ~reason
    | Start_run { generation; revision; mode; input } ->
      start_run_on
        ~idempotency_key
        t.handle
        ~request_on
        ~generation
        ~expected_revision:revision
        ~mode
        ~input
  ;;

  let require_family t features =
    let%bind.Result () = can_read t in
    let selected = (Lane.admitted_as t.lane).enabled_features in
    if
      List.exists features ~f:(fun feature ->
        List.mem selected feature ~equal:String.equal)
    then Ok ()
    else
      Error
        (P.Error.create
           Incompatible_protocol
           ~message:"no feature for these session controls was negotiated"
           ~retryable:false
           ())
  ;;

  let goals t =
    let%map.Result () =
      require_family t [ P.Goal_query.Features.inspect; P.Goal_control.Features.control ]
    in
    Goal_controls.create_selected t.lane ~session:t.reference ~attachment:(fun () ->
      t.attachment_id)
  ;;

  let fresh_runs t =
    let%map.Result () = require_family t [ P.Fresh_run.feature ] in
    Fresh_runs.create_selected t.lane ~session:t.reference ~attachment:(fun () ->
      t.attachment_id)
  ;;

  let recurrences t =
    let%map.Result () =
      require_family
        t
        [ P.Recurrence_query.Features.inspect; P.Recurrence_control.Features.control ]
    in
    Recurrence_controls.create_selected t.lane ~session:t.reference ~attachment:(fun () ->
      t.attachment_id)
  ;;

  let instructions t =
    let%map.Result () = can_read t in
    Instruction_controls.create_selected
      t.lane
      ~session_id:t.handle.session_id
      ~attachment:(fun () -> t.attachment_id)
  ;;

  let runs t =
    let%map.Result () = can_read t in
    Run_views.create_selected t.lane ~server_id:(P.Session_ref.server_id t.reference)
  ;;

  let recovery_windows t =
    let%map.Result () =
      require_family
        t
        [ P.Recovery_query.Features.windows
        ; P.Recovery_history_request.feature
        ; P.Recovery_text_range.feature
        ; P.Recovery_asset_read.feature
        ; P.Recovery_rollover_control.feature
        ; P.Recovery_rollover_control.checkpoint_feature
        ; P.Recovery_context_facts.feature
        ; P.Recovery_followup.feature
        ; P.Recovery_note_read.feature
        ; P.Recovery_note_shared_read.feature
        ; P.Recovery_note_share_control.feature
        ; P.Recovery_note_delivery_control.feature
        ]
    in
    Recovery_windows.Selected.create t.lane
  ;;
end
