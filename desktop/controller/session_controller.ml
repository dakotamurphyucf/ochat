open! Core
module P = Agent_protocol
module C = Agent_client

module Selection = struct
  type t =
    | Create of P.Session.Spec.t
    | Attach of P.Session_ref.t
    | Select_retained of P.Session_lifecycle.Expected.t
    | Select_retained_writer of P.Session_lifecycle.Expected.t
    | Attach_verified of P.Session_lifecycle.Expected.t
    | Attach_verified_writer of P.Session_lifecycle.Expected.t
    | Create_verified of
        { spec : P.Session.Spec.t
        ; prompt_revision : P.Id.Prompt_revision.t
        }
end

module Mutation = Session_intent.Mutation
module Prompt_upgrade = Session_intent.Prompt_upgrade
module Pending = Session_intent.Pending
module Outcome = Session_intent.Outcome
module State = Session_view.State
module Binding = Session_view.Binding
module Request = Session_view.Request

type clock = Clock : _ Eio.Time.clock -> clock
type receipt_result = (P.Command_receipt.t, P.Error.t) result

type work =
  | Idle
  | Running
  | Checking of Pending.t * receipt_result Eio.Promise.t

type read_kind =
  | History_read
  | Selected_observation
[@@deriving equal]

type deferred_read =
  { kind : read_kind
  ; is_current : unit -> bool
  ; dispatch_or_retire : unit -> unit
  }

type borrowed_labels = Borrowed_admission.labels =
  { agent : string option
  ; workspace : string option
  }

type creation_admission =
  | Awaiting_birth_observation
  | Captured of P.Session_lifecycle.Expected.t
  | Changed of P.Error.t

type verified_creation =
  { spec : P.Session.Spec.t
  ; prompt_revision : P.Id.Prompt_revision.t
  ; mutable admission : creation_admission
  }

type t =
  { runtime : Session_runtime.t
  ; mutable verified_creation : verified_creation option
  ; clock : clock
  ; mode : P.Session.attachment_mode
  ; requires_writer : bool
  ; history_budget : P.History_budget.t
  ; max_inbound_event_bytes : int option
  ; reconnect_policy : C.Reconnect.policy option
  ; jobs : (Eio.Switch.t -> unit) Eio.Stream.t
  ; view : Session_view.t
  ; joined : unit Eio.Promise.t
  ; intents : Session_intent.t
  ; mutable work : work
  ; mutable deferred_reads : deferred_read list
  ; mutable command_in_flight : unit Eio.Promise.t option
  ; mutable unverified_command : bool
  ; mutable accepted_floor : (int64 * int64) option
  ; mutable reference : P.Session_ref.t option
  ; mutable observed : P.Session_lifecycle.Expected.t option
  ; mutable borrowed_labels : borrowed_labels option
  ; mutable manager : C.Reconnect.t option
  ; mutable retired_dispatches : C.Connection.pending_command list
  }

let error code ~retryable message = P.Error.create code ~message ~retryable ()
let closed () = error Interrupted ~retryable:false "the session controller is closing"
let conflict message = error Conflict ~retryable:true message
let unresolved () = conflict "check the original command receipt before trying again"

let is_access_error (failure : P.Error.t) =
  match failure.code with
  | Permission_denied | Unauthenticated -> true
  | _ -> false
;;

let is_fenced t = Session_view.is_fenced t.view

let fence t ?can_reconnect_verified failure =
  let unresolved =
    t.unverified_command
    || Option.is_some t.command_in_flight
    || Option.is_some t.accepted_floor
  in
  Session_view.fence t.view ~command_in_flight:unresolved ?can_reconnect_verified failure
;;

let reject_verified_reconnect t (failure : P.Error.t) =
  Session_view.check_domain t.view;
  if Session_view.can_reconnect_verified t.view && not failure.retryable
  then (
    match failure.code with
    | Permission_denied
    | Unauthenticated
    | Session_not_found
    | Conflict
    | Incompatible_protocol -> fence t failure
    | _ -> ())
;;

let verify_admission t =
  let verified = Session_runtime.verify t.runtime in
  Result.iter_error verified ~f:(fun failure -> fence t failure);
  verified
;;

let run_mutation t f =
  let settled, settle = Eio.Promise.create () in
  t.command_in_flight <- Some settled;
  Exn.protect ~f ~finally:(fun () ->
    t.command_in_flight <- None;
    Eio.Promise.resolve settle ())
;;

let current t = Session_view.current t.view
let has_pending t = Session_intent.has_mutation t.intents
let has_pending_attachment t = has_pending t Attach || has_pending t Guarded_attach

let has_custody t ~count_intent =
  t.unverified_command
  || Option.is_some t.command_in_flight
  || List.exists (Session_intent.all t.intents) ~f:count_intent
  || (not (List.is_empty t.retired_dispatches))
  || Option.exists t.manager ~f:(fun manager ->
    not (List.is_empty (C.Reconnect.pending_commands manager)))
;;

let has_receipt_custody t = has_custody t ~count_intent:(fun _ -> true)

let has_receipt_custody_after_revocation t =
  has_custody t ~count_intent:(fun intent -> not (Pending.is_attachment intent))
;;

let set_view t view =
  Session_view.publish
    t.view
    ~session:t.reference
    ~pending:(Session_intent.all t.intents)
    ~fenced_command:t.unverified_command
    view
;;

let settle_command t mutation ?key ~before ~pending result =
  let originals = Session_intent.all t.intents in
  let outcome = Session_intent.settle t.intents mutation ?key ~before ~pending result in
  let pending = Session_intent.all t.intents in
  if not (phys_equal originals pending) then set_view t (current t);
  (match outcome with
   | Rejected _
     when List.is_empty pending
          && (not t.unverified_command)
          && Option.is_none t.accepted_floor -> Session_view.clear_fenced_command t.view
   | _ -> ());
  outcome
;;

let clear_observed_floor t projection =
  let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
  Option.iter t.accepted_floor ~f:(fun (revision, sequence) ->
    if Int64.(fields.revision >= revision && fields.latest_event_sequence >= sequence)
    then t.accepted_floor <- None)
;;

let note_accepted t ~revision ~sequence =
  let revision, sequence =
    Option.value_map t.accepted_floor ~default:(revision, sequence) ~f:(fun (r, s) ->
      Int64.max revision r, Int64.max sequence s)
  in
  t.accepted_floor <- Some (revision, sequence);
  match current t with
  | Ready { projection; _ } -> clear_observed_floor t projection
  | _ -> ()
;;

let note_session t (session : P.Session.t) =
  note_accepted t ~revision:session.revision ~sequence:0L
;;

let note_message t (result : P.Method_result.Send_message.t) =
  let mutation = result.mutation in
  note_accepted t ~revision:mutation.revision ~sequence:mutation.latest_event_sequence
;;

let check_owner_binding t (binding : Binding.t) =
  Session_view.check_domain t.view;
  if Binding.belongs_to binding t.view && Binding.active binding
  then Ok ()
  else Error (closed ())
;;

let check_binding t binding =
  let%bind.Result () = check_owner_binding t binding in
  match current t with
  | Access_fenced failure -> Error failure
  | _ -> Ok ()
;;

let bind t =
  Session_view.check_domain t.view;
  if Session_view.is_stopping t.view
  then Error (closed ())
  else Ok (Binding.create t.view)
;;

let finish_work t =
  t.work <- Idle;
  let rec dispatch () =
    match t.work, t.deferred_reads with
    | Idle, read :: pending ->
      t.deferred_reads <- pending;
      read.dispatch_or_retire ();
      dispatch ()
    | _, _ -> ()
  in
  dispatch ()
;;

let enqueue t ~work ~resolve run =
  t.work <- work;
  (* Admission holds [work] until the worker finishes, so the single-slot
     mailbox has space without waiting for the service or the view. *)
  Eio.Stream.add t.jobs (fun client_scope ->
    Exn.protect
      ~finally:(fun () -> finish_work t)
      ~f:(fun () -> Eio.Promise.resolve resolve (run client_scope)))
;;

let schedule t ~binding ?still_current ~work ~response ~resolve run =
  let ticket = Request.create ?still_current binding response in
  enqueue t ~work ~resolve run;
  ticket
;;

let admit t ~binding ?still_current run =
  match t.work with
  | Running | Checking _ -> Error (conflict "a session command is already in progress")
  | Idle ->
    let response, resolve = Eio.Promise.create () in
    Ok (schedule t ~binding ?still_current ~work:Running ~response ~resolve run)
;;

let admit_observation t ~binding ~still_current ~kind run =
  let response, resolve = Eio.Promise.create () in
  let ticket = Request.create ~still_current binding response in
  let is_current () = Request.is_current ticket ~for_binding:binding in
  let dispatch_or_retire () =
    if is_current ()
    then enqueue t ~work:Running ~resolve (run ~is_current)
    else Eio.Promise.resolve resolve (Error (closed ()))
  in
  match t.work with
  | Idle ->
    dispatch_or_retire ();
    Ok ticket
  | Running | Checking _ ->
    let same, other =
      List.partition_tf t.deferred_reads ~f:(fun read -> equal_read_kind read.kind kind)
    in
    if List.exists same ~f:(fun read -> read.is_current ())
    then (
      let message =
        match kind with
        | History_read -> "another history read is already waiting"
        | Selected_observation -> "another selected observation is already waiting"
      in
      Error (conflict message))
    else (
      List.iter same ~f:(fun read -> read.dispatch_or_retire ());
      t.deferred_reads <- other @ [ { kind; is_current; dispatch_or_retire } ];
      Ok ticket)
;;

let uses_observed_attach t =
  t.requires_writer || Session_runtime.guarded_attachment t.runtime
;;

let new_connection t =
  match
    Session_runtime.connect
      ~observed_attachment:t.requires_writer
      t.runtime
      ~max_inbound_event_bytes:t.max_inbound_event_bytes
  with
  | Ok _ as success -> success
  | Error (Unavailable failure) -> Error failure
  | Error (Authority_changed failure) ->
    fence t failure;
    Error failure
;;

let reconnect_client t () =
  match current t with
  | Access_fenced failure -> Error failure
  | _ -> if Session_view.is_stopping t.view then Error (closed ()) else new_connection t
;;

let with_connection t f =
  Result.bind (new_connection t) ~f:(fun (connection, initialized_as) ->
    Exn.protect
      ~finally:(fun () -> Eio.Cancel.protect (fun () -> C.Connection.close connection))
      ~f:(fun () -> f connection initialized_as))
;;

let server_id t =
  Session_runtime.authority t.runtime |> Session_runtime.Authority.server_id
;;

let reference t session_id = P.Session_ref.create ~server_id:(server_id t) ~session_id

let refresh t manager projection =
  let session = (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session in
  if uses_observed_attach t && is_fenced t
  then ()
  else if
    Option.exists t.observed ~f:(fun expected ->
      not
        (Int.equal session.generation (P.Session_lifecycle.Expected.generation expected)))
  then fence t (conflict "The session incarnation changed. Review it in Library.")
  else (
    match
      ( C.Reconnect.status manager
      , C.Reconnect.attachment manager
      , C.Projection.history_budget projection
      , C.Projection.synchronization projection )
    with
    | Connected, Some attachment, Some _, Current ->
      clear_observed_floor t projection;
      set_view t (Ready { projection; mode = attachment.mode })
    | status, _, _, _ -> set_view t (Recovering (Some projection, status)))
;;

let projection = function
  | State.Ready { projection; _ } -> Some projection
  | Recovering (projection, _) -> projection
  | _ -> None
;;

let check_creation_observation creation lifecycle session =
  let module L = P.Session_lifecycle in
  let open Result.Let_syntax in
  let observed = L.Observation.expected lifecycle in
  let check () =
    let%bind () =
      if Borrowed_admission.automatic lifecycle
      then Ok ()
      else
        Error
          (P.Error.invalid_request
             "the created session is no longer automatically attachable")
    in
    let%bind () =
      match creation.admission with
      | Changed failure -> Error failure
      | Captured expected ->
        Borrowed_admission.compare_observed ~current:observed ~expected
      | Awaiting_birth_observation ->
        (* The exact committed Session_create receipt identifies a newly
           allocated ID. The daemon starts that ID at generation and lifecycle
           revision zero, even when this client never saw the Create result. *)
        if
          Int.equal (L.Expected.generation observed) 0
          && L.Revision.equal (L.Expected.lifecycle_revision observed) L.Revision.zero
        then Ok ()
        else Error (P.Error.invalid_request "the original session incarnation changed")
    in
    Borrowed_admission.check_created
      ~expected:creation.spec
      ~prompt_revision:creation.prompt_revision
      session
  in
  match check () with
  | Ok () -> Ok ()
  | Error _ ->
    let failure =
      error
        Conflict
        ~retryable:false
        "The session was created, but it changed before opening. Select the current \
         session in Sessions."
    in
    creation.admission <- Changed failure;
    Error failure
;;

let observe_for_attach t connection ~initialized_as reference =
  let open Result.Let_syntax in
  match t.verified_creation with
  | None ->
    let%map expected, _ =
      Borrowed_admission.inspect connection ~initialized_as reference
    in
    expected
  | Some creation ->
    let%bind lifecycle, session =
      Borrowed_admission.observe connection ~initialized_as reference
    in
    let%map () = check_creation_observation creation lifecycle session in
    P.Session_lifecycle.Observation.expected lifecycle
;;

let attach_observed
      t
      ~can_dispatch
      ~client_scope
      ~connection
      ~initialized_as
      ~reference
      ~on_status
      ~on_update
      ~on_error
  =
  let module A = P.Session_lifecycle.Observed_attach in
  let open Result.Let_syntax in
  let (Clock clock) = t.clock in
  let%bind observed = observe_for_attach t connection ~initialized_as reference in
  let%bind () =
    Option.value_map t.observed ~default:(Ok ()) ~f:(fun expected ->
      Borrowed_admission.compare_observed ~current:observed ~expected)
  in
  let%bind mode =
    Borrowed_admission.attachment_mode
      initialized_as.principal
      ~requested:t.mode
      ~require_writer:t.requires_writer
  in
  let%bind key =
    P.Id.Transaction.create ()
    |> P.Id.Transaction.to_string
    |> P.Idempotency_key.of_string
  in
  let%bind () = verify_admission t in
  let%bind () = can_dispatch () in
  let request =
    A.create
      ~expected:observed
      ~mode
      ~history_budget:t.history_budget
      ~idempotency_key:key
  in
  (* A physical failure can leave a committed Attach and no reply. Keep the
     admission used for that request, even when the manager never opens. *)
  Option.iter t.verified_creation ~f:(fun creation ->
    match creation.admission with
    | Awaiting_birth_observation -> creation.admission <- Captured observed
    | Captured _ | Changed _ -> ());
  let%bind manager =
    C.Reconnect.attach_observed_initialized
      ~sw:client_scope
      ~clock
      ~connection:(connection, initialized_as)
      ~request
      ~on_status
      ~on_update
      ~on_error
      ()
  in
  let admitted = ref false in
  Exn.protect
    ~finally:(fun () ->
      if not !admitted then Eio.Cancel.protect (fun () -> C.Reconnect.close manager))
    ~f:(fun () ->
      let fields =
        C.Reconnect.projection manager
        |> C.Projection.snapshot
        |> P.Public.Snapshot.fields
      in
      let%bind lifecycle =
        Result.of_option
          fields.lifecycle
          ~error:(P.Error.invalid_request "Missing admitted lifecycle.")
      in
      let descriptions =
        Borrowed_admission.describe
          connection
          ~principal:initialized_as.P.Initialize.Response.principal
          fields.session
      in
      let%bind current = observe_for_attach t connection ~initialized_as reference in
      let%bind () =
        Borrowed_admission.compare_observed
          ~current
          ~expected:(P.Session_lifecycle.Observation.expected lifecycle)
      in
      let%bind () = verify_admission t in
      let%bind () = can_dispatch () in
      match C.Reconnect.status manager with
      | Connected ->
        t.observed <- Some current;
        t.borrowed_labels <- Some descriptions;
        admitted := true;
        Ok manager
      | Disconnected | Reconnecting _ | Failed _ -> Error (closed ()))
;;

let attach t ?(can_dispatch = fun () -> Ok ()) ~client_scope reference =
  match new_connection t with
  | Error failure -> Outcome.Rejected failure
  | Ok (connection, initialized_as) ->
    let (Clock clock) = t.clock in
    let transferred = ref false in
    Exn.protect
      ~finally:(fun () ->
        if not !transferred
        then Eio.Cancel.protect (fun () -> C.Connection.close connection))
      ~f:(fun () ->
        match can_dispatch () with
        | Error failure -> Outcome.Rejected failure
        | Ok () ->
          let guarded = uses_observed_attach t in
          let connection_lost () =
            Option.iter t.manager ~f:(fun _ ->
              fence
                t
                ~can_reconnect_verified:true
                (error Interrupted ~retryable:true "Reconnect to the selected runtime."))
          in
          let on_status = function
            | C.Reconnect.Connected -> ()
            | Disconnected when guarded -> connection_lost ()
            | Failed { code = Interrupted; retryable = true; _ } when guarded ->
              connection_lost ()
            | Failed failure when guarded || is_access_error failure -> fence t failure
            | status ->
              Option.iter t.manager ~f:(fun _ ->
                set_view t (Recovering (projection (current t), status)))
          in
          let on_update projection =
            Option.iter t.manager ~f:(fun manager -> refresh t manager projection)
          in
          let on_error failure = if is_access_error failure then fence t failure in
          let result =
            if guarded
            then
              attach_observed
                t
                ~can_dispatch
                ~client_scope
                ~connection
                ~initialized_as
                ~reference
                ~on_status
                ~on_update
                ~on_error
            else
              C.Reconnect.attach_initialized
                ~sw:client_scope
                ~clock
                ~connection:(connection, initialized_as)
                ~reconnect:(Some (reconnect_client t))
                ~session_id:(P.Session_ref.session_id reference)
                ~mode:t.mode
                ~history_budget:t.history_budget
                ?policy:t.reconnect_policy
                ~on_status
                ~on_update
                ~on_error
                ()
          in
          let settled =
            settle_command
              t
              (if guarded then Guarded_attach else Attach)
              ~before:[]
              ~pending:(fun () -> C.Connection.pending_commands connection)
              result
          in
          (match settled with
           | Accepted manager ->
             transferred := true;
             t.manager <- Some manager;
             t.verified_creation <- None;
             refresh t manager (C.Reconnect.projection manager);
             Outcome.Accepted ()
           | Rejected failure ->
             if is_access_error failure then fence t failure;
             Rejected failure
           | Uncertain token -> Uncertain token))
;;

let create t ?prompt_revision ~can_dispatch spec =
  let open Result.Let_syntax in
  with_connection t (fun connection initialized_as ->
    let%bind () =
      Option.value_map prompt_revision ~default:(Ok ()) ~f:(fun prompt_revision ->
        let principal = initialized_as.P.Initialize.Response.principal in
        if
          P.Principal.has_scope principal Create_sessions
          && P.Principal.has_scope principal View_session_transcript
        then Borrowed_admission.check_catalog connection spec ~prompt_revision
        else
          Error
            (error
               Permission_denied
               ~retryable:false
               "This account cannot create and view a borrowed conversation."))
    in
    let%bind () = verify_admission t in
    let%bind () = can_dispatch () in
    let%map key =
      P.Id.Transaction.create ()
      |> P.Id.Transaction.to_string
      |> P.Idempotency_key.of_string
    in
    let command =
      P.Command.Session_create
        { spec; requested_mode = None; subscribe = false; idempotency_key = key }
    in
    let result =
      match C.Connection.request connection command with
      | Ok (Session_create { session; attachment = None; _ }) ->
        let target = reference t session.id in
        t.reference <- Some target;
        set_view t Opening;
        Ok target
      | Ok _ -> Error (P.Error.invalid_request "unexpected result from unattached create")
      | Error _ as failure -> failure
    in
    settle_command
      t
      Create
      ~key
      ~before:[]
      ~pending:(fun () -> C.Connection.pending_commands connection)
      result)
;;

let set_unattached t target ~created reason =
  let view : State.view =
    if created then Created_unattached (target, reason) else Unattached (target, reason)
  in
  set_view t view
;;

let attach_reference t ?can_dispatch ~client_scope target ~created =
  t.reference <- Some target;
  set_view t Opening;
  let outcome = attach t ?can_dispatch ~client_scope target in
  let set_failure failure = set_unattached t target ~created (Some failure) in
  (match outcome with
   | Accepted () -> ()
   | Rejected failure -> set_failure failure
   | Uncertain _ -> set_failure (unresolved ()));
  outcome
;;

let open_selection t ~client_scope ~can_dispatch selection =
  let guarded = Session_runtime.guarded_attachment t.runtime in
  let invalid_selection () =
    set_view
      t
      (Failed
         (P.Error.invalid_request
            "The selected runtime cannot admit this session choice."))
  in
  let create_selected ?prompt_revision spec =
    match create t ?prompt_revision ~can_dispatch spec with
    | Ok (Accepted target) ->
      ignore
        (attach_reference t ~can_dispatch ~client_scope target ~created:true
         : unit Outcome.t)
    | Error failure | Ok (Rejected failure) -> set_view t (Failed failure)
    | Ok (Uncertain _) -> set_view t (Failed (unresolved ()))
  in
  let attach_existing target =
    if P.Id.Server.equal (P.Session_ref.server_id target) (server_id t)
    then
      ignore
        (attach_reference t ~can_dispatch ~client_scope target ~created:false
         : unit Outcome.t)
    else
      fence t (error Permission_denied ~retryable:false "session belongs to another host")
  in
  match selection with
  | Selection.Attach target when not guarded -> attach_existing target
  | (Attach_verified expected | Attach_verified_writer expected) when guarded ->
    t.observed <- Some expected;
    attach_existing (P.Session_lifecycle.Expected.reference expected)
  | (Select_retained expected | Select_retained_writer expected) when not guarded ->
    let target = P.Session_lifecycle.Expected.reference expected in
    if not (P.Id.Server.equal (P.Session_ref.server_id target) (server_id t))
    then
      fence
        t
        (error
           Permission_denied
           ~retryable:false
           "retained session belongs to another host")
    else (
      t.reference <- Some target;
      match
        Result.bind (can_dispatch ()) ~f:(fun () ->
          Session_runtime.select_retained t.runtime expected)
      with
      | Ok () ->
        if t.requires_writer then t.observed <- Some expected;
        attach_existing target
      | Error failure ->
        if is_access_error failure then fence t failure else set_view t (Failed failure))
  | Create spec when not guarded -> create_selected spec
  | Create_verified { spec; prompt_revision } when guarded ->
    create_selected ~prompt_revision spec
  | Attach _
  | Attach_verified _
  | Attach_verified_writer _
  | Select_retained _
  | Select_retained_writer _
  | Create _
  | Create_verified _ -> invalid_selection ()
;;

let close_manager t =
  let manager = t.manager in
  t.manager <- None;
  Option.iter manager ~f:C.Reconnect.close
;;

let cleanup t =
  Session_view.stop t.view;
  if uses_observed_attach t
  then
    t.retired_dispatches
    <- Option.value_map t.manager ~default:[] ~f:C.Reconnect.pending_commands;
  Eio.Cancel.protect (fun () ->
    Exn.protect
      ~finally:(fun () -> close_manager t)
      ~f:(fun () ->
        let (Clock clock) = t.clock in
        Option.iter t.manager ~f:(fun manager ->
          if
            (not (is_fenced t || has_pending t Detach))
            && Option.is_some (C.Reconnect.attachment manager)
          then
            ignore
              (Eio.Time.with_timeout clock 1. (fun () ->
                 Result.map_error (C.Reconnect.detach manager) ~f:(fun error ->
                   `Error error))
               : (unit, [ `Error of P.Error.t | `Timeout ]) result))))
;;

exception Client_scope_closed

let run t ~finish selection ~can_dispatch ~quitting =
  Exn.protect
    ~finally:(fun () ->
      ignore (Eio.Stream.take_nonblocking t.jobs : (Eio.Switch.t -> unit) option);
      t.work <- Idle;
      t.reference <- None;
      if not (uses_observed_attach t) then Session_intent.clear t.intents;
      Eio.Promise.resolve finish ())
    ~f:(fun () ->
      try
        Eio.Cancel.sub (fun custody ->
          Eio.Switch.run (fun client_scope ->
            Exn.protect
              ~finally:(fun () -> cleanup t)
              ~f:(fun () ->
                Eio.Fiber.first
                  (fun () ->
                     open_selection t ~client_scope ~can_dispatch selection;
                     finish_work t;
                     let rec work () =
                       let run = Eio.Stream.take t.jobs in
                       run client_scope;
                       work ()
                     in
                     work ())
                  (fun () ->
                     Eio.Fiber.first
                       (fun () -> Eio.Promise.await (Session_view.stopping t.view))
                       (fun () -> Eio.Promise.await quitting);
                     Session_view.stop t.view));
            (* A reconnect factory or renewal may still be in flight after
               closing the current connection. Cancel that child scope and join
               it here before the runtime releases its host. *)
            Eio.Cancel.cancel custody Client_scope_closed))
      with
      | Eio.Cancel.Cancelled Client_scope_closed -> ())
;;

let open_session
      ~clock
      ~runtime
      ~selection
      ~mode
      ?history_budget
      ?max_inbound_event_bytes
      ?reconnect_policy
      ?(can_dispatch = fun () -> Ok ())
      ()
  =
  let open Result.Let_syntax in
  let%bind history_budget =
    match history_budget with
    | Some budget -> Ok budget
    | None -> P.History_budget.create ~max_entries:24 ~max_bytes:(512 * 1024)
  in
  let joined, finish = Eio.Promise.create () in
  let t =
    { runtime
    ; verified_creation =
        (match selection with
         | Selection.Create_verified { spec; prompt_revision } ->
           Some { spec; prompt_revision; admission = Awaiting_birth_observation }
         | _ -> None)
    ; clock = Clock clock
    ; mode
    ; requires_writer =
        (match selection with
         | Selection.Attach_verified_writer _ | Select_retained_writer _ -> true
         | _ -> false)
    ; history_budget
    ; max_inbound_event_bytes
    ; reconnect_policy
    ; jobs = Eio.Stream.create 1
    ; view = Session_view.create ()
    ; joined
    ; intents = Session_intent.create ()
    ; work = Running
    ; deferred_reads = []
    ; command_in_flight = None
    ; unverified_command = false
    ; accepted_floor = None
    ; reference = None
    ; observed = None
    ; borrowed_labels = None
    ; manager = None
    ; retired_dispatches = []
    }
  in
  let%map () =
    Session_runtime.supervise runtime (run t ~finish selection ~can_dispatch)
  in
  t
;;

let creation_requires_selection t =
  Session_view.check_domain t.view;
  Option.bind t.verified_creation ~f:(fun creation ->
    match creation.admission with
    | Changed failure when not (has_receipt_custody t) -> Some failure
    | Awaiting_birth_observation | Captured _ | Changed _ -> None)
;;

let observed_incarnation t =
  Session_view.check_domain t.view;
  t.observed
;;

let borrowed_labels t =
  Session_view.check_domain t.view;
  t.borrowed_labels
;;

let close t =
  Session_view.check_domain t.view;
  Session_view.stop t.view;
  Eio.Promise.await t.joined
;;

let uses_runtime t runtime = phys_equal t.runtime runtime

let ready t =
  match current t, t.manager with
  | Ready { projection; mode }, Some manager ->
    let session = (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session in
    Ok (manager, session, mode)
  | Access_fenced failure, _ -> Error failure
  | _ ->
    Error (error Interrupted ~retryable:true "a current session attachment is required")
;;

let command_observation t ~binding =
  if Result.is_error (check_binding t binding)
  then None
  else
    Option.bind
      (Result.ok (ready t))
      ~f:(fun (manager, _, _) -> C.Reconnect.command_observation manager)
;;

let take_receipts t ~from =
  Session_view.check_domain t.view;
  let open Result.Let_syntax in
  let check () =
    match current t, t.work, current from with
    | ( Ready { projection; _ }
      , Idle
      , (Access_fenced _ | Failed _ | Recovering (_, Failed _)) )
      when phys_equal t.runtime from.runtime
           && (not (phys_equal t from))
           && Option.exists t.reference ~f:(fun reference ->
             Option.exists from.reference ~f:(P.Session_ref.equal reference))
           && List.is_empty (Session_intent.all t.intents) -> Ok projection
    | _ ->
      Error
        (error
           Permission_denied
           ~retryable:false
           "Receipt custody requires the original verified runtime and session.")
  in
  let%bind _ = check () in
  Option.iter from.command_in_flight ~f:Eio.Promise.await;
  (match from.work with
   | Checking (_, response) -> ignore (Eio.Promise.await response : receipt_result)
   | Idle | Running -> ());
  let%map projection = check () in
  let pending = Session_intent.all from.intents in
  t.unverified_command
  <- from.unverified_command
     || (Session_view.has_fenced_command from.view
         && List.is_empty pending
         && Option.is_none from.accepted_floor);
  t.accepted_floor <- from.accepted_floor;
  clear_observed_floor t projection;
  Session_intent.transfer t.intents ~from:from.intents;
  set_view t (current t)
;;

let writable t =
  let open Result.Let_syntax in
  let%bind manager, session, mode = ready t in
  match mode with
  | Read_only ->
    Error
      (error Permission_denied ~retryable:false "this session attachment is read-only")
  | Read_write | Owner_read_write -> Ok (manager, session)
;;

let command t ~binding mutation ~prepare ?(on_accept = ignore) run =
  let open Result.Let_syntax in
  let%bind () = check_binding t binding in
  if has_pending t mutation
  then Error (unresolved ())
  else (
    let%bind _ = prepare t in
    admit t ~binding (fun _ ->
      match Result.bind (verify_admission t) ~f:(fun () -> prepare t) with
      | Error failure -> Outcome.Rejected failure
      | Ok manager ->
        let before = C.Reconnect.pending_commands manager in
        run_mutation t (fun () ->
          let result = run manager in
          Result.iter result ~f:on_accept;
          settle_command
            t
            mutation
            ~before
            ~pending:(fun () -> C.Reconnect.pending_commands manager)
            result)))
;;

let submit t ~binding content =
  let prepare t =
    let open Result.Let_syntax in
    let%bind manager, session = writable t in
    if P.Session.equal_desired_state session.desired_state Running
    then Ok manager
    else Error (error Invalid_state ~retryable:false "the session must be started first")
  in
  command t ~binding Send ~prepare ~on_accept:(note_message t) (fun manager ->
    C.Reconnect.send_message manager content)
;;

let cancel t ~binding ~generation ~operation_id =
  let prepare t =
    let open Result.Let_syntax in
    let%bind manager, session = writable t in
    match session.active_operation with
    | Some operation
      when Int.equal generation session.generation
           && Int.equal generation operation.generation
           && P.Id.Operation.equal operation_id operation.id -> Ok manager
    | _ -> Error (conflict "the selected operation is no longer active")
  in
  command t ~binding Cancel ~prepare ~on_accept:(note_session t) (fun manager ->
    C.Reconnect.cancel_operation manager operation_id)
;;

let start t ~binding ~queue_if_limited =
  let prepare t =
    let open Result.Let_syntax in
    let%bind manager, session = writable t in
    match session.observed_state with
    | Stopped -> Ok manager
    | _ -> Error (error Invalid_state ~retryable:false "the session is not stopped")
  in
  command t ~binding Start ~prepare ~on_accept:(note_session t) (fun manager ->
    C.Reconnect.start manager ~queue_if_limited)
;;

let detach t ~binding =
  let prepare t = Result.map (ready t) ~f:(fun (manager, _, _) -> manager) in
  command t ~binding Detach ~prepare (fun manager ->
    let result = C.Reconnect.detach manager in
    (match result with
     | Error { code = Conflict; retryable = true; _ } -> ()
     | Ok () ->
       close_manager t;
       set_view t Detached
     | Error failure ->
       close_manager t;
       set_view t (Failed failure));
    result)
;;

let history_page t ~binding ~position =
  let open Result.Let_syntax in
  let%bind () = check_binding t binding in
  let%bind manager, _, _ = ready t in
  let still_selected () =
    Binding.active binding && Option.exists t.manager ~f:(phys_equal manager)
  in
  let%bind selected = C.Reconnect.select manager ~still_selected in
  let current () = C.Reconnect.Selected.is_current selected in
  let read ~is_current _ =
    let%bind () = check_binding t binding in
    let%bind () = verify_admission t in
    if not (is_current ())
    then Error (closed ())
    else (
      let result = C.Reconnect.history_page manager ~position in
      (match result with
       | Error failure when is_access_error failure ->
         fence t failure;
         close_manager t
       | _ -> ());
      result)
  in
  admit_observation t ~binding ~still_current:current ~kind:History_read read
;;

type writer_reselection =
  | Reuse_writer
  | Reattach_writer

let verify_writer_reselection t ~binding ~expected ~require_writer ~still_selected =
  let module Lifecycle = P.Session_lifecycle in
  let open Result.Let_syntax in
  let reference = Lifecycle.Expected.reference expected in
  let%bind () = check_binding t binding in
  let%bind manager, _, _ = ready t in
  let%bind original =
    Result.of_option (C.Reconnect.command_observation manager) ~error:(closed ())
  in
  let%bind original_incarnation =
    Result.of_option
      t.observed
      ~error:(P.Error.invalid_request "The writer has no verified incarnation.")
  in
  let current () =
    Binding.active binding
    && still_selected ()
    && Option.exists t.manager ~f:(phys_equal manager)
    && Option.exists (C.Reconnect.command_observation manager) ~f:(fun observed ->
      phys_equal original.initialized_as observed.initialized_as
      && P.Id.Attachment.equal original.attachment.id observed.attachment.id)
  in
  let%bind selected = C.Reconnect.select manager ~still_selected:current in
  let current () = C.Reconnect.Selected.is_current selected in
  let read ~is_current _ =
    let%bind () = verify_admission t in
    let%bind observed, same_grant =
      with_connection t (fun connection initialized_as ->
        let%bind observed, _ =
          Borrowed_admission.inspect connection ~initialized_as reference
        in
        let%bind () = Borrowed_admission.compare_observed ~current:observed ~expected in
        let%bind () =
          Borrowed_admission.compare_observed
            ~current:observed
            ~expected:original_incarnation
        in
        let mode =
          Borrowed_admission.attachment_mode
            initialized_as.principal
            ~requested:Read_write
            ~require_writer
        in
        let writer_mode =
          match mode with
          | Ok Read_write ->
            P.Session.equal_attachment_mode original.attachment.mode Read_write
          | Ok Read_only | Error _ -> false
        in
        Ok
          ( observed
          , writer_mode
            && Borrowed_admission.same_grant original.initialized_as initialized_as ))
    in
    let%bind () = verify_admission t in
    if not (is_current ())
    then Error (closed ())
    else if not same_grant
    then Ok Reattach_writer
    else (
      (* The page proves the old attachment still exists. Its payload is not a
         replacement for the full live projection held by this controller. *)
      let page = C.Reconnect.history_page manager ~position:Latest in
      let%bind () = verify_admission t in
      let%bind page =
        match page with
        | Error ({ code = Permission_denied; _ } as failure) when is_current () ->
          (* The fresh connection proved active admission under this same grant,
             but the old physical attachment no longer authorizes the read.
             Keep its receipt custody for the verified reopen. *)
          fence t ~can_reconnect_verified:true failure;
          Error failure
        | result -> result
      in
      let fields =
        C.Reconnect.projection manager
        |> C.Projection.snapshot
        |> P.Public.Snapshot.fields
      in
      if not (is_current ())
      then Error (closed ())
      else if
        (not (Int.equal page.generation (Lifecycle.Expected.generation observed)))
        || Int64.(page.revision < Lifecycle.Expected.session_revision observed)
        || Int64.(page.latest_event_sequence > fields.latest_event_sequence)
      then
        Error
          (conflict "The conversation changed while opening. Select it again in Library.")
      else if Int64.(page.revision > fields.revision)
      then Ok Reattach_writer
      else Ok Reuse_writer)
  in
  admit_observation t ~binding ~still_current:current ~kind:Selected_observation read
;;

let retry_attachment_on t ~binding ~can_dispatch =
  let target () =
    match current t with
    | Created_unattached (reference, _) when not (has_pending_attachment t) ->
      Ok (reference, true)
    | Unattached (reference, _) when not (has_pending_attachment t) ->
      Ok (reference, false)
    | Created_unattached _ | Unattached _ -> Error (unresolved ())
    | Access_fenced failure -> Error failure
    | _ ->
      Error (error Invalid_state ~retryable:false "no unfinished attachment is selected")
  in
  let open Result.Let_syntax in
  let%bind () = check_binding t binding in
  let%bind () = can_dispatch () in
  let%bind _ = target () in
  admit t ~binding (fun client_scope ->
    match target (), can_dispatch () with
    | Error failure, _ | _, Error failure -> Outcome.Rejected failure
    | Ok (target, created), Ok () ->
      attach_reference t ~can_dispatch ~client_scope target ~created)
;;

let retry_attachment ?(can_dispatch = fun () -> Ok ()) t ~binding =
  retry_attachment_on t ~binding ~can_dispatch
;;

let retry_selected_attachment t ~view ~receipt_binding =
  retry_attachment_on t ~binding:receipt_binding ~can_dispatch:(fun () ->
    check_binding t view)
;;

let read_receipt_fresh t token =
  with_connection t (fun connection _ ->
    let open Result.Let_syntax in
    let original = Pending.original token in
    let%bind () = C.Connection.adopt_pending connection [ original ] in
    C.Connection.reconcile connection original)
;;

let read_receipt t (token : Pending.t) =
  let%bind.Result () = verify_admission t in
  let fresh () = read_receipt_fresh t token in
  match t.manager with
  | Some manager ->
    (match C.Reconnect.status manager with
     | Connected -> C.Reconnect.reconcile manager (Pending.original token)
     | Failed _ ->
       close_manager t;
       fresh ()
     | Disconnected | Reconnecting _ ->
       Error
         (error Interrupted ~retryable:true "wait for the verified session connection"))
  | None -> fresh ()
;;

let accept_receipt t token receipt =
  let open Result.Let_syntax in
  let%map settlement =
    Session_intent.accept t.intents token ~reference:t.reference receipt
  in
  let update_attachment reason =
    let created =
      match current t with
      | Created_unattached _ -> true
      | _ -> false
    in
    Option.iter t.reference ~f:(fun target -> set_unattached t target ~created reason)
  in
  (match settlement with
   | Unresolved -> ()
   | Settled ->
     (match Pending.prompt_upgrade token, receipt with
      | _, Committed (Accepted_run { receipt; _ }) ->
        note_accepted t ~revision:receipt.session_revision ~sequence:0L
      | Some _, Committed (Session_mutation { mutation; _ }) ->
        note_accepted
          t
          ~revision:mutation.revision
          ~sequence:mutation.latest_event_sequence
      | _ -> ());
     set_view t (current t)
   | Failed (mutation, failure) ->
     (match mutation, current t with
      | Create, _ -> set_view t (Failed failure)
      | (Attach | Guarded_attach), Created_unattached (target, _) ->
        set_view t (Created_unattached (target, Some failure))
      | (Attach | Guarded_attach), _ -> set_view t (Failed failure)
      | _ -> set_view t (current t))
   | Recovered_create session_id ->
     let target = reference t session_id in
     t.reference <- Some target;
     set_view t (Created_unattached (target, None))
   | Recovered_attach -> update_attachment None
   | Recovered_detach ->
     close_manager t;
     set_view t Detached);
  receipt
;;

let reconcile t ~binding token =
  let open Result.Let_syntax in
  let%bind () = check_binding t binding in
  if not (Session_intent.contains t.intents token)
  then Error (P.Error.invalid_request "the original command is no longer pending here")
  else (
    match t.work with
    | Checking (current, response) when phys_equal current token ->
      Ok (Request.create binding response)
    | Running | Checking _ -> Error (conflict "a session command is already in progress")
    | Idle ->
      let response, resolve = Eio.Promise.create () in
      Ok
        (schedule
           t
           ~binding
           ~work:(Checking (token, response))
           ~response
           ~resolve
           (fun _ ->
              if is_fenced t
              then
                Error (error Permission_denied ~retryable:false "session access changed")
              else (
                let%bind receipt = read_receipt t token in
                accept_receipt t token receipt))))
;;

let reconcile_removal t ~binding original =
  let open Result.Let_syntax in
  let%bind () = check_owner_binding t binding in
  if
    not
      (Pending.is_delete original ~policy:Remove
       && Session_intent.contains t.intents original)
  then Error (P.Error.invalid_request "the original removal is no longer pending here")
  else (
    let%bind request =
      admit t ~binding (fun _ ->
        let%bind () = verify_admission t in
        let%bind receipt = read_receipt_fresh t original in
        accept_receipt t original receipt)
    in
    Result.of_option
      (Request.await_custody request ~for_binding:binding)
      ~error:(closed ())
    |> Result.join)
;;

let verify_command_navigation t ~binding =
  let open Result.Let_syntax in
  let%bind () = check_binding t binding in
  let%bind _ = ready t in
  let%bind () = verify_admission t in
  check_binding t binding
;;

let dispatch_desktop_control t ~view ~receipt_binding control =
  let open Result.Let_syntax in
  let%bind mutation =
    match C.Session_commands.Control.id control with
    | Continue -> Ok Mutation.Continue_history
    | Cancel -> Ok Cancel
    | _ -> Error (P.Error.invalid_request "This control is unavailable on the desktop.")
  in
  let prepare t =
    let%bind () = check_binding t view in
    let%map manager, _ = writable t in
    manager
  in
  let on_accept = function
    | C.Session_commands.Control.Outcome.Continued receipt ->
      note_accepted
        t
        ~revision:receipt.mutation.revision
        ~sequence:receipt.mutation.latest_event_sequence
    | Cancellation_requested session | Compacted session -> note_session t session
  in
  command t ~binding:receipt_binding mutation ~prepare ~on_accept (fun manager ->
    C.Session_commands.Control.execute_reconnecting control manager)
;;

module Selected = struct
  module Client = C.Reconnect.Selected

  type controller = t

  type t =
    { controller : controller
    ; binding : Binding.t
    ; client : Client.t
    }

  let acquire_if controller ~binding ~eligible =
    let open Result.Let_syntax in
    let%bind () = check_binding controller binding in
    let%bind manager, _, _ = ready controller in
    let still_selected () =
      Binding.active binding
      && eligible ()
      && Option.exists controller.manager ~f:(phys_equal manager)
      &&
      match current controller with
      | Ready _ -> true
      | _ -> false
    in
    let%map client = C.Reconnect.select manager ~still_selected in
    { controller; binding; client }
  ;;

  let acquire controller ~binding =
    acquire_if controller ~binding ~eligible:(fun () -> true)
  ;;

  let acquire_current controller ~binding ~still_selected =
    let%map.Result selected = acquire_if controller ~binding ~eligible:still_selected in
    let client =
      Client.with_dispatch_verification selected.client ~verify:(fun () ->
        verify_admission controller)
    in
    { selected with client }
  ;;

  let reference t = Client.reference t.client
  let generation t = Client.generation t.client
  let attachment_id t = Client.attachment_id t.client
  let is_current t = Client.is_current t.client
  let can_write t command = Client.can_write t.client command
  let can_inspect_full_history t = Client.can_inspect_full_history t.client

  let can_review_prompt_upgrade t =
    Result.is_ok (Client.can_review_prompt_upgrade t.client)
  ;;

  let read_using t ~wait command =
    let%bind.Result () = Client.can_read t.client in
    let still_current () = is_current t in
    let run ~is_current _ =
      let%bind.Result () = verify_admission t.controller in
      if is_current () then Client.read t.client command else Error (closed ())
    in
    if wait
    then
      admit_observation
        t.controller
        ~binding:t.binding
        ~still_current
        ~kind:Selected_observation
        run
    else
      admit t.controller ~binding:t.binding ~still_current (run ~is_current:still_current)
  ;;

  let read t command = read_using t ~wait:false command
  let read_when_available t command = read_using t ~wait:true command

  let mutation (type a) (command : a Client.write) =
    match command with
    | Start _ -> Mutation.Start
    | Stop_gracefully _ -> Mutation.Stop
    | Cancel_operation _ -> Mutation.Cancel
    | Send _ -> Mutation.Send
    | Cancel_pending _ -> Cancel_pending
    | Replace_pending _ -> Replace_pending
    | Edit_history { edit; _ } ->
      Edit_history
        { id = P.History_edit.history_id edit
        ; expected_content_revision = P.History_edit.expected_content_revision edit
        ; mode = P.History_edit.mode edit
        }
    | Continue_history _ -> Continue_history
    | Update_configuration { revision; _ } ->
      Update_configuration { expected_revision = revision }
    | Upgrade_prompt { generation; revision; prompt_id; target_revision; _ } ->
      Upgrade_prompt { generation; revision; prompt_id; target = target_revision }
    | Update_metadata _ -> Update_metadata
    | Update_organization _ -> Update_organization
    | Respond_permission { id; _ } -> Respond_permission id
    | Start_run _ -> Start_run
  ;;

  let note_selected (type a) t (command : a Client.write) (value : a) =
    match command with
    | Send _ -> note_message t value
    | Start _ -> note_session t value
    | Stop_gracefully _ -> note_session t value
    | Cancel_operation _ -> note_session t value
    | Upgrade_prompt _ ->
      note_accepted t ~revision:value.revision ~sequence:value.latest_event_sequence
    | Cancel_pending _
    | Replace_pending _
    | Edit_history _
    | Continue_history _
    | Update_configuration _
    | Update_metadata _
    | Update_organization _
    | Respond_permission _ -> ()
    | Start_run _ -> note_accepted t ~revision:value.session_revision ~sequence:0L
  ;;

  let write_if
        t
        ~admitted
        ?receipt_binding
        ?(on_prepare = ignore)
        ?(on_accept = ignore)
        command
    =
    let open Result.Let_syntax in
    let kind = mutation command in
    if not (admitted ())
    then Error (unresolved ())
    else (
      let binding, still_current =
        match receipt_binding with
        | None -> t.binding, Some (fun () -> is_current t)
        | Some binding -> binding, None
      in
      let%bind () = check_binding t.controller binding in
      let%bind prepared = Client.prepare t.client command in
      let key = Client.key prepared in
      on_prepare key;
      admit t.controller ~binding ?still_current (fun _ ->
        match verify_admission t.controller with
        | Error failure -> Outcome.Rejected failure
        | Ok () when not (admitted ()) -> Outcome.Rejected (unresolved ())
        | Ok () ->
          let before = Client.pending_commands t.client in
          run_mutation t.controller (fun () ->
            let result = Client.execute prepared in
            Result.iter result ~f:(fun result ->
              note_selected t.controller command result;
              on_accept result);
            settle_command
              t.controller
              kind
              ~key
              ~before
              ~pending:(fun () -> Client.pending_commands t.client)
              result)))
  ;;

  let detach t ~receipt_binding =
    let open Result.Let_syntax in
    let controller = t.controller in
    let%bind () = check_binding controller receipt_binding in
    let%bind _ = writable controller in
    if has_pending controller Detach
    then Error (unresolved ())
    else
      admit controller ~binding:receipt_binding (fun _ ->
        match verify_admission controller with
        | Error failure -> Outcome.Rejected failure
        | Ok () ->
          let before = Client.pending_commands t.client in
          run_mutation controller (fun () ->
            let result = Client.detach t.client in
            let outcome =
              settle_command
                controller
                Detach
                ~before
                ~pending:(fun () -> Client.pending_commands t.client)
                result
            in
            (match outcome with
             | Accepted () ->
               close_manager controller;
               set_view controller Detached
             | Rejected _ | Uncertain _ -> ());
            outcome))
  ;;

  let await_detach request ~for_binding = Request.await_custody request ~for_binding
  let await_delete request ~for_binding = Request.await_custody request ~for_binding

  let delete t ~receipt_binding ~expected_revision ~policy =
    let open Result.Let_syntax in
    let controller = t.controller in
    let%bind () = check_binding controller receipt_binding in
    let%bind _ = writable controller in
    if has_pending controller (Delete Archive) || has_pending controller (Delete Remove)
    then Error (unresolved ())
    else
      admit controller ~binding:receipt_binding (fun _ ->
        match verify_admission controller with
        | Error failure -> Outcome.Rejected failure
        | Ok () ->
          let before = Client.pending_commands t.client in
          run_mutation controller (fun () ->
            let result = Client.delete t.client ~expected_revision ~policy in
            let outcome =
              settle_command
                controller
                (Delete policy)
                ~before
                ~pending:(fun () -> Client.pending_commands t.client)
                result
            in
            (match outcome with
             | Accepted _ ->
               close_manager controller;
               set_view controller Detached
             | Rejected _ | Uncertain _ -> ());
            outcome))
  ;;

  let write t ?receipt_binding ?on_prepare ?on_accept command =
    write_if
      t
      ~admitted:(fun () -> not (has_pending t.controller (mutation command)))
      ?receipt_binding
      ?on_prepare
      ?on_accept
      command
  ;;

  let send_separately
        t
        ~reviewed
        ~still_confirmed
        ?on_prepare
        ~receipt_binding
        ~on_accept
        timing
        content
    =
    let admitted () =
      let outstanding =
        List.filter (Session_intent.all t.controller.intents) ~f:Pending.is_send
      in
      (* Each token identifies one original retained command. A receipt settlement
         or another lost reply invalidates the review of that exact set. *)
      (not t.controller.unverified_command)
      && (not (List.is_empty reviewed))
      && List.for_all reviewed ~f:(List.mem outstanding ~equal:phys_equal)
      && List.for_all outstanding ~f:(List.mem reviewed ~equal:phys_equal)
      && still_confirmed ()
    in
    (* The physical connection may wait for its request lock after preparation.
       Its selected lane rechecks this consent under that lock before writing. *)
    let%bind.Result () = if admitted () then Ok () else Error (unresolved ()) in
    let%bind.Result guarded =
      acquire_if t.controller ~binding:t.binding ~eligible:(fun () ->
        is_current t && admitted ())
    in
    write_if
      guarded
      ~admitted
      ~receipt_binding
      ?on_prepare
      ~on_accept
      (Client.Send (timing, content))
  ;;

  let goals t = Client.goals t.client
  let fresh_runs t = Client.fresh_runs t.client
  let recurrences t = Client.recurrences t.client
  let instructions t = Client.instructions t.client
  let runs t = Client.runs t.client
  let recovery_windows t = Client.recovery_windows t.client
end
