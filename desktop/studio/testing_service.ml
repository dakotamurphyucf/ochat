open! Core
module Protocol = Agent_protocol
module Developer = Protocol.Developer_common
module Wire = Protocol.Developer_wire
module Client = Agent_client.Developer_connection
module Connection = Agent_client.Connection
module Context = Protocol.Authoring.Context
open Testing_state
module Plan = Testing_state.Plan
module Attempt = Testing_state.Attempt
module Receipt_link = Testing_state.Receipt_link
module Activity = Testing_state.Activity

module Snapshot = struct
  include Testing_state.Snapshot

  let unavailable = { (create ~allowed:[]) with online = false }
end

type endpoint =
  { connection : Connection.t
  ; initialization : Protocol.Initialize.Response.t
  ; authoring : Agent_client.Authoring.t
  ; developer : Client.t
  ; mutable events : bool
  ; mutable watched : Developer.Lookup.t option
  }

type t =
  { mutex : Eio.Mutex.t
  ; mutable endpoint : endpoint
  ; mutable snapshot : Snapshot.t
  ; mutable changed : unit Eio.Promise.t * unit Eio.Promise.u
  ; mutable observer_wake : unit Eio.Promise.t * unit Eio.Promise.u
  ; mutable needs_observation : bool
  ; mutable observer_running : bool
  }

let error code message = Protocol.Error.create code ~message ~retryable:false ()
let unavailable message = error Protocol.Error.Invalid_state message

let supports endpoint method_ =
  Developer.Capabilities.supports (Client.capabilities endpoint.developer) method_
;;

let allowed_kinds endpoint =
  let kinds =
    [ Developer.Kind.Check, Protocol.Scope.Developer_check
    ; Fixture_run, Developer_fixture_run
    ; Live_run, Developer_live_run
    ]
  in
  List.filter_map kinds ~f:(fun (kind, scope) ->
    Option.some_if
      (supports endpoint Submit
       && Protocol.Principal.has_scope endpoint.initialization.principal scope)
      kind)
;;

let create_endpoint ?authoring connection =
  let open Result.Let_syntax in
  let%bind initialization =
    Connection.initialization connection
    |> Result.of_option ~error:(unavailable "Testing requires an initialized connection")
  in
  let%bind authoring =
    match authoring with
    | Some authoring -> Ok authoring
    | None -> Agent_client.Authoring.create connection
  in
  let%bind developer = Client.create connection in
  if
    Agent_client.Authoring.is_on_connection authoring connection
    && Option.exists (Connection.initialization connection) ~f:(phys_equal initialization)
  then (
    let events =
      List.mem
        initialization.enabled_features
        Developer.Features.events
        ~equal:String.equal
      && Developer.Capabilities.supports (Client.capabilities developer) Watch
    in
    Ok { connection; initialization; authoring; developer; events; watched = None })
  else
    Error
      (error Lease_stale "The Testing authoring client belongs to another initialization")
;;

let create ?authoring connection =
  let open Result.Let_syntax in
  let%map endpoint = create_endpoint ?authoring connection in
  { mutex = Eio.Mutex.create ()
  ; endpoint
  ; snapshot = Snapshot.create ~allowed:(allowed_kinds endpoint)
  ; changed = Eio.Promise.create ()
  ; observer_wake = Eio.Promise.create ()
  ; needs_observation = false
  ; observer_running = false
  }
;;

let with_lock t f =
  match
    Eio.Mutex.use_rw t.mutex ~protect:false (fun () ->
      match f () with
      | value -> Ok value
      | exception (Eio.Cancel.Cancelled _ as exn) ->
        Error (exn, Stdlib.Printexc.get_raw_backtrace ()))
  with
  | Ok value -> value
  | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
;;

let wake_observer t =
  t.needs_observation <- true;
  ignore (Eio.Promise.try_resolve (snd t.observer_wake) () : bool)
;;

let publish t snapshot =
  let _, previous = t.changed in
  t.snapshot <- snapshot;
  t.changed <- Eio.Promise.create ();
  ignore (Eio.Promise.try_resolve previous () : bool)
;;

let set_activity t activity = publish t { t.snapshot with activity }
let snapshot t = t.snapshot
let receipt_origin t = t.endpoint.initialization
let is_on_connection t connection = phys_equal t.endpoint.connection connection

let await_after t previous =
  if phys_equal t.snapshot previous then Eio.Promise.await (fst t.changed)
;;

let accept_observed t ~attempt view =
  publish t (Testing_state.accept_observed t.snapshot ~attempt view)
;;

let same_origin (a : Protocol.Initialize.Response.t) (b : Protocol.Initialize.Response.t) =
  Protocol.Id.Server.equal a.server_id b.server_id
  && Protocol.Id.Principal.equal a.principal.id b.principal.id
  && String.equal a.principal.authentication_kind b.principal.authentication_kind
;;

let reconnect ?authoring t ~connection =
  with_lock t (fun () ->
    let open Result.Let_syntax in
    let%bind initialization =
      Connection.initialization connection
      |> Result.of_option ~error:(unavailable "Testing reconnect requires initialization")
    in
    if not (same_origin initialization t.endpoint.initialization)
    then Error (error Permission_denied "Testing reconnect changed the host or principal")
    else if phys_equal t.endpoint.connection connection
    then Error (unavailable "Testing reconnect requires a fresh physical connection")
    else (
      let%bind next = create_endpoint ?authoring connection in
      let%map () =
        Client.adopt_pending next.developer (Client.pending_submits t.endpoint.developer)
      in
      t.endpoint <- next;
      publish t (Testing_state.reconnected t.snapshot ~allowed:(allowed_kinds next));
      wake_observer t))
;;

let disconnected t ~connection =
  if phys_equal t.endpoint.connection connection && t.snapshot.online
  then (
    publish t { t.snapshot with online = false };
    wake_observer t)
;;

let open_capture_checked t ~request ~selection ~target ~entrypoint ~verify =
  with_lock t (fun () ->
    Run_capture.open_checked
      t.endpoint.authoring
      ~request
      ~selection
      ~target
      ~entrypoint
      ~verify)
;;

let open_capture t ~request ~selection ~target ~entrypoint =
  open_capture_checked t ~request ~selection ~target ~entrypoint ~verify:(fun _ _ ->
    Ok ())
;;

let can_submit t kind = Snapshot.can_submit t.snapshot kind

let retains_capture t capture =
  let activity = Snapshot.activity t.snapshot in
  Activity.blocks_submission activity
  &&
  match activity with
  | Submitting attempt | Submission_unknown { attempt; _ } | Tracked { attempt; _ } ->
    Run_capture.Summary.equal (Run_capture.summary capture) (Attempt.capture attempt)
  | Idle | Rejected _ -> false
;;

let build_submit t ~capture plan =
  let open Result.Let_syntax in
  let kind = Plan.kind plan in
  let%bind () =
    if can_submit t kind
    then Ok ()
    else
      Error
        (error Permission_denied "This host does not permit the selected Testing mode")
  in
  let endpoint = t.endpoint in
  let limits = Client.capabilities endpoint.developer |> Developer.Capabilities.limits in
  let%bind route =
    Run_capture.route
      capture
      ~authoring:endpoint.authoring
      ~limits:(Developer.Limits.request limits)
  in
  let summary = Run_capture.summary capture in
  let input, fixtures, prompt, workspace =
    match plan with
    | Plan.Check -> `Null, None, None, None
    | Fixture { input; fixtures } -> input, Some fixtures, None, None
    | Live { input; prompt; workspace } -> input, None, Some prompt, Some workspace
  in
  let run_id = Protocol.Id.Developer_run.create () in
  let%bind key =
    Protocol.Id.Transaction.create ()
    |> Protocol.Id.Transaction.to_string
    |> Protocol.Idempotency_key.of_string
  in
  let%map submit =
    Developer.Submit.create
      ~limits
      ~run_id
      ~key
      ~kind
      ~route
      ~target:summary.target
      ~prompt
      ~workspace
      ~entrypoint:summary.entrypoint
      ~input
      ~fixtures
      ~requested_execution:None
      ~requested_max_output_bytes:None
  in
  let lookup = Developer.Lookup.create ~run_id ~key in
  let principal = endpoint.initialization.principal.id in
  { Attempt.lookup; capture = summary; principal; kind }, submit
;;

let pending_for endpoint lookup =
  List.find (Client.pending_submits endpoint.developer) ~f:(fun pending ->
    let identity = Client.pending_identity pending in
    same_lookup lookup (Developer.Lookup.create ~run_id:identity.run_id ~key:identity.key))
;;

let submit_error t attempt cause =
  if Option.is_some (pending_for t.endpoint attempt.Attempt.lookup)
  then set_activity t (Submission_unknown { attempt; error = cause; observed = None })
  else set_activity t (Rejected (attempt, cause));
  Error cause
;;

let run_preserving_interrupt ~on_cancel f =
  match f () with
  | value -> value
  | exception (Eio.Cancel.Cancelled _ as exn) ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    Eio.Cancel.protect on_cancel;
    Exn.raise_with_original_backtrace exn backtrace
;;

let interrupted = error Protocol.Error.Interrupted "The original request was interrupted"

let submit ?(admit = fun () -> true) t ~capture plan =
  with_lock t (fun () ->
    let open Result.Let_syntax in
    if Activity.blocks_submission t.snapshot.activity
    then
      Error (unavailable "Resolve the current Testing operation before starting another")
    else (
      let%bind attempt, submit = build_submit t ~capture plan in
      let%bind () =
        if admit ()
        then Ok ()
        else Error (error Conflict "The selected Testing capture or runtime changed.")
      in
      set_activity t (Submitting attempt);
      let on_cancel () = ignore (submit_error t attempt interrupted : (unit, _) result) in
      run_preserving_interrupt ~on_cancel (fun () ->
        match Client.send t.endpoint.developer (Wire.Request.Submit submit) with
        | Ok (Submit view) when matches_view attempt view ->
          accept_observed t ~attempt view;
          wake_observer t;
          Ok ()
        | Ok _ ->
          submit_error t attempt (unavailable "Testing Submit receipt changed identity")
        | Error cause -> submit_error t attempt cause)))
;;

let read_original t lookup =
  with_lock t (fun () ->
    let open Result.Let_syntax in
    match t.snapshot.activity, pending_for t.endpoint lookup with
    | Submission_unknown { attempt; error; observed = previous }, Some pending
      when same_lookup attempt.lookup lookup ->
      let%bind observed = Client.observe_pending t.endpoint.developer pending in
      (match observed with
       | Some view
         when (not (matches_view attempt view))
              || not
                   (Option.for_all previous ~f:(fun original ->
                      same_execution original view)) ->
         Error (unavailable "The historical receipt changed identity")
       | _ ->
         let observed = Option.first_some observed previous in
         set_activity t (Submission_unknown { attempt; error; observed });
         Ok ())
    | _ -> Error (unavailable "There is no unresolved Testing Submit for this receipt"))
;;

let retry_original t lookup =
  with_lock t (fun () ->
    let open Result.Let_syntax in
    match t.snapshot.activity, pending_for t.endpoint lookup with
    | Submission_unknown { attempt; observed; _ }, Some pending
      when same_lookup attempt.lookup lookup ->
      let%bind view = Client.retry_pending t.endpoint.developer pending in
      if
        matches_view attempt view
        && Option.for_all observed ~f:(fun original -> same_execution original view)
      then (
        accept_observed t ~attempt view;
        wake_observer t;
        Ok ())
      else Error (unavailable "The retried receipt changed identity")
    | _ -> Error (unavailable "There is no unresolved Testing Submit for this receipt"))
;;

let cancel t lookup =
  with_lock t (fun () ->
    let open Result.Let_syntax in
    match t.snapshot.activity with
    | Tracked { attempt; view; _ }
      when same_lookup attempt.lookup lookup && not (is_terminal view) ->
      set_activity t (Tracked { attempt; view; observation = Cancelling });
      let unconfirmed cause =
        set_activity
          t
          (Tracked { attempt; view; observation = Cancellation_unconfirmed cause });
        wake_observer t;
        Error cause
      in
      let on_cancel () = ignore (unconfirmed interrupted : (unit, _) result) in
      run_preserving_interrupt ~on_cancel (fun () ->
        match Client.send t.endpoint.developer (Wire.Request.Cancel_and_wait lookup) with
        | Ok (Cancel_and_wait settled)
          when matches_view attempt settled && same_execution view settled ->
          accept_observed t ~attempt settled;
          wake_observer t;
          Ok ()
        | Ok _ -> unconfirmed (unavailable "The cancellation receipt changed identity")
        | Error cause -> unconfirmed cause)
    | _ -> Error (unavailable "There is no admitted Testing operation to cancel"))
;;

let notify t ~connection envelope =
  if not (phys_equal t.endpoint.connection connection && t.snapshot.online)
  then Ok ()
  else
    let open Result.Let_syntax in
    let%map change = Client.change_of_notification t.endpoint.developer envelope in
    match change, t.snapshot.activity with
    | ( Some { kind = Command_changed | Resync_required; run_id; key }
      , Tracked { attempt; view; _ } )
      when (not (is_terminal view))
           && same_lookup attempt.lookup (Developer.Lookup.create ~run_id ~key) ->
      wake_observer t
    | _ -> ()
;;

let unwatch endpoint ~keeping =
  match endpoint.watched with
  | Some lookup when not (Option.exists keeping ~f:(same_lookup lookup)) ->
    endpoint.watched <- None;
    if supports endpoint Unwatch
    then
      ignore
        (Client.send endpoint.developer (Wire.Request.Unwatch lookup) : (_, _) result)
  | _ -> ()
;;

let read_view endpoint lookup =
  if endpoint.events && Option.is_none endpoint.watched
  then (
    (* Watch may have been accepted before an Observe response failed. Retain
       its key for teardown even when observation must fall back to polling. *)
    endpoint.watched <- Some lookup;
    match Client.watch_and_observe endpoint.developer lookup with
    | Ok _ as observed -> observed
    | Error _ as failure ->
      endpoint.events <- false;
      failure)
  else (
    match Client.send endpoint.developer (Wire.Request.Observe lookup) with
    | Ok (Observe observed) -> Ok observed
    | Ok _ -> Error (unavailable "Testing Observe returned another method")
    | Error _ as failure -> failure)
;;

let refresh t =
  with_lock t (fun () ->
    let endpoint = t.endpoint in
    match t.snapshot.activity with
    | _ when not t.snapshot.online -> ()
    | Tracked { attempt; view; observation } when not (is_terminal view) ->
      let lookup = attempt.lookup in
      unwatch endpoint ~keeping:(Some lookup);
      let unavailable cause =
        let observation =
          match observation with
          | Activity.Cancellation_unconfirmed _ -> observation
          | _ -> Observation_unavailable cause
        in
        set_activity t (Tracked { attempt; view; observation })
      in
      (match read_view endpoint lookup with
       | Ok (Some observed)
         when matches_view attempt observed && same_execution view observed ->
         if is_terminal observed
         then (
           accept_observed t ~attempt observed;
           unwatch endpoint ~keeping:None)
         else (
           match observation with
           | Cancellation_unconfirmed _ ->
             set_activity t (Tracked { attempt; view = observed; observation })
           | _ -> accept_observed t ~attempt observed)
       | Ok _ ->
         unavailable
           (error Operation_not_found "The current Testing receipt is unavailable")
       | Error cause -> unavailable cause)
    | _ -> unwatch endpoint ~keeping:None)
;;

let should_poll t =
  match t.snapshot.activity with
  | Tracked { view; observation; _ } when t.snapshot.online && not (is_terminal view) ->
    (not t.endpoint.events)
    ||
      (match observation with
      | Observation_unavailable _ | Cancellation_unconfirmed _ -> true
      | Current | Cancelling -> false)
  | _ -> false
;;

let run_observer t ~clock =
  if t.observer_running then invalid_arg "Testing already has a status observer";
  t.observer_running <- true;
  Exn.protect
    ~finally:(fun () -> t.observer_running <- false)
    ~f:(fun () ->
      while true do
        let wake = fst t.observer_wake in
        if not t.needs_observation
        then
          if should_poll t
          then
            Eio.Fiber.first
              (fun () -> Eio.Promise.await wake)
              (fun () -> Eio.Time.sleep clock 0.5)
          else Eio.Promise.await wake;
        t.needs_observation <- false;
        t.observer_wake <- Eio.Promise.create ();
        refresh t
      done)
;;
