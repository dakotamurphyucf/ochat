open! Core
module P = Agent_protocol
module B = P.Authoring_bundle.Bundle
module C = Agent_client.Connection
module Runtime = Ochat_desktop_session.Session_runtime
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Publication = Studio_publication
module Testing = Studio_testing.Testing_service
module Run = Studio_testing.Run_capture

module View = struct
  type stage =
    | Dispatching
    | Outcome_unknown
    | Staging
    | Validating
    | Published of P.Id.Authoring_bundle.t
    | Ready of P.Id.Authoring_bundle.t
    | Rejected
    | Expired

  type t =
    { stage : stage
    ; revision : Chatml_source.Digest.t
    ; original_key : P.Idempotency_key.t option
    ; message : string option
    ; busy : bool
    ; has_ready : bool
    ; can_review_independent : bool
    }
end

type binding =
  { receipt : B.Receipt.t
  ; publication : Publication.t
  ; approval_epoch : int
  ; connection : C.t
  ; testing : Testing.t option
  ; run : Run.t
  ; retire : unit Eio.Promise.u
  }

type verified =
  { summary : Run.Summary.t
  ; can_check : bool
  ; label : string
  }

type t =
  { runtime : Runtime.t
  ; scope : Scope.t
  ; clock : float Eio.Time.clock_ty Eio.Time.clock
  ; original : C.t
  ; parent : P.Authoring.Context.Expected.t
  ; changed : unit -> unit
  ; mutable reviewing : Chatml_source.Digest.t option
  ; mutable attempt : Publication.t option
  ; mutable original_interrupted : bool
  ; mutable previous_uncommitted : P.Idempotency_key.t option
  ; mutable ready : binding option
  ; mutable error : P.Error.t option
  ; mutable busy : bool
  ; mutable show_stage : bool
  }

let create ~runtime ~scope ~clock ~original ~parent ~changed =
  { runtime
  ; scope
  ; clock
  ; original
  ; parent
  ; changed
  ; reviewing = None
  ; attempt = None
  ; original_interrupted = false
  ; previous_uncommitted = None
  ; ready = None
  ; error = None
  ; busy = false
  ; show_stage = false
  }
;;

let error code message = P.Error.create code ~message ~retryable:false ()
let interrupted = error Interrupted "The publication request was interrupted."
let changed = error Conflict "The selected working copy or runtime changed."

let error_label (error : P.Error.t) =
  match error.code with
  | Permission_denied | Unauthenticated ->
    "The runtime did not authorize this publication step. Review its connection and \
     grants."
  | Lease_stale ->
    "The original context expired. Check the original status before reviewing new \
     authority."
  | Interrupted | Server_shutting_down ->
    "The runtime connection was interrupted. Check the original request after \
     reconnecting."
  | Invalid_request | Conflict -> error.message
  | _ -> "The runtime could not complete this publication step."
;;

let testing_online binding testing =
  Option.is_some (C.initialization binding.connection)
  && Testing.is_on_connection testing binding.connection
  && Testing.Snapshot.online (Testing.snapshot testing)
;;

let ready ?approval_epoch t receipt =
  Option.exists t.ready ~f:(fun current ->
    Option.is_some (C.initialization current.connection)
    && Option.for_all current.testing ~f:(testing_online current)
    && Option.for_all approval_epoch ~f:(Int.equal current.approval_epoch)
    && B.Receipt.equal receipt current.receipt)
;;

let independent_available t attempt =
  Option.is_none t.previous_uncommitted
  &&
  match Publication.state attempt with
  | Observed (Staging _) ->
    t.original_interrupted
    || Option.exists t.error ~f:(fun error -> P.Error.equal_code error.code Lease_stale)
  | _ -> false
;;

let testing_blocks_replacement t =
  Option.exists t.ready ~f:(fun binding ->
    Option.exists binding.testing ~f:(fun testing ->
      Testing.Activity.blocks_submission
        (Testing.Snapshot.activity (Testing.snapshot testing))))
;;

let can_review t ~independent =
  (not t.busy)
  && (not (testing_blocks_replacement t))
  &&
  if independent
  then Option.exists t.attempt ~f:(independent_available t)
  else
    Option.for_all t.attempt ~f:(fun attempt ->
      match Publication.state attempt with
      | Observed (Rejected _ | Expired) -> true
      | Observed (Published receipt) -> ready t receipt
      | Not_started -> true
      | Outcome_unknown _ | Observed (Staging _ | Validating) -> false)
;;

let stage t ~approval_epoch (attempt : Publication.t) : View.stage =
  match Publication.state attempt with
  | Not_started -> if t.busy then View.Dispatching else View.Rejected
  | Outcome_unknown _ -> Outcome_unknown
  | Observed (Rejected _) -> Rejected
  | Observed (Staging _) -> Staging
  | Observed Validating -> Validating
  | Observed Expired -> Expired
  | Observed (Published receipt) ->
    let id = B.Receipt.bundle_id receipt in
    if ready ~approval_epoch t receipt then Ready id else Published id
;;

let view t ~approval_epoch =
  if not t.show_stage
  then None
  else (
    let observed =
      match t.reviewing with
      | Some revision ->
        Some ((if t.busy then View.Dispatching else View.Rejected), revision, None)
      | None ->
        Option.map t.attempt ~f:(fun attempt ->
          ( stage t ~approval_epoch attempt
          , Publication.revision attempt
          , Some (Publication.key attempt) ))
    in
    Option.map observed ~f:(fun (stage, revision, original_key) ->
      { View.stage
      ; revision
      ; original_key
      ; message = Option.map t.error ~f:error_label
      ; busy = t.busy
      ; has_ready = Option.is_some t.ready
      ; can_review_independent = can_review t ~independent:true
      }))
;;

let authorize t current () =
  let open Result.Let_syntax in
  let%bind () = if current () then Ok () else Error changed in
  let%bind () = Runtime.verify t.runtime in
  if current () then Ok () else Error changed
;;

let finish t result =
  t.busy <- false;
  t.error <- Result.error result;
  t.changed ()
;;

let start ?(eligible = fun () -> true) ?(admit = ignore) t ~current ~f =
  Effect.of_thunk (fun () ->
    if (not t.busy) && eligible () && current ()
    then (
      admit ();
      t.busy <- true;
      t.show_stage <- true;
      t.error <- None;
      t.changed ();
      match
        Scope.start
          t.scope
          ~f:(fun () -> f (authorize t current))
          ~on_result:(fun result ->
            Effect.of_thunk (fun () ->
              finish t (Result.map_error result ~f:(fun _ -> interrupted) |> Result.join)))
      with
      | Ok _ -> ()
      | Error _ -> finish t (Error interrupted)))
;;

let fresh t ~f =
  let open Result.Let_syntax in
  let%bind connection, _ =
    Runtime.connect_studio t.runtime
    |> Result.map_error ~f:(function Unavailable error | Authority_changed error -> error)
  in
  Exn.protect
    ~finally:(fun () -> Eio.Cancel.protect (fun () -> C.close connection))
    ~f:(fun () -> f connection)
;;

let request_key () =
  P.Id.Transaction.create () |> P.Id.Transaction.to_string |> P.Idempotency_key.of_string
;;

let publish t saved ~independent ~current ~verify_saved =
  start
    ~eligible:(fun () -> can_review t ~independent)
    ~admit:(fun () -> t.reviewing <- Some (Publication.Saved.fingerprint saved))
    t
    ~current
    ~f:(fun authorize ->
      let open Result.Let_syntax in
      let%bind () = authorize () in
      let%bind () = verify_saved () |> Result.map_error ~f:(error Conflict) in
      let%bind () = authorize () in
      let%bind begin_key = request_key () in
      let%bind commit_key = request_key () in
      let start connection parent =
        let%bind attempt =
          Publication.prepare saved ~connection ~parent ~begin_key ~commit_key
        in
        let%bind () = authorize () in
        let%bind () =
          if testing_blocks_replacement t
          then
            Error
              (error Conflict "Resolve the current Testing operation before publishing.")
          else Ok ()
        in
        if independent
        then t.previous_uncommitted <- Option.map t.attempt ~f:Publication.key;
        t.attempt <- Some attempt;
        t.reviewing <- None;
        Scope.Expert.enqueue t.scope t.changed;
        Publication.publish attempt ~connection ~authorize
      in
      if independent
      then fresh t ~f:(fun connection -> start connection Independent)
      else (
        let result = start t.original (Original t.parent) in
        if
          Option.exists (Result.error result) ~f:(fun failure ->
            P.Error.equal_code failure.code Interrupted)
        then t.original_interrupted <- true;
        result))
;;

let on_original t ~f =
  if Option.is_some (C.initialization t.original) then f t.original else fresh t ~f
;;

let with_attempt t ~current ~f =
  match t.attempt with
  | None -> Effect.Ignore
  | Some attempt ->
    let current () = current () && Option.exists t.attempt ~f:(phys_equal attempt) in
    start t ~current ~f:(fun authorize ->
      let open Result.Let_syntax in
      let%bind () = authorize () in
      f attempt ~authorize)
;;

let check t ~current =
  with_attempt t ~current ~f:(fun attempt ~authorize ->
    fresh t ~f:(fun connection -> Publication.check attempt ~connection ~authorize))
;;

let resume t ~current =
  with_attempt t ~current ~f:(fun attempt ~authorize ->
    if t.original_interrupted && Option.is_none t.previous_uncommitted
    then
      Error (error Lease_stale "The original connection and publication context ended.")
    else
      on_original t ~f:(fun connection ->
        let result = Publication.resume attempt ~connection ~authorize in
        if
          Option.is_none t.previous_uncommitted
          && Option.exists (Result.error result) ~f:(fun failure ->
            P.Error.equal_code failure.code Interrupted)
        then t.original_interrupted <- true;
        result))
;;

let publication_to_open t =
  (* Retain a recovery route for the original binding even when a later
     publication was admitted before its Testing operation began. *)
  if testing_blocks_replacement t
  then Option.map t.ready ~f:(fun binding -> binding.publication, binding.receipt)
  else
    Option.first_some
      (Option.bind t.attempt ~f:(fun attempt ->
         match Publication.state attempt with
         | Observed (Published receipt) -> Some (attempt, receipt)
         | _ -> None))
      (Option.map t.ready ~f:(fun binding -> binding.publication, binding.receipt))
;;

let can_open_published t ~approval_epoch =
  (not t.busy)
  && Option.exists (publication_to_open t) ~f:(fun (_, receipt) ->
    (not (ready ~approval_epoch t receipt))
    && Option.for_all t.ready ~f:(fun binding ->
      Option.for_all binding.testing ~f:(fun testing ->
        (not (Testing.Snapshot.online (Testing.snapshot testing)))
        || (Int.equal binding.approval_epoch approval_epoch
            && not (B.Receipt.equal binding.receipt receipt)))))
;;

let open_published t ~approval_epoch ~current =
  match publication_to_open t with
  | Some (attempt, receipt) ->
    Effect.of_thunk (fun () ->
      let reopening =
        Option.filter t.ready ~f:(fun binding ->
          B.Receipt.equal binding.receipt receipt
          && phys_equal binding.publication attempt)
      in
      let current () =
        current ()
        && (Option.exists reopening ~f:(fun original ->
              Option.exists t.ready ~f:(phys_equal original))
            || Option.exists (publication_to_open t) ~f:(fun (selected, expected) ->
              phys_equal selected attempt && B.Receipt.equal expected receipt))
      in
      if can_open_published t ~approval_epoch && current ()
      then (
        t.busy <- true;
        t.changed ();
        let committed = ref false in
        match
          Scope.start
            t.scope
            ~f:(fun () ->
              let open Result.Let_syntax in
              let authorize = authorize t current in
              let%bind () = authorize () in
              fresh t ~f:(fun connection ->
                let previous =
                  Option.bind t.ready ~f:(fun binding ->
                    Option.filter binding.testing ~f:(fun testing ->
                      B.Receipt.equal binding.receipt receipt
                      && not (Testing.Snapshot.online (Testing.snapshot testing))))
                in
                (* Reconnect only after the old physical observer has joined
                      and only for the same reviewed immutable receipt. *)
                let%bind testing =
                  match previous with
                  | None -> Ok (Result.ok (Testing.create connection))
                  | Some testing ->
                    Testing.reconnect testing ~connection
                    |> Result.map ~f:(fun () -> Some testing)
                in
                Exn.protect
                  ~finally:(fun () ->
                    Option.iter testing ~f:(fun testing ->
                      Testing.disconnected testing ~connection))
                  ~f:(fun () ->
                    let%bind run =
                      Publication.open_published
                        attempt
                        ~connection
                        ~testing
                        ~expected:receipt
                        ~authorize
                    in
                    Exn.protect
                      ~finally:(fun () ->
                        Eio.Cancel.protect (fun () ->
                          ignore (Run.close run : (unit, P.Error.t) result)))
                      ~f:(fun () ->
                        let%bind () = authorize () in
                        let%bind lease =
                          Option.value_map testing ~default:(Ok None) ~f:(fun _ ->
                            Result.map (C.claim_notifications connection) ~f:Option.some)
                        in
                        let retirement, retire = Eio.Promise.create () in
                        let binding =
                          { receipt
                          ; publication = attempt
                          ; approval_epoch
                          ; connection
                          ; testing
                          ; run
                          ; retire
                          }
                        in
                        let queued =
                          Scope.Expert.try_enqueue t.scope (fun () ->
                            if current ()
                            then (
                              Option.iter t.ready ~f:(fun previous ->
                                ignore (Eio.Promise.try_resolve previous.retire () : bool));
                              t.ready <- Some binding;
                              committed := true;
                              finish t (Ok ()))
                            else Eio.Promise.resolve retire ())
                        in
                        if queued
                        then (
                          match testing, lease with
                          | Some testing, Some lease ->
                            Studio_testing_observer.run
                              testing
                              ~connection
                              ~lease
                              ~clock:t.clock
                              ~changed:(fun () -> Scope.Expert.enqueue t.scope t.changed)
                              ~until:retirement
                          | _ ->
                            Eio.Promise.await retirement;
                            Ok ())
                        else (
                          Option.iter lease ~f:C.release_notifications;
                          Error interrupted)))))
            ~on_result:(fun result ->
              Effect.of_thunk (fun () ->
                if not !committed
                then
                  finish
                    t
                    (Result.map_error result ~f:(fun _ -> interrupted) |> Result.join)))
        with
        | Ok _ -> ()
        | Error _ -> finish t (Error interrupted)))
  | None -> Effect.Ignore
;;

let check_label snapshot =
  let is_check attempt =
    P.Developer_common.Kind.equal (Testing.Attempt.kind attempt) Check
  in
  let previous () =
    match
      List.find (Testing.Snapshot.recent snapshot) ~f:(fun link ->
        is_check (Testing.Receipt_link.attempt link))
    with
    | None -> "Ready for Check"
    | Some receipt ->
      (match Testing.Receipt_link.outcome receipt with
       | Passed -> "Check passed"
       | Failed -> "Check failed"
       | Cancelled -> "Check cancelled"
       | Interrupted -> "Check interrupted")
  in
  let activity = Testing.Snapshot.activity snapshot in
  match activity with
  | Submitting attempt when is_check attempt -> "Submitting Check…"
  | Rejected (attempt, _) when is_check attempt -> "Check was refused"
  | Submission_unknown { attempt; _ } when is_check attempt ->
    "Check receipt is unavailable"
  | Tracked { attempt; observation = Observation_unavailable _; _ } when is_check attempt
    -> "Checking status is unavailable"
  | Tracked { attempt; view; _ } when is_check attempt ->
    (match P.Developer_common.View.phase view with
     | Terminal _ -> previous ()
     | _ -> "Checking bundle…")
  | _ when Testing.Activity.blocks_submission activity ->
    "Resolve the current operation in Testing."
  | _ -> previous ()
;;

let can_check binding testing =
  let snapshot = Testing.snapshot testing in
  testing_online binding testing
  && Testing.Snapshot.can_submit snapshot Check
  && not (Testing.Activity.blocks_submission (Testing.Snapshot.activity snapshot))
;;

let connection_available t =
  Option.exists t.ready ~f:(fun binding ->
    Option.is_some (C.initialization binding.connection))
  || ((not t.original_interrupted) && Option.is_some (C.initialization t.original))
;;

let binding t ~approval_epoch =
  Option.filter t.ready ~f:(fun binding ->
    Int.equal approval_epoch binding.approval_epoch)
;;

let verified t ~approval_epoch =
  Option.map (binding t ~approval_epoch) ~f:(fun binding ->
    let label, can_check =
      Option.value_map
        binding.testing
        ~default:("Check is unavailable on this runtime", false)
        ~f:(fun testing ->
          if testing_online binding testing
          then check_label (Testing.snapshot testing), can_check binding testing
          else "Connection unavailable", false)
    in
    { summary = Run.summary binding.run; can_check = (not t.busy) && can_check; label })
;;

let testing t ~approval_epoch =
  let open Option.Let_syntax in
  let%bind binding = binding t ~approval_epoch in
  let%bind testing = binding.testing in
  let%map () = Option.some_if (testing_online binding testing) () in
  binding.connection, testing, binding.run
;;

let check_verified t ~approval_epoch ~current =
  match binding t ~approval_epoch with
  | None | Some { testing = None; _ } -> Effect.Ignore
  | Some ({ testing = Some testing; _ } as binding) ->
    let current () = current () && Option.exists t.ready ~f:(phys_equal binding) in
    start
      t
      ~current
      ~eligible:(fun () -> can_check binding testing)
      ~f:(fun authorize ->
        Result.bind (authorize ()) ~f:(fun () ->
          Testing.submit testing ~capture:binding.run Check ~admit:current))
;;

let retire_testing t =
  Option.iter t.ready ~f:(fun binding ->
    if Option.is_some binding.testing
    then ignore (Eio.Promise.try_resolve binding.retire () : bool))
;;

let dismiss t =
  Effect.of_thunk (fun () ->
    if (not t.busy) && t.show_stage
    then (
      match t.reviewing with
      | Some _ ->
        t.reviewing <- None;
        t.show_stage <- Option.is_some t.attempt;
        t.error <- None;
        t.changed ()
      | None when can_review t ~independent:false ->
        t.show_stage <- false;
        t.changed ()
      | None -> ()))
;;
