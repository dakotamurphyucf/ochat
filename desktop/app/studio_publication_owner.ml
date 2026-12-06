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
module Services = Studio_host_services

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

  type retained =
    { stage : stage
    ; key : P.Idempotency_key.t
    ; revision : Chatml_source.Digest.t
    ; message : string option
    ; busy : bool
    }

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
  ; services : Services.t
  ; run : Run.t
  ; owned_run : Run.t ref
  }

type verified =
  { summary : Run.Summary.t
  ; can_check : bool
  ; label : string
  }

module Review = struct
  type t =
    { attempt : Publication.t option
    ; approval_epoch : int
    ; independent : bool
    }

  let original_key t =
    if t.independent then Option.map t.attempt ~f:Publication.key else None
  ;;
end

type retained =
  { attempt : Publication.t
  ; mutable error : P.Error.t option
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
  ; mutable checked_epoch : int option
  ; mutable retained : retained option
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
  ; checked_epoch = None
  ; retained = None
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
  Services.is_current binding.services
  && Testing.is_on_connection testing (Services.connection binding.services)
  && Testing.Snapshot.online (Testing.snapshot testing)
;;

let ready ?approval_epoch t receipt =
  Option.exists t.ready ~f:(fun current ->
    Services.is_current current.services
    && Option.for_all approval_epoch ~f:(Int.equal current.approval_epoch)
    && B.Receipt.equal receipt current.receipt)
;;

let independent_available t attempt ~approval_epoch =
  Option.is_none t.retained
  && Option.equal Int.equal t.checked_epoch (Some approval_epoch)
  &&
  match Publication.pre_commit_check attempt with
  | Some Begin_receipt_unavailable -> true
  | Some Staging ->
    Publication.requires_original attempt
    && (t.original_interrupted || Option.is_none (C.initialization t.original))
  | None -> false
;;

let execution_blocks_replacement t =
  Option.exists t.ready ~f:(fun binding ->
    Services.testing_blocks_replacement binding.services)
;;

let ordinary_available t =
  (not (execution_blocks_replacement t))
  && Option.for_all t.attempt ~f:(fun attempt ->
    match Publication.state attempt with
    | Observed (Rejected _ | Expired) -> true
    | Observed (Published receipt) -> ready t receipt
    | Not_started -> true
    | Outcome_unknown _ | Observed (Staging _ | Validating) -> false)
;;

let choice_available t ~approval_epoch ~independent =
  if independent
  then
    (not (execution_blocks_replacement t))
    && Option.exists t.attempt ~f:(fun attempt ->
      independent_available t attempt ~approval_epoch)
  else ordinary_available t
;;

let review t ~approval_epoch ~independent =
  Option.some_if
    ((not t.busy) && choice_available t ~approval_epoch ~independent)
    { Review.attempt = t.attempt; approval_epoch; independent }
;;

let same_review_attempt t (review : Review.t) =
  Option.equal phys_equal t.attempt review.attempt
  && choice_available
       t
       ~approval_epoch:review.approval_epoch
       ~independent:review.independent
;;

let review_current t (review : Review.t) ~approval_epoch =
  (not t.busy)
  && Int.equal approval_epoch review.approval_epoch
  && same_review_attempt t review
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
      ; can_review_independent =
          Option.is_some (review t ~approval_epoch ~independent:true)
      }))
;;

let retained_view t ~approval_epoch =
  Option.map t.retained ~f:(fun original ->
    { View.stage = stage t ~approval_epoch original.attempt
    ; key = Publication.key original.attempt
    ; revision = Publication.revision original.attempt
    ; message = Option.map original.error ~f:error_label
    ; busy = t.busy
    })
;;

let authorize t current () =
  let open Result.Let_syntax in
  let%bind () = if current () then Ok () else Error changed in
  let%bind () = Runtime.verify t.runtime in
  if current () then Ok () else Error changed
;;

let finish ?report_error t result =
  t.busy <- false;
  (match report_error with
   | None -> t.error <- Result.error result
   | Some report -> report (Result.error result));
  t.changed ()
;;

let start ?(eligible = fun () -> true) ?(admit = ignore) ?report_error t ~current ~f =
  Effect.of_thunk (fun () ->
    if (not t.busy) && eligible () && current ()
    then (
      admit ();
      t.busy <- true;
      (match report_error with
       | None ->
         t.show_stage <- true;
         t.error <- None
       | Some report -> report None);
      t.changed ();
      match
        Scope.start
          t.scope
          ~f:(fun () -> f (authorize t current))
          ~on_result:(fun result ->
            Effect.of_thunk (fun () ->
              finish
                ?report_error
                t
                (Result.map_error result ~f:(fun _ -> interrupted) |> Result.join)))
      with
      | Ok _ -> ()
      | Error _ -> finish ?report_error t (Error interrupted)))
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

let recheck_original t (review : Review.t) connection ~authorize =
  let open Result.Let_syntax in
  match review.independent, review.attempt with
  | false, _ -> Ok None
  | true, None -> Error changed
  | true, Some original ->
    t.reviewing <- None;
    let checked = Publication.check original ~connection ~authorize in
    let%bind () = authorize () in
    if same_review_attempt t review
    then Ok (Some { attempt = original; error = Result.error checked })
    else (
      t.checked_epoch <- None;
      match checked with
      | Error _ as failure -> failure
      | Ok () -> Error changed)
;;

let publish t saved ~(review : Review.t) ~current ~verify_saved =
  start
    ~eligible:(fun () -> same_review_attempt t review)
    ~admit:(fun () -> t.reviewing <- Some (Publication.Saved.fingerprint saved))
    t
    ~current
    ~f:(fun authorize ->
      let open Result.Let_syntax in
      let%bind () = authorize () in
      let start connection parent =
        let%bind original = recheck_original t review connection ~authorize in
        let%bind () = verify_saved () |> Result.map_error ~f:(error Conflict) in
        let%bind begin_key = request_key () in
        let%bind commit_key = request_key () in
        let%bind attempt =
          Publication.prepare saved ~connection ~parent ~begin_key ~commit_key
        in
        let%bind () = authorize () in
        let%bind () =
          if same_review_attempt t review
          then Ok ()
          else if execution_blocks_replacement t
          then
            Error
              (error Conflict "Resolve the current Testing operation before publishing.")
          else Error changed
        in
        let%bind () =
          match original with
          | None -> Ok ()
          | Some original ->
            let%map () = Publication.retain_for_check original.attempt in
            t.retained <- Some original
        in
        t.attempt <- Some attempt;
        t.checked_epoch <- None;
        t.reviewing <- None;
        Scope.Expert.enqueue t.scope t.changed;
        Publication.publish attempt ~connection ~authorize
      in
      if review.independent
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

let with_attempt ?admit t ~current ~f =
  match t.attempt with
  | None -> Effect.Ignore
  | Some attempt ->
    let current () = current () && Option.exists t.attempt ~f:(phys_equal attempt) in
    start ?admit t ~current ~f:(fun authorize ->
      let open Result.Let_syntax in
      let%bind () = authorize () in
      f attempt ~authorize)
;;

let check t ~approval_epoch ~current =
  with_attempt
    t
    ~admit:(fun () -> t.checked_epoch <- None)
    ~current
    ~f:(fun attempt ~authorize ->
      fresh t ~f:(fun connection ->
        let result = Publication.check attempt ~connection ~authorize in
        if current () && Option.is_some (Publication.pre_commit_check attempt)
        then t.checked_epoch <- Some approval_epoch;
        result))
;;

let check_retained t ~key ~current =
  match t.retained with
  | Some original when P.Idempotency_key.equal key (Publication.key original.attempt) ->
    let current () = current () && Option.exists t.retained ~f:(phys_equal original) in
    start
      t
      ~report_error:(fun error -> original.error <- error)
      ~current
      ~f:(fun authorize ->
        fresh t ~f:(fun connection ->
          Publication.check original.attempt ~connection ~authorize))
  | Some _ | None -> Effect.Ignore
;;

let resume t ~current =
  with_attempt
    t
    ~admit:(fun () -> t.checked_epoch <- None)
    ~current
    ~f:(fun attempt ~authorize ->
      if not (Publication.requires_original attempt)
      then
        fresh t ~f:(fun connection -> Publication.resume attempt ~connection ~authorize)
      else if t.original_interrupted
      then
        Error (error Lease_stale "The original connection and publication context ended.")
      else
        on_original t ~f:(fun connection ->
          let result = Publication.resume attempt ~connection ~authorize in
          if
            Option.exists (Result.error result) ~f:(fun failure ->
              P.Error.equal_code failure.code Interrupted
              || P.Error.equal_code failure.code Lease_stale)
          then t.original_interrupted <- true;
          result))
;;

let publication_to_open t =
  (* A later publish can start before work on the original binding begins. *)
  if
    execution_blocks_replacement t
    || Option.exists t.ready ~f:(fun binding ->
      Services.owns_repl binding.services && not (Services.is_current binding.services))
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
    Option.for_all t.ready ~f:(fun binding ->
      (not (Services.is_current binding.services))
      || (Int.equal binding.approval_epoch approval_epoch
          && ((not (B.Receipt.equal binding.receipt receipt))
              || Services.can_retry_admission binding.services))))
;;

let open_capture attempt ~receipt ~authorize services =
  Publication.open_published
    attempt
    ~connection:(Services.connection services)
    ~authoring:(Services.authoring services)
    ~expected:receipt
    ~authorize
;;

let replace_capture t previous attempt receipt ~current =
  let current () =
    current ()
    && Option.exists t.ready ~f:(phys_equal previous)
    && Services.is_current previous.services
    && not (execution_blocks_replacement t)
  in
  start t ~current ~f:(fun authorize ->
    let open Result.Let_syntax in
    let%bind run = open_capture attempt ~receipt ~authorize previous.services in
    let committed = ref false in
    let accepting = ref true in
    Exn.protect
      ~finally:(fun () ->
        accepting := false;
        if !committed
        then Services.retire_saved previous.services previous.run
        else
          Eio.Cancel.protect (fun () -> ignore (Run.close run : (unit, P.Error.t) result)))
      ~f:(fun () ->
        let%bind () = authorize () in
        let result, answer = Eio.Promise.create () in
        let queued =
          Scope.Expert.try_enqueue t.scope (fun () ->
            if !accepting && current ()
            then (
              previous.owned_run := run;
              t.ready <- Some { previous with receipt; publication = attempt; run };
              committed := true;
              Eio.Promise.resolve answer (Ok ()))
            else Eio.Promise.resolve answer (Error changed))
        in
        if queued then Eio.Promise.await result else Error interrupted))
;;

let retry_services t ~approval_epoch ~current =
  match t.ready with
  | Some binding when Int.equal binding.approval_epoch approval_epoch ->
    start
      t
      ~current:(fun () ->
        current ()
        && Option.exists t.ready ~f:(phys_equal binding)
        && Services.can_retry_admission binding.services)
      ~f:(fun authorize ->
        let open Result.Let_syntax in
        let%bind () = authorize () in
        Services.retry_admission binding.services)
  | Some _ | None -> Effect.Ignore
;;

let rec open_published t ~approval_epoch ~current =
  let active =
    Option.filter t.ready ~f:(fun binding ->
      Int.equal binding.approval_epoch approval_epoch
      && Services.is_current binding.services)
  in
  match publication_to_open t, active with
  | Some (_, receipt), Some binding when B.Receipt.equal binding.receipt receipt ->
    retry_services t ~approval_epoch ~current
  | Some (attempt, receipt), Some binding ->
    replace_capture t binding attempt receipt ~current
  | Some (attempt, receipt), None -> open_fresh t attempt receipt ~approval_epoch ~current
  | None, _ -> Effect.Ignore

and open_fresh t attempt receipt ~approval_epoch ~current =
  Effect.of_thunk (fun () ->
    let reopening =
      Option.filter t.ready ~f:(fun binding ->
        B.Receipt.equal binding.receipt receipt && phys_equal binding.publication attempt)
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
              let previous = Option.map reopening ~f:(fun binding -> binding.services) in
              Option.iter previous ~f:(fun services ->
                Services.retire services;
                Services.await_retired services;
                C.close (Services.connection services));
              Services.with_connection ?previous connection ~f:(fun services ->
                let%bind run = open_capture attempt ~receipt ~authorize services in
                let owned_run = ref run in
                Exn.protect
                  ~finally:(fun () ->
                    Eio.Cancel.protect (fun () ->
                      ignore (Run.close !owned_run : (unit, P.Error.t) result)))
                  ~f:(fun () ->
                    let%bind () = authorize () in
                    Option.iter t.ready ~f:(fun previous ->
                      Services.retire previous.services;
                      Services.await_retired previous.services);
                    let%bind () = authorize () in
                    let binding =
                      { receipt
                      ; publication = attempt
                      ; approval_epoch
                      ; services
                      ; run
                      ; owned_run
                      }
                    in
                    let queued =
                      Scope.Expert.try_enqueue t.scope (fun () ->
                        if current () && Services.is_current services
                        then (
                          t.ready <- Some binding;
                          committed := true;
                          finish t (Ok ()))
                        else Services.retire services)
                    in
                    if queued
                    then
                      Services.observe services ~clock:t.clock ~changed:(fun () ->
                        Scope.Expert.enqueue t.scope t.changed)
                    else Error interrupted))))
          ~on_result:(fun result ->
            Effect.of_thunk (fun () ->
              if not !committed
              then
                finish t (Result.map_error result ~f:(fun _ -> interrupted) |> Result.join)
              else t.changed ()))
      with
      | Ok _ -> ()
      | Error _ -> finish t (Error interrupted)))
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
  Option.exists t.ready ~f:(fun binding -> Services.is_current binding.services)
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
        (Services.testing binding.services)
        ~default:("Check is unavailable on this runtime", false)
        ~f:(fun testing ->
          if testing_online binding testing
          then check_label (Testing.snapshot testing), can_check binding testing
          else "Connection unavailable", false)
    in
    { summary = Run.summary binding.run; can_check = (not t.busy) && can_check; label })
;;

let services t ~approval_epoch =
  Option.map (binding t ~approval_epoch) ~f:(fun binding -> binding.services)
;;

let execution_capture t ~approval_epoch =
  let open Option.Let_syntax in
  let%bind binding = binding t ~approval_epoch in
  Option.some_if (Services.is_current binding.services) (binding.services, binding.run)
;;

let execution_saved t ~approval_epoch run =
  let open Option.Let_syntax in
  let%bind binding = binding t ~approval_epoch in
  Option.some_if
    (Services.is_current binding.services && Run.equal run binding.run)
    (Publication.saved binding.publication)
;;

let check_verified t ~approval_epoch ~current =
  match
    Option.bind (binding t ~approval_epoch) ~f:(fun binding ->
      Option.map (Services.testing binding.services) ~f:(fun testing -> binding, testing))
  with
  | None -> Effect.Ignore
  | Some (binding, testing) ->
    let current () = current () && Option.exists t.ready ~f:(phys_equal binding) in
    start
      t
      ~current
      ~eligible:(fun () -> can_check binding testing)
      ~f:(fun authorize ->
        Result.bind (authorize ()) ~f:(fun () ->
          Testing.submit testing ~capture:binding.run Check ~admit:current))
;;

let retire_services t =
  Option.iter t.ready ~f:(fun binding -> Services.retire binding.services)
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
      | None when ordinary_available t ->
        t.show_stage <- false;
        t.changed ()
      | None -> ()))
;;
