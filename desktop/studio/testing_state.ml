open! Core
module Protocol = Agent_protocol
module Developer = Protocol.Developer_common

module Plan = struct
  type t =
    | Check
    | Fixture of
        { input : Jsonaf.t
        ; fixtures : Developer.Fixture.t
        }
    | Live of
        { input : Jsonaf.t
        ; prompt : Protocol.Id.Prompt_definition.t
        ; workspace : Protocol.Id.Workspace_definition.t
        }

  let kind = function
    | Check -> Developer.Kind.Check
    | Fixture _ -> Fixture_run
    | Live _ -> Live_run
  ;;

  let equal_json a b = String.equal (Jsonaf.to_string a) (Jsonaf.to_string b)

  let equal a b =
    phys_equal a b
    ||
    match a, b with
    | Check, Check -> true
    | Fixture a, Fixture b ->
      equal_json a.input b.input
      && equal_json
           (Developer.Fixture.to_json a.fixtures)
           (Developer.Fixture.to_json b.fixtures)
    | Live a, Live b ->
      Protocol.Id.Prompt_definition.equal a.prompt b.prompt
      && Protocol.Id.Workspace_definition.equal a.workspace b.workspace
      && equal_json a.input b.input
    | (Check | Fixture _ | Live _), _ -> false
  ;;
end

module Attempt = struct
  type t =
    { lookup : Developer.Lookup.t
    ; capture : Run_capture.Summary.t
    ; principal : Protocol.Id.Principal.t
    ; kind : Developer.Kind.t
    }

  let lookup t = t.lookup
  let capture t = t.capture
  let kind t = t.kind
end

module Receipt_link = struct
  type outcome =
    | Passed
    | Failed
    | Cancelled
    | Interrupted

  type t =
    { attempt : Attempt.t
    ; command_id : Protocol.Developer_command_id.t
    ; owner : Protocol.Execution_owner.developer
    ; capture_fingerprint : Chatml_source.Digest.t
    ; request_fingerprint : Chatml_source.Digest.t
    ; outcome : outcome
    ; graph_fingerprint : Chatml_source.Digest.t option
    }

  let attempt t = t.attempt
  let command_id t = t.command_id
  let owner t = t.owner
  let capture_fingerprint t = t.capture_fingerprint
  let request_fingerprint t = t.request_fingerprint
  let outcome t = t.outcome
  let graph_fingerprint t = t.graph_fingerprint

  let describe receipt =
    match Protocol.Developer_receipt.value receipt with
    | Check Ready | Live (Succeeded _) -> Passed, None
    | Check (Rejected _) | Live (Failed _ | Limited _) -> Failed, None
    | Check Cancelled | Fixture Cancelled | Live Cancelled -> Cancelled, None
    | Check Interrupted | Fixture Interrupted | Live Interrupted -> Interrupted, None
    | Fixture (Completed result) ->
      let outcome =
        match result.outcome with
        | Succeeded _ -> Passed
        | Tool_failed _ | Failed _ -> Failed
      in
      outcome, Some result.graph_fingerprint
  ;;
end

let is_terminal view =
  match Developer.View.phase view with
  | Terminal _ -> true
  | Reserved | Waiting_permission | Execution_started -> false
;;

module Activity = struct
  type observation =
    | Current
    | Cancelling
    | Observation_unavailable of Protocol.Error.t
    | Cancellation_unconfirmed of Protocol.Error.t

  type t =
    | Idle
    | Submitting of Attempt.t
    | Rejected of Attempt.t * Protocol.Error.t
    | Submission_unknown of
        { attempt : Attempt.t
        ; error : Protocol.Error.t
        ; observed : Developer.View.t option
        }
    | Tracked of
        { attempt : Attempt.t
        ; view : Developer.View.t
        ; observation : observation
        }

  let blocks_submission = function
    | Submitting _ | Submission_unknown _ -> true
    | Tracked { view; _ } -> not (is_terminal view)
    | Idle | Rejected _ -> false
  ;;
end

module Snapshot = struct
  type t =
    { activity : Activity.t
    ; online : bool
    ; allowed : Developer.Kind.t list
    ; recent : Receipt_link.t list
    ; last_receipt : (Receipt_link.t * Protocol.Developer_receipt.t) option
    }

  let create ~allowed =
    { activity = Idle; online = true; allowed; recent = []; last_receipt = None }
  ;;

  let activity t = t.activity
  let online t = t.online
  let can_submit t kind = t.online && List.mem t.allowed kind ~equal:Developer.Kind.equal
  let recent t = t.recent
  let last_receipt t = t.last_receipt
end

let same_lookup (a : Developer.Lookup.t) (b : Developer.Lookup.t) =
  Protocol.Id.Developer_run.equal a.run_id b.run_id
  && Protocol.Idempotency_key.equal a.key b.key
;;

let matches_view (attempt : Attempt.t) view =
  let lookup = attempt.lookup in
  let owner = Developer.View.owner view in
  Protocol.Id.Developer_run.equal lookup.run_id owner.run_id
  && Protocol.Idempotency_key.equal lookup.key (Developer.View.key view)
  && Developer.Kind.equal attempt.kind (Developer.View.kind view)
  && Protocol.Id.Server.equal attempt.capture.host owner.host_id
  && Protocol.Id.Principal.equal attempt.principal owner.principal_id
;;

let same_execution a b =
  Protocol.Execution_owner.equal_developer
    (Developer.View.owner a)
    (Developer.View.owner b)
  && Protocol.Developer_command_id.equal
       (Developer.View.command_id a)
       (Developer.View.command_id b)
  && Chatml_source.Digest.equal
       (Developer.View.capture_fingerprint a)
       (Developer.View.capture_fingerprint b)
  && Chatml_source.Digest.equal
       (Developer.View.request_fingerprint a)
       (Developer.View.request_fingerprint b)
;;

let accept_observed (t : Snapshot.t) ~attempt view =
  let activity = Activity.Tracked { attempt; view; observation = Current } in
  match Developer.View.phase view with
  | Reserved | Waiting_permission | Execution_started -> { t with activity }
  | Terminal { receipt; _ } ->
    let outcome, graph_fingerprint = Receipt_link.describe receipt in
    let link =
      { Receipt_link.attempt
      ; command_id = Developer.View.command_id view
      ; owner = Developer.View.owner view
      ; capture_fingerprint = Developer.View.capture_fingerprint view
      ; request_fingerprint = Developer.View.request_fingerprint view
      ; outcome
      ; graph_fingerprint
      }
    in
    let recent =
      List.filter t.recent ~f:(fun item ->
        not (same_lookup item.attempt.lookup attempt.lookup))
      |> fun recent -> List.take recent 11
    in
    { t with activity; recent = link :: recent; last_receipt = Some (link, receipt) }
;;

let reconnected (t : Snapshot.t) ~allowed =
  let permits (attempt : Attempt.t) =
    List.mem allowed attempt.kind ~equal:Developer.Kind.equal
  in
  let activity =
    match t.activity with
    | Tracked { attempt; view; _ } when is_terminal view && not (permits attempt) ->
      Activity.Idle
    | Tracked { attempt; view; observation = Current } when not (is_terminal view) ->
      let observation =
        Activity.Observation_unavailable
          (Protocol.Error.create
             Invalid_state
             ~message:"Reobserving the original Testing receipt"
             ~retryable:false
             ())
      in
      Tracked { attempt; view; observation }
    | Submission_unknown ({ attempt; _ } as pending) when not (permits attempt) ->
      Submission_unknown { pending with observed = None }
    | activity -> activity
  in
  let recent =
    List.filter t.recent ~f:(fun link -> permits (Receipt_link.attempt link))
  in
  let last_receipt =
    Option.filter t.last_receipt ~f:(fun (link, _) -> permits (Receipt_link.attempt link))
  in
  { Snapshot.activity; online = true; allowed; recent; last_receipt }
;;
