open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_trace_wire
module Capture = Studio_testing.Run_capture
module Testing = Studio_testing.Testing_service
module Developer = Protocol.Developer_common
module Repl = Studio_repl.Repl_service
module Entry = Studio_repl.Repl_transcript.Entry

type kind =
  | Check
  | Fixture
  | Live
  | Statement
  | Task
[@@deriving equal]

type outcome =
  | Pending
  | Passed
  | Failed
  | Cancelled
  | Interrupted
[@@deriving equal]

type t =
  { locator : Wire.Locator.t
  ; kind : kind
  ; outcome : outcome
  ; capture : Capture.Summary.t
  ; origin : Protocol.Initialize.Response.t
  ; identity : string
  ; submission : Chatml_source.Digest.t option
  ; selection : Chatml_source.Digest.t option
  }

let locator t = t.locator
let kind t = t.kind
let outcome t = t.outcome
let capture t = t.capture

let same_origin (a : Protocol.Initialize.Response.t) (b : Protocol.Initialize.Response.t) =
  Protocol.Id.Server.equal a.server_id b.server_id
  && Protocol.Id.Principal.equal a.principal.id b.principal.id
  && String.equal a.principal.authentication_kind b.principal.authentication_kind
;;

let equal t other =
  Wire.Locator.equal t.locator other.locator
  && same_origin t.origin other.origin
  && Capture.Summary.equal t.capture other.capture
  && String.equal t.identity other.identity
  && Option.equal Chatml_source.Digest.equal t.submission other.submission
  && Option.equal Chatml_source.Digest.equal t.selection other.selection
;;

let allows t (initialization : Protocol.Initialize.Response.t) =
  let has_scope = Protocol.Principal.has_scope initialization.principal in
  same_origin t.origin initialization
  &&
  match t.kind with
  | Check -> has_scope Developer_check
  | Fixture -> has_scope Developer_fixture_run
  | Live -> has_scope Developer_live_run
  | Statement -> has_scope Developer_repl
  | Task -> has_scope Developer_repl && has_scope Developer_live_run
;;

let matches_header t header =
  let trusted expected matches =
    Option.for_all expected ~f:(Chatml_source.Digest.equal matches)
  in
  trusted t.submission (Wire.Header.submission_fingerprint header)
  && trusted t.selection (Wire.Header.selection_fingerprint header)
;;

let kind_label = function
  | Check -> "Check"
  | Fixture -> "Fixture"
  | Live -> "Live"
  | Statement -> "Statement"
  | Task -> "Task"
;;

let label t =
  let badge =
    Chatml_source.Digest.of_contents t.identity ~checkpoint:Fn.id
    |> Chatml_source.Digest.to_hex
    |> fun value -> String.prefix value 8
  in
  sprintf
    "%s · %s · %s"
    badge
    (kind_label t.kind)
    (String.prefix (Chatml_source.Digest.to_hex t.capture.basis) 8)
;;

let command_locator link =
  Wire.Locator.Command (Testing.Attempt.lookup (Testing.Receipt_link.attempt link))
;;

let matches_testing_link t link =
  Wire.Locator.equal t.locator (command_locator link)
  && String.equal
       t.identity
       (Protocol.Developer_command_id.to_string (Testing.Receipt_link.command_id link))
  && Option.exists
       t.submission
       ~f:(Chatml_source.Digest.equal (Testing.Receipt_link.request_fingerprint link))
  && Capture.Summary.equal
       t.capture
       (Testing.Attempt.capture (Testing.Receipt_link.attempt link))
;;

let command_kind attempt =
  match Testing.Attempt.kind attempt with
  | Check -> Check
  | Fixture_run -> Fixture
  | Live_run -> Live
;;

let testing service =
  let origin = Testing.receipt_origin service in
  let snapshot = Testing.snapshot service in
  let retained =
    Testing.Snapshot.recent snapshot
    |> List.map ~f:(fun link ->
      let attempt = Testing.Receipt_link.attempt link in
      let outcome =
        match Testing.Receipt_link.outcome link with
        | Passed -> Passed
        | Failed -> Failed
        | Cancelled -> Cancelled
        | Interrupted -> Interrupted
      in
      { locator = command_locator link
      ; kind = command_kind attempt
      ; outcome
      ; capture = Testing.Attempt.capture attempt
      ; origin
      ; identity =
          Protocol.Developer_command_id.to_string (Testing.Receipt_link.command_id link)
      ; submission = Some (Testing.Receipt_link.request_fingerprint link)
      ; selection = Testing.Receipt_link.graph_fingerprint link
      })
  in
  match Testing.Snapshot.activity snapshot with
  | Tracked { attempt; view; _ } ->
    (match Developer.View.phase view with
     | Terminal _ -> retained
     | Reserved | Waiting_permission | Execution_started ->
       { locator = Command (Testing.Attempt.lookup attempt)
       ; kind = command_kind attempt
       ; outcome = Pending
       ; capture = Testing.Attempt.capture attempt
       ; origin
       ; identity =
           Protocol.Developer_command_id.to_string (Developer.View.command_id view)
       ; submission = Some (Developer.View.request_fingerprint view)
       ; selection = None
       }
       :: retained)
  | Idle | Submitting _ | Rejected _ | Submission_unknown _ -> retained
;;

let repl service =
  let origin = Repl.receipt_origin service in
  let snapshot = Repl.snapshot service in
  match Repl.Snapshot.instance snapshot with
  | None -> []
  | Some current ->
    let instance = Repl.Instance.wire current in
    let capture = Repl.Instance.captured current in
    let module R = Protocol.Developer_repl_wire in
    let cases =
      Repl.Snapshot.transcript snapshot
      |> Studio_repl.Repl_transcript.entries
      |> List.rev_filter_map ~f:(fun entry ->
        let epoch = Entry.epoch entry in
        if not (R.Wire_id.Epoch.equal epoch (R.View.epoch instance))
        then None
        else (
          let key = Entry.key entry in
          let outcome =
            match Entry.outcome entry with
            | Awaiting_more -> Pending
            | Finished -> Passed
            | Rejected -> Failed
            | Stopped -> Interrupted
          in
          Some
            { locator = Repl_statement { instance = R.View.instance instance; epoch; key }
            ; kind = Statement
            ; outcome
            ; capture
            ; origin
            ; identity = Protocol.Idempotency_key.to_string key
            ; submission = None
            ; selection = None
            }))
    in
    List.map (Repl.Snapshot.tasks snapshot) ~f:(fun task ->
      let view = Repl.Task.view task in
      let owner = R.Task_view.owner view in
      let lookup =
        Developer.Lookup.create ~run_id:owner.run_id ~key:(R.Task_view.key view)
      in
      let outcome =
        match R.Task_view.phase view with
        | Reserved | Waiting_permission | Execution_started -> Pending
        | Terminal { outcome; _ } ->
          (match outcome with
           | Succeeded _ -> Passed
           | Failed _ | Limited _ -> Failed
           | Cancelled -> Cancelled
           | Interrupted -> Interrupted)
      in
      { locator = Repl_task lookup
      ; kind = Task
      ; outcome
      ; capture
      ; origin
      ; identity = Protocol.Developer_command_id.to_string (R.Task_view.command_id view)
      ; submission = Some (R.Task_view.request_fingerprint view)
      ; selection = None
      })
    @ cases
;;
