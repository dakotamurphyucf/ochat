open! Core
module Service = Testing_service
module Developer = Agent_protocol.Developer_common

module Mode = struct
  type t =
    | Check
    | Fixture
    | Live
  [@@deriving equal, sexp_of]
end

module Admission = struct
  type t =
    | Unavailable of string
    | Capture of
        { capture : Run_capture.t
        ; draft_edits_excluded : bool
        ; fixture : Service.Plan.t option
        ; live : Service.Plan.t option
        }

  let plan t mode =
    match t, mode with
    | Unavailable _, _ -> None
    | Capture { capture; _ }, Mode.Check -> Some (capture, Service.Plan.Check)
    | Capture { capture; fixture = Some (Fixture _ as plan); _ }, Mode.Fixture
    | Capture { capture; live = Some (Live _ as plan); _ }, Mode.Live ->
      Some (capture, plan)
    | Capture _, (Mode.Fixture | Mode.Live) -> None
  ;;

  let equal a b =
    match a, b with
    | Unavailable a, Unavailable b -> String.equal a b
    | Capture a, Capture b ->
      Run_capture.equal a.capture b.capture
      && Bool.equal a.draft_edits_excluded b.draft_edits_excluded
      && Option.equal Service.Plan.equal a.fixture b.fixture
      && Option.equal Service.Plan.equal a.live b.live
    | (Unavailable _ | Capture _), _ -> false
  ;;
end

module Review = struct
  type t =
    { capture : Run_capture.t
    ; draft_edits_excluded : bool
    ; prompt : Agent_protocol.Id.Prompt_definition.t
    ; workspace : Agent_protocol.Id.Workspace_definition.t
    }

  let capture t = Run_capture.summary t.capture
  let draft_edits_excluded t = t.draft_edits_excluded
  let live_target t = t.prompt, t.workspace
end

module Submission = struct
  type t =
    { capture : Run_capture.t
    ; plan : Service.Plan.t
    }

  let send t service = Service.submit service ~capture:t.capture t.plan
end

type t =
  { mode : Mode.t
  ; admission : Admission.t
  ; review : Review.t option
  ; snapshot : Service.Snapshot.t
  ; submitting : Submission.t option
  ; error : Agent_protocol.Error.t option
  }

type action =
  | Select_mode of Mode.t
  | Run_selected
  | Confirm_live of Review.t
  | Dismiss_live
  | Cancel of Developer.Lookup.t
  | Read_original of Developer.Lookup.t
  | Retry_original of Developer.Lookup.t
  | Open_receipt of Service.Receipt_link.t

type command =
  | Submit of Submission.t
  | Cancel_command of Developer.Lookup.t
  | Read_original_submit of Developer.Lookup.t
  | Retry_original_submit of Developer.Lookup.t
  | Show_receipt of Service.Receipt_link.t

let create snapshot =
  { mode = Check
  ; admission = Unavailable "Select an available saved or published capture"
  ; review = None
  ; snapshot
  ; submitting = None
  ; error = None
  }
;;

let create_unavailable reason =
  let snapshot : Service.Snapshot.t = Testing_state.Snapshot.create ~allowed:[] in
  { (create snapshot) with admission = Unavailable reason }
;;

let select_capture t admission =
  if Admission.equal t.admission admission
  then t
  else { t with admission; review = None; error = None }
;;

let refresh t snapshot =
  let review =
    if
      Service.Activity.blocks_submission (Service.Snapshot.activity snapshot)
      || not (Service.Snapshot.can_submit snapshot Live_run)
    then None
    else t.review
  in
  { t with snapshot; review }
;;

let mode t = t.mode
let admission t = t.admission
let review t = t.review
let snapshot t = t.snapshot
let error t = t.error

let mode_allowed t mode =
  let kind =
    match mode with
    | Mode.Check -> Developer.Kind.Check
    | Fixture -> Fixture_run
    | Live -> Live_run
  in
  Service.Snapshot.can_submit t.snapshot kind
;;

let submitting t = Option.is_some t.submitting

let ready t =
  (not (submitting t))
  && (not (Service.Activity.blocks_submission (Service.Snapshot.activity t.snapshot)))
  && mode_allowed t t.mode
  && Option.is_some (Admission.plan t.admission t.mode)
;;

let submit t capture plan =
  let submission = { Submission.capture; plan } in
  ( { t with review = None; submitting = Some submission; error = None }
  , Some (Submit submission) )
;;

let finish_submission t submission ~result ~snapshot =
  match t.submitting with
  | Some current when phys_equal current submission ->
    let error =
      match result, Service.Snapshot.activity snapshot with
      | Ok (), _ | Error _, (Rejected _ | Submission_unknown _) -> None
      | Error error, _ -> Some error
    in
    refresh { t with submitting = None; error } snapshot
  | _ -> t
;;

let report_error t error = { t with error = Some error }

let update t action =
  match action with
  | Select_mode mode -> { t with mode; review = None; error = None }, None
  | Dismiss_live -> { t with review = None }, None
  | Run_selected when ready t ->
    (match t.admission, Admission.plan t.admission t.mode with
     | Capture { draft_edits_excluded; _ }, Some (capture, Live { prompt; workspace; _ })
       ->
       ( { t with
           review = Some { capture; draft_edits_excluded; prompt; workspace }
         ; error = None
         }
       , None )
     | _, Some (capture, ((Check | Fixture _) as plan)) -> submit t capture plan
     | _ -> t, None)
  | Confirm_live review when ready t ->
    let candidate = Admission.plan t.admission Live in
    (match t.review, candidate with
     | Some current, Some (capture, (Live _ as plan))
       when phys_equal review current && Run_capture.equal capture review.capture ->
       submit t capture plan
     | _ -> t, None)
  | Run_selected | Confirm_live _ -> t, None
  | Cancel lookup -> { t with error = None }, Some (Cancel_command lookup)
  | Read_original lookup -> { t with error = None }, Some (Read_original_submit lookup)
  | Retry_original lookup -> { t with error = None }, Some (Retry_original_submit lookup)
  | Open_receipt receipt -> t, Some (Show_receipt receipt)
;;
