(** Pure interaction state for the Testing dock. The app runs each returned
    action under its persistent Testing service scope. *)

module Service = Testing_service
module Developer = Agent_protocol.Developer_common

module Mode : sig
  type t =
    | Check
    | Fixture
    | Live
  [@@deriving equal, sexp_of]
end

module Admission : sig
  type t =
    | Unavailable of string
    | Capture of
        { capture : Run_capture.t
        ; draft_edits_excluded : bool
        ; fixture : Service.Plan.t option
        ; live : Service.Plan.t option
        }

  (** The owning app supplies actual deterministic fixture inputs and, where
      applicable, actual Host-authorized Live admission coordinates. *)
  val plan : t -> Mode.t -> (Run_capture.t * Service.Plan.t) option

  val equal : t -> t -> bool
end

type t

module Review : sig
  type t

  val capture : t -> Run_capture.Summary.t
  val draft_edits_excluded : t -> bool

  val live_target
    :  t
    -> Agent_protocol.Id.Prompt_definition.t * Agent_protocol.Id.Workspace_definition.t
end

module Submission : sig
  type t

  val send
    :  ?admit:(unit -> bool)
    -> t
    -> Service.t
    -> (unit, Agent_protocol.Error.t) result
end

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

val create : Service.Snapshot.t -> t
val create_unavailable : string -> t
val select_capture : t -> Admission.t -> t
val refresh : t -> Service.Snapshot.t -> t
val mode : t -> Mode.t
val admission : t -> Admission.t
val review : t -> Review.t option
val snapshot : t -> Service.Snapshot.t
val mode_allowed : t -> Mode.t -> bool
val submitting : t -> bool
val ready : t -> bool
val error : t -> Agent_protocol.Error.t option

(** Call on the owning UI state after the issued [Submit] settles. Pass the
    service's latest snapshot at delivery time. Stale/disposed submissions
    cannot clear a newer admission reservation. *)
val finish_submission
  :  t
  -> Submission.t
  -> result:(unit, Agent_protocol.Error.t) result
  -> snapshot:Service.Snapshot.t
  -> t

val report_error : t -> Agent_protocol.Error.t -> t
val update : t -> action -> t * command option
