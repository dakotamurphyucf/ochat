(** An explicit authored operator checkpoint. The execution ID is minted by the
    owning host. It identifies a completed checkpoint, not a live stack frame or
    an automated producer occurrence. The visible reason is nonblank and bounded
    by [Goal_text.Reason]. This value conveys no authority to resume work. *)
module Operator_input : sig
  type t = private
    { checkpoint : Id.Moderator_execution.t
    ; reason : Goal_text.Reason.t
    }
  [@@deriving equal]

  val feature : string

  val create
    :  checkpoint:Id.Moderator_execution.t
    -> reason:Goal_text.Reason.t
    -> (t, Error.t) result
end

(** Exact host-issued delivered occurrence. A whole schedule/subscription ID is
    insufficient: the actor validates source/install/generation and actual owner
    against its bound timer count, job attempt or subscription delivery/epoch. *)
module Occurrence : sig
  type t =
    | Job_completion of
        { job_id : Id.Job.t
        ; attempt : int
        }
    | Delivered_timer of
        { schedule_id : Id.Schedule.t
        ; delivery_count : int
        ; creator : Job.launch_owner
        ; subscription : (Id.Subscription.t * int) option
        }
    | Subscription_delivery of
        { subscription_id : Id.Subscription.t
        ; epoch : int
        ; delivery_id : Id.Delivery.t
        ; creator : Job.launch_owner
        }
    | Operator_input of Operator_input.t
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { run_id : Id.Run.t
  ; source : Run_source.t
  ; occurrence : Occurrence.t
  }
[@@deriving equal, sexp]

val operator_input : t -> Operator_input.t option
val validate : t -> (unit, Error.t) result

val create
  :  run_id:Id.Run.t
  -> source:Run_source.t
  -> occurrence:Occurrence.t
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
