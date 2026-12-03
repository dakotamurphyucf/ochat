(** Immutable host intent and result. History-changing operator input is
    reconciled by looking up the original receipt without retransmitting text. *)

module P = Agent_protocol

type t =
  | Metadata of P.Goal_command.t
  | Start of P.Goal_control.Start.t
  | Resume of P.Goal_resume_request.t
  | Input of P.Goal_operator_input.Intent.t

type outcome =
  | Committed of
      { run : P.Id.Run.t option
      ; notice : string option
      }
  | Refused of P.Error.t
  | Uncertain of string

val criteria_label : string
val objective : text:string -> criteria:string -> (P.Goal.Objective.t, P.Error.t) result
val objective_parts : P.Goal.Objective.t -> string * string option

val create
  :  P.Goal_query.View.t
  -> objective:string
  -> criteria:string
  -> turns:string
  -> (t, P.Error.t) result

val hold : P.Goal_query.View.t -> P.Goal_query.View.row -> (t, P.Error.t) result

val start
  :  P.Goal_query.View.t
  -> P.Goal_query.View.row
  -> input:string
  -> (t, P.Error.t) result

val resume : P.Goal_query.View.t -> P.Goal_query.View.row -> (t, P.Error.t) result
val input : P.Goal_operator_input.Offer.t -> string -> (t, P.Error.t) result
val execute : t -> Agent_client.Goal_controls.t -> outcome
val reconcile : t -> Agent_client.Goal_controls.t -> outcome

(** Display metadata for an original order under the same verified writer. *)
val describe : t -> string * string option
