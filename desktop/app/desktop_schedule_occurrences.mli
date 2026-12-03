(** One occurrence disclosure in a selected definition. A read token belongs to
    one expansion and attempt. Refresh and selection changes clear it. *)
module P = Agent_protocol

module Q = P.Recurrence_query

type t
type reading

type row =
  | Nominal of Q.Occurrence_id.t
  | Range of
      { first : Q.Occurrence_id.t
      ; last : int64
      }

val range : Q.History.range -> row
val contains : Q.Status.t -> Q.History.t -> row -> bool

type evidence =
  | Not_requested
  | Reading_run
  | Run_unavailable
  | Run_receipt of P.Run_query.View.t

val create : unit -> t
val clear : t -> unit
val expanded : t -> row -> bool
val toggle : t -> row -> unit
val run_evidence : t -> Q.Occurrence_id.t -> attempt:int -> evidence
val begin_read : t -> Q.Occurrence_id.t -> attempt:int -> reading option
val is_reading : t -> reading -> bool
val finish_read : t -> reading -> (P.Run_query.View.t option, P.Error.t) result -> unit
val rows : Q.Status.t -> Q.History.t -> (Q.Nominal.t * Q.Attempt.t list) list
