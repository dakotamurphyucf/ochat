(** A Goal read uses the current physical session's verified projection and
    correlates an operator-input offer with exactly one visible authorized Run. *)

module P = Agent_protocol
module C = Agent_client
module Q = P.Goal_query

type basis =
  { attachment : P.Id.Attachment.t
  ; lineage : C.Projection.history_basis
  ; generation : int
  ; revision : int64
  }

type t = private
  { view : Q.View.t
  ; offer : P.Goal_operator_input.Offer.t option
  ; controls : bool
  }

val snapshot
  :  reference:P.Session_ref.t
  -> projection:C.Projection.t
  -> attachment:P.Id.Attachment.t
  -> (C.Projection.t * basis) option

val same_placement : C.Projection.t * basis -> basis -> bool
val read : basis -> C.Goal_controls.t -> (t, P.Error.t) result
val offer_for : t -> Q.View.row -> P.Goal_operator_input.Offer.t option
