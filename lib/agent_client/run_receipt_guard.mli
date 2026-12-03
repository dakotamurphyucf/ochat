module P = Agent_protocol

(** Admit the immutable proof of this writer's original managed Run only. *)
val response_matches
  :  initialized:P.Initialize.Response.t option
  -> P.Run_start.t
  -> P.Public.Result.t
  -> bool

val receipt_matches
  :  initialized:P.Initialize.Response.t option
  -> P.Run_start.t
  -> P.Command_receipt.committed
  -> bool
