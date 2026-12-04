(** The client owns the canonical pending requests. A call holds only the
    typed intent, display context, and the selector for that exact custody. *)

module Protocol = Agent_protocol
module Wire = Protocol.Developer_repl_wire
module Client = Agent_client.Developer_repl_connection

type kind =
  | Create
  | Statement
  | Run_task
  | Reset
  | Close
[@@deriving equal]

type reply =
  | Created of Studio_testing.Run_capture.Summary.t * Wire.View.t
  | Submitted of Wire.Submit.t * Wire.Submission.t
  | Task_admitted of Repl_transcript.Task.t * Wire.Task_view.t
  | Reset_done of Wire.View.t
  | Closed

type target =
  | Statement of Wire.Lookup.t
  | Task of Protocol.Developer_common.Lookup.t

type t

val kind : t -> kind
val key : t -> Protocol.Idempotency_key.t
val target : t -> target option
val capture : t -> Studio_testing.Run_capture.t option
val send : t -> Client.t -> (reply, Protocol.Error.t) result
val retry : t -> Client.t -> (unit -> (reply, Protocol.Error.t) result) option

(** Retire only the exact observed Close after a definite host rejection. *)
val abandon_close : t -> Client.t -> (unit, Protocol.Error.t) result option

val create : capture:Studio_testing.Run_capture.t -> Wire.Create.t -> t
val submit : Wire.Submit.t -> t
val run_task : view:Wire.View.t -> task:Repl_transcript.Task.t -> Wire.Task_submit.t -> t
val reset : Wire.Current_epoch.t -> t
val close : Wire.Current_epoch.t -> t
