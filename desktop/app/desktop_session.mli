open! Core
module Controller = Ochat_desktop_session.Session_controller

type t

(** Own one controller independently of windows. A created session may start on
    its first admitted message. A retained session requires an explicit Start. *)
val open_
  :  Ochat_desktop_session.Session_runtime.t
  -> clock:_ Eio.Time.clock
  -> selection:Controller.Selection.t
  -> mode:Agent_protocol.Session.attachment_mode
  -> ?can_dispatch:(unit -> (unit, Agent_protocol.Error.t) result)
  -> unit
  -> (t, Agent_protocol.Error.t) Result.t

val controller : t -> Controller.t
val binding : t -> Controller.Binding.t
val state : t -> Controller.State.t option

val current
  :  t
  -> (Agent_protocol.Session.t * Agent_protocol.Session.attachment_mode) option

val may_send : t -> bool
val may_send_separately : t -> reviewed:Controller.Pending.t list -> bool
val may_start : t -> bool
val may_own_work : t -> bool
val needs_reopen : t -> bool

(** Transfer numerical custody only after a fresh, verified attach of this
    exact session by the same principal. No earlier receipt or view is reused. *)
val carry_work : t -> from:t -> unit

(** A receipt can arrive ahead of its durable projection. Keep the accepted
    work in app custody until the verified observation reaches that result. *)
val note_session : t -> Agent_protocol.Session.t -> unit

(** A read-only check that the projection includes every accepted receipt. *)
val observed_accepted_work : t -> Agent_client.Projection.t -> bool

(** While the selected projection has not reached the most recent committed work. *)
val awaiting_work : t -> bool

val note_run_admission : t -> Agent_protocol.Run_receipt.t -> unit
val note_mutation : t -> Agent_protocol.Mutation_result.t -> unit
val close : t -> unit

type submit_result =
  | Submitted of Agent_protocol.Method_result.Send_message.t Controller.Outcome.t
  | Start_failed of Agent_protocol.Error.t
  | Start_uncertain of Controller.Pending.t
  | Send_unverified
  | Retired

(** One calling fiber owns the submit action, with app-owned receipt bookkeeping.
    This may join the first explicit Start within the same original action. *)
val submit
  :  t
  -> view:Controller.Binding.t
  -> timing:Agent_protocol.Pending_input.Timing.t
  -> ?separate:Controller.Pending.t list * (unit -> bool)
  -> ?on_prepare:(Agent_protocol.Idempotency_key.t -> unit)
  -> on_sent:(unit -> unit)
  -> string
  -> submit_result

(** Require the mounted view at the physical request lane. A result from an
    admitted command is settled through the retained owner's receipt binding. *)
val selected
  :  t
  -> view:Controller.Binding.t
  -> ?on_accept:('a -> unit)
  -> 'a Agent_client.Reconnect.Selected.write
  -> ('a Controller.Outcome.t Controller.Request.t, Agent_protocol.Error.t) result

val can_select
  :  t
  -> view:Controller.Binding.t
  -> _ Agent_client.Reconnect.Selected.write
  -> bool

(** No page is verified while the controller is recovering. A definitive loss
    of attachment makes its retained page stale. *)
val history_page_status
  :  t
  -> Agent_client.Session_handle.history_page
  -> Agent_client.Session_handle.history_page_status option

val older_position
  :  t
  -> Agent_client.Session_handle.history_page option
  -> Agent_protocol.History.Window_request.subscribed_position option
