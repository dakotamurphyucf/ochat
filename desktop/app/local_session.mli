open! Core
module Controller = Ochat_desktop_session.Session_controller

type t

(** Own one controller independently of windows. Local creation starts on the first
    admitted message. A retained session requires its explicit Start action. *)
val open_
  :  clock:_ Eio.Time.clock
  -> Local_host.t
  -> selection:Controller.Selection.t
  -> (t, Agent_protocol.Error.t) Result.t

val controller : t -> Controller.t
val binding : t -> Controller.Binding.t
val state : t -> Controller.State.t option
val may_send : t -> bool
val may_start : t -> bool
val may_own_work : t -> bool
val close : t -> unit

type submit_result =
  | Submitted of
      Agent_protocol.Method_result.Send_message.t Controller.Outcome.t * (unit -> bool)
  | Start_failed of Agent_protocol.Error.t
  | Start_uncertain of Controller.Pending.t
  | Retired

(** One calling fiber owns the submit action, with app-owned receipt bookkeeping.
    This may join the first explicit Start within the same original action. *)
val submit : t -> string -> submit_result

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
