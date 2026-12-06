open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module View = Ochat_desktop_conversation.Conversation_configuration

(** A configuration intent belongs to the retained session owner. Readbacks and
    controls belong to one mounted view of that owner. *)
type owner

type t

val own : unit -> owner
val mount : owner -> t

type observation =
  { generation : int
  ; configuration : P.Session_configuration.t
  ; options : P.Session_configuration_options.t option
  }

(** Read both values through one verified physical selection. The caller
    rechecks this selection and approval again at native delivery. *)
val read_selected
  :  Controller.t
  -> binding:Controller.Binding.t
  -> wait_for_lane:bool
  -> (Controller.Selected.t * observation, P.Error.t) result

type access =
  { projection : unit -> C.Projection.t option
  ; visible : unit -> bool
  ; changed : unit -> unit
  ; pending : unit -> Controller.Pending.t option
  ; can_write : P.Session_configuration.t C.Reconnect.Selected.write -> bool
  ; read : apply:((observation, P.Error.t) result -> unit) -> unit
  ; write :
      P.Session_configuration.t C.Reconnect.Selected.write
      -> on_accept:(P.Session_configuration.t -> unit)
      -> finish:
           ((P.Session_configuration.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reconcile :
      Controller.Pending.t
      -> finish:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> unit
  ; reference : P.Session_ref.t
  }

(** Request the initial observation, then refresh on new durable events while
    Details is visible. [refresh_on_open] also permits an explicit user opening to
    refresh without a new event. At most one read is outstanding, with a single
    coalesced follow-up. *)
val observe : t -> ?refresh_on_open:bool -> access -> unit

val is_reading : t -> bool

(** Recheck visible settings after a selected mutation has released the shared
    command lane, including when an earlier observation reached it too soon. *)
val refresh_visible : t -> access -> unit

val hide : t -> unit

(** A read-only observation that does not admit an operation. *)
val readiness : t -> access -> P.Session_configuration_options.readiness

val present : t -> access -> View.t
