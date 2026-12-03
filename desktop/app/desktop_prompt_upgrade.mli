(** Review state belongs to one native mount. A committed cursor and in-flight
    receipt remain with the retained owner when that mount closes. *)

module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module Intent = Controller.Prompt_upgrade

type owner
type t
type form

type access =
  { projection : unit -> C.Projection.t option
  ; visible : unit -> bool
  ; can_review : unit -> bool
  ; can_write : P.Session.t C.Reconnect.Selected.write -> bool
  ; pending : unit -> (Controller.Pending.t * Intent.t) option
  ; changed : unit -> unit
  ; read :
      P.Id.Prompt_definition.t -> apply:((P.Prompt.t, P.Error.t) result -> unit) -> unit
  ; write :
      P.Session.t C.Reconnect.Selected.write
      -> record:((P.Session.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> apply:((P.Session.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reconcile :
      Controller.Pending.t
      -> record:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> apply:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> unit
  }

type row =
  | Target of P.Id.Prompt_revision.t * [ `Review | `Stop | `Unavailable ]
  | Check_receipt
  | Awaiting_readback
  | Upgraded

type decision =
  | Review
  | Moderator_consent of bool
  | Submitting
  | Check_original
  | Rejected of string

type presentation =
  { identity : P.Id.Prompt_definition.t
  ; name : string option
  ; installed : P.Id.Prompt_revision.t option
  ; target : P.Id.Prompt_revision.t
  ; decision : decision
  }

val own : unit -> owner
val mount : owner -> t
val observe : t -> access -> unit
val row : t -> access -> row option

(** A reviewed name can label only the adopted pin in a current authorized
    projection. A receipt without a reviewed name may use a fresh exact catalog read. *)
val pin_label : t -> access -> (P.Id.Prompt_revision.t * string) option

val open_review : t -> access -> unit
val form : t -> access -> form option
val present : form -> presentation
val id : form -> string
val dismiss : t -> access -> form -> unit
val toggle_consent : t -> access -> form -> unit
val confirm : t -> access -> form -> unit
