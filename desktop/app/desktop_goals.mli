(** Goals for one verified selected conversation. Immutable commands outlive the
    inspector mount. Goal observations and form authority belong to that mount. *)

open! Core
module P = Agent_protocol
module C = Agent_client
module Q = P.Goal_query

type owner
type t

module Form : sig
  module Id : Unique_id.Id

  type fields =
    | Create of
        { objective : string
        ; criteria : string
        ; turns : string
        }
    | Start of { input : string }
    | Resume
    | Input of
        { text : string
        ; reason : P.Goal.Reason.t
        }

  type field =
    | Objective
    | Criteria
    | Turns
    | Work_input

  type t

  val id : t -> Id.t
  val fields : t -> fields
  val submitting : t -> bool
  val issue : t -> string option
  val subject : t -> Q.View.t * Q.View.row option
end

type access =
  { projection : unit -> C.Projection.t option
  ; attachment : unit -> P.Id.Attachment.t option
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; can_review_original : unit -> bool
  ; changed : unit -> unit
  ; reveal_run : P.Id.Run.t -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (C.Goal_controls.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> (C.Goal_controls.t -> Desktop_goal_intent.outcome)
      -> record:(Desktop_goal_intent.outcome -> Desktop_goal_intent.outcome)
      -> apply:(Desktop_goal_intent.outcome -> unit)
      -> unit
  }

type action =
  | Hold
  | Start
  | Resume
  | Supply_input

type card = private
  { row : Q.View.row
  ; view : Q.View.t
  ; actions : action list
  ; offer : P.Goal_operator_input.Offer.t option
  }

type page =
  | Checking
  | Unavailable of string
  | Goals of
      { cards : card list
      ; can_create : bool
      ; create_block : string option
      }

type pending =
  | Idle
  | Submitting
  | Original of
      { receipt_only : bool
      ; action : string
      ; original_text : string option
      }

type presentation =
  { page : page
  ; pending : pending
  ; issue : string option
  }

val own : reference:P.Session_ref.t -> owner

(** Keeps the original decision with its conversation owner while the host
    outcome is uncertain. Review still requires the current writer. *)
val has_receipt_custody : owner -> bool

val mount : owner -> t
val hide : t -> unit
val observe : t -> access -> unit
val refresh : t -> access -> unit
val present : t -> access -> presentation
val create_goal : t -> access -> unit
val act : t -> access -> card -> action -> unit
val reveal_run : t -> access -> card -> unit
val form : t -> access -> Form.t option
val dismiss : t -> access -> Form.t -> unit
val edit : t -> access -> Form.t -> Form.field -> string -> unit
val current_basis : t -> access -> Form.t -> bool
val can_submit : t -> access -> Form.t -> bool
val submit : t -> access -> Form.t -> unit
val reconcile : t -> access -> unit
