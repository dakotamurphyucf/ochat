(** Runs for one selected conversation. The transport and original command
    receipts remain with the selected session controller. A retired view
    can neither start work nor disclose a page. *)

open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller

type owner
type t

module Form : sig
  module Id : Unique_id.Id

  type target =
    | Existing
    | Fresh of P.Fresh_run.Offer.t
  [@@deriving equal]

  type t

  val id : t -> Id.t
  val target : t -> target
  val mode : t -> P.Run.Mode.t
  val text : t -> string
  val submitting : t -> bool
  val issue : t -> string option
end

type access =
  { input : Desktop_conversation_input.access
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; authored : Desktop_fresh_runs.access
  ; attachment : unit -> P.Id.Attachment.t option
  ; pending : unit -> Controller.Pending.t option
  ; read :
      still_selected:(unit -> bool)
      -> P.Run_query.Request.t
      -> apply:((P.Run_query.View.t P.Page.t, P.Error.t) result -> unit)
      -> unit
  ; lookup :
      still_selected:(unit -> bool)
      -> P.Run_query.Lookup_request.t
      -> apply:((P.Run_query.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> P.Run_receipt.t C.Reconnect.Selected.write
      -> on_accept:(P.Run_receipt.t -> unit)
      -> apply:((P.Run_receipt.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; note_admission : P.Run_receipt.t -> unit
  ; cancellation_pending : generation:int -> P.Id.Operation.t -> bool
  ; cancel : generation:int -> P.Id.Operation.t -> (unit -> unit Bonsai.Effect.t) option
  ; reveal_approval : compact:bool -> P.Id.Permission.t -> unit
  }

type action =
  | Approval of P.Id.Permission.t
  | Cancel_work of P.Id.Operation.t

type link_origin =
  | Goal_episode
  | Fresh_session

type card =
  { view : P.Run_query.View.t
  ; manual : bool
  ; expanded : bool
  ; link_origin : link_origin option
  ; cancellation_requested : bool
  ; actions : action list
  }

type page =
  | Checking
  | Unavailable of string
  | Rows of
      { cards : card list
      ; has_older : bool
      ; has_latest : bool
      }

type presentation =
  { page : page
  ; can_start : bool
  ; start_block : string option
  ; check_original : bool
  ; reconciling : bool
  ; issue : string option
  }

val own : reference:P.Session_ref.t -> owner
val has_fresh_receipt_custody : owner -> bool

(** Remember a validated admission settled from either Runs or Runtime Hosts. *)
val remember : owner -> P.Run_receipt.t -> unit

val mount : owner -> t
val hide : t -> unit
val observe : t -> access -> unit
val present : t -> access -> presentation
val refresh : t -> access -> unit
val older : t -> access -> unit
val latest : t -> access -> unit
val toggle_receipt : t -> access -> P.Id.Run.t -> unit
val act : t -> access -> compact:bool -> P.Id.Run.t -> action -> unit Bonsai.Effect.t
val show : t -> access -> unit
val form : t -> access -> Form.t option
val dismiss : t -> access -> Form.t -> unit
val choose_mode : t -> access -> Form.t -> P.Run.Mode.t -> unit
val choose_target : t -> access -> Form.t -> Form.target -> unit
val fresh_offers : t -> access -> P.Fresh_run.Offer.t list
val fresh_offers_unavailable : t -> access -> bool
val existing_block : t -> access -> string option
val fresh_receipt : t -> access -> Desktop_fresh_runs.receipt option
val check_fresh_receipt : t -> access -> unit
val can_open_fresh_receipt : t -> access -> P.Fresh_run.Receipt.t -> bool
val edit : t -> access -> Form.t -> string -> unit
val can_submit : t -> access -> Form.t -> bool
val submit : t -> access -> Form.t -> string -> unit
val submit_fresh : t -> access -> Form.t -> unit
val check_receipt : t -> access -> unit

(** Reveal a single authorized exact Run, independent of list pagination. *)
val reveal : t -> access -> origin:link_origin -> P.Id.Run.t -> unit
