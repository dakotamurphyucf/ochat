open! Core
module P = Agent_protocol
module Q = P.Recurrence_query
module Control = P.Recurrence_control
module Client = Agent_client.Recurrence_controls

type selection =
  { generation : int
  ; attachment : P.Id.Attachment.t
  ; control : bool
  }
[@@deriving equal]

type access =
  { selection : unit -> selection option
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; changed : unit -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (Client.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> Control.Intent.t
      -> record:((Control.Receipt.t, P.Error.t) result -> unit)
      -> apply:((Control.Receipt.t, P.Error.t) result -> unit)
      -> unit
  }

(** Stable custody belongs to the exact selected session/principal owner.
    Hiding the inspector discards reads, retaining any original submitted intent. *)
type owner

type t

val own : reference:P.Session_ref.t -> owner
val has_receipt : owner -> bool
val mount : owner -> t
val hide : t -> unit
val observe : t -> access -> unit

type catalog =
  | Checking
  | Unavailable of string
  | Verified of Q.Definition.t list Q.Result.view

type details =
  | No_definition
  | Reading
  | Failed of string
  | Observed of Q.Status.t * Q.History.t

type presentation =
  { catalog : catalog
  ; selected : P.Id.Recurrence.t option
  ; details : details
  ; can_write : bool
  ; can_check_original : bool
  ; checking_original : bool
  ; notice : string option
  }

val present : t -> access -> presentation
val refresh : t -> access -> unit
val inspect : t -> access -> P.Id.Recurrence.t -> unit
val row_expanded : t -> access -> Desktop_schedule_occurrences.row -> bool
val toggle_row : t -> access -> Desktop_schedule_occurrences.row -> unit

val run_evidence
  :  t
  -> access
  -> Q.Occurrence_id.t
  -> attempt:int
  -> Desktop_schedule_occurrences.evidence

val inspect_run : t -> access -> Q.Occurrence_id.t -> attempt:int -> unit
val pause : t -> access -> P.Id.Recurrence.t -> unit
val resume : t -> access -> P.Id.Recurrence.t -> unit

(** Rerun the exact original submission with a current verified writer.
    Its retained receipt is checked before the host considers new admission. *)
val check_original : t -> access -> unit

module Review : sig
  module Id : Unique_id.Id

  module Collection : sig
    type t
  end

  type t

  val id : t -> Id.t
  val replacement : t -> P.Id.Recurrence.t option
  val definition_revision : t -> int64 option
  val source : t -> P.Run_source.t option
  val draft : t -> Desktop_schedule_form.t
  val busy : t -> bool
  val can_refresh : t -> bool
  val needs_refresh : t -> bool
  val error : t -> string option
end

val review : t -> access -> Review.t option
val create : t -> access -> unit
val edit : t -> access -> P.Id.Recurrence.t -> unit
val dismiss : t -> access -> Review.t -> unit

val update
  :  t
  -> access
  -> Review.t
  -> (Desktop_schedule_form.t -> Desktop_schedule_form.t)
  -> unit

type save_availability =
  { enabled : bool
  ; issues : Desktop_schedule_form.Validation.error list
  }

val save_availability : t -> access -> Review.t -> save_availability

val begin_save
  :  t
  -> access
  -> Review.t
  -> expected:Desktop_schedule_form.t
  -> Review.Collection.t option

val save
  :  t
  -> access
  -> Review.t
  -> Review.Collection.t
  -> (Desktop_schedule_form.t, string) result
  -> unit

val mark_composing : t -> access -> Review.t -> unit
val refresh_review : t -> access -> Review.t -> unit
