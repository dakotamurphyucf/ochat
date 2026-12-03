(** An authored worker selection and its original receipt belong to the
    selected parent owner. A receipt can identify a child without granting
    authority to open or control it. *)

module P = Agent_protocol
module F = P.Fresh_run

type scope =
  { parent : F.Parent.t
  ; attachment : P.Id.Attachment.t
  ; revision : P.Id.Prompt_revision.t option
  }

type 'a delivery =
  | Unsent
  | Interrupted
  | Response of ('a, P.Error.t) result

type access =
  { current : unit -> scope option
  ; can_offer : unit -> bool
  ; can_start : unit -> bool
  ; changed : unit -> unit
  ; dispatch :
      'a.
      write:bool
      -> still_selected:(unit -> bool)
      -> (Agent_client.Fresh_runs.t -> ('a, P.Error.t) result)
      -> record:('a delivery -> unit)
      -> apply:('a delivery -> unit)
      -> unit
  }

type owner
type t

type receipt =
  { record : (F.Offer.t * F.Receipt.t) option
  ; busy : bool
  ; check : bool
  ; issue : string option
  }

val own : unit -> owner
val has_receipt_custody : owner -> bool
val mount : owner -> t
val hide : t -> unit
val observe : t -> access -> unit
val offers : t -> access -> F.Offer.t list
val offers_unavailable : t -> access -> bool
val can_start : t -> access -> F.Offer.t -> bool

val start
  :  t
  -> access
  -> F.Offer.t
  -> still_confirmed:(unit -> bool)
  -> finished:(string option -> unit)
  -> unit

val receipt : t -> access -> receipt option
val check_receipt : t -> access -> unit

(** Recheck the sealed parent placement and an exact published child receipt
    before handing its reference to the runtime's normal selection path. *)
val can_open : t -> access -> F.Receipt.t -> bool
