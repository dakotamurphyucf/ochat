open! Core
module P = Agent_protocol

type selection =
  | Owned of P.Recovery_note_share_control.Selection.t
  | Received of P.Recovery_note_share_control.Reference.t
[@@deriving equal]

type body =
  | Closed
  | Opening of selection
  | Open of selection * string

type 'a request =
  selection
  -> still_selected:(unit -> bool)
  -> apply:(('a, P.Error.t) result -> unit)
  -> unit

type access =
  { current : unit -> bool
  ; allowed : selection -> bool
  ; read : string request
  ; verify : bool request
  ; now : unit -> Mtime.t
  ; after : float -> (unit -> unit) -> unit
  ; changed : unit -> unit
  ; read_failed : unit -> unit
  ; access_lost : unit -> unit
  }

type t

val create : unit -> t
val close : t -> unit

(** Retire an open or pending body that is absent from the new verified
    outline. Outline reads do not renew the displayed body's lease. *)
val reconcile : t -> allowed:(selection -> bool) -> unit

val present : t -> access -> body
val read : t -> access -> selection -> unit
