module Origin = Desktop_session_pool.Origin

type 'a t
type reservation

val create : capacity:int -> 'a t

(** Reserve before dispatch. A live creation and its unresolved receipt share
    one slot. [current] checks the logical approval owner without I/O. *)
val reserve : 'a t -> origin:Origin.t -> current:(unit -> bool) -> reservation option

(** Transfer the same reservation from an outstanding creation to its receipt.
    A retired or no-longer-current reservation cannot install a receipt. *)
val retain : 'a t -> reservation -> 'a -> bool

(** Release an outstanding reservation, leaving an already-retained receipt. *)
val release : 'a t -> reservation -> unit

val find : 'a t -> origin:Origin.t -> 'a option
val has_custody : 'a t -> bool

(** Remove only the exact origin on definitive reconciliation or retirement. *)
val remove : 'a t -> origin:Origin.t -> unit
