open! Core

module Origin : sig
  (** An app-owned runtime binding. Allocate a new token for every distinct
      durable approval, and keep it stable until that approval is released. *)
  type t

  val embedded : t
  val named_approval : unit -> t
  val equal : t -> t -> bool
end

module Key : sig
  type t [@@deriving equal]

  val create
    :  origin:Origin.t
    -> principal:Agent_protocol.Id.Principal.t
    -> reference:Agent_protocol.Session_ref.t
    -> t
end

type 'a t
type slot

type 'a reservation =
  | Place of
      { slot : slot
      ; reclaim : 'a option
      }
  | Full

type commit_error =
  | Reservation_retired
  | Reference_changed
  | Existing_owner

val create : capacity:int -> 'a t

(** Held places count against capacity. Exact lookup remains available at capacity. *)
val can_reserve : 'a t -> is_busy:('a -> bool) -> bool

(** Hold one place for the given origin and principal. [reference] is absent only
    before a new session is assigned an identity. A returned [reclaim] belongs to
    the caller for cleanup. An already indexed or reserved reference is occupied. *)
val reserve
  :  'a t
  -> origin:Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> reference:Agent_protocol.Session_ref.t option
  -> is_busy:('a -> bool)
  -> 'a reservation

(** Consume the exact live slot and install a new owner atomically. On error the
    caller still owns any live reservation and the uninstalled controller. *)
val commit
  :  'a t
  -> slot
  -> Agent_protocol.Session_ref.t
  -> 'a
  -> (unit, commit_error) Result.t

(** Release an unused slot. It is safe to release a consumed or retired slot. *)
val release : 'a t -> slot -> unit

val find
  :  'a t
  -> origin:Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> 'a option

(** Move only the previously indexed physical owner to the front of the pool. *)
val touch
  :  'a t
  -> origin:Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> 'a
  -> bool

(** Transfer just this exact cached owner to the caller. *)
val take
  :  'a t
  -> origin:Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> 'a option

(** Inspect bounded owners for exactly one approved runtime and account. *)
val filter_map
  :  'a t
  -> origin:Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> f:(Agent_protocol.Session_ref.t -> 'a -> 'b option)
  -> 'b list

val exists : 'a t -> origin:Origin.t -> f:('a -> bool) -> bool
val exists_any : 'a t -> f:('a -> bool) -> bool

(** Invalidate outstanding slots for the retired origin and retain only its
    owners for which [retain] returns true. Other origins are unaffected. *)
val retire_origin : 'a t -> origin:Origin.t -> retain:('a -> bool) -> unit

(** The runtime has already joined its controllers when it releases this index. *)
val clear : 'a t -> unit

(** An async selection must resume the latest route after the originating
    view leaves, whether the original attachment succeeds or fails. *)
module Selection : sig
  type t
  type stamp

  val create : unit -> t
  val capture : t -> stamp
  val invalidate : t -> unit
  val is_current : t -> stamp -> bool
  val finish : t -> stamp -> current:(unit -> 'a) -> superseded:(unit -> 'a) -> 'a
end
