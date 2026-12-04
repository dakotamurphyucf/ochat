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

type 'a reservation =
  | Place of 'a option
  | Full

val create : capacity:int -> 'a t

(** [Place (Some owner)] transfers a reclaimable owner to the caller for
    cleanup before opening another controller. The caller serializes new
    admission through installation. Exact lookup remains available at capacity. *)
val can_reserve : 'a t -> is_busy:('a -> bool) -> bool

val reserve : 'a t -> is_busy:('a -> bool) -> 'a reservation

val find
  :  'a t
  -> origin:Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> 'a option

val add
  :  'a t
  -> origin:Origin.t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> 'a
  -> unit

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
