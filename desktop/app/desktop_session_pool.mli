open! Core

type 'a t

type 'a reservation =
  | Place of 'a option
  | Full

val create : capacity:int -> 'a t

(** [Place (Some owner)] transfers a reclaimable owner to the caller for
    cleanup before opening another controller. The caller serializes new
    admission through installation. Exact lookup remains available at capacity. *)
val reserve : 'a t -> is_busy:('a -> bool) -> 'a reservation

val find
  :  'a t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> 'a option

val add
  :  'a t
  -> principal:Agent_protocol.Id.Principal.t
  -> Agent_protocol.Session_ref.t
  -> 'a
  -> unit

val exists : 'a t -> f:('a -> bool) -> bool

(** The runtime has already joined its controllers when it releases this index. *)
val clear : 'a t -> unit
