open Gpuio

type t
type presentation

val create : ?on_change:(unit -> unit) -> unit -> t
val observe : t -> presentation Bonsai.Cont.t

(** Sample a dynamically selected retained owner in an existing native view
      update. [on_change] invalidates that update after a disclosure or an
      explicit scroll request. Ordinary viewport reports need no redraw. *)
val current : t -> presentation

val restore : t -> unit

(** Keep the ordinary bookmark until Find returns ownership of the track.
    Viewport events produced while the Find bar changes its layout do not
    move the ordinary reading position. *)
val begin_find : t -> unit

val end_find : t -> unit
val latest : t -> unit

(** The ordinary visible reading place, including while Find owns the viewport. *)
val bookmark : t -> earlier:bool -> (Key.t * float) option

val position_unchanged : t -> unit -> bool
val reveal : t -> Agent_protocol.History.Id.t -> unit
val reveal_at_offset : t -> Agent_protocol.History.Id.t -> offset:float -> unit
val reveal_latest : t -> Key.t -> unit
val restore_latest : t -> Agent_protocol.History.Id.t -> offset:float -> unit
val is_open : presentation -> string -> bool
val toggle : presentation -> string -> unit Bonsai.Effect.t

module Timeline : sig
  type t =
    | Latest
    | Earlier of Key.t
    | Find
end

val scroll
  :  presentation
  -> timeline:Timeline.t
  -> contains:(Key.t -> bool)
  -> Virtual_list.Scroll_request.t option

val on_viewport
  :  presentation
  -> timeline:Timeline.t
  -> Virtual_list.Viewport.t
  -> unit Bonsai.Effect.t
