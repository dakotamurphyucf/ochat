open Gpuio

type t
type presentation

val create : unit -> t
val observe : t -> presentation Bonsai.Cont.t
val restore : t -> unit
val latest : t -> unit
val is_open : presentation -> string -> bool
val toggle : presentation -> string -> unit Bonsai.Effect.t

module Timeline : sig
  type t =
    | Latest
    | Earlier of Key.t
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
