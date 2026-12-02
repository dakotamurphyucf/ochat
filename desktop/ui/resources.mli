open! Core

type t

(** Read the seven bounded SVG resources from the bundle before opening any
    window. A missing glyph uses passive native fallback text. *)
val load : _ Eio.Path.t -> t

module Icon : sig
  type t =
    | Brand
    | Sessions
    | Sidebar
    | Search
    | Workspace
    | Messages
    | Runtime
end

type registered

(** Registrations live on the caller's window scope and retire with it. *)
val register
  :  t
  -> app:Gpuio_eio.App.t
  -> scope:Gpuio_eio.Scope.t
  -> registered Bonsai.Effect.t

val empty : registered

val icon
  :  registered
  -> Icon.t
  -> size:float
  -> color:Gpuio.Color.t
  -> ?on_change:(Gpuio.Image.State.t -> 'action)
  -> unit
  -> 'action Gpuio.View.t

val decoration : registered -> Icon.t -> size:float -> Gpuio.Icon.Decoration.t option
