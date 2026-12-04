open! Core

type t

(** Read the bounded SVG resources from the bundle before opening any window. *)
val load : _ Eio.Path.t -> t

module Icon : sig
  type t =
    | Brand
    | Bot
    | Close
    | User_round
    | Sessions
    | Sidebar
    | Search
    | Workspace
    | Messages
    | Runtime
    | Cpu
    | Circle_alert
    | Flask_conical
    | Activity
    | Terminal
    | Circle_check
    | Circle_x
    | Circle_minus
    | Laptop
    | Server
    | App_window
    | Link
    | Key_round
    | History
    | File_text
    | Download
    | Trash
    | Cloud_upload
    | Power
    | Arrow_right
    | Shield_alert
    | Shield_check
    | List_end
    | List_plus
    | Copy
    | Pencil
    | Unplug
    | Refresh_cw
    | Inspector_panel_right
    | Inspector_sliders_horizontal
    | Inspector_target
    | Inspector_calendar_clock
    | Inspector_layers
    | Inspector_history
end

type registered

(** Registrations live on the caller's window scope and retire with it. *)
val register
  :  t
  -> app:Gpuio_eio.App.t
  -> scope:Gpuio_eio.Scope.t
  -> registered Bonsai.Effect.t

val empty : registered

(** Borrow the existing window-scoped SVG handle for a native decoration. *)
val icon_handle : registered -> Icon.t -> Gpuio.Asset.Handle.t option

val icon
  :  registered
  -> Icon.t
  -> size:float
  -> color:Gpuio.Color.t
  -> ?on_change:(Gpuio.Image.State.t -> 'action)
  -> unit
  -> 'action Gpuio.View.t

(** Passive toolbar glyph. The same native presenter paints the text fallback
    while the SVG is loading, missing or invalid. Use inside the named button. *)
val toolbar_glyph : registered -> Icon.t -> fallback:string -> 'action Gpuio.View.t

(** Decorative full-canvas brush for the expanded REPL. *)
val repl_glow : registered -> style:Gpuio.Style.t -> 'action Gpuio.View.t option

(** Passive tone-colored layers for a collection cover. *)
val collection_layers : registered -> style:Gpuio.Style.t -> 'action Gpuio.View.t option

val manage_header_dots : registered -> style:Gpuio.Style.t -> 'action Gpuio.View.t option
