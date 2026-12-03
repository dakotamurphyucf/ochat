(** Presentation retained with the bounded draft placement for one principal and
    host-qualified session. It never stores a host observation or a capability. *)

module Section : sig
  type t =
    | Details
    | Runs
    | Goals
    | Schedules
    | Skills
    | Recovery
  [@@deriving enumerate, equal]

  val label : t -> string
  val move_row : t -> t
end

type t

val create : unit -> t

(** Drop a transient focus request before mounting this placement again. *)
val remount : t -> unit

(** First placement chooses the approved initial width default. Later calls
    and routes keep the same choice until explicitly changed. *)
val is_open : t -> width:float -> bool

val selected : t -> Section.t
val section_visible : t -> Section.t -> bool
val details_visible : t -> bool
val toggle : t -> width:float -> unit

(** A workflow transferring focus to another control can suppress opener restoration. *)
val close : ?restore_opener:bool -> t -> unit

(** Reveal the named installed section and request native tab focus. *)
val open_section : t -> Section.t -> from_draft:bool -> unit

val composer_focus : t -> bool
val clear_composer_focus : t -> unit

(** Open Details at its model row and use the composer shortcut as the opener. *)
val open_model : t -> row:Gpuio.Key.t -> unit

val model_target : t -> Gpuio.Key.t option

(** Select a native tab, or move vertically across the tab grid and reenter
    its native focus owner on the newly selected tab. *)
val select : t -> Section.t -> unit

val move_row : t -> unit
val focus_pane : t -> bool
val opener_focus : ?model_available:bool -> t -> int option
val model_opener_focus : t -> int option
val tab_focus : t -> int
val pane_version : t -> int

val scroll
  :  t
  -> contains:(Gpuio.Key.t -> bool)
  -> Gpuio.Virtual_list.Scroll_request.t option

val remember : t -> Section.t -> Gpuio.Virtual_list.Viewport.t -> unit
