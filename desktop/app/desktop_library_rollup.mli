open! Core

type t

type view =
  | Catalog
  | Attention

type presentation =
  { filter : Library_browser.filter
  ; page : Library_aggregate.presentation option
  ; loading : bool
  ; previous : bool
  ; first_row : int
  }

val create : scope:Gpuio_eio.Scope.t -> changed:(unit -> unit) -> t

(** Change the exact set of sources, without dialing one. A changed source
    resets invalid cursors, but other sources remain visible until refreshed. *)
val sources : t -> Library_aggregate.source list -> unit

val select_workspace : t -> Library_aggregate.workspace -> unit
val enter : t -> view -> unit
val leave : t -> unit
val refresh_attention : t -> unit
val presentation : t -> view -> presentation
val attention : t -> Library_aggregate.count
val filter : t -> Library_browser.filter -> unit
val move : t -> view -> Library_pages.direction -> unit

(** Bind an asynchronous admission and its later navigation to the original
    visible page, selected row and host. A page or selection change retires it. *)
val select : t -> view -> Library_aggregate.row -> (unit -> bool) option
