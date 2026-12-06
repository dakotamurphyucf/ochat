open! Core

type t

type view =
  | Catalog
  | Attention
[@@deriving equal]

type snapshot

module Search_editor_id : Unique_id.Id

(** Keep the native field, including an unsubmitted draft, across ordinary
    submissions and page updates. A newly seeded scope or launcher handoff owns
    a new field. *)
val search_editor_id : t -> view -> Search_editor_id.t

type presentation =
  { filter : Library_browser.filter
  ; page : Library_aggregate.presentation option
  ; matches : Library_aggregate.Search.presentation option
  ; term : string
  ; notice : Agent_protocol.Error.t option
  ; loading : bool
  ; restart : bool
  ; previous : bool
  ; has_next : bool
  ; first_row : int
  }

val create : scope:Gpuio_eio.Scope.t -> changed:(unit -> unit) -> t

(** Change the exact set of sources, without dialing one. A changed source
    resets invalid cursors, but other sources remain visible until refreshed. *)
val sources : t -> Library_aggregate.source list -> unit

val select_workspace
  :  t
  -> Library_aggregate.workspace
  -> source:Library_service.Scope.t option
  -> unit

val workspace : t -> Library_aggregate.workspace

(** The configured workspace only when the picker is using the original
    verified source. Two runtimes can advertise the same workspace ID. *)
val workspace_on
  :  t
  -> Library_service.Scope.t
  -> Agent_protocol.Id.Workspace_definition.t option

val selected : t -> view -> bool
val enter : t -> view -> unit
val leave : t -> unit
val snapshot : t -> view -> snapshot
val restore : t -> view -> snapshot -> unit
val refresh_attention : t -> unit
val presentation : t -> view -> presentation
val attention : t -> Library_aggregate.count
val attention_has_more : t -> bool
val attention_rows : t -> Library_aggregate.row list
val capture : t -> view -> current:(unit -> bool) -> Library_aggregate.Search.scope
val submit : ?origin:Library_aggregate.Search.scope -> t -> view -> string -> unit
val filter : t -> Library_browser.filter -> unit
val move : t -> view -> Library_pages.direction -> unit

(** Bind an asynchronous admission and its later navigation to the original
    visible page, selected row and host. A page or selection change retires it. *)
val select : t -> view -> Library_aggregate.row -> (unit -> bool) option

val select_match : t -> view -> Library_aggregate.Search.item -> (unit -> bool) option
