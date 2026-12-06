(** First-launch view while no runtime supplies a catalog. Features can replace
    this slot with the authorized library without changing the shell. *)
val unavailable
  :  resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> Workbench.content

type row =
  { key : Gpuio.Key.t
  ; name : string
  ; status : string
  ; open_session : unit -> Workbench.action
  }

type catalog =
  | Unavailable of string
  | Loading
  | Ready of
      { rows : row list
      ; more : bool
      }

val render
  :  appearance:Library_appearance.t
  -> resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> workspace:string option
  -> catalog:catalog
  -> configure:(unit -> Workbench.action) option
  -> new_session:(unit -> Workbench.action) option
  -> controls:Workbench.action Gpuio.View.t list
  -> Workbench.content

(** Use the shared scroll surface and standard heading for an explicitly
    named scope. Without [heading], use the current-workspace cover.
    [cover] supplies the collection's own presentation. *)
val render_body
  :  appearance:Library_appearance.t
  -> resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> workspace:string option
  -> ?heading:string * string
  -> ?cover:Workbench.action Gpuio.View.t
  -> new_session:(unit -> Workbench.action) option
  -> Workbench.action Gpuio.View.t list
  -> Workbench.content
