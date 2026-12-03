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
  :  resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> workspace:string option
  -> catalog:catalog
  -> configure:(unit -> Workbench.action) option
  -> new_session:(unit -> Workbench.action) option
  -> controls:Workbench.action Gpuio.View.t list
  -> Workbench.content

(** Use the shared cover and responsive scroll surface for an admitted catalog. *)
val render_body
  :  resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> workspace:string option
  -> ?heading:string * string * string
  -> ?cover:Workbench.action Gpuio.View.t
  -> new_session:(unit -> Workbench.action) option
  -> Workbench.action Gpuio.View.t list
  -> Workbench.content
