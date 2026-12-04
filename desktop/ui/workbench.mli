open! Core

type action = unit Bonsai.Effect.t

module Layout : sig
  type t

  val width : t -> float

  (** In a route context, the workspace below the toolbar after any docked
      sidebar. The compact overlay drawer takes no space from this width. *)
  val content_width : t -> float

  val height : t -> float
  val compact : t -> bool
end

module Route : sig
  module Approval_id : Core.Unique_id.Id

  type selection =
    { reference : Agent_protocol.Session_ref.t
    ; generation : int
    ; approval : Approval_id.t option
    }
  [@@deriving equal]

  type t =
    | Library
    | Conversation of Agent_protocol.Session_ref.t
    | Selected_conversation of selection
    | Studio of { origin : selection option }
    | Runtime_hosts
  [@@deriving equal]

  val reference : t -> Agent_protocol.Session_ref.t option
end

(** A process-local entry in one window's Back/Forward history. *)
module Visit : sig
  module Id : Unique_id.Id

  type kind =
    | Opened
    | Library_scope
    | Revisited

  type t = private
    { id : Id.t
    ; route : Route.t
    ; kind : kind
    ; retained : Id.t list
    }
end

type content =
  { title : string
  ; body : action Gpuio.View.t
  ; inspector : action Gpuio.View.t option
  ; developer_dock : action Gpuio.View.t option
  }

type context =
  { layout : Layout.t
  ; route : Route.t
  ; visit_id : Visit.Id.t
  ; navigate : Route.t -> action
  ; return_to_origin : (unit -> action) option
  }

(** [return_to_origin] is available to the originating Studio's own chrome.
    It preserves shell Back and Forward history and ignores an obsolete
    control after the current Studio origin changes. *)

(** A scoped launcher action supplied by the currently mounted route. Its
    callback must revalidate the selection when invoked. IDs are unique in the
    workbench command registry. *)
type launcher_action =
  { id : Gpuio.Command.Id.t
  ; label : string
  ; keywords : string list
  ; content : action Gpuio.View.t
  ; enabled : bool
  ; invoke : unit -> action
  }

(** Search belongs to the application and is scoped to one window and route.
    [observe] retires the previous query on edits, dismissal, and composition.
    [rows] returns only commands bound to the supplied native query identity.
    Command callbacks must reauthorize their original target. *)
type launcher_search =
  { observe : Route.t -> Gpuio.Command_palette.Snapshot.t option -> action
  ; rows :
      resources:Resources.registered
      -> context
      -> Gpuio.Command_palette.Snapshot.t
      -> launcher_action list
  }

type workspace_controls =
  { trigger : action Gpuio.View.t
  ; dialog : action Gpuio.View.t option
  }

val workspace_plate
  :  Resources.registered
  -> compact:bool
  -> name:string
  -> label:string
  -> on_press:(unit -> action) option
  -> action Gpuio.View.t

type sidebar_content =
  { sections : action Gpuio.View.t list
  ; runtime : action Gpuio.View.t option
  }

type slots =
  { library : context -> content
  ; conversation : (Agent_protocol.Session_ref.t -> context -> content) option
  ; studio : (origin:Route.selection option -> context -> content) option
  ; runtime_hosts : (context -> content) option
  ; sidebar : (context -> dismiss_drawer:(unit -> action) -> sidebar_content) option
  ; status : string
  }

(** Mount the workbench for one exact window. A slot navigates by sending a route
    through its context. Conversation and originating Studio preserve the exact
    host-qualified reference, observed incarnation and process-local approval.
    A destination rechecks authorization before any
    operation, including on Back or return to the originating session. Library
    and conversation controllers keep their saved query, drafts and scroll state
    outside the view. Shell route entry focuses the first eligible native control
    in that route's surface. A slot with a specific surviving focus target can use
    its widget's public focus controller once mounted. Modal focus restoration
    uses GPUIO's native policy. The Library sidebar slot can dismiss the compact
    drawer when it selects a scope or opens its own sheet. [open_sessions]
    handles explicit Sessions destination actions, including the shortcut.
    [studio_expanded] temporarily hides the sidebar
    and its toggle on the Studio route without changing saved sidebar state. *)
val component
  :  ?initial_route:Route.t
  -> ?on_visit:(Visit.t -> open_library_scope:(unit -> action) -> action)
  -> ?open_sessions:(context -> action)
  -> ?workspace_picker:
       (resources:Resources.registered
        -> context
        -> dismiss_drawer:(unit -> action)
        -> workspace_controls)
         option
         Bonsai.Cont.t
  -> ?overlay:
       (layout:Layout.t -> resources:Resources.registered -> action Gpuio.View.t option)
         Bonsai.Cont.t
  -> ?studio_expanded:bool Bonsai.Cont.t
  -> ?launcher_search:launcher_search Bonsai.Cont.t
  -> ?attention:
       (resources:Resources.registered -> context -> action Gpuio.View.t option)
         Bonsai.Cont.t
  -> ?launcher_actions:
       (resources:Resources.registered -> context -> launcher_action list) Bonsai.Cont.t
  -> app:Gpuio_eio.App.t
  -> resources:Resources.t
  -> window:Gpuio_eio.App.Window.t
  -> initial_width:float
  -> initial_height:float
  -> slots:(layout:Layout.t -> resources:Resources.registered -> slots) Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> action Gpuio.View.t Bonsai.Cont.t
