open Ochat_desktop_ui

type action = unit -> Workbench.action

type row =
  { id : Agent_protocol.Id.Workspace_definition.t
  ; name : string
  ; count : string
  ; current : bool
  ; busy : bool
  ; select : action
  }

type page =
  | Loading
  | Ready of row list
  | Failed of string

type page_action =
  | Refresh
  | First
  | Previous
  | More

type catalog =
  | Unavailable
  | Retired
  | Current of
      { host : string
      ; page : page
      ; error : string option
      ; navigation : (page_action * action) list
      }

type dialog =
  { catalog : catalog
  ; dismiss : action
  }

(** The caller supplies only rows allowed by the currently held catalog. Actions
    must recheck that authorization and the owning picker before applying. *)
val render
  :  resources:Resources.registered
  -> layout:Workbench.Layout.t
  -> selected_name:string option
  -> open_picker:action
  -> dialog:dialog option
  -> Workbench.workspace_controls
