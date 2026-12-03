module P = Agent_protocol
module Resources = Ochat_desktop_ui.Resources
module Workbench = Ochat_desktop_ui.Workbench

type action = Workbench.action

type timing =
  { value : P.Pending_input.Timing.t
  ; set : P.Pending_input.Timing.t -> action
  }

type approval =
  { request : P.Permission.t
  ; open_details : bool
  ; toggle_details : unit -> action
  ; choose : P.Permission.choice -> (unit -> action) option
  }

type pending =
  { item : P.Pending_query.Item.t
  ; edit : (unit -> action) option
  ; remove : (unit -> action) option
  }

type queue =
  { rows : pending list
  ; offset : int
  ; first : (unit -> action) option
  ; next : (unit -> action) option
  }

type t =
  { timing : timing option
  ; approvals : approval list
  ; queue : queue option
  ; review : (unit -> action) option
  ; jump_to_approval : (unit -> action) option
  ; refresh_queue : (unit -> action) option
  }

val empty : t
val timing : timing -> action Gpuio.View.t
val queue : resources:Resources.registered -> compact:bool -> queue -> action Gpuio.View.t
val approval_key : P.Id.Permission.t -> Gpuio.Key.t

val approval
  :  resources:Resources.registered
  -> compact:bool
  -> agent:string
  -> host:string
  -> approval
  -> Gpuio.Key.t * action Gpuio.View.t
