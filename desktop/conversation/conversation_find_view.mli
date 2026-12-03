(** Presentation of the verified selected Find bar and its exact current hit.
    The application owns the search input, result and admission. *)

module Workbench = Ochat_desktop_ui.Workbench
module Resources = Ochat_desktop_ui.Resources

type result =
  { page : Agent_client.Session_handle.history_page
  ; hit : Conversation_find.hit
  ; fragment : Conversation_find.fragment
  }

type bar =
  { input : style:Gpuio.Style.t -> Workbench.action Gpuio.View.t
  ; status : string
  ; advance : (string * (unit -> Workbench.action)) option
  ; close : unit -> Workbench.action
  ; result : result option
  }

type t =
  { open_ : unit -> Workbench.action
  ; focus_return : int
  ; bar : bar option
  }

val trigger
  :  t
  -> width:float
  -> inspector:bool
  -> resources:Resources.registered
  -> Workbench.action Gpuio.View.t

val render : bar -> resources:Resources.registered -> Workbench.action Gpuio.View.t
