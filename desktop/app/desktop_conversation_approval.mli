open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module UI = Ochat_desktop_conversation.Conversation_input_view
module Model = Ochat_desktop_conversation.Conversation_input.Approval
module Effect = Bonsai.Effect
module Theme = Ochat_desktop_ui.Desktop_theme

type access =
  { fields : unit -> P.Public.Snapshot.Fields.t option
  ; changed : unit -> unit
  ; receipt_pending : P.Id.Permission.t -> bool
  ; can_respond : P.Permission.t C.Reconnect.Selected.write -> bool
  ; respond :
      P.Permission.t C.Reconnect.Selected.write
      -> apply:((P.Permission.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reveal : P.Id.Permission.t -> unit
  ; notice : title:string -> Theme.tone -> string -> unit
  }

type t

val create : unit -> t
val observe : t -> P.Public.Snapshot.Fields.t -> unit
val present : t -> access -> P.Public.Snapshot.Fields.t -> UI.approval list
val jump : access -> P.Public.Snapshot.Fields.t -> (unit -> unit Effect.t) option
