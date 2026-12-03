open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module UI = Ochat_desktop_conversation.Conversation_input_view
module Effect = Bonsai.Effect

type access =
  { projection : unit -> C.Projection.t option
  ; changed : unit -> unit
  ; draft : Desktop_drafts.Entry.t
  ; can_show_draft : unit -> bool
  ; can_inspect_full_history : unit -> bool
  ; has_permission_receipt : P.Id.Permission.t -> bool
  ; can_write : 'a. 'a C.Reconnect.Selected.write -> bool
  ; read :
      'a. 'a C.Reconnect.Selected.read -> apply:(('a, P.Error.t) result -> unit) -> unit
  ; write :
      'a.
      'a C.Reconnect.Selected.write
      -> on_accept:('a -> unit)
      -> record:(('a Controller.Outcome.t, P.Error.t) result -> unit)
      -> apply:(('a Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reconcile :
      Controller.Pending.t
      -> record:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> apply:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> unit
  ; note_mutation : P.Mutation_result.t -> unit
  ; reveal : P.History.Window_request.anchor -> unit Effect.t
  ; reveal_approval : P.Id.Permission.t -> unit
  ; notice : title:string -> Ochat_desktop_ui.Desktop_theme.tone -> string -> unit
  }

type t

val create : unit -> t

(** Observe the verified durable projection. Reads are bounded and coalesced
    for the current mount. A stale or unverified response grants no actions. *)
val observe : t -> access -> unit

(** A real deferred acknowledgement triggers inspection even when a bounded
    projection has not yet delivered the queue event. *)
val acknowledged_deferred : t -> access -> unit

(** A typed queue page is available at the current verified observation. *)
val has_current_queue : t -> C.Projection.t -> bool

val present : t -> access -> timing:bool -> UI.t

module Form = Desktop_pending_review

val form : t -> access -> Form.t option
val edit : t -> access -> Form.t -> string -> unit Effect.t
val dismiss : t -> access -> Form.t -> unit Effect.t
val submit : t -> access -> Form.t -> text:string option -> unit Effect.t
val check_receipt : t -> access -> Form.t -> unit Effect.t
val reveal : t -> access -> Form.t -> unit Effect.t
val review_queue : t -> access -> Form.t -> unit Effect.t
val check_item : t -> access -> Form.t -> unit Effect.t
