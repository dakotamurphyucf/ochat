(** Native conversation leaf. The workbench owns navigation, the application
    owns the verified session binding and native editor, and this view owns the
    bounded transcript presentation. *)

module Workbench = Ochat_desktop_ui.Workbench
module Theme = Ochat_desktop_ui.Desktop_theme
module Resources = Ochat_desktop_ui.Resources
module Controller = Ochat_desktop_session.Session_controller

type identity =
  { agent : string
  ; workspace : string
  ; host : string
  }

type composer =
  { editor : style:Gpuio.Style.t -> Workbench.action Gpuio.View.t
  ; has_text : bool
  ; draft_restored : bool
  ; command_line : bool
  ; command_button : Workbench.action Gpuio.View.t option
  ; command_menu : Workbench.action Gpuio.View.t option
  ; submitting : bool
  ; cancelling : bool
  }

(** Use [Some] only for actions admitted by the current binding. The cancel
    callback owns the exact active operation identity and generation; the send
    callback obtains the exact committed native draft at action time. *)
type actions =
  { overview : unit -> Workbench.action
  ; submit : (unit -> Workbench.action) option
  ; cancel : (unit -> Workbench.action) option
  ; start : (unit -> Workbench.action) option
  ; reconnect : (unit -> Workbench.action) option
  ; manage_connection : (unit -> Workbench.action) option
  ; reconcile : (unit -> Workbench.action) option
  ; load_older : (unit -> Workbench.action) option
  ; jump_to_latest : (unit -> Workbench.action) option
  }

type notice =
  { title : string
  ; detail : string
  ; tone : Theme.tone
  }

module Reading : sig
  type t
  type presentation

  (** Retain with the draft for this one verified session view. Owns presentation
      state only; release it with the mounted view's saved state. *)
  val create : ?on_change:(unit -> unit) -> unit -> t

  val observe : t -> presentation Bonsai.Cont.t

  (** Sample a dynamically selected retained owner in an existing native view
      update. [on_change] invalidates that update after a disclosure or an
      explicit scroll request. Ordinary viewport reports need no redraw. *)
  val current : t -> presentation

  (** Retain the last reported viewport across a route or window-tree remount.
      Invoke on entry for an existing saved view. The current authorization and
      current history rows still determine whether an anchor can be restored. *)
  val restore : t -> unit

  (** Park the current ordinary viewport while Find owns the track. Ending
      Find restores that bookmark without accepting intervening viewport
      reports from the bar or result page. *)
  val begin_find : t -> unit

  val end_find : t -> unit

  (** Place the live view at the canonical tail when an explicit return to
      latest succeeds. *)
  val latest : t -> unit

  (** Reveal a still offered approval on the current live timeline. *)
  val reveal_latest : t -> Gpuio.Key.t -> unit

  val restore_latest : t -> Agent_protocol.History.Id.t -> offset:float -> unit

  (** Reveal an exact history row after the mounted canonical page is verified. *)
  val reveal : t -> Agent_protocol.History.Id.t -> unit

  val reveal_at_offset : t -> Agent_protocol.History.Id.t -> offset:float -> unit
  val bookmark : t -> earlier:bool -> (Gpuio.Key.t * float) option
  val position_unchanged : t -> unit -> bool
end

(** An older page is a read result for the same verified session and generation.
    Omitting it follows the canonical tail. The mounted composer stays in the
    same placement as operation, connection and window-size state change. *)
val render
  :  layout:Workbench.Layout.t
  -> resources:Resources.registered
  -> identity:identity
  -> state:Controller.State.t option
  -> composer:composer
  -> actions:actions
  -> reading:Reading.presentation
  -> notice:notice option
  -> ?delivery_actions:(string * (unit -> Workbench.action)) list
  -> ?saved_projection:Agent_client.Projection.t
  -> ?stop_session:(unit -> Workbench.action)
  -> ?copy_history:
       (Agent_client.Projection.t
        -> Agent_protocol.Public.History.t
        -> (unit -> Workbench.action) option)
  -> ?edit_history:(History_edit_offer.t -> (unit -> Workbench.action) option)
  -> ?continue_history:(unit -> Workbench.action)
  -> ?input:Conversation_input_view.t
  -> ?history_page:Agent_client.Session_handle.history_page
  -> ?checkpoint_history:Workbench.action Gpuio.View.t
  -> ?find:Conversation_find_view.t
  -> ?inspector:Conversation_inspector.t
  -> ?inspector_rows:Conversation_inspector.section_rows
  -> ?configuration:Conversation_configuration.t
  -> ?prompt_upgrade:Gpuio.Key.t * Workbench.action Gpuio.View.t
  -> unit
  -> Workbench.content
