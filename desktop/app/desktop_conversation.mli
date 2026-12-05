open! Core
open Ochat_desktop_ui
module Controller = Desktop_session.Controller
module Input = Gpuio.Text_input

type notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

(** App-owned working state. The controller, an admitted command and its
    original receipt can outlive all views. *)
type owned

val own
  :  scope:Gpuio_eio.Scope.t
  -> session:Desktop_session.t
  -> reference:Agent_protocol.Session_ref.t
  -> principal:Agent_protocol.Id.Principal.t
  -> agent:string
  -> workspace:string
  -> host_name:string
  -> changed:(unit -> unit)
  -> describe_error:(Agent_protocol.Error.t -> string)
  -> owned

val may_own_work : owned -> bool
val has_unresolved_operator_request : owned -> bool
val has_receipt_custody : owned -> bool
val has_receipt_custody_after_revocation : owned -> bool

(** Actions using a mounted conversation as their authority preserve that mount. *)
val blocks_reclaim : owned -> preserve_mount:bool -> bool

val has_active_turn : owned -> bool
val needs_reopen : owned -> bool
val take_receipts : owned -> Desktop_session.t -> (unit, Agent_protocol.Error.t) result

(** Replace an inaccessible controller after verifying the same authority and
    session. Return the old controller for the caller to join. *)
val renew : owned -> Desktop_session.t -> Desktop_session.t

val close : owned -> unit

(** Each mount authorizes a fresh window/route view. A retired mount can
    never admit another action, even when the same session is mounted again. *)
type t

type verify_read =
  still_selected:(unit -> bool)
  -> apply:((unit, Agent_protocol.Error.t) result -> unit)
  -> unit

module Mount_id : Unique_id.Id

val mount
  :  owned
  -> window:Gpuio_eio.App.Window.t
  -> sleep:(float -> unit)
  -> note_clock:Eio.Time.Mono.ty Eio.Time.Mono.t
  -> verify_read:verify_read option
  -> draft:Desktop_drafts.Entry.t option
  -> expected_generation:int option
  -> (t, Agent_protocol.Error.t) result

val id : t -> Mount_id.t
val retire : t -> unit
val owner : t -> owned
val session : owned -> Desktop_session.t
val remember_run : owned -> Agent_protocol.Run_receipt.t -> unit
val set_editor : t -> Gpuio_eio.Text_input.t -> unit

(** Read the currently mounted native draft, without reconnecting or opening
    checkpoint data. Known preedit blocks Quit until composition is resolved. *)
val prepare_draft_quit : t -> (unit, string) result Bonsai.Effect.t

(** Transfer requested focus once the receiving editor and any modal dismissal are displayed. *)
val focus_draft_after_display : t -> Gpuio_eio.Text_input.t -> Workbench.action

val local : t -> Desktop_session.t
val generation : t -> int option
val reference : t -> Agent_protocol.Session_ref.t
val agent : t -> string
val workspace : t -> string
val host_name : t -> string
val current : t -> bool
val state : t -> Controller.State.t option
val refresh_observation : t -> unit
val suspend_observation : t -> unit

(** Called only from the current Conversation route's admitted observation. *)
val observe_draft_checkpoint
  :  t
  -> Desktop_draft_checkpoint.t
  -> target:(int -> Desktop_route_checkpoint.Session.t option)
  -> authority_current:(unit -> bool)
  -> check_authority:(unit -> bool)
  -> unit

val inspector
  :  t
  -> Controller.State.t option
  -> Ochat_desktop_conversation.Conversation_inspector.t

val notice : t -> notice option
val can_show_draft : t -> bool
val draft : t -> string
val draft_restored : t -> bool

val reading_presentation
  :  t
  -> Ochat_desktop_conversation.Conversation_view.Reading.presentation

val has_draft : t -> bool
val is_submitting : t -> bool
val is_cancelling : t -> bool
val can_send : t -> bool
val can_start : t -> bool
val can_cancel : t -> bool
val can_reattach : t -> bool
val can_reconcile : t -> bool
val can_read_older : t -> bool
val history_page : t -> Agent_client.Session_handle.history_page option
val retire_stale_history : t -> unit
val find : t -> Desktop_conversation_find.t * Desktop_conversation_find.access

(** Operate only while this exact mount can still read its selected history. *)
val open_find
  :  ?return_to_composer:bool
  -> t
  -> close_inspector:bool
  -> unit Bonsai.Effect.t

val commands : t -> Desktop_inline_commands.t
val command_context : t -> Agent_client.Session_commands.Context.t

type command_result =
  | Navigation of Agent_client.Session_commands.Navigation.t
  | Control of Agent_client.Session_commands.Control.Outcome.t Controller.Outcome.t

(** Scope admission to this mount; record a settled control in the retained
    owner before delivering it only to the same verified view. *)
val run_session_command
  :  t
  -> Agent_client.Session_commands.Invocation.t
  -> apply:((command_result, string) result -> Workbench.action)
  -> Workbench.action

val open_command_section
  :  t
  -> Ochat_desktop_conversation.Conversation_inspector_state.Section.t
  -> from_draft:bool
  -> Workbench.action

val command_notice : t -> string -> Workbench.action

val clear_command_text
  :  t
  -> Gpuio_eio.Text_input.t
  -> Input.Snapshot.t
  -> Workbench.action

val observe_draft
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> editor:Gpuio_eio.Text_input.t
  -> Input.Event.t
  -> Workbench.action

(** Offer a local composer edit from this exact authorized history projection.
    The selected read binding, draft lease and text revision must still match
    when the native edit runs. This does not send a host command. *)
val copy_history_action
  :  t
  -> editor:Gpuio_eio.Text_input.t
  -> Agent_client.Projection.t
  -> Agent_protocol.Public.History.t
  -> (unit -> Workbench.action) option

val submit : t -> Input.Submission.t -> window:Gpuio_eio.App.Window.t -> Workbench.action
val start : t -> Workbench.action
val cancel_action : t -> (unit -> Workbench.action) option
val reattach : t -> Workbench.action
val reconcile : t -> Workbench.action
val send_review : t -> compact:bool -> Workbench.action Gpuio.View.t option

(** The currently verified writer observation. No retained snapshot is used for
    access-sensitive recovery actions. *)
val recovery_session : t -> Agent_protocol.Session.t option

val send_shelf_actions
  :  t
  -> width:float
  -> new_session:(unit -> Workbench.action) option
  -> (string * (unit -> Workbench.action)) list

val send_receipt_rows
  :  t
  -> width:float
  -> new_session:(unit -> Workbench.action) option
  -> (Gpuio.Key.t * Workbench.action Gpuio.View.t) list option

val read_older : t -> Workbench.action
val read_at : t -> Agent_protocol.History.Window_request.anchor -> Workbench.action
val pending_approval : t -> Agent_protocol.Id.Permission.t -> bool
val reveal_pending_approval : t -> Agent_protocol.Id.Permission.t -> compact:bool -> unit
val latest : t -> Workbench.action
val observe_input : t -> unit
val observe_configuration : ?refresh_on_open:bool -> t -> unit
val observe_initial_read_only_configuration : t -> unit
val observe_context_windows : t -> unit
val context_windows : t -> Desktop_context_windows.t * Desktop_context_windows.access
val observe_instructions : t -> unit
val instructions : t -> Desktop_instructions.t * Desktop_instructions.access
val observe_runs : t -> unit
val reveal_fresh_run : t -> Agent_protocol.Id.Run.t -> unit

val verify_fresh_run
  :  t
  -> Agent_protocol.Fresh_run.Receipt_query.t
  -> still_selected:(unit -> bool)
  -> (Agent_protocol.Fresh_run.Receipt.t option, Agent_protocol.Error.t) result

val runs : t -> Desktop_runs.t * Desktop_runs.access
val observe_schedules : t -> unit
val schedules : t -> Desktop_schedules.t * Desktop_schedules.access
val observe_goals : t -> unit
val goals : t -> Desktop_goals.t * Desktop_goals.access
val can_inspect_goals : t -> bool
val configuration : t -> Ochat_desktop_conversation.Conversation_configuration.t
val observe_prompt_upgrade : t -> unit
val prompt_upgrade : t -> Desktop_prompt_upgrade.row option
val prompt_upgrade_form : t -> Desktop_prompt_upgrade.form option
val review_prompt_upgrade : t -> unit Bonsai.Effect.t
val dismiss_prompt_upgrade : t -> Desktop_prompt_upgrade.form -> unit Bonsai.Effect.t
val consent_prompt_upgrade : t -> Desktop_prompt_upgrade.form -> unit Bonsai.Effect.t
val confirm_prompt_upgrade : t -> Desktop_prompt_upgrade.form -> unit Bonsai.Effect.t
val input_presentation : t -> Desktop_conversation_input.UI.t
val pending_form : t -> Desktop_conversation_input.Form.t option
val edit_pending : t -> Desktop_conversation_input.Form.t -> string -> Workbench.action
val dismiss_pending : t -> Desktop_conversation_input.Form.t -> Workbench.action

val submit_pending
  :  t
  -> Desktop_conversation_input.Form.t
  -> text:string option
  -> Workbench.action

val check_pending_receipt : t -> Desktop_conversation_input.Form.t -> Workbench.action
val reveal_pending : t -> Desktop_conversation_input.Form.t -> Workbench.action
val review_pending_queue : t -> Desktop_pending_review.t -> unit Bonsai.Effect.t
val check_pending_item : t -> Desktop_pending_review.t -> unit Bonsai.Effect.t

val history_edit_action
  :  t
  -> Ochat_desktop_conversation.History_edit_offer.t
  -> (unit -> Workbench.action) option

val history_form : t -> Desktop_history_review.t option
val edit_history_text : t -> Desktop_history_review.t -> string -> Workbench.action
val dismiss_history : t -> Desktop_history_review.t -> Workbench.action
val save_history : t -> Desktop_history_review.t -> text:string -> Workbench.action
val check_history_receipt : t -> Desktop_history_review.t -> Workbench.action
val continue_history : t -> (unit -> Workbench.action) option
val stop_action : t -> (unit -> Workbench.action) option
val stop_review : t -> compact:bool -> Workbench.action Gpuio.View.t option
val observe_recovery_notes : t -> unit
val recovery_notes : t -> Desktop_recovery_notes.t * Desktop_recovery_notes.access
