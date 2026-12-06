open! Core
open Ochat_desktop_ui

type t

type notice = Desktop_conversation.notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

type session_recovery =
  | Retry_selection
  | Reselect_in_library

val create
  :  env:Eio_unix.Stdenv.base
  -> app:Gpuio_eio.App.t
  -> local_startup:Local_host.startup
  -> t

val changes : t -> int Bonsai.Cont.t

val workspace_picker
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> hosts:Desktop_hosts.t
  -> resources:Resources.registered
  -> Workbench.context
  -> dismiss_drawer:(unit -> Workbench.action)
  -> Workbench.workspace_controls

val studio : t -> Desktop_studio.t
val studio_origin : t -> Desktop_conversation.t -> Workbench.Route.selection option

(** Display name from the retained owner for this exact origin, when its
    current snapshot and approval still permit disclosure. *)
val studio_origin_name : t -> Workbench.Route.selection -> string option

val status : t -> string
val workspace : t -> string option
val local_host : t -> Local_host.t option
val provider_receipts : t -> Provider_receipts.t
val notice : t -> notice option
val session_unavailable : t -> (notice * session_recovery) option

val saved_view
  :  t
  -> Agent_protocol.Session_ref.t
  -> Desktop_route_recovery.saved_view option

val previous_session
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> (string * (string * (unit -> Workbench.action)) option * (unit -> Workbench.action))
       option

val cold_studio_origin
  :  t
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> (unit -> Workbench.action) option

val library : t -> Library_browser.t
val library_visit_current : t -> Workbench.Visit.Id.t -> bool
val library_visit : t -> Workbench.Visit.Id.t option
val rollup : t -> Desktop_library_rollup.t
val rollup_view : t -> Desktop_library_rollup.view option
val has_named_catalog : t -> bool
val catalog_sources_changed : t -> unit
val attention_badge : t -> Workbench.Route.t -> Library_aggregate.count option

val select_rollup
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Workbench.context
  -> Desktop_library_rollup.view
  -> Workbench.action

val open_rollup_selection
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Workbench.context
  -> Desktop_library_rollup.view
  -> Library_aggregate.row
  -> review:bool
  -> Workbench.action

val open_rollup_match
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Workbench.context
  -> Desktop_library_rollup.view
  -> Library_aggregate.Search.item
  -> Workbench.action

val search_rollup
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> visit:Workbench.Visit.Id.t
  -> editor:Desktop_library_rollup.Search_editor_id.t
  -> Desktop_library_rollup.view
  -> string
  -> Workbench.action

val sidebar : t -> Desktop_sidebar.t
val toggle_sidebar_section : t -> Desktop_sidebar.section -> Workbench.action

(** Open a recent row from its rendered route and authorized sidebar catalog.
    Leaving that visit retires the action, even if the same route is reopened. *)
val open_recent_session
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> context:Workbench.context
  -> authority:Library_service.Scope.t
  -> Agent_protocol.Session_catalog.t
  -> Workbench.action

val organizer : t -> Library_organizer.t
val library_hosts : t -> Library_hosts.t
val library_read_peers : t -> Library_read_peers.t
val host_run_access : t -> Desktop_host_run_recovery.access
val select_library_host : t -> Library_hosts.selection -> Workbench.action

(** Open the selected, verified Hosts catalog in this window. Retire the
    previous Library projection before revealing the new destination. *)
val browse_catalog_from_hosts
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> Library_hosts.selection
  -> Workbench.action

val named_profile : t -> Desktop_conversation.t -> Borrowed_host.Profile.t option

val open_library_selection
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Library_browser.activation
  -> Agent_protocol.History.Window_request.anchor option
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> Workbench.action

val launcher_catalog
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> hosts:Desktop_hosts.t
  -> Workbench.Route.t
  -> Desktop_launcher_origin.t option

val open_admitted_selection
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Library_service.Selection.admission
  -> Agent_protocol.History.Window_request.anchor option
  -> still_selected:(unit -> bool)
  -> failed:(Agent_protocol.Error.t -> Workbench.action)
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> Workbench.action

val open_fresh_run
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Desktop_conversation.t
  -> Agent_protocol.Fresh_run.Receipt.t
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> Workbench.action

val catalog : t -> Session_library.catalog
val form : t -> Desktop_setup.t option
val form_fields : t -> Desktop_setup.t -> New_session.fields
val can_create_library : t -> authority:Library_service.Scope.t option -> bool

val new_session
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Workbench.context
  -> authority:Library_service.Scope.t option
  -> Workbench.action

val new_rollup_session
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Workbench.context
  -> Desktop_library_rollup.view
  -> (unit -> Workbench.action) option

val choose_runtime
  :  t
  -> Desktop_setup.t
  -> window:Gpuio_eio.App.Window.t
  -> submission:Desktop_setup.submission
  -> Gpuio.Choice.Id.t
  -> Workbench.action

(** Offer the standard chooser from the current receipt's exact conversation
    origin. The callback rechecks this mounted window, session and authority. *)
val recovery_new_session
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Desktop_conversation.t
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> (unit -> Workbench.action) option

val configure : t -> navigate:(Workbench.Route.t -> Workbench.action) -> Workbench.action
val dismiss_form : t -> Desktop_setup.t -> Workbench.action
val pick_workspace : t -> Desktop_setup.t -> Gpuio_eio.App.Window.t -> Workbench.action
val pick_definition : t -> Desktop_setup.t -> Gpuio_eio.App.Window.t -> Workbench.action

val submit_form
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Desktop_setup.review
  -> string
  -> Workbench.action

val active : t -> Agent_protocol.Session_ref.t -> Desktop_conversation.t option
val mounted : t -> Desktop_conversation.t option
val reconnect : t -> Desktop_conversation.t -> Workbench.action
val borrowed_profile_changed : t -> unit

(** Bridge an exact selected admission into a named Conversation. The caller's
    [still_selected] includes its active Library or mounted form origin. *)
val activate_named
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> profile:Borrowed_host.Profile.t
  -> server_id:Agent_protocol.Id.Server.t
  -> principal_id:Agent_protocol.Id.Principal.t
  -> authentication_kind:string
  -> subject:Borrowed_target.subject
  -> still_selected:(unit -> bool)
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> failed:(Agent_protocol.Error.t -> Workbench.action)
  -> Workbench.action

val named_creation_pending : t -> profile:Borrowed_host.Profile.t -> bool

val check_named_creation
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> profile:Borrowed_host.Profile.t
  -> still_selected:(unit -> bool)
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> failed:(Agent_protocol.Error.t -> Workbench.action)
  -> Workbench.action

val select_current : t -> window:Gpuio_eio.App.Window.t -> Workbench.action
val last_route : t -> Workbench.Route.t

val visit
  :  t
  -> window:Gpuio_eio.App.Window.t
  -> Workbench.Visit.t
  -> open_library_scope:(unit -> Workbench.action)
  -> Workbench.action

val bind_window : t -> Gpuio_eio.App.Window.t -> unit

val request_quit
  :  t
  -> reveal:(unit -> bool Bonsai.Effect.t)
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t

val close_window
  :  t
  -> Gpuio.Window.Close_reason.t
  -> Gpuio.Window.Close_decision.t Bonsai.Effect.t

type quit_actions =
  | Stop_review
  | Confirm_quit of Workbench.action
  | Choose_drafts of
      { keep : Workbench.action
      ; discard : Workbench.action
      }

type quit_confirmation =
  { key : Gpuio.Key.t
  ; title : string
  ; description : string
  ; error : string option
  ; working : bool
  ; keep_open : Workbench.action
  ; actions : quit_actions
  }

val quit_confirmation : t -> quit_confirmation option
