open Ochat_desktop_hosts
module P = Agent_protocol
module Profile = Runtime_profile

type t

type remote_state =
  | Saved
  | Checking
  | Verified of P.Initialize.Response.t
  | Identity_changed of Profile.mismatch
  | Offline of string

type selection =
  | This_mac
  | Named of Profile.t * remote_state

type focus_target =
  | Pair_runtime
  | Paired_profile of Profile.t

type modal

type step =
  | Enter_endpoint
  | Review_change of Profile.t * Profile.mismatch
  | Review of
      { proposed : P.Initialize.Response.t
      ; previous : Profile.t option
      ; descriptor : Profile.Descriptor.t
      }
  | Forget of Profile.t

val create
  :  env:Eio_unix.Stdenv.base
  -> app:Gpuio_eio.App.t
  -> window:Gpuio_eio.App.Window.t
  -> catalog_peers:Library_read_peers.t
  -> approval_changed:(unit -> unit)
  -> t

val changes : t -> (int * int) Bonsai.Cont.t
val visit : t -> Ochat_desktop_ui.Workbench.Route.t -> Ochat_desktop_ui.Workbench.action

(** Enter Hosts and select the original saved approval after current readback.
    If it changed, the operator can make a new explicit selection. *)
val review_saved
  :  t
  -> Profile.t
  -> navigate:(Ochat_desktop_ui.Workbench.Route.t -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action

val selection : t -> selection
val profiles : t -> Profile.t list
val notice : t -> (string * Ochat_desktop_ui.Desktop_theme.tone) option
val requested_focus : t -> (int * focus_target) option
val can_pair : t -> bool
val select_local : t -> Ochat_desktop_ui.Workbench.action
val select : t -> Profile.t -> Ochat_desktop_ui.Workbench.action
val reconnect : t -> Profile.t -> Ochat_desktop_ui.Workbench.action

val disconnect
  :  t
  -> Profile.t
  -> P.Initialize.Response.t
  -> Ochat_desktop_ui.Workbench.action

val review : t -> Profile.t -> Ochat_desktop_ui.Workbench.action
val pair : t -> Ochat_desktop_ui.Workbench.action
val forget : t -> Profile.t -> Ochat_desktop_ui.Workbench.action
val modal : t -> modal option
val step : modal -> step
val modal_id : modal -> int
val step_revision : modal -> int
val credential_file : modal -> string option
val draft_fields : modal -> (string * string) option

val choose_credential
  :  t
  -> modal
  -> Gpuio_eio.App.Window.t
  -> step_revision:int
  -> Ochat_desktop_ui.Workbench.action

val clear_credential
  :  t
  -> modal
  -> step_revision:int
  -> Ochat_desktop_ui.Workbench.action

val working : modal -> bool
val error : modal -> string option
val cancel : t -> modal -> Ochat_desktop_ui.Workbench.action

val check_endpoint
  :  t
  -> modal
  -> step_revision:int
  -> name:string
  -> endpoint:string
  -> Ochat_desktop_ui.Workbench.action

val edit_pairing : t -> modal -> step_revision:int -> Ochat_desktop_ui.Workbench.action
val confirm : t -> modal -> step_revision:int -> Ochat_desktop_ui.Workbench.action

type verified

(** Obtain an access anchor for the exact verified selection. The anchor retires
    when selecting, reconnecting or leaving the route. The catalog socket and
    any separately verified physical role have independent lifetimes. *)
val verified : t -> verified option

val verified_profile : verified -> Profile.t

(** Nonsuspending route/approval retirement check for an already rendered view.
    A fresh transport read or effect also requires [validate_verified]. *)
val verified_current : verified -> bool

(** Recheck exact durable approval and route authority before each operation
    on a previously opened connection. No network operation holds the lease. *)
val validate_verified : verified -> (unit, P.Error.t) result

(** Recheck approval in the window's task scope, then deliver a navigation effect
    only while the original selection remains current. *)
val visit_verified
  :  verified
  -> f:(Profile.t -> Ochat_desktop_ui.Workbench.action)
  -> Ochat_desktop_ui.Workbench.action

(** Open one owned physical connection for the supplied role. Check the actual
    negotiated feature and scope on the returned Initialize. *)
val connect_verified
  :  verified
  -> sw:Eio.Switch.t
  -> notification_capacity:int
  -> ?max_inbound_event_bytes:int
  -> features:string list
  -> unit
  -> (Profile.Descriptor.initialized_connection Profile.verification, P.Error.t) result
