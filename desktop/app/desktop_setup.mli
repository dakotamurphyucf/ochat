open! Core
open Ochat_desktop_ui
module Controller = Desktop_session.Controller
module Id : Unique_id.Id

type t
type submission
type review

type named_catalog =
  { profile : Ochat_desktop_hosts.Runtime_profile.t
  ; still_selected : unit -> bool
  }

val create
  :  intent:New_session.intent
  -> navigate:(Workbench.Route.t -> Workbench.action)
  -> runtimes:Desktop_creation_hosts.t option
  -> t

(** Stable for this form, including while its catalog selection changes. *)
val id : t -> Id.t

val intent : t -> New_session.intent
val busy : t -> bool
val set_busy : t -> bool -> unit
val set_error : t -> string -> unit

(** Display the result of a committed Create whose current incarnation needs
    explicit selection. This form can still be dismissed. *)
val finish_creation : t -> unit

val source
  :  t
  -> env:Eio_unix.Stdenv.base
  -> (Local_host.Source.t, string) Result.t option

val navigate : t -> Workbench.Route.t -> Workbench.action
val catalog : t -> Library_chooser.t option
val named_catalog : t -> named_catalog option

(** Recover a retained original receipt without opening a new catalog chooser. *)
val use_named_receipt : t -> named_catalog -> unit

val runtimes : t -> Desktop_creation_hosts.t option
val selection_available : t -> bool
val submission : t -> submission
val current_submission : t -> submission -> bool

(** The host and exact chooser state reviewed at native Create/Enter. *)
val review : t -> review

val current_review : t -> review -> bool
val reviewed_catalog : review -> (Library_chooser.t * Library_chooser.review) option

(** Retire the old selection before a new chooser starts any catalog reads. *)
val change_catalog : t -> submission

val use_catalog : t -> ?named:named_catalog -> Library_chooser.t -> unit

val fields
  :  t
  -> selected:Local_host.Source.t option
  -> selecting:bool
  -> checking_creation:bool
  -> New_session.fields

val pick_workspace
  :  t
  -> Gpuio_eio.App.Window.t
  -> can_apply:(unit -> bool)
  -> changed:(unit -> unit)
  -> Workbench.action

val pick_definition
  :  t
  -> Gpuio_eio.App.Window.t
  -> can_apply:(unit -> bool)
  -> changed:(unit -> unit)
  -> Workbench.action

module Creation : sig
  type t

  type selection =
    | Selected of Desktop_session.t * Agent_protocol.Session_ref.t
    | Pending of Desktop_session.t * Controller.Pending.t

  val select
    :  Ochat_desktop_session.Session_runtime.t
    -> clock:_ Eio.Time.clock
    -> selection:Controller.Selection.t
    -> mode:Agent_protocol.Session.attachment_mode
    -> ?can_dispatch:(unit -> (unit, Agent_protocol.Error.t) result)
    -> unit
    -> (selection, Agent_protocol.Error.t) Result.t

  val original
    :  Desktop_session.t
    -> Controller.Pending.t
    -> agent:string
    -> workspace:string
    -> t

  type recovered =
    { session : Desktop_session.t
    ; reference : Agent_protocol.Session_ref.t
    ; agent : string
    ; workspace : string
    }

  type receipt =
    | Created of recovered
    | Failed of Agent_protocol.Error.t
    | Unknown of Agent_protocol.Error.t

  (** Read the original mutation receipt through its verified controller. It
      never repeats Create. Re-check the returned freshness function before
      applying queued delivery to the current native session. *)
  val check : t -> receipt * (unit -> bool)
end
