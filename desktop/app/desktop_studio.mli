(** Window-independent Studio source and draft custody. Each attached host
    has its own exclusive Authoring connection and connection-local roots. *)

module Sources = Studio_workspace_sources.Workspace_sources
module Documents = Studio_workspace_native.Workspace_documents
module Runtime = Ochat_desktop_session.Session_runtime
module Route = Ochat_desktop_ui.Workbench.Route
module Read = Sources.Read
module Saved = Studio_workspace_files.Workspace_saved_capture

module Endpoint : sig
  type t

  val create
    :  ?borrowed:bool
    -> ?draft_profile:Ochat_desktop_hosts.Runtime_profile.t
    -> name:string
    -> Runtime.t
    -> current:(unit -> bool)
    -> t

  val name : t -> string
  val is_borrowed : t -> bool
  val admits : t -> Runtime.t -> bool
  val equal : t -> t -> bool
end

type t

val create
  :  ?draft_checkpoint:Desktop_draft_checkpoint.t
  -> Gpuio_eio.App.t
  -> env:Eio_unix.Stdenv.base
  -> t

val draft_review_current : t -> unit -> bool

module Draft_quit_plan : sig
  type t

  val changes : t -> Desktop_draft_checkpoint.change list
  val still_current : t -> bool
  val recheck : t -> bool Bonsai.Effect.t
end

val draft_quit_plan
  :  t
  -> Desktop_draft_checkpoint.t
  -> [ `Keep | `Discard ]
  -> (Draft_quit_plan.t, string) result Bonsai.Effect.t

val changes : t -> int Bonsai.Cont.t
val visible : t -> bool

(** Present Testing on the next Studio render. This does not start execution
    and can be paired with ordinary navigation into Studio. *)
val open_testing : t -> unit Bonsai.Effect.t

val testing_requests : t -> int Bonsai.Cont.t

(** Consume the current explicit Testing request once, even if the view is remounted. *)
val take_testing_request : t -> int -> bool

val open_repl : t -> unit Bonsai.Effect.t
val repl_requests : t -> int Bonsai.Cont.t
val take_repl_request : t -> int -> bool
val runtime_status : t -> string
val documents : t -> Documents.t
val visit_generation : t -> int
val analysis : t -> Studio_analysis.t
val analysis_request : t -> Studio_analysis.request option

(** Capture the current Studio authority before a native editor read. The
    returned reader can observe its attached document only under that authority. *)
val analysis_requester : t -> (unit -> Studio_analysis.request option) option

val file_edits : t -> Studio_file_edit.t
val has_retained_backup : t -> bool
val review_retained_backup : t -> unit Bonsai.Effect.t
val file_target : t -> Studio_file_edit.target option
val can_rename : t -> bool

val create_chatmd
  :  t
  -> copy:int
  -> Documents.Files.Name.t
  -> on_result:((unit, Studio_file_edit.Name_error.t) result -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val rename_chatmd
  :  t
  -> tab:Documents.Tab.t
  -> Documents.Files.Name.t
  -> on_result:((unit, Studio_file_edit.Name_error.t) result -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val refresh_authority : t -> unit
val revoke_borrowed : t -> Ochat_desktop_session.Session_runtime.t -> unit
val suspend_borrowed : t -> unit
val confirm_borrowed : t -> Runtime.t -> unit

val visit
  :  t
  -> Route.t
  -> endpoints:Endpoint.t list
  -> preferred:Endpoint.t option
  -> unit Bonsai.Effect.t

type project =
  { declaration : Sources.Project.t
  ; entry : string option
  ; environment : string option
  ; capture : Sources.Capture.t option
  }

type local_project = private
  { declaration : Saved.project
  ; entry : string option
  ; environment : string option
  }

type explorer_entry =
  { member : string
  ; kind : Documents.Files.Entry.kind
  }

type view = private
  { revision : int
  ; endpoints : Endpoint.t list
  ; endpoint : Endpoint.t option
  ; local_copies : (string * int) list
  ; local : (string * int) option
  ; local_project : local_project option
  ; saved : Saved.t option
  ; saved_projects : (string * int) list
  ; prepared : Studio_testing.Run_capture.Summary.t option
  ; roots : Read.Root.t list
  ; root : Read.Root.t option
  ; directory : string option
  ; members : explorer_entry list
  ; project : project option
  ; busy : bool
  ; message : string option
  }

val view : t -> view

(** Reject UI actions from an older source projection, including when another
    host, root or directory presents a member with the same display name. *)
val act : t -> view -> (unit -> unit Bonsai.Effect.t) -> unit Bonsai.Effect.t

val pick_local : t -> Gpuio_eio.App.Window.t -> unit Bonsai.Effect.t
val select_local : t -> int -> unit Bonsai.Effect.t
val select_endpoint : t -> Endpoint.t -> unit Bonsai.Effect.t
val retry : t -> unit Bonsai.Effect.t
val open_root : t -> Read.Root.t -> unit Bonsai.Effect.t
val browse : t -> string option -> unit Bonsai.Effect.t

val open_member
  :  t
  -> string
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val open_navigation_member
  :  t
  -> Studio_analysis_backend.Analysis_service.Assistance.reveal
  -> current:(unit -> bool)
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> on_changed:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val read_project : t -> string -> unit Bonsai.Effect.t
val select_entry : t -> string option -> unit Bonsai.Effect.t
val select_environment : t -> string option -> unit Bonsai.Effect.t
val can_capture : t -> bool
val capture_saved : t -> unit Bonsai.Effect.t
val prepare_saved : t -> int -> unit Bonsai.Effect.t
val open_project : t -> unit Bonsai.Effect.t

module Remote_copy : sig
  type t

  val current : t -> bool
  val members : t -> Source.Portable_path.t list
  val entry : t -> Source.Portable_path.t
  val host_name : t -> string
  val project_name : t -> string
end

val can_review_copy : t -> bool

val review_copy
  :  t
  -> visible:(unit -> bool)
  -> on_result:((Remote_copy.t, Agent_protocol.Error.t) result -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val install_copy
  :  t
  -> Remote_copy.t
  -> Gpuio.File_path.t
  -> name:Documents.Files.Copy_name.t
  -> initial:Source.Portable_path.t
  -> visible:(unit -> bool)
  -> on_committed:(unit -> unit)
  -> on_error:(string -> unit)
  -> unit Bonsai.Effect.t

module Publication_review : sig
  type t

  val destination : t -> string
  val revision : t -> Chatml_source.Digest.t
  val member_count : t -> int
  val original_key : t -> Agent_protocol.Idempotency_key.t option
end

val review_publication : t -> independent:bool -> Publication_review.t option
val publication_review_current : t -> Publication_review.t -> bool
val publish_review : t -> Publication_review.t -> unit Bonsai.Effect.t
val publication_view : t -> (string * Studio_publication_owner.View.t) option
val retained_publication_view : t -> Studio_publication_owner.View.retained option
val has_imported_project : t -> bool
val publication_unavailable : t -> bool
val check_publication : t -> unit Bonsai.Effect.t

val check_retained_publication
  :  t
  -> Agent_protocol.Idempotency_key.t
  -> unit Bonsai.Effect.t

val resume_publication : t -> unit Bonsai.Effect.t
val open_published : t -> unit Bonsai.Effect.t
val dismiss_publication : t -> unit Bonsai.Effect.t
val verified_bundle : t -> Studio_publication_owner.verified option
val check_verified_bundle : t -> unit Bonsai.Effect.t

type testing_source_action =
  | Use_saved_capture
  | Use_published_capture
  | Open_published_capture

val select_testing_source : t -> testing_source_action -> unit Bonsai.Effect.t

type testing_setup = private
  { roots : Read.Root.t list
  ; selected_root : Read.Root.t option
  ; saved_copy : int option
  ; can_prepare : bool
  ; can_reconnect : bool
  ; source_actions : testing_source_action list
  ; notice : string option
  }

val testing_setup : t -> testing_setup
val repl_setup : t -> testing_setup
val reconnect_repl : t -> unit Bonsai.Effect.t
val testing_access : t -> (Studio_testing_dock.Access.t, string) result
val choose_testing_root : t -> Read.Root.t -> unit Bonsai.Effect.t
val reconnect_testing : t -> unit Bonsai.Effect.t

module Repl_access : sig
  module Service = Studio_repl.Repl_service

  type t = private
    { scope : Gpuio_eio.Scope.t
    ; connection : Agent_client.Connection.t
    ; service : Service.t
    ; host_name : string
    ; capture : Studio_testing.Run_capture.t option
    ; capture_reason : string
    ; current : unit -> bool
    ; verify : unit -> (unit, Agent_protocol.Error.t) result
    ; verify_capture : unit -> (unit, Agent_protocol.Error.t) result
    ; dispatch :
        admit:(unit -> bool)
        -> Service.Action.t
        -> (Service.acknowledgement, Agent_protocol.Error.t) result
    }

  (** Create needs the current selected capture. Operations on an existing
      console stay on its original authorized service after selection changes. *)

  val perform
    :  ?admit:(unit -> bool)
    -> t
    -> Service.Action.t
    -> (Service.acknowledgement, Agent_protocol.Error.t) result
end

val repl_access : t -> (Repl_access.t, string) result
val repl_offline : t -> (Repl_access.Service.t * string) option

type repl_retirement

val repl_retirement : t -> repl_retirement option
val can_release_repl : t -> repl_retirement -> bool
val release_repl : t -> repl_retirement -> bool
val trace_receipts : t -> Studio_trace.Trace_receipt.t list

val trace_route
  :  t
  -> Studio_trace.Trace_receipt.t
  -> Studio_trace.Trace_service.Route.t option

module Trace_destination : sig
  type t = private
    { copy : int
    ; member : Source.Portable_path.t
    ; source : Chatml_source.t
    }
end

val trace_destination
  :  t
  -> Studio_trace.Trace_receipt.t
  -> Agent_protocol.Developer_trace_wire.Location.t
  -> Trace_destination.t option

val observe_trace_member
  :  t
  -> Trace_destination.t
  -> Documents.Files.Observation.t option

val owns_local_copy : t -> int -> bool

val open_captured
  :  t
  -> Chatml_source.Id.t
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t
