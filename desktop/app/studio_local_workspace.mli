(** App-scoped local copy selection and exact member routing. The application
    retains each admitted folder until its workspaces are released. Local file
    custody is independent of authorized runtime-provided sources. *)

module Documents = Studio_workspace_native.Workspace_documents
module Saved = Studio_workspace_files.Workspace_saved_capture

type t

type draft_authority =
  { current : unit -> bool
  ; recheck : Source.Portable_path.t list -> (unit, string) result
  }

val create
  :  ?draft_checkpoint:Desktop_draft_checkpoint.t
  -> Gpuio_eio.App.t
  -> env:Eio_unix.Stdenv.base
  -> documents:Documents.t
  -> next_id:(unit -> int)
  -> changed:(unit -> unit)
  -> t

val draft_review_current : t -> unit -> bool

val draft_copies
  :  t
  -> readmit:(Studio_draft_recovery.named -> (draft_authority, string) result)
  -> Studio_draft_quit.copy list

val file_edits : t -> Studio_file_edit.t
val file_target : t -> Studio_file_edit.target option
val active : t -> bool
val restore_selection : t -> unit
val deactivate : t -> unit
val cancel_picker : t -> unit
val set_visible : t -> visible:bool -> changed_route:bool -> unit

val pick_local
  :  t
  -> Gpuio_eio.App.Window.t
  -> readmit:(Studio_draft_recovery.named -> (draft_authority, string) result)
  -> unit Bonsai.Effect.t

val select_local : t -> int -> unit Bonsai.Effect.t
val has_retained_backup : t -> bool
val review_retained_backup : t -> unit Bonsai.Effect.t
val browse : t -> string option -> unit Bonsai.Effect.t

val open_member
  :  t
  -> string
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val observe_trace_member
  :  t
  -> copy:int
  -> Source.Portable_path.t
  -> Documents.Files.Observation.t option

val owns_copy : t -> int -> bool

(** Reobserve one analysis-authorized member of the selected copy and select
    it only if its live backing matches the checked source revision. *)
val open_navigation_member
  :  t
  -> Studio_analysis_backend.Analysis_service.Assistance.reveal
  -> current:(unit -> bool)
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> on_changed:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t

val can_install : t -> bool

val install_copy
  :  t
  -> Gpuio.File_path.t
  -> Studio_remote_working_copy.Remote_working_copy.plan
  -> name:Studio_local_copy.Files.Copy_name.t
  -> initial:Source.Portable_path.t
  -> draft_origin:Studio_draft_recovery.named option
  -> still_reviewed:(unit -> bool)
  -> on_admitted:(int -> unit)
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> on_error:(string -> unit)
  -> unit Bonsai.Effect.t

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

type project =
  { declaration : Saved.project
  ; entry : string option
  ; environment : string option
  }

val read_project : t -> string -> unit Bonsai.Effect.t
val select_entry : t -> string option -> unit Bonsai.Effect.t
val select_environment : t -> string option -> unit Bonsai.Effect.t
val can_capture : t -> bool
val capture_saved : t -> unit Bonsai.Effect.t
val verify_saved : t -> id:int -> expected:Saved.t -> (unit, string) result

(** Reobserve the exact retained working-copy Project before a fresh Testing
    submit. This may read a parked local copy, with the caller guarding the
    corresponding runtime and its still-selected root. *)
val verify_testing_capture : t -> id:int -> expected:Saved.t -> (unit, string) result

(** Reobserve the selected local Project from its directory capability before
    an independent local authoring context can receive overlays. *)
val analysis_capture : t -> project -> (Saved.t, string) result

val saved_project : t -> int -> Saved.t option
val saved_projects : t -> (string * int) list

type view = private
  { copies : (string * int) list
  ; active : (string * int) option
  ; directory : string option
  ; members : Documents.Files.Entry.t list
  ; project : project option
  ; saved : Saved.t option
  ; busy : bool
  ; message : string option
  }

val view : t -> view
