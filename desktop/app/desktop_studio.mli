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

  val create : ?borrowed:bool -> name:string -> Runtime.t -> current:(unit -> bool) -> t
  val name : t -> string
  val is_borrowed : t -> bool
  val equal : t -> t -> bool
end

type t

val create : Gpuio_eio.App.t -> env:Eio_unix.Stdenv.base -> t
val changes : t -> int Bonsai.Cont.t
val documents : t -> Documents.t
val analysis : t -> Studio_analysis.t
val analysis_request : t -> Studio_analysis.request option
val file_edits : t -> Studio_file_edit.t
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
  ; members : string list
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

val read_project : t -> string -> unit Bonsai.Effect.t
val select_entry : t -> string option -> unit Bonsai.Effect.t
val select_environment : t -> string option -> unit Bonsai.Effect.t
val can_capture : t -> bool
val capture_saved : t -> unit Bonsai.Effect.t
val prepare_saved : t -> int -> unit Bonsai.Effect.t
val open_project : t -> unit Bonsai.Effect.t

val open_captured
  :  t
  -> Chatml_source.Id.t
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t
