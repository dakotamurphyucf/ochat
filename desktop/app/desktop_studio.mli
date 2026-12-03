(** Window-independent Studio source and draft custody. Each attached host
    has its own exclusive Authoring connection and connection-local roots. *)

module Sources = Studio_workspace_sources.Workspace_sources
module Documents = Studio_workspace_native.Workspace_documents
module Runtime = Ochat_desktop_session.Session_runtime
module Route = Ochat_desktop_ui.Workbench.Route
module Read = Sources.Read

module Endpoint : sig
  type t

  val create : ?borrowed:bool -> name:string -> Runtime.t -> current:(unit -> bool) -> t
  val name : t -> string
  val is_borrowed : t -> bool
  val equal : t -> t -> bool
end

type t

val create : Gpuio_eio.App.t -> clock:_ Eio.Time.Mono.t -> t
val changes : t -> int Bonsai.Cont.t
val documents : t -> Documents.t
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

type view = private
  { revision : int
  ; endpoints : Endpoint.t list
  ; endpoint : Endpoint.t option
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
val open_project : t -> unit Bonsai.Effect.t
val open_captured
  :  t
  -> Chatml_source.Id.t
  -> on_selected:(unit -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t
