(** Transport and source admission for Studio analysis. Editor placement and
    debounced publication are owned by [Studio_analysis]. *)

module P = Agent_protocol
module Runtime = Ochat_desktop_session.Session_runtime
module Sources = Studio_workspace_sources.Workspace_sources
module Saved = Studio_workspace_files.Workspace_saved_capture

type member = private
  { path : string
  ; baseline : P.Authoring.Source.t
  ; contents : string
  ; editor_revision : int
  }

val member
  :  path:string
  -> baseline:P.Authoring.Source.t
  -> contents:string
  -> editor_revision:int
  -> member

type host_selection =
  { runtime : Runtime.t
  ; sources : Sources.t
  ; root : Sources.Read.Root.t
  ; project :
      (Sources.Project.t * P.Authoring.Context.Selection.target * string option) option
  }

type t =
  | Local_document of Runtime.t
  | Local_project of
      { runtime : Runtime.t
      ; root : Sources.Read.Root.t
      ; project : Studio_local_workspace.project
      ; saved : unit -> (Saved.t, string) result
      }
  | Host of host_selection

val equal : t -> t -> bool
val host_id : t -> P.Id.Server.t

val with_source
  :  ?script:Studio_document_scripts.selection
  -> t
  -> current:(unit -> bool)
  -> active:member
  -> related:member list
  -> f:(Studio_analysis_backend.Analysis_service.prepared -> ('a, P.Error.t) result)
  -> ('a, P.Error.t) result

val run
  :  t
  -> current:(unit -> bool)
  -> active:member
  -> related:member list
  -> (Studio_analysis_backend.Analysis_service.t, P.Error.t) result
