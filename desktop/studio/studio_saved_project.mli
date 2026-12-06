(** Bind a captured working-copy Project to an independently authorized host
    root. The root comes from the user's runtime selection. The saved capture
    supplies only comparison evidence and the exact declared entry. *)

module Saved = Studio_workspace_files.Workspace_saved_capture

val has_entry : Saved.t -> bool
val can_prepare : Studio_testing.Testing_service.t -> bool

(** Open a fresh Project context on the existing Testing client and compare its
    exact manifest, entry, environment and complete source inventory. No match
    is made by display name and nothing is submitted or executed. *)
val prepare
  :  Studio_testing.Testing_service.t
  -> root:Agent_protocol.Authoring.Source_read.Root.t
  -> Saved.t
  -> (Studio_testing.Run_capture.t, Agent_protocol.Error.t) result

(** Use the admitted role's shared checked authoring client. The caller
    verifies the selected host and at least one eligible execution service. *)
val prepare_checked
  :  Agent_client.Authoring.t
  -> root:Agent_protocol.Authoring.Source_read.Root.t
  -> Saved.t
  -> (Studio_testing.Run_capture.t, Agent_protocol.Error.t) result

(** Open fresh authoring scope and compare the complete saved Project before
    any native draft overlay is supplied. The caller retires the context. *)
val open_for_analysis
  :  Agent_client.Authoring.t
  -> root:Agent_protocol.Authoring.Source_read.Root.t
  -> Saved.t
  -> ( Agent_protocol.Authoring.Context.t * Agent_protocol.Authoring.Source.t list
       , Agent_protocol.Error.t )
       result
