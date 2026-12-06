module Profile = Ochat_desktop_hosts.Runtime_profile
module Workspace = Studio_workspace_sources.Workspace_sources
module Copy = Studio_remote_working_copy.Remote_working_copy
module P = Agent_protocol
module Recovery = Studio_draft_recovery

val capture
  :  Profile.t
  -> Workspace.t
  -> Workspace.Capture.t
  -> Copy.plan
  -> (Recovery.named, P.Error.t) result

val profile_matches : Profile.t -> Recovery.named -> bool

(** Use the original already approved, live Studio connection. Fresh root IDs
    are the sole authorization handles; the fingerprint is only a comparison. *)
val recheck
  :  Recovery.named
  -> Workspace.t
  -> members:Source.Portable_path.t list
  -> current:(unit -> bool)
  -> authorize:(unit -> (unit, P.Error.t) result)
  -> (unit, P.Error.t) result
