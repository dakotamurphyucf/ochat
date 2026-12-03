open Core
module Files = Studio_workspace_files.Workspace_files
module Saved = Studio_workspace_files.Workspace_saved_capture
module Manifest = Agent_protocol.Authoring_bundle.Bundle.Manifest

(** Recapture this exact saved entry, using only the current retained working
    copy and the standard target declared by the selected local Project. *)
val capture
  :  Files.t
  -> Saved.project
  -> entry:string
  -> environment:string option
  -> clock:_ Eio.Time.Mono.t
  -> (Saved.t, string) Result.t

(** Compose a complete immutable Project upload. All owner-local routes and
    source IDs come from the saved capture, with no live host root access.
    Admission and publication still require the selected host's policy. *)
val manifest : Saved.t -> (Manifest.t, Agent_protocol.Error.t) Result.t
