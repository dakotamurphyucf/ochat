module A = Agent_protocol.Authoring
module Suggestions = A.Assistance.Assistance

type completions =
  | Candidates of Gpuio.Editor_completion.Batch.t
  | Empty
  | Unavailable

(** Convert only ranges that name [source]. The native offer still checks its
    focused placement, selection, committed bytes and Unicode boundaries. *)
val completions : source:A.Source.t -> Suggestions.Result.t -> completions

val members
  :  source:A.Source.t
  -> Studio_analysis_backend.Analysis_service.Assistance.member list
  -> completions

(** The service currently supplies a checked type display. No active argument is
    constructed by the desktop without actual compiler evidence. *)
val information
  :  environment:string
  -> A.Analysis.Query.Display.t
  -> Gpuio.Editor_information.t option
