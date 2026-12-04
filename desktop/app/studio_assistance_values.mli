module A = Agent_protocol.Authoring
module Suggestions = A.Assistance.Assistance

type completions =
  | Candidates of Gpuio.Editor_completion.Batch.t
  | Empty
  | Unavailable

(** Convert only ranges that name [source]. The native offer still checks its
    focused placement, selection, committed bytes and Unicode boundaries. *)
val completions : source:A.Source.t -> Suggestions.Result.t -> completions

val checked_template
  :  source:A.Source.t
  -> Studio_analysis_backend.Analysis_service.Assistance.template_replacement
  -> Suggestions.Suggestion.t
  -> completions

val members
  :  source:A.Source.t
  -> Studio_analysis_backend.Analysis_service.Assistance.member list
  -> completions

type hover = private
  { anchor : Gpuio.Editor_anchor.Target.t
  ; content : Gpuio.Editor_information.t
  }

(** Native pointer hover requires an exact, nonempty occurrence containing the
    original pointer byte. [display] is checked text, including function types. *)
val hover
  :  source:A.Source.t
  -> byte_offset:int
  -> occurrence:A.Analysis.Byte_range.t
  -> environment:string
  -> ?script_id:string
  -> A.Analysis.Query.Display.t
  -> hover option
