(** Bounded foregrounds for the exact admitted editor source. *)

type t =
  | Unavailable
  | Plain_at_limit
  | Colored of
      { spans : Gpuio.Editor_document.Highlight.Spans.t
      ; partial : bool
      }

val lexical
  :  Agent_protocol.Authoring.Assistance.Lexical.Result.t
  -> source:Agent_protocol.Authoring.Source.t
  -> t

(** Exact classified byte ranges are a second foreground layer. Syntax-only
    classifications retain their evidence kind in the analysis receipt. *)
val classified : Studio_analysis_backend.Analysis_service.Classification.t -> t
