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

(** Presentation-only foreground hints for a canonical displayed type. The exact
    string is [type_text ^ "\n" ^ provenance]. The provenance is unstyled. *)
val hover_content
  :  type_text:string
  -> provenance:string
  -> Gpuio.Text_content.t Core.Or_error.t

(** Map bundled grammar roles to the same native palette as other Studio sources. *)
val bundled
  :  Bundled_textmate.Span.t list
  -> Gpuio.Editor_document.Highlight.Spans.t option
