(** Bounded colors for the exact admitted authored bytes. A baseline digest,
    when present, binds the preview to the selected source. *)
type scanner =
  expected_digest:Chatml_source.Digest.t option
  -> contents:string
  -> Gpuio.Editor_document.Highlight.Spans.t option

val json : scanner
val sexp : scanner
val markdown : scanner
val markdown_text : contents:string -> Gpuio.Text_content.t option
