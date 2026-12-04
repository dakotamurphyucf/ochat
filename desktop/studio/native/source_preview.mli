(** Lexical foregrounds for the initial visible part of an admitted UTF-8 document.
    The native open or revision guard binds the result to [contents]. An available
    baseline digest is checked against the exact bytes. Unsupported files receive
    no paint. No project, host, or compiler request is made. *)
val scan
  :  Chatml_source.Id.t
  -> expected_digest:Chatml_source.Digest.t option
  -> contents:string
  -> Gpuio.Editor_document.Highlight.Spans.t option

(** Accepted lexical paint follows the document's committed revision across
    attachments. A preview is useful only for a newer, still-unpainted revision. *)
module Paint : sig
  type quality =
    | Preview
    | Checked

  type t

  val initial : t
  val admits : t -> revision:Gpuio.Text_input.Revision.t -> quality:quality -> bool
  val accepted : Gpuio.Text_input.Revision.t -> t
end

(** Style the exact Markdown bytes already disclosed by an authorized instruction preview. *)
val markdown_text : contents:string -> Gpuio.Text_content.t option
