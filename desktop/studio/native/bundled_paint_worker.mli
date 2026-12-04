(** One lazy, application-owned domain for optional editor grammars. Native
    documents, UI state and callbacks stay on the caller's domain. *)
type t

val create : Gpuio_eio.Scope.t -> domain_mgr:_ Eio.Domain_manager.t -> t

(** Waiting for a busy worker or its result is cancellable. Cancelling an
    accepted request also tells the scanner to stop between lines. *)
val highlight
  :  t
  -> Bundled_textmate.Kind.t
  -> contents:string
  -> Bundled_textmate.outcome

val native_spans
  :  Bundled_textmate.Span.t list
  -> Gpuio.Editor_document.Highlight.Spans.t option
