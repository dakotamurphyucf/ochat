type t

val create : window:Gpuio_eio.App.Window.t -> Studio_analysis.t -> t

(** Replace verified foregrounds in their respective layers. Losing checked
    evidence retires only its semantic paint; lexical colors belong to the
    exact source revision and survive semantic refreshes and hover. *)
val update : t -> Studio_analysis.receipt option -> unit Bonsai.Effect.t

(** Exact diagnostics for the same receipt, published by the editor's retained
    assistance reader. *)
val diagnostic_batch : Studio_analysis.Service.t -> Gpuio.Editor_diagnostic.Batch.t
