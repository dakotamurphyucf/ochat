type t

val create : window:Gpuio_eio.App.Window.t -> Studio_analysis.t -> t

(** Retire the previous attachment's foreground paint before painting the latest
    receipt at its active placement. [None] only retires. *)
val update : t -> Studio_analysis.receipt option -> unit Bonsai.Effect.t

(** Exact diagnostics for the same receipt, published by the editor's retained
    assistance reader. *)
val diagnostic_batch : Studio_analysis.Service.t -> Gpuio.Editor_diagnostic.Batch.t
