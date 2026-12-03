type t

type command =
  | Completions
  | Symbol_information

val create
  :  window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.Mono.t
  -> Studio_analysis.t
  -> t

(** This owns the sole native assistance reader on the selected retained
    document. Switching the admitted source or placement retires the previous
    native generation and any outstanding user operation. *)
val activate : t -> Studio_analysis.request option -> unit Bonsai.Effect.t

(** Route Problems' paint observations through the same reader as user
    commands. An active user offer retains its native observation. *)
val diagnostics : t -> Studio_analysis.receipt option -> unit Bonsai.Effect.t

val command
  :  t
  -> view:Gpuio_eio.Editor_document.View.t
  -> Studio_analysis.Documents.Tab.t
  -> command
  -> unit Bonsai.Effect.t

val pointer : t -> Studio_analysis.Documents.Tab.t -> unit Bonsai.Effect.t
val message : t -> string option Bonsai.Cont.t
