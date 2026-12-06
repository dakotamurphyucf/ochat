(** Custody of the checked context for the active read-only external script. *)
type t

val create
  :  window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.Mono.t
  -> Studio_analysis.Documents.t
  -> t

(** Recheck the selected source and original workspace grant on a native
    placement change. A deselection retires the single context lease. *)
val observe_selection : t -> unit

(** A newer explicit action retires any uninstalled external source. *)
val cancel_open : t -> unit

(** Transfer the admitted context only after the original native assistance
    ticket is consumed and the verified read-only tab is selected. *)
val open_script
  :  t
  -> Studio_analysis.request
  -> Studio_analysis.editor
  -> current:(unit -> bool)
  -> consume:(unit -> bool)
  -> Studio_document_scripts.selection
  -> (unit, Agent_protocol.Error.t) result

(** Borrow only the exact live retained context through the mounted editor's
    current guard. [None] allows an independent stable-graph check instead. *)
val use
  :  t
  -> Studio_analysis.request
  -> current:(unit -> bool)
  -> f:(Studio_analysis.Service.prepared -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result option
