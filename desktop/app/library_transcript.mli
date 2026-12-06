open! Core

(** Save the canonical transcript exposed by the runtime at the selected row's
    revision. The scope must be restricted to the invoking window and form.
    Terminal publication rechecks that scope under its current profile approval. *)
val save
  :  Library_service.Scope.t
  -> env:Eio_unix.Stdenv.base
  -> row:Agent_protocol.Session_catalog.t
  -> destination:Gpuio.File_path.t
  -> (unit, Agent_protocol.Error.t) Result.t

(** The native picker returns the user's exact destination or a cancellation. *)
val choose
  :  Gpuio_eio.App.Window.t
  -> (Gpuio.File_path.t option, Agent_protocol.Error.t) Result.t Bonsai.Effect.t
