module Documents = Studio_workspace_native.Workspace_documents
module Files = Documents.Files
module Recovery = Studio_draft_recovery

(** Install a verified draft as edits to a clean, newly attached backing.
    The retained checkpoint stays until this tab saves or explicitly discards. *)
val install
  :  Documents.t
  -> Documents.Tab.t
  -> scope:Gpuio_eio.Scope.t
  -> clock:_ Eio.Time.Mono.t
  -> disk:Files.Observation.t
  -> record:Studio_draft_record.t
  -> from_backup:bool
  -> authority:(unit -> bool) option
  -> Recovery.candidate
  -> current:(unit -> bool)
  -> (unit, string) result Bonsai.Effect.t
