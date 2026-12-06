module Documents = Studio_workspace_native.Workspace_documents
module Files = Documents.Files
module Recovery = Studio_draft_recovery

(** Read through the original held descriptor after authority work and compare
    both physical backing and bytes with the reviewed observation. *)
val verify_backing
  :  Files.Observation.t
  -> observe:(unit -> (Files.Observation.t, string) result)
  -> (unit, string) result

(** Install a verified draft as edits to a clean, newly attached backing.
    The retained checkpoint stays until this tab saves or explicitly discards. *)
val install
  :  Documents.t
  -> Documents.Tab.t
  -> scope:Gpuio_eio.Scope.t
  -> clock:_ Eio.Time.Mono.t
  -> disk:Files.Observation.t
  -> observe:(unit -> (Files.Observation.t, string) result)
  -> record:Studio_draft_record.t
  -> authority:(unit -> bool) option
  -> Recovery.candidate
  -> current:(unit -> bool)
  -> remember:
       (Recovery.lineage
        -> retire:(current:(unit -> bool) -> (unit, string) result Bonsai.Effect.t)
        -> unit)
  -> (unit, string) result Bonsai.Effect.t
