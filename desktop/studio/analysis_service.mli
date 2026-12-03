(** One authorized analysis invocation. The caller owns the physical
    connection and must fence publication against its editor snapshots.
    Context preparation does not execute code or write any source file. *)

module P = Agent_protocol
module A = P.Authoring

module Draft : sig
  type t

  (** A native draft bound by the caller to an independently verified
      source in the open context. [base] is the exact host capture. *)
  val create
    :  base:A.Source.t
    -> editor:A.Source.t
    -> contents:string
    -> editor_revision:int
    -> t
end

type input =
  | Semantic of A.Analysis.Target.selector * A.Assistance.Lexical.View.t
  | Lexical of A.Assistance.Lexical.View.t

type diagnostic = private
  { value : A.Analysis.Diagnostic.t
  ; primary : Analysis_locations.site option
  ; related : (A.Analysis.Diagnostic.Related.t * Analysis_locations.site) list
  }

type evidence =
  | Checked of A.Analysis.Analyze.t * diagnostic list
  | Scanned of A.Assistance.Lexical.Result.t * P.Error.t option

module Classification : sig
  type role =
    | Module
    | Member
    | Type
    | Variant

  type fidelity =
    | Certified
    | Syntax_only

  type t = private
    { fidelity : fidelity
    ; spans : (A.Analysis.Byte_range.t * role) list
    ; partial : bool
    }
end

type t = private
  { context : A.Context.Expected.t
  ; source : A.Source.t
  ; evidence : evidence
  ; provisional : A.Analysis.Prefix.provisional option
    (** Optional checked prefix for an active Project parse failure. The complete
        draft's diagnostics and classifications still come from [evidence]. *)
  ; lexical : A.Assistance.Lexical.Result.t option
  ; classification : Classification.t option
  ; editors : (A.Source.t * A.Source.t) list
    (** Exact native backing metadata paired with its admitted revision. *)
  }

(** The latest context (including any partial overlay admission) is retired
    before return. [open_context] transfers custody to [run] before [drafts]
    binds editor bytes to exact captured source members. [current] is checked
    before each new RPC. Already admitted requests settle normally. *)
val run
  :  Agent_client.Authoring.t
  -> current:(unit -> bool)
  -> open_context:(unit -> (A.Context.t * 'basis, P.Error.t) result)
  -> drafts:(A.Context.t -> 'basis -> (Draft.t * Draft.t list, P.Error.t) result)
  -> input:input
  -> (t, P.Error.t) result
