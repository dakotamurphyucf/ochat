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

type prepared

module Workspace : sig
  type t

  (** Bind current root-relative working-copy members to the canonical source
      IDs in this authorized capture. The capture may also contain dependencies
      with the same path. [source_id] is the selected workspace's projection. *)
  val project : A.Source.t list -> source_id:(string -> Chatml_source.Id.t option) -> t

  val document : A.Source.t -> member:string -> t
  val source : t -> member:string -> A.Source.t option
  val member : t -> Chatml_source.Id.t -> string option
end

type drafts =
  { active : Draft.t
  ; related : Draft.t list
  ; workspace : Workspace.t
  }

(** The latest context, including any partial overlay admission, is retired
    before return. [open_context] transfers custody before [drafts] binds editor
    bytes to exact captured source members. [workspace] maps a canonical ID
    to the selected working copy using that same authorized capture. Use
    [prepared] only inside [f].
    [current] is checked before each new RPC and at delivery. An optional
    [admit_script] checks the resolved declaration belongs to this exact
    authored selection before any semantic result can be used. *)
val with_source
  :  ?admit_script:(document:A.Source.t -> A.Analysis.Target.script_stamp -> bool)
  -> Agent_client.Authoring.t
  -> current:(unit -> bool)
  -> open_context:(unit -> (A.Context.t * 'basis, P.Error.t) result)
  -> drafts:(A.Context.t -> 'basis -> (drafts, P.Error.t) result)
  -> input:input
  -> f:(prepared -> ('a, P.Error.t) result)
  -> ('a, P.Error.t) result

val analyze : prepared -> (t, P.Error.t) result

module Assistance : sig
  module Suggestions = A.Assistance.Assistance
  module Query = A.Analysis.Query

  val source : prepared -> A.Source.t

  (** The admitted Host_document origin on this prepared connection. Its
      registration cannot be used by a different authoring connection. *)
  val document_root : prepared -> P.Id.Authoring_root.t option

  (** The returned edits carry the exact authored source and replacement range.
      Their scope is the current prepared source and its native observation. *)
  val complete
    :  prepared
    -> byte_offset:int
    -> max_items:int
    -> (Suggestions.Result.t, P.Error.t) result

  type template_replacement =
    | Script_body
    | Project_entry

  (** Explicit opt-in. Analyze and retrieve one checked template within the same
      admission and prepared context. Only the host's exact replacement range
      can be used. [None] includes unsupported capabilities or selection. *)
  val complete_checked_template
    :  prepared
    -> byte_offset:int
    -> ((template_replacement * Suggestions.Suggestion.t) option, P.Error.t) result

  type member = private
    { name : string
    ; replace : A.Analysis.Byte_range.t
    ; display : Query.Display.t option
    ; provisional : bool
    }

  type qualified_members =
    | Not_applicable
    | Members of member list
    | Unavailable

  (** Checked exports for an admitted configured qualifier. First-use
      members require a current checked prefix at the full source's caret.
      An unchecked configured qualifier remains unavailable. Ordinary
      lexical suggestions may be requested after [Not_applicable]. *)
  val qualified_members
    :  prepared
    -> byte_offset:int
    -> max_items:int
    -> (qualified_members, P.Error.t) result

  type checked

  (** A live checked result, with the selected environment and exact input
      owner used by the following point queries. [None] means no checked
      evidence is available. Use only in the same [with_source] callback. *)
  val check : prepared -> (checked option, P.Error.t) result

  val environment : checked -> string
  val script_id : checked -> string option

  (** ChatML uses the compiled point. Authored ChatMD requires the negotiated
      authored type query and a certified selected script. The host returns
      missing evidence when it cannot map the point exactly. *)
  val type_at
    :  checked
    -> byte_offset:int
    -> (Query.Display.t Query.selected option, P.Error.t) result

  module Hover_scan : sig
    (** One lexical scan owned by the current editor placement and revision.
        Discard it when the placement or authority changes. *)
    type t

    val create : unit -> t
  end

  (** Reuse current lexical evidence or request it once from the checked source
      when the current placement has no scan. The type is always checked.
      Missing, denied or unsupported lexical evidence falls back to the exact
      UTF-8 scalar (or CRLF) at the pointer. *)
  val hover_at
    :  checked
    -> scan:Hover_scan.t
    -> lexical:A.Assistance.Lexical.Result.t option
    -> byte_offset:int
    -> ((Query.Display.t * A.Analysis.Byte_range.t) option, P.Error.t) result

  type navigation_position =
    | Editor_byte of int
    | Compiled_script_byte of int

  (** [Editor_byte] uses the checked editor's authored or native coordinates.
      [Compiled_script_byte] uses the selected script from this same receipt. *)
  val navigate
    :  checked
    -> position:navigation_position
    -> purpose:Query.navigation_purpose
    -> after:P.Page.Cursor.t option
    -> max_items:int
    -> (Query.navigation, P.Error.t) result

  type external_script = private
    { script_id : string
    ; environment : string
    ; fingerprint : Chatml_source.Digest.t
    ; source : A.Source.t
    ; contents : string
    }

  (** Independently read the selected native script in the current document's
      admitted root. It must have this same certificate's exact compiled bytes.
      Call only for an exact authored declaration with an external source. *)
  val external_script : checked -> (external_script, P.Error.t) result

  (** Bind a mounted external source's native point to this current checked
      script. A different digest, member identity, or captured revision fails. *)
  val external_position
    :  checked
    -> source:A.Source.t
    -> fingerprint:Chatml_source.Digest.t
    -> byte_offset:int
    -> (navigation_position, P.Error.t) result

  (** The selected workspace member bound to the exact checked location.
      [member] is a root-relative path admitted by the current capture; [location]
      retains the full source identity, bytes and checked editor coordinates. *)
  type reveal = private
    { member : string
    ; location : Analysis_locations.exact
    }

  (** Sites outside the selected working copy, or without exact bytes, remain
      display-only. An external script projection requires an independent
      read under the current hosted document's root and the same projected
      body digest. Read at most four uncached 256 KiB members per query. *)
  type destination = private
    { site : A.Analysis.Site.t
    ; reveal : reveal option
    }

  val destination
    :  ?native_script:bool
    -> checked
    -> A.Analysis.Site.t
    -> (destination, P.Error.t) result

  (** Resolve the checked authored declaration's start in the current editor. *)
  val declaration_destination : checked -> (destination, P.Error.t) result
end
