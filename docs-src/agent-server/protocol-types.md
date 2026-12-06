# Protocol types and implementation reference

Generated from the current public interfaces. Do not hand-edit the excerpts.
The [protocol guide](protocol.md) explains operation semantics and authorization.
Each section includes the complete typed contract and its implementation.
Modules with wire codecs define their tags/defaults there, not through OCaml
constructor spelling.

## activity

[implementation](../../lib/agent_protocol/activity.ml) · [interface](../../lib/agent_protocol/activity.mli)

```ocaml
(** Neutral transient tool activity. A call alias is scoped to an actual source
    and attempt; it never substitutes for a host history or invocation ID. *)
module Key : sig
  type parent =
    { scope : Transcript.Scope.Key.t
    ; call_alias : string
    }
  [@@deriving compare, equal, hash, sexp_of]

  type t = private
    { scope : Transcript.Scope.Key.t
    ; call_alias : string
    ; parent : parent option
    }
  [@@deriving compare, equal, hash, sexp_of]

  val create
    :  scope:Transcript.Scope.Key.t
    -> call_alias:string
    -> parent:parent option
    -> (t, Error.t) result
end

module Progress : sig
  type channel =
    | Assistant
    | Reasoning
    | Stdout
    | Stderr
    | Activity
  [@@deriving compare, equal, sexp_of]

  type update =
    | Append of string
    | Replace of string
  [@@deriving equal, sexp_of]

  type t =
    { channel : channel
    ; update : update
    }
  [@@deriving equal, sexp_of]
end

module Tool : sig
  type classification =
    | Subagent
    | Shell_script
  [@@deriving equal, sexp_of]

  type outcome =
    | Returned
    | Raised
    | Cancelled
  [@@deriving equal, sexp_of]

  type descriptor = private
    { key : Key.t
    ; call_entry_id : History_entry.Id.t option
    ; name : string
    ; kind : History_entry.Payload.Call_kind.t
    ; input : string
    ; classification : classification option
    }
  [@@deriving sexp_of]

  val descriptor
    :  Key.t
    -> call_entry_id:History_entry.Id.t option
    -> name:string
    -> kind:History_entry.Payload.Call_kind.t
    -> input:string
    -> classification:classification option
    -> (descriptor, Error.t) result

  type event =
    | Started of descriptor
    | Progress of
        { key : Key.t
        ; progress : Progress.t
        }
    | Finished of
        { key : Key.t
        ; outcome : outcome
        ; output : History_entry.Payload.Output.t option
        }
  [@@deriving sexp_of]

  (** Nested activity records the actual parent scope and call alias. Only existing
      actual parent attribution is supplied; no guessed parent or host ID. *)
  val key : event -> Key.t

  val to_json : event -> Jsonaf.t
  val of_json : Jsonaf.t -> (event, Error.t) result

  type channel_text =
    { channel : Progress.channel
    ; text : string
    ; complete : bool
    }
  [@@deriving sexp_of]

  type state =
    | Running
    | Finished of
        { outcome : outcome
        ; output : History_entry.Payload.Output.t option
        }
  [@@deriving sexp_of]

  type summary = private
    { key : Key.t
    ; descriptor : descriptor option
    ; channels : channel_text list
    ; state : state
    }
  [@@deriving sexp_of]

  (** Missing descriptors and incomplete channel prefixes remain explicit after
      a live gap. The client ordering owner performs bounded accumulation. *)
  val summary
    :  Key.t
    -> descriptor:descriptor option
    -> channels:channel_text list
    -> state:state
    -> (summary, Error.t) result

  val summary_to_json : summary -> Jsonaf.t
  val summary_of_json : Jsonaf.t -> (summary, Error.t) result
end
```

## activity_query

[implementation](../../lib/agent_protocol/activity_query.ml) · [interface](../../lib/agent_protocol/activity_query.mli)

```ocaml
(** Bounded cross-session query. The scan bound is checked against the authorized
    matching catalog before immutable state IO. Cursor remains a top-level field;
    reasons and the bound are part of its authenticated query binding. *)
type t = private
  { server_id : Id.Server.t
  ; catalog : Session.List_request.t
  ; reasons : Session_activity.Reason.t list
  ; scan_limit : int
  }
[@@deriving sexp]

val create
  :  server_id:Id.Server.t
  -> catalog:Session.List_request.t
  -> reasons:Session_activity.Reason.t list
  -> scan_limit:int
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## audit

[implementation](../../lib/agent_protocol/audit.ml) · [interface](../../lib/agent_protocol/audit.mli)

```ocaml
(** Redacted, cursor-paged server and session audit records. *)

type level =
  | Info
  | Warning
  | Error
[@@deriving compare, equal, sexp]

type t =
  { sequence : int64
  ; timestamp : Timestamp.t
  ; level : level
  ; name : string
  ; session_id : Id.Session.t option
  ; principal_id : Id.Principal.t option
  ; payload : Jsonaf.t
  ; redacted : bool
  }
[@@deriving sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

module Read_request : sig
  type t =
    { page : Page.Request.t
    ; session_id : Id.Session.t option
    ; principal_id : Id.Principal.t option
    ; minimum_level : level option
    ; name_prefix : string option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## authoring

[implementation](../../lib/agent_protocol/authoring.ml) · [interface](../../lib/agent_protocol/authoring.mli)

```ocaml
(** Thin public facade for the portable authoring wire contracts. DTO modules
    are split by ownership so codecs do not become one monolithic component. *)

module Features = Authoring_common.Features
module Encoding = Authoring_common.Encoding
module Method = Authoring_common.Method
module Failure = Authoring_common.Failure
module Limits = Authoring_common.Limits
module Capabilities = Authoring_common.Capabilities
module Source = Authoring_common.Source
module Position = Authoring_common.Position
module Site = Authoring_common.Site
module Context = Authoring_context.Context
module Document = Authoring_context.Document
module Source_read = Authoring_context.Source_read
module Bundle = Authoring_bundle.Bundle
module Analysis = Authoring_analysis
module Assistance = Authoring_assistance
module Wire = Authoring_wire
```

## authoring_analysis

[implementation](../../lib/agent_protocol/authoring_analysis.ml) · [interface](../../lib/agent_protocol/authoring_analysis.mli)

```ocaml
(** Portable analysis and query DTOs. These values are comparison evidence, not
    source access or proof that a host ran the checker. The host constructs them
    only from its current admitted closure and the public semantic facade; the
    client checks them against its current context and requested evidence. No
    compiler, Eio, runtime or UI dependency belongs in this library.

    Textual wire labels, messages, names and environment identifiers require
    valid UTF-8 and return a typed constructor/decoder error otherwise. This
    never changes compiler acceptance of arbitrary captured source bytes or
    their native byte sites. A host must explicitly render unrepresentable
    diagnostic text as escaped bytes or return a typed unavailable projection;
    it cannot silently normalize or discard source evidence. *)

module Context = Authoring_context_core.Context
module Source = Authoring_common.Source

module Limits : sig
  (** Fixed protocol ceilings; a host may select smaller request/result limits
      through the existing authoring capabilities. Every constructor checks
      retained counts and aggregate label bytes before building JSON. Decoders
      also enforce the outer encoded-byte/node/depth budget. *)
  val max_result_bytes : int

  val max_diagnostics : int
  val max_syntax_sites : int
  val max_query_items : int
  val max_label_bytes : int
  val max_display_bytes : int
end

module Byte_range : sig
  (** Exact half-open byte site. Zero-width sites are allowed for cursors and
      diagnostics. Construction checks 0 <= start <= finish <= source length;
      a later host projection checks the actual captured source ID/digest. *)
  type t

  val create : source:Source.t -> start_byte:int -> end_byte:int -> (t, Error.t) result
  val source : t -> Source.t
  val start_byte : t -> int
  val end_byte : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Site : sig
  (** The compiler-owned [native] location is always retained. An embedded
      ChatMD projection is optional and never replaces or relabels that native
      source. [Authored_exact] alone is safe for a precise editor selection;
      an approximate declaration is a related display site only. An external
      member is unresolved until the host separately proves captured custody. *)
  type projection =
    | Authored_exact of Byte_range.t
    | External_origin of
        { member : string
        ; body_digest : Chatml_source.Digest.t
        ; start_byte : int
        ; end_byte : int
        }
    | Approximate_declaration of Byte_range.t

  type t

  val create : native:Byte_range.t -> projection:projection option -> (t, Error.t) result
  val native : t -> Byte_range.t
  val projection : t -> projection option
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Target : sig
  (** A request selects a project or one parser-assigned script ID in the
      current document context. The client does not supply a Build, contract,
      graph or parser fingerprint before its first analysis. The host resolves
      a script ID against the actual current Parsed declaration registry;
      missing or ambiguous selection never guesses a path. *)
  type selector = private
    | Project
    | Selected_script of string
  [@@deriving compare, equal, sexp_of]

  val project : selector
  val selected_script : string -> (selector, Error.t) result
  val selector_to_json : selector -> Jsonaf.t
  val selector_of_json : Jsonaf.t -> (selector, Error.t) result

  (** Host-derived comparison stamp for one genuinely selected declaration.
      The two source revisions and parser/declaration fingerprints are distinct:
      a document edit, changed preprocessor output or different selected graph
      cannot silently reuse the old result. None is a source grant. *)
  type script_stamp

  val script_stamp
    :  document_source:Source.t
    -> parser_root_fingerprint:Chatml_source.Digest.t
    -> script_id:string
    -> declaration_input_fingerprint:Chatml_source.Digest.t
    -> declaration_input_byte_length:int
    -> declaration_start_byte:int
    -> declaration_end_byte:int
    -> selected_script_source:Source.t
    -> (script_stamp, Error.t) result

  val document_source : script_stamp -> Source.t
  val parser_root_fingerprint : script_stamp -> Chatml_source.Digest.t
  val script_id : script_stamp -> string
  val declaration_input_fingerprint : script_stamp -> Chatml_source.Digest.t
  val declaration_input_byte_length : script_stamp -> int
  val declaration_start_byte : script_stamp -> int
  val declaration_end_byte : script_stamp -> int
  val selected_script_source : script_stamp -> Source.t

  type resolved =
    | Project_input
    | Script_input of script_stamp

  val selector : resolved -> selector
  val resolved_to_json : resolved -> Jsonaf.t
  val resolved_of_json : Jsonaf.t -> (resolved, Error.t) result
end

module Capture : sig
  (** Full input identity. [input_fingerprint] includes the selected exact
      source closure, entry, provenance, environment and compiler contract.
      It is meaningful for Complete and Failed, without implying success.
      The selected contract and environment come from authentic host admission,
      not client labels. [context] binds the whole overlay generation. *)
  type t

  val create
    :  context:Context.Expected.t
    -> target:Target.resolved
    -> input_fingerprint:Chatml_source.Digest.t
    -> environment:string
    -> required_contract:Chatml_source.Digest.t
    -> selected_contract:Chatml_source.Digest.t
    -> (t, Error.t) result

  val context : t -> Context.Expected.t
  val target : t -> Target.resolved
  val input_fingerprint : t -> Chatml_source.Digest.t
  val environment : t -> string
  val required_contract : t -> Chatml_source.Digest.t
  val selected_contract : t -> Chatml_source.Digest.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Snapshot_id : sig
  (** Host-minted, bounded snapshot-incarnation label. Equal bytes do not make
      independently published snapshots share an owner. Not a bearer token. *)
  type t [@@deriving compare, equal, sexp_of]

  val create : string -> (t, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Diagnostic : sig
  module Related : sig
    type t

    val create : site:Site.t -> message:string -> (t, Error.t) result
    val site : t -> Site.t
    val message : t -> string
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  type t

  (** A diagnostic carries a message, optional owned site and related sites.
      A missing site is distinct from a
      zero-width site; no legacy unowned span becomes a source claim. *)
  val create
    :  message:string
    -> site:Site.t option
    -> related:Related.t list
    -> (t, Error.t) result

  val message : t -> string
  val site : t -> Site.t option
  val related : t -> Related.t list

  module Repair : sig
    type t

    val range : t -> Byte_range.t
    val replacement : t -> string
  end

  (** Adds a bounded member spelling to the exact primary site. The repair
      addresses the authored projection when supplied. Missing, empty,
      approximate and unresolved external sites cannot carry an edit. *)
  val with_member_repair : t -> replacement:string -> (t, Error.t) result

  val repair : t -> Repair.t option
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Syntax_site : sig
  (** Parser-owned same-run syntax only, never a certified binding, type or
      reference. These rows are allowed on Failed, including earlier units that
      parsed before a later unit failed. *)
  type role =
    | Value_reference
    | Value_binder
    | Module_binder
    | Module_reference
    | Type_binder
    | Type_parameter_binder
    | Type_reference
    | Signature_value_binder
    | Field_label
    | Variant_tag
    | Constraint_name
    | Constraint_parameter_reference
  [@@deriving compare, equal, sexp_of]

  type t

  val create : role:role -> name:string -> site:Site.t -> (t, Error.t) result
  val role : t -> role
  val name : t -> string
  val site : t -> Site.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Analyze : sig
  module Request : sig
    type t

    val create
      :  context:Context.Expected.t
      -> target:Target.selector
      -> (t, Error.t) result

    (** Explicitly opt in to preparing at most one selected-contract checked
        template during this Analyze request. The default is analysis only.
        The flag does not certify a template or grant a source/host selection. *)
    val with_checked_template : t -> t

    val context : t -> Context.Expected.t
    val target : t -> Target.selector
    val prepare_checked_template : t -> bool
    val equal : t -> t -> bool
    val sexp_of_t : t -> Core.Sexp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  type parser_phase =
    | Implementation
    | Interface
  [@@deriving compare, equal, sexp_of]

  type failure_phase =
    | Parse of
        { source : Source.t
        ; phase : parser_phase
        }
    | Implementation of Source.t
    | Companion of Source.t
    | Host_requirements
    | Dependency
  [@@deriving equal, sexp_of]

  type unavailable =
    | Document_basis
    | No_checked_closure
    | No_selected_script
    | Ambiguous_script_id
    | No_validated_project
    | Incomplete_or_malformed_document
    | Dynamic_only_source
    | Unsupported_target
  [@@deriving compare, equal, sexp_of]

  (** A Failed result carries no Snapshot_id, certified item, graph order or
      type root. [syntax] and diagnostics come from exactly this check run.
      Complete binds a real host-owned immutable snapshot and validated graph;
      its diagnostics may include warnings. Every list and string has both
      per-field and aggregate result bounds. *)
  type t = private
    | Complete of
        { capture : Capture.t
        ; snapshot : Snapshot_id.t
        ; validated_graph : Chatml_source.Digest.t
        ; diagnostics : Diagnostic.t list
        ; truncated_diagnostics : bool
        }
    | Failed of
        { capture : Capture.t
        ; phase : failure_phase
        ; syntax : Syntax_site.t list
        ; diagnostics : Diagnostic.t list
        ; truncated_syntax : bool
        ; truncated_diagnostics : bool
        }
    | Unavailable of
        { context : Context.Expected.t
        ; target : Target.selector
        ; reason : unavailable
        }

  val complete
    :  capture:Capture.t
    -> snapshot:Snapshot_id.t
    -> validated_graph:Chatml_source.Digest.t
    -> diagnostics:Diagnostic.t list
    -> truncated_diagnostics:bool
    -> (t, Error.t) result

  val failed
    :  capture:Capture.t
    -> phase:failure_phase
    -> syntax:Syntax_site.t list
    -> diagnostics:Diagnostic.t list
    -> truncated_syntax:bool
    -> truncated_diagnostics:bool
    -> (t, Error.t) result

  (** A raw document has no project Analysis_key, even when a separately
      authorized static Build is attached. A genuinely selected and admitted
      script can still be analyzed under that Document context. A project
      without an admitted checked closure is unavailable. These are not
      compiler failures; denial, stale context and exhausted work use protocol
      errors. Reason/target combinations are validated by this constructor. *)
  val unavailable
    :  context:Context.Expected.t
    -> target:Target.selector
    -> reason:unavailable
    -> (t, Error.t) result

  val capture : t -> Capture.t option
  val sexp_of_t : t -> Core.Sexp.t
  val to_json : t -> Jsonaf.t

  (** Bounded structural byte/node/depth admission of this already validated
      result under a host-selected response ceiling. The protocol's private
      codec performs the same conservative encoding preflight used by its
      constructors. It constructs a bounded Jsonaf value to measure; callers
      do not first build an unbounded encoded JSON string. *)
  val within_bytes : t -> max_bytes:int -> (unit, Error.t) result

  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Prefix : sig
  (** Full and prefix owners remain separate. [full_source] is the current
      compiler-owned source revision; [prefix_source] is its parser-confirmed
      prefix under the same source ID, normally with another digest/length.
      For selected ChatMD scripts an optional authored request echoes the
      distinct current editor source/cursor while this compiled prefix remains
      native. The prefix graph can be queried provisionally only, never run or
      relabelled Complete. Unavailable is distinct from an empty success. *)
  type unavailable =
    | No_complete_statement
    | Unsupported_source_phase
    | Unchecked_source
    | Prefix_rejected of Analyze.failure_phase
    | Invalid_rebased_metadata
  [@@deriving equal, sexp_of]

  type provisional

  module Authored_request : sig
    (** An exact current Document or imported authored source cursor echoed
        alongside a selected script's DIFFERENT compiled full source/cursor.
        Construction validates the source and byte bound. This is comparison
        data only; the host proves physical parser-input and extraction-map
        ownership before producing it. *)
    type t

    val create : source:Source.t -> cursor_byte:int -> (t, Error.t) result
    val source : t -> Source.t
    val cursor_byte : t -> int
  end

  val create
    :  capture:Capture.t
    -> full_source:Source.t
    -> prefix_source:Source.t
    -> cursor_byte:int
    -> end_byte:int
    -> prefix_graph:Chatml_source.Digest.t
    -> snapshot:Snapshot_id.t
    -> (provisional, Error.t) result

  (** The native full/prefix sources and cursor remain the compiler-owned
      emitted script body. [authored_request] echoes the exact editor request;
      it is admitted only for a Script_input target, with its cursor in range.
      The host separately proves its parser-input membership and maps it via
      the selected Script's bound extraction map. It must not label compiled
      prefix bytes as an authored document prefix. *)
  val create_with_authored_request
    :  capture:Capture.t
    -> full_source:Source.t
    -> prefix_source:Source.t
    -> cursor_byte:int
    -> end_byte:int
    -> prefix_graph:Chatml_source.Digest.t
    -> snapshot:Snapshot_id.t
    -> authored_request:Authored_request.t
    -> (provisional, Error.t) result

  val capture : provisional -> Capture.t
  val full_source : provisional -> Source.t
  val prefix_source : provisional -> Source.t
  val cursor_byte : provisional -> int
  val end_byte : provisional -> int
  val prefix_graph : provisional -> Chatml_source.Digest.t
  val snapshot : provisional -> Snapshot_id.t
  val authored_request : provisional -> Authored_request.t option

  (** Compare the complete admitted provisional wire value, including its
      optional authored request. This is comparison data, not authority. *)
  val equal_provisional : provisional -> provisional -> bool

  module Request : sig
    type t

    val create
      :  context:Context.Expected.t
      -> target:Target.selector
      -> source:Source.t
      -> cursor_byte:int
      -> (t, Error.t) result

    val context : t -> Context.Expected.t
    val target : t -> Target.selector
    val source : t -> Source.t
    val cursor_byte : t -> int
    val equal : t -> t -> bool
    val sexp_of_t : t -> Core.Sexp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  type t = private
    | Provisional of provisional
    | Unavailable of
        { context : Context.Expected.t
        ; target : Target.selector
        ; source : Source.t
        ; cursor_byte : int
        ; reason : unavailable
        }

  val provisional : provisional -> t

  val unavailable
    :  context:Context.Expected.t
    -> target:Target.selector
    -> source:Source.t
    -> cursor_byte:int
    -> reason:unavailable
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t

  (** Bounded structural encoded-size preflight under the host's smaller
      response ceiling, using the protocol's existing node/depth/byte codec. *)
  val within_bytes : t -> max_bytes:int -> (unit, Error.t) result

  val of_json : Jsonaf.t -> (t, Error.t) result
  val sexp_of_t : t -> Core.Sexp.t
end

module Query : sig
  (** Every response carries one of these CLOSED evidence forms. A Failed
      analysis cannot be used as Certified or Provisional. Syntax_only is
      parsed same-run syntax, never a name/type fact. *)
  type evidence =
    | Certified of
        { capture : Capture.t
        ; snapshot : Snapshot_id.t
        ; validated_graph : Chatml_source.Digest.t
        }
    | Provisional of Prefix.provisional
    | Syntax_only of Capture.t

  type namespace =
    | Value
    | Type
    | Type_parameter
  [@@deriving compare, equal, sexp_of]

  type navigation_purpose =
    | Declaration
    | Binding_references
  [@@deriving compare, equal, sexp_of]

  type navigation_coordinates =
    | Compiled_source
    | Authored_document
  [@@deriving compare, equal, sexp_of]

  type kind =
    | References
    | Definitions
    | Type_at
    | Authored_type_at
    | Candidates of namespace
    | Configured_modules
    | Check_configured_exports
    | Syntax_at
    | Navigate of
        { purpose : navigation_purpose
        ; coordinates : navigation_coordinates
        ; after : Page.Cursor.t option
        }
  [@@deriving compare, equal, sexp_of]

  module Request : sig
    type t

    val create
      :  evidence:evidence
      -> source:Source.t
      -> byte_offset:int
      -> kind:kind
      -> max_items:int
      -> (t, Error.t) result

    val evidence : t -> evidence
    val source : t -> Source.t
    val byte_offset : t -> int
    val kind : t -> kind
    val max_items : t -> int
    val navigation_scope : t -> Jsonaf.t option
    val equal : t -> t -> bool
    val sexp_of_t : t -> Core.Sexp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  type unavailable =
    | Not_checked
    | No_recorded_context
    | No_recorded_type
    | No_nominal_members
    | No_syntax
  [@@deriving compare, equal, sexp_of]

  type 'a page =
    { items : 'a list
    ; truncated : bool
    }

  type 'a found =
    | Available of 'a
    | Unavailable of unavailable

  type 'a selected =
    | Selected of 'a
    | Missing of unavailable
    | Ambiguous of 'a page

  module Display : sig
    (** Bounded, escaped IDE presentation of one actual frozen type root. It
        names a versioned display format and never claims to be a portable
        executable/inferable type graph. The host renders the selected PUBLIC
        binding root for completion/signature results; a principal declaration
        root remains separate and cannot replace a restricted public scheme. *)
    type format = Chatml_display_v1 [@@deriving compare, equal, sexp_of]

    type kind =
      | Type
      | Signature
    [@@deriving compare, equal, sexp_of]

    type completeness =
      | Complete
      | Truncated of [ `Work_limit | `Byte_limit ]
    [@@deriving compare, equal, sexp_of]

    type t

    val create
      :  format:format
      -> kind:kind
      -> completeness:completeness
      -> text:string
      -> (t, Error.t) result

    val format : t -> format
    val kind : t -> kind
    val completeness : t -> completeness
    val text : t -> string
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Item : sig
    type symbol_kind =
      | Value
      | Parameter
      | Module
      | Type_alias
      | Type_parameter
    [@@deriving compare, equal, sexp_of]

    type origin =
      | Authored of Site.t
      | Implicit_specification_parameter of Site.t
      | Host of
          { contract : Chatml_source.Digest.t
          ; member_path : string list
          }

    type symbol

    val symbol
      :  id:int
      -> name:string
      -> kind:symbol_kind
      -> origin:origin
      -> principal_signature:Display.t option
      -> specification_ids:int list
      -> (symbol, Error.t) result

    val symbol_id : symbol -> int
    val symbol_name : symbol -> string
    val symbol_kind : symbol -> symbol_kind
    val symbol_origin : symbol -> origin
    val principal_signature : symbol -> Display.t option
    val symbol_specification_ids : symbol -> int list

    type target =
      | Symbol of int
      | Configured_module of string
      | Structural_label
      | Unlocated_module_member
      | Language_type of string

    type reference

    val reference
      :  selection:Site.t
      -> target:target
      -> inferred_type:Display.t option
      -> (reference, Error.t) result

    val reference_selection : reference -> Site.t
    val reference_target : reference -> target
    val reference_inferred_type : reference -> Display.t option

    type binding

    (** The selected scheme and actual nominal member bindings are projected
        from one Snapshot.Binding view. Member traversal has explicit depth,
        edge and aggregate-byte caps; a truncated available member page stays
        distinct from both an unavailable fact and an available empty page. *)

    val binding
      :  symbol:int
      -> name:string
      -> selected_signature:Display.t option
      -> value_members:binding page found
      -> type_members:binding page found
      -> (binding, Error.t) result

    val binding_symbol : binding -> int
    val binding_name : binding -> string
    val binding_selected_signature : binding -> Display.t option
    val binding_value_members : binding -> binding page found
    val binding_type_members : binding -> binding page found

    type configured_module

    (** One authentic export fact has separate value and type namespaces. An
        unavailable export fact cannot be represented as one populated namespace
        and one fabricated empty namespace. *)
    type exports

    val exports : values:binding page -> types:binding page -> (exports, Error.t) result
    val export_values : exports -> binding page
    val export_types : exports -> binding page

    val configured_module
      :  name:string
      -> module_key:string
      -> declared_at:Site.t
      -> exports:exports found
      -> shadowed_by:int option
      -> (configured_module, Error.t) result

    val configured_module_name : configured_module -> string
    val configured_module_key : configured_module -> string
    val configured_module_declared_at : configured_module -> Site.t
    val configured_module_exports : configured_module -> exports found
    val configured_module_shadowed_by : configured_module -> int option
    val symbol_to_json : symbol -> Jsonaf.t
    val symbol_of_json : Jsonaf.t -> (symbol, Error.t) result
    val reference_to_json : reference -> Jsonaf.t
    val reference_of_json : Jsonaf.t -> (reference, Error.t) result
    val binding_to_json : binding -> Jsonaf.t
    val binding_of_json : Jsonaf.t -> (binding, Error.t) result
    val configured_module_to_json : configured_module -> Jsonaf.t
    val configured_module_of_json : Jsonaf.t -> (configured_module, Error.t) result
  end

  (** Sites report the checked declaration or checked references in the admitted
      closure. The cursor continues the same certified query and grants no rights. *)
  type navigation =
    | Navigation_page of Site.t Page.t
    | No_binding
    | Ambiguous_binding
    | Unlocated_binding
    | Unchecked_source
    | No_exact_document_point

  type configured_member =
    { name : string
    ; signature : Display.t
    }

  (** Names are complete ChatML members of at most 256 ASCII bytes. Uppercase
      names can identify public nested modules. Variant tags appear in a
      member's signature rather than as standalone members. *)
  type configured_exports =
    | Checked_members of configured_member page
    | Qualifier_unavailable
    | Qualifier_shadowed
    | Configured_module_unchecked

  type payload =
    | References_result of Item.reference page found
    | Definitions_result of Item.symbol page found
    | Type_result of Display.t selected
    | No_exact_authored_point
    | Candidates_result of Item.binding page selected
    | Configured_modules_result of Item.configured_module page selected
    | Syntax_result of Syntax_site.t page found
    | Navigation_result of navigation
    | Configured_exports_result of configured_exports

  type t

  val create : request:Request.t -> payload:payload -> (t, Error.t) result
  val request : t -> Request.t
  val payload : t -> payload
  val sexp_of_t : t -> Core.Sexp.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## authoring_assistance

[implementation](../../lib/agent_protocol/authoring_assistance.ml) · [interface](../../lib/agent_protocol/authoring_assistance.mli)

```ocaml
(** Portable lexical and early authoring DTOs. Byte scans and suggestions never
    certify parser/type success or grant source/catalog access. The host binds
    these values to its current admitted context and actual captured bytes;
    this library depends on neither the compiler, highlighter implementation,
    filesystem, Eio nor terminal UI. *)

module Context = Authoring_context_core.Context
module Source = Authoring_common.Source

module Limits : sig
  (** Fixed portable result ceilings, also constrained by the initialized
      host's existing request/result byte limits. Counting includes labels,
      insert text, owners, issues and spans before JSON construction. *)
  val max_result_bytes : int

  val max_spans : int
  val max_issues : int
  val max_suggestions : int
  val max_label_bytes : int
end

module Lexical : sig
  module View : sig
    type t =
      | Chatml
      | Chatmd_authored
      | Chatmd_effective
    [@@deriving compare, equal, sexp_of]
  end

  module Request : sig
    (** [source] is the current captured document/ChatML revision. ChatMD
        effective-byte highlighting is selected explicitly; its response owner
        retains a distinct view digest/length. No UTF-8 position conversion is
        required for lexical bytes. *)
    type t

    val create
      :  context:Context.Expected.t
      -> source:Source.t
      -> view:View.t
      -> (t, Error.t) result

    val context : t -> Context.Expected.t
    val source : t -> Source.t
    val view : t -> View.t
    val equal : t -> t -> bool
    val sexp_of_t : t -> Core.Sexp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Owner : sig
    type chatmd_view =
      | Authored
      | Effective
    [@@deriving compare, equal, sexp_of]

    type t = private
      | Chatml of Source.t
      | Chatmd of
          { captured_source : Source.t
          ; input_identity : Chatml_source.Digest.t
          ; view : chatmd_view
          ; view_sha256 : Chatml_source.Digest.t
          ; view_byte_length : int
          }

    (** The host derives the ChatMD input identity from actual parser input.
        Authored digest and length must equal [captured_source]; Effective may
        differ. A client cannot apply Effective spans to the authored edit
        buffer. *)
    val chatml : Source.t -> t

    val chatmd
      :  captured_source:Source.t
      -> input_identity:Chatml_source.Digest.t
      -> view:chatmd_view
      -> view_sha256:Chatml_source.Digest.t
      -> view_byte_length:int
      -> (t, Error.t) result

    val byte_length : t -> int
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Range : sig
    (** Nonempty half-open byte span inside one exact Owner. Invalid UTF-8 is
        permitted; CRLF remains byte-exact. *)
    type t

    val create : owner:Owner.t -> start_byte:int -> end_byte:int -> (t, Error.t) result
    val owner : t -> Owner.t
    val start_byte : t -> int
    val end_byte : t -> int
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Role : sig
    (** Version-1 roles of the portable highlighter, without inferred symbols. *)
    type t =
      | Tag_name
      | Attribute_name
      | Attribute_value
      | Keyword
      | Identifier
      | Type_variable
      | Variant_tag
      | String_literal
      | Number_literal
      | Boolean_literal
      | Comment
      | Raw_delimiter
      | Raw_text
      | Script_body
      | Operator
      | Punctuation
    [@@deriving compare, equal, sexp_of]
  end

  module Span : sig
    type t

    val create : range:Range.t -> role:Role.t -> t
    val range : t -> Range.t
    val role : t -> Role.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Issue : sig
    type kind =
      | Open_comment
      | Open_string
      | Open_raw_block
      | Open_tag
      | Open_script
    [@@deriving compare, equal, sexp_of]

    type t

    val create : kind:kind -> range:Range.t -> t
    val kind : t -> kind
    val range : t -> Range.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Status : sig
    type reason =
      | Span_limit
      | Issue_limit
      | Work_limit
      | Nesting_limit
    [@@deriving compare, equal, sexp_of]

    type t =
      | Reached_eof
      | Truncated of
          { next_byte : int
          ; reason : reason
          }
    [@@deriving compare, equal, sexp_of]
  end

  module Result : sig
    (** Spans are ordered/nonoverlapping and issues lie inside the scanned
        prefix. [Request.view] and [Owner] must select the same ChatML or
        ChatMD authored/effective view and exact captured source. Every range
        ends at or before [next_byte] when Truncated, or the owner's byte
        length on Reached_eof. The latter is LEXICAL completion only. Aggregate
        span/issue/owner/label bytes and JSON nodes/depth are checked before
        whole-result construction and again during decoding. *)
    type t

    val create
      :  request:Request.t
      -> owner:Owner.t
      -> spans:Span.t list
      -> issues:Issue.t list
      -> status:Status.t
      -> (t, Error.t) result

    val request : t -> Request.t
    val owner : t -> Owner.t
    val spans : t -> Span.t list
    val issues : t -> Issue.t list
    val status : t -> Status.t
    val sexp_of_t : t -> Core.Sexp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end
end

module Assistance : sig
  module Request : sig
    (** The host derives parser/embedded script context and any separately
        authorized catalog at this exact byte cursor. A document-only context
        with no Build can still ask for basic local markup help. A client path
        or environment name is never resolver authority. *)
    type t

    val create
      :  context:Context.Expected.t
      -> source:Source.t
      -> cursor_byte:int
      -> max_items:int
      -> (t, Error.t) result

    val context : t -> Context.Expected.t
    val source : t -> Source.t
    val cursor_byte : t -> int
    val max_items : t -> int
    val equal : t -> t -> bool
    val sexp_of_t : t -> Core.Sexp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Selected_catalog : sig
    (** One authentic selected Build for the particular embedded script, when
        a suggestion actually needs admitted closure or compiler contract.
        Basic grammar and parsed environment-name help require no Build. The
        handler rechecks source/catalog authority before publication; this
        comparison stamp grants no path access. *)
    type t

    val create
      :  environment:string
      -> input_fingerprint:Chatml_source.Digest.t
      -> compiler_contract:Chatml_source.Digest.t
      -> (t, Error.t) result

    val environment : t -> string
    val input_fingerprint : t -> Chatml_source.Digest.t
    val compiler_contract : t -> Chatml_source.Digest.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Checked_template : sig
    (** Portable comparison evidence emitted only after the host has matched a
        retained opaque checked-example witness to the current selected Build,
        environment, compiler contract and source. This DTO itself is not
        compiler certification or a capability. *)
    type target =
      | One_off_v1
      | Tool_v1
      | Developer_tool_v1
      | Moderator_v1
      | Delegated_moderator_v1
    [@@deriving equal, sexp_of]

    type t

    val create
      :  selected:Selected_catalog.t
      -> target:target
      -> example_digest:Chatml_source.Digest.t
      -> checked_input_fingerprint:Chatml_source.Digest.t
      -> (t, Error.t) result

    val selected : t -> Selected_catalog.t
    val target : t -> target
    val example_digest : t -> Chatml_source.Digest.t
    val checked_input_fingerprint : t -> Chatml_source.Digest.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Selected_tool : sig
    (** Comparison evidence for one binding in the host's ACTUALLY selected
        tool registry. Both digests come from the existing SHA-256
        Tool_capability reference/selected-registry fingerprints, admitted
        through Digest.of_hex. The host resolves the same capability within
        the current selected registry before publishing a suggestion. This
        carries no implementation, invocation or permission grant. *)
    type t

    val create
      :  capability_id:Id.Capability.t
      -> binding_fingerprint:Chatml_source.Digest.t
      -> selected_registry_fingerprint:Chatml_source.Digest.t
      -> (t, Error.t) result

    val capability_id : t -> Id.Capability.t
    val binding_fingerprint : t -> Chatml_source.Digest.t
    val selected_registry_fingerprint : t -> Chatml_source.Digest.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  (** Reuse the semantic protocol's exact source-bound, zero-width-capable byte
      range. The host admits replacement only against the current AUTHORED
      source, projecting embedded effective coordinates through the real map;
      the range itself does not grant edit authority. *)
  module Range = Authoring_analysis.Byte_range

  module Suggestion : sig
    type kind =
      | Tag
      | Attribute
      | Value
      | Reference
      | Path
      | Template
      | Environment
    [@@deriving compare, equal, sexp_of]

    type evidence =
      | Lexical
      | Parsed_document of Source.t
      | Parsed_project of Source.t
      | Installed_builtin of
          { id : string
          ; sha256 : Chatml_source.Digest.t
          }
      | Selected_catalog of Selected_catalog.t
      | Checked_template of Checked_template.t
      | Selected_tool of Selected_tool.t
      | Host_root of Id.Authoring_root.t
    [@@deriving sexp_of]

    (** Admitted evidence matrix: Tag/Attribute/Value use Lexical or
        Parsed_document; Reference uses Parsed_document, Selected_catalog or
        Selected_tool;
        Path uses Parsed_project for a declared path, or Host_root or
        Selected_catalog for a separately authorized member; Template uses
        Lexical static syntax, Parsed_document, Installed_builtin or an
        independently checked current Checked_template witness. For the latter
        the suggestion constructor/decoder recomputes the bounded inserted
        text digest; copied evidence still cannot authorize or certify.
        Environment uses Parsed_project or Selected_catalog. Parsed_document
        refers to genuine captured parser input. Parsed_project identifies the
        actual captured project declaration whose environment names were
        decoded, even when selecting one would fail. Installed_builtin comes
        from a found embedded asset, not a caller-named catalog. The host
        authenticates every source/root/asset stamp before emission and must
        not present declared paths as verified files. No suggestion certifies
        a semantic binding. *)
    type t

    val create
      :  kind:kind
      -> label:string
      -> insert_text:string
      -> replace:Range.t
      -> evidence:evidence
      -> (t, Error.t) result

    val kind : t -> kind
    val label : t -> string
    val insert_text : t -> string
    val evidence : t -> evidence
    val replace : t -> Range.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Status : sig
    type unavailable =
      | No_local_context
      | Catalog_unavailable
      | Source_map_unavailable
    [@@deriving compare, equal, sexp_of]

    type truncation =
      | Item_limit
      | Work_limit
      | Result_bytes
      (** A relevant source-derived candidate needs bytes that cannot be
          represented as valid UTF-8 insert text in this cursor context.
          Earlier valid items remain; unrelated invalid metadata does not
          truncate another suggestion family. No source bytes are rewritten. *)
      | Unrepresentable_text
    [@@deriving compare, equal, sexp_of]

    type t =
      | Complete
      | Truncated of truncation
      | Unavailable of unavailable
    [@@deriving compare, equal, sexp_of]
  end

  module Result : sig
    (** Empty Complete is an available empty set, not Unavailable. The client
        checks echoed context/generation/source, every replacement range and
        selected method feature before applying an item. *)
    type t

    module Builder : sig
      (** Incremental bounded result admission for producers. [Full] means
          only aggregate output capacity was reached. Invalid ownership or
          suggestion structure returns the original typed error. The builder
          reserves the largest finite status envelope before accepting items,
          so [finish] performs one final shared validation without trimming. *)
      type completed = t

      type t

      type addition =
        | Added
        | Full of Status.truncation

      val create : request:Request.t -> (t, Error.t) result
      val add : t -> Suggestion.t -> (addition, Error.t) result
      val finish : t -> status:Status.t -> (completed, Error.t) result
    end

    val create
      :  request:Request.t
      -> items:Suggestion.t list
      -> status:Status.t
      -> (t, Error.t) result

    val request : t -> Request.t
    val items : t -> Suggestion.t list
    val status : t -> Status.t
    val sexp_of_t : t -> Core.Sexp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end
end
```

## authoring_bundle

[implementation](../../lib/agent_protocol/authoring_bundle.ml) · [interface](../../lib/agent_protocol/authoring_bundle.mli)

```ocaml
(** Immutable bundle-upload wire values. These DTOs validate portable syntax and
    finite framing; they do not authorize an upload, prove source custody, close
    a project graph, or publish a bundle. The host reauthorizes the authenticated
    principal on every call. Storage (OCH-263) and closure validation (OCH-264)
    independently enforce their own limits and evidence. Explicit [None] fields
    are absent in JSON; explicit null, duplicate and unknown fields are errors. *)

module Bundle : sig
  module Wire_limits : sig
    (** Fixed codec ceilings. The initialized host may advertise and enforce
        lower principal/store limits; these constants do not reserve quota. *)
    val max_members : int

    val max_manifest_bytes : int
    val max_member_bytes : int
    val max_total_declared_bytes : int
    val max_chunk_bytes : int
  end

  module Owner : sig
    (** Echoed comparison coordinates from the authenticated upload owner.
        These labels carry no upload, read or execution authority. *)
    type t = private
      { host : Id.Server.t
      ; principal : Id.Principal.t
      }
    [@@deriving equal, sexp_of]

    val create : host:Id.Server.t -> principal:Id.Principal.t -> t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Member : sig
    (** One qualified source ID, SHA-256 digest and exact byte length. An open
        editor revision cannot be placed in an immutable upload manifest. *)
    type t [@@deriving equal, sexp_of]

    val create : source:Authoring_common.Source.t -> (t, Error.t) result
    val source : t -> Authoring_common.Source.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Manifest : sig
    module Route : sig
      type t [@@deriving equal]

      (** Owner-local selected dependency associations. Git origin is routing
          intent, never an acquisition grant. Actual declaration and prior-lock
          coherence belongs to the captured Project gate. *)
      val create
        :  declaration:Chatml_source.Id.t
        -> origin:Chatml_project.Lock.Catalog.origin
        -> dependencies:Chatml_project.Lock.Dependency_selection.t list
        -> (t, Error.t) result

      val declaration : t -> Chatml_source.Id.t
      val origin : t -> Chatml_project.Lock.Catalog.origin
      val dependencies : t -> Chatml_project.Lock.Dependency_selection.t list
    end

    module Project : sig
      module Captured_entry : sig
        type delivery =
          | Uploaded_member
          | Derived_script
        [@@deriving equal, sexp_of]

        type t [@@deriving equal]

        val create
          :  source:Authoring_common.Source.t
          -> delivery:delivery
          -> (t, Error.t) result

        val source : t -> Authoring_common.Source.t
        val delivery : t -> delivery
      end

      type entry =
        | Declared
        | Captured of Captured_entry.t

      type mode =
        | Exact_lock of Chatml_source.Id.t
        | Compose of
            { selected_previous_lock : Authoring_common.Source.t option
            ; generated_lock : Chatml_source.Id.t
            }

      type t [@@deriving equal]

      val create
        :  root_source:Chatml_source.Id.t
        -> selection:Authoring_context.Context.Selection.t
        -> entry:entry
        -> source_members:Chatml_source.Id.t list
        -> routes:Route.t list
        -> mode:mode
        -> (t, Error.t) result

      val root_source : t -> Chatml_source.Id.t
      val selection : t -> Authoring_context.Context.Selection.t
      val entry : t -> entry
      val source_members : t -> Chatml_source.Id.t list
      val routes : t -> Route.t list
      val mode : t -> mode
    end

    module Document_member : sig
      type t [@@deriving equal]

      val create
        :  source:Chatml_source.Id.t
        -> member:Source.Portable_path.t
        -> (t, Error.t) result

      val source : t -> Chatml_source.Id.t
      val member : t -> Source.Portable_path.t
    end

    module Script : sig
      module Selector : sig
        type t [@@deriving equal]

        (** Exact uploaded document owner/range and expected extracted body.
            No parser Binding or read authority is constructed here. *)
        val create
          :  registration_source:Chatml_source.Id.t
          -> declaration_source:Chatml_source.Id.t
          -> start_byte:int
          -> end_byte:int
          -> script_id:string
          -> body_digest:Chatml_source.Digest.t
          -> body_byte_length:int
          -> (t, Error.t) result

        val registration_source : t -> Chatml_source.Id.t
        val declaration_source : t -> Chatml_source.Id.t
        val start_byte : t -> int
        val end_byte : t -> int
        val script_id : t -> string
        val body_digest : t -> Chatml_source.Digest.t
        val body_byte_length : t -> int
        val to_json : t -> Jsonaf.t
        val of_json : Jsonaf.t -> (t, Error.t) result
      end

      type choice =
        | Source_only
        | Selected_project of Project.t

      type t [@@deriving equal]

      val create : selector:Selector.t -> choice:choice -> (t, Error.t) result
      val selector : t -> Selector.t
      val choice : t -> choice
    end

    module Chatmd_document : sig
      type t [@@deriving equal]

      (** [root_source] and both owner sources of every script selector must be
          present in [document_members]. Exact byte-range admission follows
          when the enclosing manifest supplies their immutable metadata. *)
      val create
        :  root_source:Chatml_source.Id.t
        -> document_members:Document_member.t list
        -> scripts:Script.t list
        -> (t, Error.t) result

      val root_source : t -> Chatml_source.Id.t
      val document_members : t -> Document_member.t list
      val scripts : t -> Script.t list
    end

    type basis =
      | Project of Project.t
      | Chatmd_document of Chatmd_document.t
    [@@deriving equal]

    type t [@@deriving equal, sexp_of]

    (** One canonical immutable inventory. Nested Project subsets can share
        only this single qualified ID/digest/length record. Project root and
        selected exact lock must occur in its subset. Top-level Project cannot
        use Derived_script; nested derived entry must match the enclosing script
        body digest/length and cannot collide with an uploaded member. Repeated
        derived IDs require exact same revision metadata. Decoder performs the
        same validation. Metadata never grants custody or execution.

        Fixed wire ceilings: <=1024 members, <=32MiB/member, <=512MiB total,
        <=4MiB manifest JSON; <=256 document members/scripts and <=4096 total
        nested metadata nodes. One aggregate admission ledger covers the whole
        manifest, not a renewed allowance per script. ChatMD document members
        obey <=1MiB each and <=8MiB jointly. The canonical v2 fingerprint
        includes tag, all basis fields and typed-sorted full member inventory. *)
    val create : basis:basis -> members:Member.t list -> (t, Error.t) result

    val basis : t -> basis
    val members : t -> Member.t list
    val fingerprint : t -> Chatml_source.Digest.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Begin : sig
    (** The optional parent is current-read provenance only. It is not an
        upload prerequisite. Host authorization binds the request to the
        authenticated principal and server; an upload-only caller may set it
        to None. Reusing [idempotency_key] with an identical complete request
        recovers the same upload without a second quota reservation. *)
    type request = private
      { parent_context : Authoring_context.Context.Expected.t option
      ; idempotency_key : Idempotency_key.t
      ; manifest : Manifest.t
      }
    [@@deriving sexp_of]

    type response [@@deriving sexp_of]

    val create_request
      :  ?parent_context:Authoring_context.Context.Expected.t
      -> idempotency_key:Idempotency_key.t
      -> manifest:Manifest.t
      -> unit
      -> request

    (** The host echoes exact request affinity. [expires_at] is host clock
        output, never a client lease extension. [max_chunk_bytes] is positive
        and no larger than the protocol's fixed decoded-chunk ceiling. *)
    val create_response
      :  owner:Owner.t
      -> upload_id:Id.Authoring_upload.t
      -> idempotency_key:Idempotency_key.t
      -> manifest_fingerprint:Chatml_source.Digest.t
      -> parent_context:Authoring_context.Context.Expected.t option
      -> max_chunk_bytes:int
      -> expires_at:Timestamp.t
      -> (response, Error.t) result

    val owner : response -> Owner.t
    val upload_id : response -> Id.Authoring_upload.t
    val idempotency_key : response -> Idempotency_key.t
    val manifest_fingerprint : response -> Chatml_source.Digest.t
    val parent_context : response -> Authoring_context.Context.Expected.t option
    val max_chunk_bytes : response -> int
    val expires_at : response -> Timestamp.t
    val request_to_json : request -> Jsonaf.t
    val request_of_json : Jsonaf.t -> (request, Error.t) result
    val response_to_json : response -> Jsonaf.t
    val response_of_json : Jsonaf.t -> (response, Error.t) result
  end

  module Chunk : sig
    (** One exact member byte offset and bounded binary payload. The wire uses
        base64 and checks encoded size before decoding, decoded size before
        retention, and offset + length without overflow. A repeat of already
        accepted identical bytes is safe; changed or partial-overlap repeats
        conflict in storage. The source ID is never a filesystem path. *)
    type request = private
      { upload_id : Id.Authoring_upload.t
      ; source : Chatml_source.Id.t
      ; byte_offset : int
      ; bytes : string
      }
    [@@deriving sexp_of]

    type response [@@deriving sexp_of]

    val create_request
      :  upload_id:Id.Authoring_upload.t
      -> source:Chatml_source.Id.t
      -> byte_offset:int
      -> bytes:string
      -> (request, Error.t) result

    val create_response
      :  owner:Owner.t
      -> upload_id:Id.Authoring_upload.t
      -> source:Chatml_source.Id.t
      -> accepted_until_byte:int
      -> (response, Error.t) result

    val owner : response -> Owner.t
    val upload_id : response -> Id.Authoring_upload.t
    val source : response -> Chatml_source.Id.t
    val accepted_until_byte : response -> int
    val request_to_json : request -> Jsonaf.t
    val request_of_json : Jsonaf.t -> (request, Error.t) result
    val response_to_json : response -> Jsonaf.t
    val response_of_json : Jsonaf.t -> (response, Error.t) result
  end

  module Rejection : sig
    (** Coarse safe status codes, with no source path, private policy or
        compiler diagnostic body. Detailed authorized diagnostics are separate. *)
    type t =
      | Invalid_closure
      | Unsupported_environment
      | Resource_limit
      | Internal_failure
    [@@deriving compare, equal, sexp_of]

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Receipt : sig
    module Project : sig
      type t [@@deriving equal]

      (** Exact admitted Prepared input identity; not semantic check success or
          an execution grant. The selected lock is the validated Build's lock. *)
      val create
        :  root_source:Chatml_source.Id.t
        -> entry_source:Chatml_source.Id.t
        -> selected_lock:Chatml_source.Id.t
        -> input_fingerprint:Chatml_source.Digest.t
        -> compiler_contract:Chatml_source.Digest.t
        -> environment:string
        -> (t, Error.t) result

      val root_source : t -> Chatml_source.Id.t
      val entry_source : t -> Chatml_source.Id.t
      val selected_lock : t -> Chatml_source.Id.t
      val input_fingerprint : t -> Chatml_source.Digest.t
      val compiler_contract : t -> Chatml_source.Digest.t
      val environment : t -> string
    end

    module Script : sig
      (** Source-only is deliberately graph-free. Selected Project records
          remain separate per script even if source IDs and bytes overlap. *)
      type result =
        | Source_only of
            { selector : Manifest.Script.Selector.t
            ; body_digest : Chatml_source.Digest.t
            }
        | Selected_project of
            { selector : Manifest.Script.Selector.t
            ; body_digest : Chatml_source.Digest.t
            ; project : Project.t
            }
      [@@deriving equal]
    end

    module Chatmd_document : sig
      type t [@@deriving equal]

      val create
        :  root_source:Chatml_source.Id.t
        -> closure_fingerprint:Chatml_source.Digest.t
        -> scripts:Script.result list
        -> (t, Error.t) result

      val root_source : t -> Chatml_source.Id.t
      val closure_fingerprint : t -> Chatml_source.Digest.t
      val scripts : t -> Script.result list
    end

    type basis =
      | Project of Project.t
      | Chatmd_document of Chatmd_document.t
    [@@deriving equal]

    (** Constructing/decoding this DTO does not mint a validated-closure proof.
        Only the proof-gated publisher may expose Published. Shared owner/upload,
        manifest fingerprint and expiry apply to both bases. No document accessor
        invents a Project graph. Script results are bounded, canonical and unique. *)
    type t [@@deriving equal, sexp_of]

    val create
      :  owner:Owner.t
      -> upload_id:Id.Authoring_upload.t
      -> bundle_id:Id.Authoring_bundle.t
      -> manifest_fingerprint:Chatml_source.Digest.t
      -> basis:basis
      -> expires_at:Timestamp.t
      -> (t, Error.t) result

    val owner : t -> Owner.t
    val upload_id : t -> Id.Authoring_upload.t
    val bundle_id : t -> Id.Authoring_bundle.t
    val manifest_fingerprint : t -> Chatml_source.Digest.t
    val basis : t -> basis
    val expires_at : t -> Timestamp.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Status : sig
    type request = private { upload_id : Id.Authoring_upload.t } [@@deriving sexp_of]

    module Progress : sig
      type t [@@deriving equal, sexp_of]

      val create
        :  source:Chatml_source.Id.t
        -> accepted_until_byte:int
        -> (t, Error.t) result

      val source : t -> Chatml_source.Id.t
      val accepted_until_byte : t -> int
    end

    type state =
      | Staging of Progress.t list
      | Validating
      | Published of Receipt.t
      | Rejected of Rejection.t
      | Expired
    [@@deriving sexp_of]

    (** [Validating] covers a sealed claim pending a publisher as well as an
        active durable validation intent. It promises neither automatic
        scheduling nor eventual publication. A same-key commit retry is
        required to resume a sealed claim when publication was unavailable. *)

    (** A status response always echoes the upload ID. Staging progress is
        bounded, ordered by qualified source ID and has no duplicate source.
        Published receipts must echo that same owner and upload ID. Status never renews
        expiry or retries commit/publication. *)
    type t [@@deriving sexp_of]

    val create_request : upload_id:Id.Authoring_upload.t -> request

    val create
      :  owner:Owner.t
      -> upload_id:Id.Authoring_upload.t
      -> state:state
      -> (t, Error.t) result

    val owner : t -> Owner.t
    val upload_id : t -> Id.Authoring_upload.t
    val state : t -> state
    val request_to_json : request -> Jsonaf.t
    val request_of_json : Jsonaf.t -> (request, Error.t) result
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Commit : sig
    (** An incomplete attempt is an error and records no commit key. Once
        complete, the key binds upload, manifest and exact payload digest;
        repeated same-key requests recover the same sealed claim/result.
        A different key conflicts. A successful response may still be pending
        closure validation and does not itself assert publication. *)
    type request = private
      { upload_id : Id.Authoring_upload.t
      ; idempotency_key : Idempotency_key.t
      }
    [@@deriving sexp_of]

    type outcome =
      | Accepted_for_validation
      | Published of Receipt.t
      | Rejected of Rejection.t
    [@@deriving sexp_of]

    (** A Published receipt must echo this response's owner and upload ID. *)
    type response [@@deriving sexp_of]

    val create_request
      :  upload_id:Id.Authoring_upload.t
      -> idempotency_key:Idempotency_key.t
      -> request

    val create_response
      :  owner:Owner.t
      -> upload_id:Id.Authoring_upload.t
      -> idempotency_key:Idempotency_key.t
      -> outcome:outcome
      -> (response, Error.t) result

    val owner : response -> Owner.t
    val upload_id : response -> Id.Authoring_upload.t
    val idempotency_key : response -> Idempotency_key.t
    val outcome : response -> outcome
    val request_to_json : request -> Jsonaf.t
    val request_of_json : Jsonaf.t -> (request, Error.t) result
    val response_to_json : response -> Jsonaf.t
    val response_of_json : Jsonaf.t -> (response, Error.t) result
  end
end
```

## authoring_bundle_basis

[implementation](../../lib/agent_protocol/authoring_bundle_basis.ml) · [interface](../../lib/agent_protocol/authoring_bundle_basis.mli)

```ocaml
module A = Authoring_common
module Context = Authoring_context.Context
module Captured = Chatml_source
module Project = Chatml_project
module Path = Source.Portable_path

module Route : sig
  type t

  val create
    :  declaration:Captured.Id.t
    -> origin:Project.Lock.Catalog.origin
    -> dependencies:Project.Lock.Dependency_selection.t list
    -> (t, Error.t) result

  val declaration : t -> Captured.Id.t
  val origin : t -> Project.Lock.Catalog.origin
  val dependencies : t -> Project.Lock.Dependency_selection.t list
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Project_basis : sig
  module Captured_entry : sig
    type delivery =
      | Uploaded_member
      | Derived_script
    [@@deriving equal, sexp_of]

    type t

    val create : source:A.Source.t -> delivery:delivery -> (t, Error.t) result
    val source : t -> A.Source.t
    val delivery : t -> delivery
    val equal : t -> t -> bool
  end

  type entry =
    | Declared
    | Captured of Captured_entry.t

  type mode =
    | Exact_lock of Captured.Id.t
    | Compose of
        { selected_previous_lock : A.Source.t option
        ; generated_lock : Captured.Id.t
        }

  type t

  val create
    :  root_source:Captured.Id.t
    -> selection:Context.Selection.t
    -> entry:entry
    -> source_members:Captured.Id.t list
    -> routes:Route.t list
    -> mode:mode
    -> (t, Error.t) result

  val root_source : t -> Captured.Id.t
  val selection : t -> Context.Selection.t
  val entry : t -> entry
  val source_members : t -> Captured.Id.t list
  val routes : t -> Route.t list
  val mode : t -> mode
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Document_member : sig
  type t

  val create : source:Captured.Id.t -> member:Path.t -> (t, Error.t) result
  val source : t -> Captured.Id.t
  val member : t -> Path.t
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Script : sig
  module Selector : sig
    type t

    val create
      :  registration_source:Captured.Id.t
      -> declaration_source:Captured.Id.t
      -> start_byte:int
      -> end_byte:int
      -> script_id:string
      -> body_digest:Captured.Digest.t
      -> body_byte_length:int
      -> (t, Error.t) result

    val registration_source : t -> Captured.Id.t
    val declaration_source : t -> Captured.Id.t
    val start_byte : t -> int
    val end_byte : t -> int
    val script_id : t -> string
    val body_digest : t -> Captured.Digest.t
    val body_byte_length : t -> int
    val key_compare : t -> t -> int
    val equal : t -> t -> bool
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  type choice =
    | Source_only
    | Selected_project of Project_basis.t

  type t

  val create : selector:Selector.t -> choice:choice -> (t, Error.t) result
  val selector : t -> Selector.t
  val choice : t -> choice
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Chatmd_document : sig
  type t

  val create
    :  root_source:Captured.Id.t
    -> document_members:Document_member.t list
    -> scripts:Script.t list
    -> (t, Error.t) result

  val root_source : t -> Captured.Id.t
  val document_members : t -> Document_member.t list
  val scripts : t -> Script.t list
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t =
  | Project of Project_basis.t
  | Chatmd_document of Chatmd_document.t

val equal : t -> t -> bool
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** One whole-manifest preflight; [member_sources] is already bounded by the
    enclosing wire count/bytes. Reject missing or conflicting references,
    including dependency targets outside their Project subset or without a
    selected owner route, and conflicting
    derived/uploaded identities, before canonical JSON.
    No source-body or host authority validation happens here. *)
val validate_inventory : t -> member_sources:A.Source.t list -> (unit, Error.t) result
```

## authoring_bundle_basis_common

[implementation](../../lib/agent_protocol/authoring_bundle_basis_common.ml) · [interface](../../lib/agent_protocol/authoring_bundle_basis_common.mli)

```ocaml
(** Private bounded primitives shared by the tagged project/document basis and
    the single-inventory validator. These helpers convey syntax, never custody. *)

module A = Authoring_common
module C = Authoring_codec
module Context = Authoring_context.Context
module Captured = Chatml_source
module Project = Chatml_project
module Path = Source.Portable_path

val ( let* ) : ('a, 'error) result -> ('a -> ('b, 'error) result) -> ('b, 'error) result
val obj : (string * Jsonaf.t) list -> Jsonaf.t
val str : string -> Jsonaf.t
val invalid : string -> ('a, Error.t) result
val bounded_count : max:int -> 'a list -> bool
val fields : Jsonaf.t -> string list -> (Json_codec.fields, Error.t) result

val required
  :  Json_codec.fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a, Error.t) result

val optional
  :  Json_codec.fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a option, Error.t) result

val path_json : Path.t -> Jsonaf.t
val path_of_json : Jsonaf.t -> (Path.t, Error.t) result
val immutable_source : A.Source.t -> (unit, Error.t) result
val origin_equal : Project.Lock.Catalog.origin -> Project.Lock.Catalog.origin -> bool
val origin_to_json : Project.Lock.Catalog.origin -> Jsonaf.t
val origin_of_json : Jsonaf.t -> (Project.Lock.Catalog.origin, Error.t) result
```

## authoring_bundle_basis_document

[implementation](../../lib/agent_protocol/authoring_bundle_basis_document.ml) · [interface](../../lib/agent_protocol/authoring_bundle_basis_document.mli)

```ocaml
(** Private typed basis constructors; canonical syntax is not source custody. *)
module A = Authoring_common

module Context = Authoring_context.Context
module Captured = Chatml_source
module Project = Chatml_project
module Path = Source.Portable_path
module Project_basis = Authoring_bundle_basis_project.Project_basis

module Document_member : sig
  type t

  val create : source:Captured.Id.t -> member:Path.t -> (t, Error.t) result
  val source : t -> Captured.Id.t
  val member : t -> Path.t
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Script : sig
  module Selector : sig
    type t

    val create
      :  registration_source:Captured.Id.t
      -> declaration_source:Captured.Id.t
      -> start_byte:int
      -> end_byte:int
      -> script_id:string
      -> body_digest:Captured.Digest.t
      -> body_byte_length:int
      -> (t, Error.t) result

    val registration_source : t -> Captured.Id.t
    val declaration_source : t -> Captured.Id.t
    val start_byte : t -> int
    val end_byte : t -> int
    val script_id : t -> string
    val body_digest : t -> Captured.Digest.t
    val body_byte_length : t -> int
    val key_compare : t -> t -> int
    val equal : t -> t -> bool
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  type choice =
    | Source_only
    | Selected_project of Project_basis.t

  type t

  val create : selector:Selector.t -> choice:choice -> (t, Error.t) result
  val selector : t -> Selector.t
  val choice : t -> choice
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Chatmd_document : sig
  type t

  val create
    :  root_source:Captured.Id.t
    -> document_members:Document_member.t list
    -> scripts:Script.t list
    -> (t, Error.t) result

  val root_source : t -> Captured.Id.t
  val document_members : t -> Document_member.t list
  val scripts : t -> Script.t list
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## authoring_bundle_basis_project

[implementation](../../lib/agent_protocol/authoring_bundle_basis_project.ml) · [interface](../../lib/agent_protocol/authoring_bundle_basis_project.mli)

```ocaml
(** Private typed basis constructors; canonical syntax is not source custody. *)
module A = Authoring_common

module Context = Authoring_context.Context
module Captured = Chatml_source
module Project = Chatml_project
module Path = Source.Portable_path

module Route : sig
  type t

  val create
    :  declaration:Captured.Id.t
    -> origin:Project.Lock.Catalog.origin
    -> dependencies:Project.Lock.Dependency_selection.t list
    -> (t, Error.t) result

  val declaration : t -> Captured.Id.t
  val origin : t -> Project.Lock.Catalog.origin
  val dependencies : t -> Project.Lock.Dependency_selection.t list
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Project_basis : sig
  module Captured_entry : sig
    type delivery =
      | Uploaded_member
      | Derived_script
    [@@deriving equal, sexp_of]

    type t

    val create : source:A.Source.t -> delivery:delivery -> (t, Error.t) result
    val source : t -> A.Source.t
    val delivery : t -> delivery
    val equal : t -> t -> bool
  end

  type entry =
    | Declared
    | Captured of Captured_entry.t

  type mode =
    | Exact_lock of Captured.Id.t
    | Compose of
        { selected_previous_lock : A.Source.t option
        ; generated_lock : Captured.Id.t
        }

  type t

  val create
    :  root_source:Captured.Id.t
    -> selection:Context.Selection.t
    -> entry:entry
    -> source_members:Captured.Id.t list
    -> routes:Route.t list
    -> mode:mode
    -> (t, Error.t) result

  val root_source : t -> Captured.Id.t
  val selection : t -> Context.Selection.t
  val entry : t -> entry
  val source_members : t -> Captured.Id.t list
  val routes : t -> Route.t list
  val mode : t -> mode
  val equal : t -> t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## authoring_codec

[implementation](../../lib/agent_protocol/authoring_codec.ml) · [interface](../../lib/agent_protocol/authoring_codec.mli)

```ocaml
(** Internal strict, bounded primitives shared by the authoring DTO codecs. *)

(** Largest exact integer shared with common JSON clients. Constructors and
    decoders keep all revision/generation counters within this bound. *)
val maximum_wire_integer : int

(** Conservative escaped-JSON byte, node and depth preflight over an already parsed
    value, before family-specific decoding. The new analysis/assistance family
    uses the smaller of its fixed limit and the negotiated result limit; the
    host checks request/result sizes against its current capability as well.
    This does not replace constructors' pre-allocation count/label budgets. *)
val admit_json : max_bytes:int -> Jsonaf.t -> (unit, Error.t) result

(** Conservative escaped-wire upper bound, with the same node/depth checks as
    [admit_json]. Callers can debit many bounded DTO pieces before forming a
    whole response; punctuation overcount is allowed and fails closed. *)
val encoded_size : max_bytes:int -> Jsonaf.t -> (int, Error.t) result

(** A single conservative budget for DTO pieces. [reserve] accounts for the
    fixed enclosing objects, arrays and punctuation before any large response
    is assembled. [charge_json] counts bytes and nodes across all pieces and
    checks their depth at the position they occupy in the complete JSON tree. *)
module Budget : sig
  type t

  val create : max_bytes:int -> (t, Error.t) result
  val reserve : t -> bytes:int -> nodes:int -> (unit, Error.t) result
  val charge_json : t -> parent_depth:int -> Jsonaf.t -> (unit, Error.t) result
end

val invalid : string -> ('a, Error.t) result
val fields : allowed:string list -> Jsonaf.t -> (Json_codec.fields, Error.t) result
val required : Json_codec.fields -> string -> (Jsonaf.t, Error.t) result

val required_as
  :  Json_codec.fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a, Error.t) result

val optional_as
  :  Json_codec.fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a option, Error.t) result

val string : max_bytes:int -> Jsonaf.t -> (string, Error.t) result
val nonnegative : Jsonaf.t -> (int, Error.t) result
val positive : Jsonaf.t -> (int, Error.t) result
val integer : int -> Jsonaf.t
val boolean : bool -> Jsonaf.t

val list
  :  max_items:int
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> Jsonaf.t
  -> ('a list, Error.t) result

val array : ('a -> Jsonaf.t) -> 'a list -> Jsonaf.t
val optional_field : string -> 'a option -> ('a -> Jsonaf.t) -> (string * Jsonaf.t) list

(** Source IDs encode the arbitrary-byte package namespace as bounded base64;
    the portable relative member remains a UTF-8 JSON string. Constructor and
    decoder validation both require each source-ID component to fit 1,024
    bytes, so an admitted ID can round-trip through this wire codec. *)
val source_id : Jsonaf.t -> (Chatml_source.Id.t, Error.t) result

val validate_source_id : Chatml_source.Id.t -> (unit, Error.t) result
val source_id_json : Chatml_source.Id.t -> Jsonaf.t
val digest : Jsonaf.t -> (Chatml_source.Digest.t, Error.t) result
val digest_json : Chatml_source.Digest.t -> Jsonaf.t
val portable_member : Jsonaf.t -> (string, Error.t) result
val portable_member_string : string -> (string, Error.t) result
val utf8_text : max_bytes:int -> Jsonaf.t -> (string, Error.t) result
val bytes_base64 : max_bytes:int -> Jsonaf.t -> (string, Error.t) result
val bytes_base64_json : string -> Jsonaf.t
```

## authoring_common

[implementation](../../lib/agent_protocol/authoring_common.ml) · [interface](../../lib/agent_protocol/authoring_common.mli)

```ocaml
(** Versioned, transport-neutral authoring DTOs. All identities and source sites
    are comparison coordinates, never read, write, analysis or execution grants.
    The host reauthorizes the authenticated actor on every method, including
    cached reads. Codecs validate bounded wire values before domain admission.
    Every optional field in this family uses absence for [None] and a concrete
    value for [Some]; explicit JSON null is invalid, including response fields.
    Unknown and duplicate object fields are invalid. Integers must be exact
    bounded JSON integers, never floats or exponent notation.
    Method failures use the existing typed protocol error channel:
    [Permission_denied] for unauthorized access, [Lease_stale] for a lost
    context lease, [Conflict] for stale source/context revisions,
    [Invalid_request] with a bounded position-reason tag for invalid editor
    coordinates, [Resource_limit] for work/admission ceilings and [Interrupted]
    for cancellation. These wire codes do not reveal whether a denied source
    exists. Later semantic queries return unavailable facts as typed results
    rather than protocol errors.
    This module has no compiler, Eio, filesystem, runtime or UI dependency. *)

module Features : sig
  (** Initialization advertises [core] only after a host installs the
      source/context handlers. Codecs and {!Command.supported_methods} alone
      do not make any method available. Bundle and later analysis features
      are selected separately only after their handlers are installed. *)
  val core : string

  (** Separately negotiated corroboration of a currently admitted host root. *)
  val root_recovery : string

  (** Separately negotiated immutable upload access. An upload-only principal
      need not select [core] or open a source context. *)
  val bundle : string

  (** Selected separately from source access, and advertised only when the
      corresponding analyze/query or lexical/assistance handlers are installed. *)
  val semantic : string

  val binding_navigation : string
  val authored_type_at : string
  val configured_exports : string

  (** Optional checked member repairs on Analyze responses. Also requires
      the ordinary semantic feature; selection alone grants no source access. *)
  val diagnostic_repairs : string

  (** Lexical scanning and early assistance may be installed independently.
      Neither feature implies a selected Build or semantic analysis. *)
  val lexical : string

  val assistance : string
end

module Encoding : sig
  type t = Chatml_editor_position.Encoding.t =
    | Utf8_bytes
    | Utf16_units
  [@@deriving compare, equal, sexp_of]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Method : sig
  type t =
    | Capabilities
    | Roots
    | Root_recovery
    | Host_list
    | Host_read
    | Context_open
    | Context_refresh
    | Context_close
    | Source_list
    | Source_read
    | Document_version
    | Document_replace
    | Document_close
    | Bundle_begin
    | Bundle_read_begin
    | Bundle_chunk
    | Bundle_commit
    | Bundle_status
    | Analyze
    | Prefix
    | Query
    | Lexical
    | Assistance
  [@@deriving compare, equal, sexp_of]

  (** Closed stable [authoring.*] method names. A method's presence in this
      enumeration or the decoder does not advertise an installed handler. *)
  val to_string : t -> string

  val of_string : string -> (t, Error.t) Result.t
end

module Failure : sig
  (** Bounded authoring-specific reasons in [Protocol_error.data]. The ordinary
      protocol code remains authoritative; malformed or mismatched detail
      decodes as [Other] instead of changing that code's meaning. No path,
      source existence, supplied bytes or private host policy is exposed. *)
  type invalid_position =
    | Invalid_utf8
    | Out_of_bounds
    | Inside_scalar
    | Inside_surrogate
    | Inside_crlf
    | Foreign_source
  [@@deriving compare, equal, sexp_of]

  type reason =
    | Unauthorized
    | Context_lease_stale
    | Stale_context
    | Stale_source
    | Invalid_position of invalid_position
    | Source_unavailable
    | Environment_unavailable
    | Work_limit
    | Cancelled
    | Other
  [@@deriving compare, equal, sexp_of]

  (** [attach] admits only reason/code pairs defined by this protocol family.
      [classify] never string-matches messages. Server code may create an
      ordinary error when no more specific safe detail applies. *)
  val attach : Error.t -> reason -> (Error.t, Error.t) Result.t

  val classify : Error.t -> reason
end

module Limits : sig
  (** Largest exact JSON counter admitted for generations and editor revisions. *)
  val maximum_wire_integer : int

  (** Actual per-host method limits, not claims about OCaml heap or wall time.
      [max_request_bytes] is also bounded by the generic initialize limit.
      Constructors check positivity, representable integer bounds and local
      cross-field consistency. They do not prove a host can honor a limit;
      the handler selects ceilings at initialization and checks each request
      against them and its current principal quota before allocation. *)
  type t = private
    { max_sources : int
    ; max_source_bytes : int
    ; max_context_source_bytes : int
    ; max_request_bytes : int
    ; max_result_bytes : int
    ; max_path_candidates : int
    }
  [@@deriving sexp_of]

  val create
    :  max_sources:int
    -> max_source_bytes:int
    -> max_context_source_bytes:int
    -> max_request_bytes:int
    -> max_result_bytes:int
    -> max_path_candidates:int
    -> (t, Error.t) Result.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Capabilities : sig
  (** Actual installed handler methods, selected position encodings and policy
      bounds. [encodings] is empty for an upload-only principal with no source
      position service; it never advertises an unavailable editor conversion.
      A codec may know a method that is absent here. [authoring.capabilities]
      requires selected [Features.core] or [Features.bundle], according to the
      installed handler and authenticated principal. *)
  type t = private
    { methods : string list
    ; encodings : Encoding.t list
    ; limits : Limits.t
    }
  [@@deriving sexp_of]

  val create
    :  methods:string list
    -> encodings:Encoding.t list
    -> limits:Limits.t
    -> (t, Error.t) Result.t

  (** Unknown future [authoring.*] method names are retained but do not make
      an older client callable; [supports] tests only its typed known methods. *)
  val supports : t -> Method.t -> bool

  val supports_encoding : t -> Encoding.t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Source : sig
  (** Exact captured source revision. Optional [editor_revision] is absent for
      host/bundle base bytes and present as a positive monotonically increasing
      client revision for an open overlay. Wire [null] is invalid: absence and
      a value are the only admitted states. Byte length is nonnegative and
      digest is SHA-256; neither claims that the bytes are currently readable. *)
  type t [@@deriving equal, sexp_of]

  val create
    :  id:Chatml_source.Id.t
    -> digest:Chatml_source.Digest.t
    -> byte_length:int
    -> editor_revision:int option
    -> (t, Error.t) Result.t

  val id : t -> Chatml_source.Id.t
  val digest : t -> Chatml_source.Digest.t
  val byte_length : t -> int
  val editor_revision : t -> int option
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Position : sig
  (** Zero-based coordinates. Construction rejects negatives; applying a
      position to a source additionally validates CRLF, scalar, surrogate and
      EOF boundaries with {!Chatml_editor_position}. *)
  type t = Chatml_editor_position.Position.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Site : sig
  (** Exact source owner plus ordered half-open editor coordinates in one
      explicit encoding. A site is accepted for a query only after the service
      matches its source ID, digest, byte length and editor revision to the
      current context and projects through the captured position index. An
      [Approximate] site denotes declaration-level attribution, never an exact
      embedded byte map; OCH-259 owns that provenance projection. *)
  type precision =
    | Exact
    | Approximate
  [@@deriving compare, equal, sexp_of]

  type t [@@deriving sexp_of]

  val create
    :  source:Source.t
    -> encoding:Encoding.t
    -> start:Position.t
    -> finish:Position.t
    -> precision:precision
    -> (t, Error.t) Result.t

  val source : t -> Source.t
  val encoding : t -> Encoding.t
  val start : t -> Position.t
  val finish : t -> Position.t
  val precision : t -> precision
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end
```

## authoring_context

[implementation](../../lib/agent_protocol/authoring_context.ml) · [interface](../../lib/agent_protocol/authoring_context.mli)

```ocaml
(** Compatibility umbrella for the three cohesive authoring core DTO families. *)
module Context = Authoring_context_core.Context

module Document = Authoring_document.Document
module Source_read = Authoring_source_read.Source_read
```

## authoring_context_core

[implementation](../../lib/agent_protocol/authoring_context_core.ml) · [interface](../../lib/agent_protocol/authoring_context_core.mli)

```ocaml
open Authoring_common

module Context : sig
  module Selection : sig
    type target =
      | Entry of string
      | Library
    [@@deriving equal, sexp_of]

    (** [environment] absent selects the declared default; explicit JSON null
        is rejected. Names are bounded, nonempty, exact bytes. *)
    type t = private
      { target : target
      ; environment : string option
      }
    [@@deriving equal, sexp_of]

    val create : target:target -> environment:string option -> (t, Error.t) Result.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  type origin =
    | Host_project of
        { root : Id.Authoring_root.t
        ; dependency_roots : Id.Authoring_root.t list
        ; project_member : string
        ; selection : Selection.t
        }
    | Uploaded_project of Id.Authoring_bundle.t
    | Host_document of
        { root : Id.Authoring_root.t
        ; source : Source.t
        ; default_environment : string option
        }
    | Supplied_document of
        { source : Source.t
        ; default_environment : string option
        }
  [@@deriving equal, sexp_of]

  module Open_request : sig
    (** [Supplied_document] transports exact bytes by base64 and requires an
        independent document-admission grant. It creates a captured base
        source, not a host file or uploaded project. Other origins have no
        supplied content. No project graph/check success is required for either
        document-only origin. *)
    type t = private
      | Host_project of
          { root : Id.Authoring_root.t
          ; dependency_roots : Id.Authoring_root.t list
          ; project_member : string
          ; selection : Selection.t
          }
      | Uploaded_project of Id.Authoring_bundle.t
      | Host_document of
          { root : Id.Authoring_root.t
          ; member : string
          ; default_environment : string option
          }
      | Supplied_document of
          { member : string
          ; default_environment : string option
          ; contents : string
          }
    [@@deriving sexp_of]

    val create_host_project
      :  root:Id.Authoring_root.t
      -> dependency_roots:Id.Authoring_root.t list
      -> project_member:string
      -> selection:Selection.t
      -> (t, Error.t) Result.t

    val create_uploaded_project : Id.Authoring_bundle.t -> t

    val create_host_document
      :  root:Id.Authoring_root.t
      -> member:string
      -> default_environment:string option
      -> (t, Error.t) Result.t

    val create_supplied_document
      :  member:string
      -> default_environment:string option
      -> contents:string
      -> (t, Error.t) Result.t

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  type static_selection =
    { environment : string
    ; compiler_contract : Chatml_source.Digest.t
    }
  [@@deriving equal, sexp_of]

  (** A document-only static selection is host-admitted from an actual
      immutable catalog/compiler contract, never client-provided signatures.
      Absence still permits lexical and basic declaration syntax help; paths,
      templates and script references require separate source/catalog grants. *)

  type basis =
    | Project of
        { base_graph : Chatml_source.Digest.t
        ; selection : static_selection
        }
    | Document of
        { source : Source.t
        ; selection : static_selection option
        }
  [@@deriving equal, sexp_of]

  (** One connection-scoped context view. The host and nonce are selected by
      the server; [id] alone is not a transferable capability. Generation is
      nonnegative and advances on each edit/close. A document basis can be
      admitted without a successful project build; optional static selection
      exists only after the host authenticates that environment. It is not a
      certified analysis or a synthetic project graph. [origin] records the
      admitted base capture; [basis] reflects the current overlay revision.
      Host-document refresh may replace the base source revision under the same
      authorized root/member locator. A supplied document keeps its original
      base capture until a new context is opened. Generation is bounded by
      {!Authoring_common.Limits.maximum_wire_integer}.
      The host, not this DTO constructor, mints the fingerprint from exact
      custody/selection/source identity. *)
  type t [@@deriving sexp_of]

  val create
    :  id:Id.Authoring_context.t
    -> host:Id.Server.t
    -> origin:origin
    -> generation:int
    -> basis:basis
    -> basis_fingerprint:Chatml_source.Digest.t
    -> editable_sources:Source.t list
    -> (t, Error.t) Result.t

  val id : t -> Id.Authoring_context.t
  val host : t -> Id.Server.t
  val origin : t -> origin
  val generation : t -> int
  val basis : t -> basis
  val basis_fingerprint : t -> Chatml_source.Digest.t
  val editable_sources : t -> Source.t list
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t

  type view = t

  module Expected : sig
    (** CAS input for operations on one current context generation. A stale
        response cannot be applied after another document changes. *)
    type t = private
      { context_id : Id.Authoring_context.t
      ; host : Id.Server.t
      ; generation : int
      ; basis_fingerprint : Chatml_source.Digest.t
      }
    [@@deriving equal, sexp_of]

    val of_view : view -> t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Refresh_request : sig
    type policy =
      | Reject_open_documents
      | Discard_open_documents
    [@@deriving equal, sexp_of]

    type t = private
      { expected : Expected.t
      ; policy : policy
      }
    [@@deriving sexp_of]

    val create : expected:Expected.t -> policy:policy -> t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Close_request : sig
    type t = private { expected : Expected.t } [@@deriving sexp_of]

    val create : expected:Expected.t -> t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Close_result : sig
    (** Closing removes the requested active generation. The receipt identifies that
        same generation. *)
    type t = private
      { id : Id.Authoring_context.t
      ; host : Id.Server.t
      ; generation : int
      }
    [@@deriving sexp_of]

    val create
      :  id:Id.Authoring_context.t
      -> host:Id.Server.t
      -> generation:int
      -> (t, Error.t) Result.t

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end
end
```

## authoring_document

[implementation](../../lib/agent_protocol/authoring_document.ml) · [interface](../../lib/agent_protocol/authoring_document.mli)

```ocaml
open Authoring_common
module Context = Authoring_context_core.Context

module Document : sig
  module Version : sig
    (** Source CAS receipt: exact source revision and whole context generation.
        [overlay_open] distinguishes a base version after a close. The last
        accepted editor revision remains in the CAS even after closing an
        overlay, so a later replacement cannot reuse it. *)
    type t [@@deriving sexp_of]

    val create
      :  context:Context.Expected.t
      -> source:Source.t
      -> last_editor_revision:int option
      -> overlay_open:bool
      -> (t, Error.t) Result.t

    val context : t -> Context.Expected.t
    val source : t -> Source.t
    val last_editor_revision : t -> int option
    val overlay_open : t -> bool
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Version_request : sig
    (** Read current source CAS after any context edit. The server authorizes
        and resolves the source under this context; a caller cannot assert a
        fresh version using a source digest. *)
    type t = private
      { context : Context.Expected.t
      ; source_id : Chatml_source.Id.t
      }
    [@@deriving sexp_of]

    val create
      :  context:Context.Expected.t
      -> source_id:Chatml_source.Id.t
      -> (t, Error.t) Result.t

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Replace_request : sig
    (** Full exact UTF-8 text only. Arbitrary byte content uses bundle chunks;
        this method never repairs invalid UTF-8 or writes a host file. *)
    type t = private
      { expected : Version.t
      ; next_editor_revision : int
      ; contents : string
      }
    [@@deriving sexp_of]

    val create
      :  expected:Version.t
      -> next_editor_revision:int
      -> contents:string
      -> (t, Error.t) Result.t

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Close_request : sig
    type t = private { expected : Version.t } [@@deriving sexp_of]

    val create : expected:Version.t -> t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Result : sig
    type t = private
      { context : Context.t
      ; version : Version.t
      }
    [@@deriving sexp_of]

    val create : context:Context.t -> version:Version.t -> (t, Error.t) Core.Result.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Core.Result.t
  end
end
```

## authoring_guidance

[implementation](../../lib/agent_protocol/authoring_guidance.ml) · [interface](../../lib/agent_protocol/authoring_guidance.mli)

```ocaml
(** Host-owned provenance for guidance, never inferred from message text. Source
    identities are content hashes, not paths, credentials or executable grants. *)
type source =
  | Installed of string
  | Authored of string
[@@deriving equal, sexp]

type purpose =
  | Primer
  | Preload
  | Reference
  | Rediscovery
[@@deriving equal, sexp]

type topic =
  { id : string
  ; document_sha256 : string
  ; source : source
  ; complete : bool
  }
[@@deriving equal, sexp]

type t = private
  { version : int
  ; context_identity : string
  ; policy_fingerprint : string
  ; payload_sha256 : string
  ; purpose : purpose
  ; topics : topic list
  ; fragments : fragment list [@sexp.list]
  ; surface_id : string option [@sexp.option]
  }

and part =
  { index : int
  ; item_sha256 : string
  }

and fragment =
  { topic_id : string
  ; total_parts : int
  ; parts : part list
  }
[@@deriving equal, sexp]

(** [context_identity] binds installed language/runtime, target and effective
    capability identities. [policy_fingerprint] comes from resolved author policy.
    The payload digest binds the complete provider item, including its role.
    Rediscovery pointers must not claim to contain complete topic content. *)
val create
  :  context_identity:string
  -> policy_fingerprint:string
  -> purpose:purpose
  -> topics:topic list
  -> payload:Jsonaf.t
  -> (t, Error.t) result

(** Version-2 reference provenance. Every topic has exactly one coverage record;
    indexes are ordered and unique, and per-page [complete] requires every part.
    At most 1024 topics and 4096 parts are recorded, matching query-receipt bounds.
    Version-1 primer/preload/reference/pointer
    records remain readable and do not acquire fragment metadata. The host must
    derive this evidence from a verified query receipt and the actual provider
    item; model-supplied labels are not an authority to create provenance. *)
val create_reference
  :  context_identity:string
  -> policy_fingerprint:string
  -> topics:topic list
  -> fragments:fragment list
  -> payload:Jsonaf.t
  -> (t, Error.t) result

(** Version-3 references preserve the queried compiler surface. Version-1/2
    records remain readable without inventing a surface for legacy evidence. *)
val create_surface_reference
  :  surface_id:string
  -> context_identity:string
  -> policy_fingerprint:string
  -> topics:topic list
  -> fragments:fragment list
  -> payload:Jsonaf.t
  -> (t, Error.t) result

(** A surface-specific pointer contains no topic content or fragment coverage. *)
val create_surface_rediscovery
  :  surface_id:string
  -> context_identity:string
  -> policy_fingerprint:string
  -> topics:topic list
  -> payload:Jsonaf.t
  -> (t, Error.t) result

val validate : t -> (unit, Error.t) result
val valid_topic : topic -> bool
val topic_to_json : topic -> Jsonaf.t
val topic_of_json : Jsonaf.t -> (topic, Error.t) result
val matches_payload : t -> Jsonaf.t -> bool
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## authoring_reference

[implementation](../../lib/agent_protocol/authoring_reference.ml) · [interface](../../lib/agent_protocol/authoring_reference.mli)

```ocaml
(** Persisted evidence of an exact documentation response, not an execution grant
    or proof of model delivery. Decode only as part of trusted persisted state. *)
type part =
  { index : int
  ; item_sha256 : string
  }
[@@deriving equal, sexp]

type topic =
  { topic : Authoring_guidance.topic
  ; total_parts : int
  ; parts : part list
  }
[@@deriving equal, sexp]

type t = private
  { version : int
  ; query_identity : string
  ; host_identity : string
  ; capability_fingerprint : string
  ; scope : string
  ; surface_id : string
  ; corpus_identity : string
  ; response_sha256 : string
  ; topics : topic list
  }
[@@deriving equal, sexp]

val create
  :  query_identity:string
  -> host_identity:string
  -> capability_fingerprint:string
  -> scope:string
  -> surface_id:string
  -> corpus_identity:string
  -> response_sha256:string
  -> topics:topic list
  -> (t, Error.t) result

(** Version/closed-shape, identity and coverage validation. At most 1024 topics,
    4096 total recorded parts and 1 MiB encoded metadata. Per-topic indexes must
    be strictly increasing and within the declared total. Complete means all
    parts occur in this response, never just that this is the last query page. *)
val validate : t -> (unit, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Digest of the actual response JSON. Neither comparison nor decoding gives a
    caller permission to attach the receipt to an invocation/history entry. *)
val matches_response : t -> Jsonaf.t -> bool

val matches_output : t -> Jsonaf.t -> bool
val scope_for : session_id:Id.Session.t -> generation:int -> string
```

## authoring_source_read

[implementation](../../lib/agent_protocol/authoring_source_read.ml) · [interface](../../lib/agent_protocol/authoring_source_read.mli)

```ocaml
open Authoring_common
module Context = Authoring_context_core.Context

module Source_read : sig
  (** Host-root IDs are connection-local candidates, not path grants. Host
      browse/read observes a granted root afresh; context inventory/read uses
      exact captured effective bytes at a generation, including an open
      overlay. Only explicit context refresh reobserves host bytes for that
      context. Path strings are validated portable members. *)
  module Root : sig
    type t = private
      { id : Id.Authoring_root.t
      ; display_name : string
      }
    [@@deriving sexp_of]

    val create : id:Id.Authoring_root.t -> display_name:string -> (t, Error.t) Result.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Roots_result : sig
    (** Authorized roots available to this connection at the time of read.
        A subsequent open reauthorizes the chosen root. *)
    type t = private { roots : Root.t list } [@@deriving sexp_of]

    val create : roots:Root.t list -> (t, Error.t) Result.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  (** Available only when both [core] and [root_recovery] were selected. The
      fresh connection root is the sole selector. The opaque binding can only
      corroborate continuity; the server never accepts it as authorization. *)
  module Root_recovery : sig
    module Request : sig
      type t = private { root : Id.Authoring_root.t } [@@deriving sexp_of]

      val create : root:Id.Authoring_root.t -> t
      val to_json : t -> Jsonaf.t
      val of_json : Jsonaf.t -> (t, Error.t) Result.t
    end

    module Response : sig
      type t = private
        { root : Id.Authoring_root.t
        ; binding : Chatml_source.Digest.t option
        }
      [@@deriving sexp_of]

      val create : root:Id.Authoring_root.t -> binding:Chatml_source.Digest.t option -> t
      val to_json : t -> Jsonaf.t
      val of_json : Jsonaf.t -> (t, Error.t) Result.t
    end
  end

  module Host_list_request : sig
    type t = private
      { root : Id.Authoring_root.t
      ; directory : string option
      }
    [@@deriving sexp_of]

    val create
      :  root:Id.Authoring_root.t
      -> directory:string option
      -> (t, Error.t) Result.t

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Host_list_result : sig
    (** Complete bounded nonrecursive candidates from one granted root.
        Entries do not prove file type or grant a subsequent read. If native
        enumeration exceeds its cap, the whole request fails Resource_limit. *)
    type t = private
      { root : Id.Authoring_root.t
      ; members : string list
      }
    [@@deriving sexp_of]

    val create : root:Id.Authoring_root.t -> members:string list -> (t, Error.t) Result.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Host_read_request : sig
    type t = private
      { root : Id.Authoring_root.t
      ; member : string
      }
    [@@deriving sexp_of]

    val create : root:Id.Authoring_root.t -> member:string -> (t, Error.t) Result.t
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Host_read_result : sig
    (** New read observation with host-constructed Source ID/digest/length.
        Content is exact base64 bytes and does not mutate any open context. *)
    type t [@@deriving sexp_of]

    val create
      :  root:Id.Authoring_root.t
      -> member:string
      -> source:Source.t
      -> contents:string
      -> (t, Error.t) Result.t

    val root : t -> Id.Authoring_root.t
    val member : t -> string
    val source : t -> Source.t
    val contents : t -> string
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module List_request : sig
    type t = private
      { context : Context.Expected.t
      ; package_namespace : string option
      ; directory : string option
      }
    [@@deriving sexp_of]

    val create
      :  context:Context.Expected.t
      -> package_namespace:string option
      -> directory:string option
      -> (t, Error.t) Result.t

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Read_request : sig
    type t = private
      { context : Context.Expected.t
      ; source_id : Chatml_source.Id.t
      }
    [@@deriving sexp_of]

    val create
      :  context:Context.Expected.t
      -> source_id:Chatml_source.Id.t
      -> (t, Error.t) Result.t

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module List_result : sig
    (** A finite authorized inventory prefix sorted by full Source ID.
        [omitted] is the number of
        further entries in this exact observed manifest; [truncated] iff it
        is positive. A changed context requires a fresh list. *)
    type t [@@deriving sexp_of]

    val create
      :  context:Context.Expected.t
      -> sources:Source.t list
      -> omitted:int
      -> (t, Error.t) Result.t

    val context : t -> Context.Expected.t
    val sources : t -> Source.t list
    val omitted : t -> int
    val truncated : t -> bool
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end

  module Read_result : sig
    type t [@@deriving sexp_of]

    (** Wire contents are base64 of exact source bytes. Source ID/digest/length
        must match decoded bytes before this value is admitted. The context
        echo lets a client reject a response from a superseded generation. *)
    val create
      :  context:Context.Expected.t
      -> source:Source.t
      -> contents:string
      -> (t, Error.t) Result.t

    val context : t -> Context.Expected.t
    val source : t -> Source.t
    val contents : t -> string
    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) Result.t
  end
end
```

## authoring_wire

[implementation](../../lib/agent_protocol/authoring_wire.ml) · [interface](../../lib/agent_protocol/authoring_wire.mli)

```ocaml
(** Closed, portable dispatch for the authoring method family. The sum
    constructors keep each request and result tied to its method-specific DTO;
    accepted syntax alone does not advertise an installed server handler. *)

module Request : sig
  type t =
    | Capabilities
    | Roots
    | Root_recovery of Authoring_context.Source_read.Root_recovery.Request.t
    | Host_list of Authoring_context.Source_read.Host_list_request.t
    | Host_read of Authoring_context.Source_read.Host_read_request.t
    | Context_open of Authoring_context.Context.Open_request.t
    | Context_refresh of Authoring_context.Context.Refresh_request.t
    | Context_close of Authoring_context.Context.Close_request.t
    | Source_list of Authoring_context.Source_read.List_request.t
    | Source_read of Authoring_context.Source_read.Read_request.t
    | Document_version of Authoring_context.Document.Version_request.t
    | Document_replace of Authoring_context.Document.Replace_request.t
    | Document_close of Authoring_context.Document.Close_request.t
    | Bundle_begin of Authoring_bundle.Bundle.Begin.request
    | Bundle_read_begin of Authoring_bundle.Bundle.Begin.request
    | Bundle_chunk of Authoring_bundle.Bundle.Chunk.request
    | Bundle_commit of Authoring_bundle.Bundle.Commit.request
    | Bundle_status of Authoring_bundle.Bundle.Status.request
    | Analyze of Authoring_analysis.Analyze.Request.t
    | Prefix of Authoring_analysis.Prefix.Request.t
    | Query of Authoring_analysis.Query.Request.t
    | Lexical of Authoring_assistance.Lexical.Request.t
    | Assistance of Authoring_assistance.Assistance.Request.t
  [@@deriving sexp_of]

  val method_name : t -> string
  val params : t -> Jsonaf.t
  val of_method_and_params : method_:string -> params:Jsonaf.t -> (t, Error.t) result
  val supported_methods : string list
end

module Response : sig
  type t =
    | Capabilities of Authoring_common.Capabilities.t
    | Roots of Authoring_context.Source_read.Roots_result.t
    | Root_recovery of Authoring_context.Source_read.Root_recovery.Response.t
    | Host_list of Authoring_context.Source_read.Host_list_result.t
    | Host_read of Authoring_context.Source_read.Host_read_result.t
    | Context_open of Authoring_context.Context.t
    | Context_refresh of Authoring_context.Context.t
    | Context_close of Authoring_context.Context.Close_result.t
    | Source_list of Authoring_context.Source_read.List_result.t
    | Source_read of Authoring_context.Source_read.Read_result.t
    | Document_version of Authoring_context.Document.Version.t
    | Document_replace of Authoring_context.Document.Result.t
    | Document_close of Authoring_context.Document.Result.t
    | Bundle_begin of Authoring_bundle.Bundle.Begin.response
    | Bundle_read_begin of Authoring_bundle.Bundle.Begin.response
    | Bundle_chunk of Authoring_bundle.Bundle.Chunk.response
    | Bundle_commit of Authoring_bundle.Bundle.Commit.response
    | Bundle_status of Authoring_bundle.Bundle.Status.t
    | Analyze of Authoring_analysis.Analyze.t
    | Prefix of Authoring_analysis.Prefix.t
    | Query of Authoring_analysis.Query.t
    | Lexical of Authoring_assistance.Lexical.Result.t
    | Assistance of Authoring_assistance.Assistance.Result.t
  [@@deriving sexp_of]

  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_json : method_:string -> Jsonaf.t -> (t, Error.t) result
  val supported_methods : string list
end
```

## blob

[implementation](../../lib/agent_protocol/blob.ml) · [interface](../../lib/agent_protocol/blob.mli)

```ocaml
(** Server-managed blob metadata and typed message input references. *)

type kind =
  | File
  | Image
  | Audio
  | Binary
[@@deriving compare, equal, sexp]

(** A MIME type with two bounded token components, without parameters. *)
val is_media_type : string -> bool

module Metadata : sig
  type t =
    { id : Id.Blob.t
    ; kind : kind
    ; media_type : string
    ; byte_length : int64
    ; digest : string
    ; display_name : string option
    }
  [@@deriving sexp]

  val create
    :  id:Id.Blob.t
    -> kind:kind
    -> media_type:string
    -> byte_length:int64
    -> digest:string
    -> ?display_name:string
    -> unit
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Input : sig
  type source =
    | Stored of Id.Blob.t
    | Inline_base64 of string
  [@@deriving sexp]

  type t =
    { kind : kind
    ; media_type : string
    ; byte_length : int64
    ; digest : string
    ; display_name : string option
    ; source : source
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Bounded transport-neutral reads for server-owned session blobs. This is
    used by duplex transports that cannot use the HTTP streaming route.
    An absent attachment requests retained access under current principal
    visibility and method scopes. A supplied attachment must remain current.
    Encoding omits absence; explicit JSON null is invalid. No execution admission. *)
module Read_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t option
    ; blob_id : Id.Blob.t
    ; offset : int64
    ; max_bytes : int
    }
  [@@deriving sexp]

  val max_chunk_bytes : int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** One base64-encoded blob chunk. [next_offset] is the exact cursor for the
    next request and [eof] is true only after the advertised blob length has
    been reached. *)
module Chunk : sig
  type t =
    { blob : Metadata.t
    ; offset : int64
    ; next_offset : int64
    ; data_base64 : string
    ; eof : bool
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## bounded_history

[implementation](../../lib/agent_protocol/bounded_history.ml) · [interface](../../lib/agent_protocol/bounded_history.mli)

```ocaml
(** Shared serialization accounting and tail admission for subscribed history.
    The budget applies independently to canonical history, effective history
    and deferred entries. A clipped tail preserves contiguous order. *)

val entry_bytes : Public_history.t -> int

val admit_entry
  :  History_budget.t
  -> Public_history.t
  -> (Public_history.t * int, Error.t) result

(** Select a contiguous newest suffix. The input is newest first, the result
    oldest first. The boolean reports whether an older entry was omitted. *)
val take_tail
  :  History_budget.t
  -> 'a list
  -> project:('a -> (Public_history.t, Error.t) result)
  -> (Public_history.t list * bool, Error.t) result

val append
  :  History_budget.t
  -> Public_history.Window.t
  -> Public_history.t list
  -> discard_previous:bool
  -> (Public_history.Window.t, Error.t) result

val validate_entries : History_budget.t -> Public_history.t list -> (unit, Error.t) result
val validate_snapshot : History_budget.t -> Public_snapshot.t -> (unit, Error.t) result

val advance_deferred
  :  History_budget.t
  -> Public_history.t list
  -> Public_durable_event.t
  -> (Public_history.t list, Error.t) result
```

## chatml_identifier

[implementation](../../lib/agent_protocol/chatml_identifier.ml) · [interface](../../lib/agent_protocol/chatml_identifier.mli)

```ocaml
(** Common byte shape for the ChatML lexer's lower- and upper-case identifiers. *)
val has_identifier_spelling : string -> max_bytes:int -> bool

(** A complete field name, excluding reserved keywords, literals and the
    wildcard. Modules can be uppercase; a variant tag is not a member name. *)
val is_member : string -> max_bytes:int -> bool
```

## command

[implementation](../../lib/agent_protocol/command.ml) · [interface](../../lib/agent_protocol/command.mli)

```ocaml
(** Typed method dispatch for transport-neutral protocol requests. *)

type t =
  | Protocol_initialize of Initialize.Request.t
  | Command_receipt of Command_receipt.Request.t
  | Provider_setup of Provider_operator.Setup_request.t
  | Provider_status of Provider_operator.Status_request.t
  | Provider_login_begin of Provider_operator.Login_request.t
  | Provider_login_challenge of Provider_operator.Challenge_request.t
  | Provider_login_cancel of Provider_operator.Cancel_request.t
  | Provider_logout of Provider_operator.Logout_request.t
  | Provider_select of Provider_operator.Select_request.t
  | Provider_configure_environment of Provider_operator.Environment_request.t
  | Provider_observed of Provider_operator.Observed_request.t
  | Protocol_ping of Ping.Request.t
  | Server_info
  | Server_health of Health.Request.t
  | Prompt_list of Prompt.List_request.t
  | Prompt_get of Prompt.Get_request.t
  | Prompt_dependencies_status
  | Prompt_dependencies_update of Prompt_dependency_selection.Update_request.t
  | Workspace_list of Workspace.List_request.t
  | Workspace_get of Workspace.Get_request.t
  | Blob_read of Blob.Read_request.t
  | Session_create of Session.Create_request.t
  | Session_seed of Session_seed.Request.t
  | Session_list of Session.List_request.t
  | Session_search of Search_query.t
  | Session_search_navigate of Search_navigation.Request.t
  | Activity_list of Activity_query.t
  | Session_work of Session_work.Query.t
  | Session_configuration_get of Session_configuration.Get_request.t
  | Session_configuration_options of Session_configuration_options.Request.t
  | Session_configuration_update of Session_configuration.Update_request.t
  | Instructions of (Instruction_control.Request.t[@sexp.opaque])
  | Recovery_enable of (Recovery_query.Enable.t[@sexp.opaque])
  | Recovery_windows of (Recovery_query.List_windows.t[@sexp.opaque])
  | Recovery_history of (Recovery_history_request.t[@sexp.opaque])
  | Recovery_range of (Recovery_text_range.t[@sexp.opaque])
  | Recovery_asset_read of (Recovery_asset_read.t[@sexp.opaque])
  | Recovery_context_facts of (Recovery_context_facts.t[@sexp.opaque])
  | Recovery_status of (Recovery_rollover_control.Inspect.t[@sexp.opaque])
  | Recovery_rollover of (Recovery_rollover_control.Request.t[@sexp.opaque])
  | Recovery_checkpoint_rollover of
      (Recovery_rollover_control.Checkpoint_request.t[@sexp.opaque])
  | Recovery_followup of (Recovery_followup.t[@sexp.opaque])
  | Recovery_note_shared_read of (Recovery_note_shared_read.Request.t[@sexp.opaque])
  | Recovery_note_shares of (Recovery_note_share_control.Request.t[@sexp.opaque])
  | Recovery_owned_notes of (Recovery_note_read.Request.t[@sexp.opaque])
  | Recovery_note_delivery of (Recovery_note_delivery_control.Request.t[@sexp.opaque])
  | Goal_query of (Goal_query.Request.t[@sexp.opaque])
  | Goal_control of (Goal_control.Request.t[@sexp.opaque])
  | Recurrence_query of (Recurrence_query.Request.t[@sexp.opaque])
  | Recurrence_control of (Recurrence_control.Request.t[@sexp.opaque])
  | Session_get of Session.Get_request.t
  | Session_inference_summary of Inference_query.Summary_request.t
  | Session_inference_observations of Inference_query.Request.t
  | Session_attach of Session.Attach_request.t
  | Session_attach_observed of Session_lifecycle.Observed_attach.t
  | Session_detach of Session.Detach_request.t
  | Session_renew_owner of Session.Renew_owner_request.t
  | Session_start of Session.Start_request.t
  | Project_create of Organization_request.Create.t
  | Project_get of Organization_request.Project.Get.t
  | Project_list of Organization_request.List.t
  | Project_update of Organization_request.Project.Update.t
  | Project_delete of Organization_request.Project.Delete.t
  | Collection_create of Organization_request.Create.t
  | Collection_get of Organization_request.Collection.Get.t
  | Collection_list of Organization_request.List.t
  | Collection_update of Organization_request.Collection.Update.t
  | Collection_delete of Organization_request.Collection.Delete.t
  | Session_update_metadata of Session_metadata.Request.t
  | Session_update_organization of Session_organization.Request.t
  | Session_stop of Session.Stop_request.t
  | Session_cancel_operation of Session.Cancel_operation_request.t
  | Session_runs of Run_query.Request.t
  | Session_run of Run_query.Lookup_request.t
  | Session_run_fresh_query of (Fresh_run.Query.t[@sexp.opaque])
  | Session_run_fresh_start of (Fresh_run.Start_request.t[@sexp.opaque])
  | Session_run_start of Run_start.t
  | Session_send_message of Session.Send_message_request.t
  | Session_pending_inputs of Pending_query.Request.t
  | Session_pending_input of Pending_query.Lookup_request.t
  | Session_cancel_pending_input of Pending_control.Cancel_request.t
  | Session_replace_pending_input of Pending_control.Replace_request.t
  | Session_compact of Session.Compact_request.t
  | Session_edit_history of History_edit.Edit_request.t
  | Session_continue_history of History_edit.Continue_request.t
  | Session_delete_history of Session.Delete_history_request.t
  | Session_export of Session.Export_request.t
  | Session_reset of Session.Reset_request.t
  | Session_rebuild of Session.Rebuild_request.t
  | Session_upgrade_prompt of Session.Upgrade_prompt_request.t
  | Session_delete of Session.Delete_request.t
  | Session_retained_delete of Session_lifecycle.Retained_delete.t
  | Session_restore of Session_lifecycle.Request.t
  | Session_resume of Session_lifecycle.Request.t
  | Permission_list of Permission.List_request.t
  | Permission_respond of Permission.Respond_request.t
  | Grant_list of Grant.List_request.t
  | Grant_revoke of Grant.Revoke_request.t
  | Audit_read of Audit.Read_request.t
  | Job_list of Job.List_request.t
  | Job_get of Job.Get_request.t
  | Job_cancel of Job.Cancel_request.t
  | Schedule_list of Schedule.List_request.t
  | Schedule_get of Schedule.Get_request.t
  | Schedule_create of Schedule.Create_request.t
  | Schedule_cancel of Schedule.Cancel_request.t
  | Ingress_submit of Ingress.Submit_request.t
  | Authoring of (Authoring_wire.Request.t[@sexp.opaque])
[@@deriving sexp]

(** The individual attach and page frames on the bounded subscribed path. *)
val requests_bounded_history : t -> bool

(** [method_name t] returns the stable protocol method. *)
val method_name : t -> string

(** [params t] encodes the command parameters. *)
val params : t -> Jsonaf.t

(** [of_method_and_params ~method_ ~params] performs closed typed dispatch. *)
val of_method_and_params : method_:string -> params:Jsonaf.t -> (t, Error.t) result

(** [supported_methods] is the codec inventory: every method accepted by this
    typed decoder. It does not assert that a server has installed or advertised
    a handler for the method. *)
val supported_methods : string list
```

## command_receipt

[implementation](../../lib/agent_protocol/command_receipt.ml) · [interface](../../lib/agent_protocol/command_receipt.mli)

```ocaml
(** Read-only reconciliation of an original bounded request. The authenticated
    principal is implicit. Original params prove mode/authority and digest;
    lookup never admits, retries or replays the command. *)
module Request : sig
  type t =
    { method_name : string
    ; original_params : Jsonaf.t
    }
  [@@deriving sexp]

  (** Shared admission/receipt bounds apply to original parameters; the small
      receipt envelope does not consume their byte or nesting allowance. *)
  val validate_original_params : Jsonaf.t -> (unit, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Narrow result references, never a replay of a full original result.
    Create/attach recovery must use a fresh authorized attachment. *)
type committed =
  | Provider_setup of Provider_operator.Setup_result.t
  | Provider_login of Provider_operator.Flow_ref.t
  | Provider_cancel of Provider_operator.Flow_result.t
  | Provider_logout of Provider_operator.Logout_result.t
  | Provider_selection of Provider_operator.Selection_result.t
  | Provider_configuration of Provider_operator.Configuration_result.t
  | Prompt_dependencies_updated of Prompt_dependency_selection.Update_result.t
  | Created_session of Id.Session.t
  | Attached_session of Id.Session.t
  | Session_mutation of
      { session_id : Id.Session.t
      ; mutation : Mutation_result.t
      }
  | Configuration_updated of
      { session_id : Id.Session.t
      ; revision : int64
      }
  | Edited_history of
      { session_id : Id.Session.t
      ; history_id : History.Id.t
      ; content_revision : History.Content_revision.t
      ; archived_revision : int64
      ; continuation : History_edit.Continuation.t
      ; mutation : Mutation_result.t
      }
  | Continued_history of
      { session_id : Id.Session.t
      ; continuation : History_edit.Continuation.t
      ; mutation : Mutation_result.t
      }
  | Accepted_run of
      { session_id : Id.Session.t
      ; receipt : Run_receipt.t
      }
  | Sent_message of
      { session_id : Id.Session.t
      ; history_id : History.Id.t
      ; operation_id : Id.Operation.t option
      ; mutation : Mutation_result.t
      }
  | Project_mutation of
      { project_id : Id.Project.t
      ; revision : int64
      }
  | Deleted_project of
      { project_id : Id.Project.t
      ; revision : int64
      }
  | Collection_mutation of
      { collection_id : Id.Collection.t
      ; revision : int64
      }
  | Deleted_collection of
      { collection_id : Id.Collection.t
      ; revision : int64
      }
  | Deleted_session of Id.Session.t
  | Permission_response of Id.Permission.t * Mutation_result.t
  | Revoked_grant of Id.Grant.t * Mutation_result.t
  | Cancelled_job of Id.Job.t * Mutation_result.t
  | Schedule_mutation of Id.Schedule.t * Mutation_result.t
[@@deriving sexp]

type t =
  | Missing
  | Unavailable
  | Pending of
      { accepted_sequence : int64 option
      ; expires_at : Timestamp.t option
      }
  | Failed of Error.t
  | Committed of committed
[@@deriving sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## completion

[implementation](../../lib/agent_protocol/completion.ml) · [interface](../../lib/agent_protocol/completion.mli)

```ocaml
(** Terminal background outcomes, separate from initial tool acknowledgements. *)
type t =
  | Succeeded of Jsonaf.t
  | Failed of Invocation.tool_error
  | Cancelled of string
  | Expired
[@@deriving equal, sexp]

type wake =
  | Request_turn
  | Next_turn
  | No_wake
[@@deriving compare, equal, sexp]

val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val wake_to_json : wake -> Jsonaf.t
val wake_of_json : Jsonaf.t -> (wake, Error.t) result
```

## completion_contract

[implementation](../../lib/agent_protocol/completion_contract.ml) · [interface](../../lib/agent_protocol/completion_contract.mli)

```ocaml
open Core

(** Host-captured standalone completion contract. It does not authorize execution
    or delivery: the runtime must rebind the pinned publisher/tool ceiling and
    verify the owning invocation's actual Pending acknowledgement. *)
type t =
  { tool_name : string
  ; tool_fingerprint : string
  ; capability_pins : (string * string) list
  ; completion_schema : Jsonaf.t option
  ; max_output_bytes : int
  ; max_output_depth : int
  }
[@@deriving equal, sexp]

val validate : t -> (unit, Protocol_error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result
```

## completion_projection

[implementation](../../lib/agent_protocol/completion_projection.ml) · [interface](../../lib/agent_protocol/completion_projection.mli)

```ocaml
(** Evidence retained by a host-managed standalone completion adapter. The hashes
    bind the original immutable invocation contract and terminal job storage; a
    rejected projection never replaces the job's business result. This DTO alone
    does not authorize publication. Admission must validate the materialized
    completion against both the stored result and the original contract. *)
type t =
  { job_attempt : int
  ; contract_sha256 : string
  ; result_sha256 : string
  ; rejected : bool
  ; result_reference : Job_result_reference.t option [@sexp.option]
    (** Version2: the accepted original result is retained, and the bounded
        delivery contains its reference. Invalid original results never expose it. *)
  }
[@@deriving equal, sexp]

val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Hash the exact canonical protocol representation, including an artifact's
    owner, outcome and content digest when the result is stored externally. *)
val contract_digest : Completion_contract.t -> string

val result_digest : Stored_completion.t -> string

(** Fixed, bounded public error, without rejected business data. *)
val rejection : Invocation.tool_error
```

## delivery

[implementation](../../lib/agent_protocol/delivery.ml) · [interface](../../lib/agent_protocol/delivery.mli)

```ocaml
(** Durable notification intent. Committing a delivery is only valid in the
    actor transaction that inserts its matching history entry. *)
type source =
  | Moderator
  | Job_adapter
  | External_ingress
[@@deriving compare, equal, sexp]

(** Actual creating moderator source and execution. An absent owner identifies
    a legacy/host-adapter record, never implicit authority for a current script. *)
module Subscription_binding = Delivery_subscription_binding

type ownership =
  { source : Invocation.observer
  ; creator : Job.launch_owner
  ; subscription_binding : Subscription_binding.t option [@sexp.option]
    (** Captured terminal subscription ID/epoch. Historical absence remains None
        and supplies no exact subscription wake authority. New public values use
        an explicit version-6 envelope; versions 1–5 retain their encoding. *)
  }
[@@deriving equal, sexp]

type context =
  { id : Id.Delivery.t
  ; session_id : Id.Session.t
  ; generation : int
  ; invocation_id : Id.Invocation.t option
  ; work : Invocation.work option
  ; correlation : string
  ; source : source
  ; completion : Completion.t
  ; wake : Completion.wake
  ; created_at : Timestamp.t
  ; ownership : ownership option [@sexp.option]
  }
[@@deriving equal, sexp]

type status =
  | Pending
  | Committed of
      { history_id : History_entry.Id.t
      ; at : Timestamp.t
      }
  | Failed of Invocation.tool_error
[@@deriving equal, sexp]

(** A durable request to wake after history insertion. Accepted binds the actual
    foreground operation admitted by the actor; it does not claim model success.
    Discarded retains a bounded explanation for policy/lifecycle rejection. *)
type wake_disposition =
  | Pending_wake
  | Accepted_wake of Id.Operation.t
  | Discarded_wake of string
[@@deriving equal, sexp]

type t = private
  { context : context
  ; attempt : int
  ; status : status
  ; wake_disposition : wake_disposition option [@sexp.option]
    (** Envelope3, or Envelope4 with disclosure pins. Only committed Request_turn deliveries carry
        this receipt. Source ownership is independent of wake tracking.
        Historical absent values do not acquire a new wake. *)
  ; disclosure_pins : (string * string) list option [@sexp.option]
    (** Envelope4: immutable ordered configuration pins for the publisher's exact
        tool ceiling. None is historical/untracked, not authority to use the whole
        current registry. Some [] is an explicitly empty ceiling. *)
  ; completion_projection : Completion_projection.t option [@sexp.option]
    (** Envelope5: immutable original-result evidence for a standalone adapter.
        The host validates the contract and actual job before admission. *)
  }
[@@deriving equal, sexp]

val create
  :  ?disclosure_pins:(string * string) list
  -> ?completion_projection:Completion_projection.t
  -> context
  -> (t, Error.t) result

val validate : t -> (unit, Error.t) result

(** New execution services opt into durable wake tracking with [track_wake:true].
    It creates Pending_wake only for Request_turn, for moderators or approved host
    adapters. The default preserves legacy publication behavior; reading or
    recommitting an existing record never synthesizes a new wake. *)
val commit
  :  ?track_wake:bool
  -> t
  -> history_id:History_entry.Id.t
  -> now:Timestamp.t
  -> (t, Error.t) result

(** Settle once, idempotently for the same disposition. The host must commit
    acceptance with admission of the named operation, using Delivery_wake_changed;
    these pure transitions alone neither authorize nor start a turn. *)
val accept_wake : t -> operation_id:Id.Operation.t -> (t, Error.t) result

val discard_wake : t -> reason:string -> (t, Error.t) result
val fail : t -> Invocation.tool_error -> (t, Error.t) result
val retry : t -> max_attempts:int -> (t, Error.t) result
val validate_transition : previous:t option -> t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Complete current durable record projection. Required-null option fields;
    independent of the public protocol's historical envelope variants. *)
module Storage : sig
  type binding_field =
    | Missing
    | Nullable

  (** Changes only a None binding's wire presence. A real captured binding always
      emits its validated ID/epoch, regardless of the original field presence. *)
  val to_json_with_binding_field : t -> binding_field:binding_field -> Jsonaf.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## delivery_subscription_binding

[implementation](../../lib/agent_protocol/delivery_subscription_binding.ml) · [interface](../../lib/agent_protocol/delivery_subscription_binding.mli)

```ocaml
(** Immutable subscription epoch captured at actual notification admission.
    An ID alone cannot identify a delivered occurrence after rearming. This
    record conveys no permission: the owner also checks delivery source, creator,
    generation and the exact committed history identity. *)
type t = private
  { subscription_id : Id.Subscription.t
  ; epoch : int
  }
[@@deriving equal, sexp]

val create : subscription_id:Id.Subscription.t -> epoch:int -> (t, Error.t) result
val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## developer

[implementation](../../lib/agent_protocol/developer.ml) · [interface](../../lib/agent_protocol/developer.mli)

```ocaml
(** Public transport-neutral Developer DTO family. The physical Host remains
    the only source/Store/execution/approval authority. *)

module Command_id = Developer_command_id
module Receipt = Developer_receipt
module Common = Developer_common
module Approval = Developer_approval
module Wire = Developer_wire
module Features = Developer_common.Features
module Method = Developer_common.Method
module Kind = Developer_common.Kind
module Target = Developer_common.Target
module Route = Developer_common.Route
module Fixture = Developer_common.Fixture
module Execution_limits = Developer_common.Execution_limits
module Limits = Developer_common.Limits
module Capabilities = Developer_common.Capabilities
module Submit = Developer_common.Submit
module Lookup = Developer_common.Lookup
module Owner = Developer_common.Owner
module View = Developer_common.View
```

## developer_agent_artifact

[implementation](../../lib/agent_protocol/developer_agent_artifact.ml) · [interface](../../lib/agent_protocol/developer_agent_artifact.mli)

```ocaml
open! Core

(** Immutable reference to an already selected Agent.run source artifact. Its
    validated revision, manifest digest, and portable root member are data, not
    source, native, actor, provider, or execution authority. The same codec is
    used by Background_request v2 and durable inference-row classification. *)
type t

type artifact = t

val create
  :  revision_id:Id.Prompt_revision.t
  -> manifest_sha256:Chatml_source.Digest.t
  -> root_relative_path:Source.Portable_path.t
  -> t

val revision_id : t -> Id.Prompt_revision.t
val manifest_sha256 : t -> Chatml_source.Digest.t
val root_relative_path : t -> Source.Portable_path.t

(** The existing three-field Background_request v2 representation, with exact
    known keys, duplicate rejection, bounded field count, typed digest and
    portable member. [of_json] inspects this small object only; callers bound
    the surrounding JSON tree before admitting it. *)
val to_json : t -> Jsonaf.t

val of_json : Jsonaf.t -> (t, Protocol_error.t) result

module Issuer_source : sig
  (** Pure v3 issuing-child comparison data. The [artifact] is the issuer's
      selected revision, independent of a Tool's optional target artifact.
      This object is never a source lease, Claim or execution grant. *)
  type nonrec artifact = artifact

  type t

  module Tool_contract : sig
    type t =
      | Standard
      | Developer_model_spawn
    [@@deriving equal, sexp_of]
  end

  val create
    :  artifact:artifact
    -> prompt:Id.Prompt_definition.t
    -> workspace:Id.Workspace_definition.t
    -> tool_contract:Tool_contract.t
    -> source_policy:Chatml_source.Digest.t
    -> runtime_policy:Chatml_source.Digest.t
    -> t

  val artifact : t -> artifact
  val prompt : t -> Id.Prompt_definition.t
  val workspace : t -> Id.Workspace_definition.t
  val tool_contract : t -> Tool_contract.t
  val source_policy : t -> Chatml_source.Digest.t
  val runtime_policy : t -> Chatml_source.Digest.t

  (** Six exact known fields, duplicate rejection and typed validation. The
      enclosing bounded Store payload is already admitted before this decoder;
      the finite contract spelling is mapped by its Chat_response consumer. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Saved_tool_request : sig
  type t

  (** Structural historical classification of an immutable Async_tool job
      payload. Require a strict v2 or v3 envelope, Tool target/name, exactly
      one matching capability pin, and [agent_artifact] decoded above. A v3
      [issuer_source] is a separate fixed-shape comparison field; it does not
      change the target artifact or grant issuer authority. Inspect only
      these fixed-size fields; the Store has already bounded the complete job
      payload and does not reparse its executable input or policy. Valid copied
      JSON may classify historically but cannot enter a Worker, source owner,
      native callback, or inference provider. Host execution still re-decodes
      the whole Background_request with its actual policy and physical proof. *)
  val of_payload : Jsonaf.t -> (t, Protocol_error.t) result

  val artifact : t -> artifact
  val selected_name : t -> string
end
```

## developer_approval

[implementation](../../lib/agent_protocol/developer_approval.ml) · [interface](../../lib/agent_protocol/developer_approval.mli)

```ocaml
(** Process-local approval comparison data. A decoded pending request or ID is
    never a Shell approval, responder grant, Root scope or Worker capability.
    The Host rechecks separate read/respond policy and the physical command or
    claimed Job, source, attempt and origin when using these values. *)

module Owner : sig
  type t =
    | Command of Developer_command_id.t
    | Claimed_job of
        { job_id : Id.Job.t
        ; attempt : int
        }
end

module Execution : sig
  type t =
    | Native_invocation of Id.Invocation.t
    | Claimed_model_job of
        { job_id : Id.Job.t
        ; attempt : int
        }
end

module Pending : sig
  type t

  (** The bounded display is already redacted by the installed owner. No raw
      Shell request or unbounded stdout is represented. An expiration time is
      informational; the real owner clock decides currentness. *)
  val create
    :  limits:Developer_common.Limits.t
    -> id:Id.Permission.t
    -> owner:Owner.t
    -> execution:Execution.t
    -> runtime_id:string
    -> manifest_sha256:string
    -> redacted_display:string
    -> expires_at:Timestamp.t
    -> (t, Error.t) result

  val id : t -> Id.Permission.t
  val owner : t -> Owner.t
  val execution : t -> Execution.t
  val runtime_id : t -> string
  val manifest_sha256 : t -> string
  val redacted_display : t -> string
  val expires_at : t -> Timestamp.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Developer_common.Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Page : sig
  type t

  (** One finite process-local snapshot under the advertised page bound. The
      complete JSON also fits [Limits.approval_page]'s bytes, fields, nodes
      and depth. Overflow returns Resource_limit and no partial page; there is
      no cursor or silent truncation. An installation advertises Approval_list
      only when its finite page policy can represent its configured pending
      set. The Host applies current disclosure policy before construction. *)
  val create : limits:Developer_common.Limits.t -> Pending.t list -> (t, Error.t) result

  val pending : t -> Pending.t list
  val to_json : t -> Jsonaf.t
  val of_json : limits:Developer_common.Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Decision : sig
  type t =
    | Approve_once
    | Deny of string

  (** [Deny] reason is bounded by the installed decision policy. Decoding a
      decision cannot bypass the Host's separate response authorization. *)
  val create_deny : max_reason_bytes:int -> string -> (t, Error.t) result
end

module Response : sig
  type t = private
    { run_id : Id.Developer_run.t
    ; id : Id.Permission.t
    ; decision : Decision.t
    }

  val create
    :  max_reason_bytes:int
    -> run_id:Id.Developer_run.t
    -> id:Id.Permission.t
    -> decision:Decision.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : max_reason_bytes:int -> Jsonaf.t -> (t, Error.t) result
end
```

## developer_codec

[implementation](../../lib/agent_protocol/developer_codec.ml) · [interface](../../lib/agent_protocol/developer_codec.mli)

```ocaml
(** Strict finite JSON primitives for the Developer wire family only. *)

val invalid : string -> ('a, Error.t) result
val limit : string -> ('a, Error.t) result
val validate : limits:Document_schema.Limits.t -> Jsonaf.t -> (unit, Error.t) result
val measure : limits:Document_schema.Limits.t -> Jsonaf.t -> (int, Error.t) result
val fields : allowed:string list -> Jsonaf.t -> (Json_codec.fields, Error.t) result
val required : Json_codec.fields -> string -> (Jsonaf.t, Error.t) result
val optional : Json_codec.fields -> string -> (Jsonaf.t option, Error.t) result
val string : max_bytes:int -> Jsonaf.t -> (string, Error.t) result
val nonnegative : Jsonaf.t -> (int, Error.t) result
val positive : Jsonaf.t -> (int, Error.t) result
val finite_positive_float : Jsonaf.t -> (float, Error.t) result
val boolean : Jsonaf.t -> (bool, Error.t) result

val array
  :  max_items:int
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> Jsonaf.t
  -> ('a list, Error.t) result

val integer_json : int -> Jsonaf.t
val optional_field : string -> 'a option -> ('a -> Jsonaf.t) -> (string * Jsonaf.t) list
val digest : Jsonaf.t -> (Chatml_source.Digest.t, Error.t) result
val digest_json : Chatml_source.Digest.t -> Jsonaf.t
val source_id : Jsonaf.t -> (Chatml_source.Id.t, Error.t) result
val source_id_json : Chatml_source.Id.t -> Jsonaf.t
```

## developer_command_id

[implementation](../../lib/agent_protocol/developer_command_id.ml) · [interface](../../lib/agent_protocol/developer_command_id.mli)

```ocaml
(** Portable comparison identity for an existing persisted Developer command.
    This preserves the Store receipt ID's historical wire format exactly:
    any nonempty string of at most 256 bytes. It is deliberately not a
    prefixed {!Id} value. Decoding an ID never creates or controls a command.

    Agent_store.Developer_command_receipt.Id aliases this type and delegates
    validation here, adapting only its existing Document_schema error channel.
    Persisted bytes and equality remain unchanged. *)

type t [@@deriving compare, equal, sexp_of]

val of_string : string -> (t, Error.t) result
val to_string : t -> string
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## developer_common

[implementation](../../lib/agent_protocol/developer_common.ml) · [interface](../../lib/agent_protocol/developer_common.mli)

```ocaml
(** Versioned, transport-neutral Developer request, view and capability data.
    All source selectors, fingerprints, IDs and owner coordinates are data, not
    a source read, execution, approval or cancellation grant. Every method must
    be reauthorized by the physical Host after decoding and after yields.
    Unknown/duplicate fields and explicit null for absent options reject. *)

module Features : sig
  val run : string
  val approvals : string
  val events : string
end

module Method : sig
  type t =
    | Capabilities
    | Submit
    | Observe
    | Await_terminal
    | Cancel_and_wait
    | Approval_list
    | Approval_respond
    | Approval_cancel
    | Watch
    | Unwatch
  [@@deriving compare, equal, sexp_of]

  val to_string : t -> string
  val of_string : string -> (t, Error.t) result
end

module Kind = Developer_receipt.Kind

module Target : sig
  type t =
    | One_off_v1
    | Tool_v1
    | Developer_tool_v1
    | Moderator_v1
    | Delegated_moderator_v1
  [@@deriving compare, equal, sexp_of]

  (** Closed pure counterpart of the existing compiler Target. The server
      converts only after its actual captured compiler ABI is selected. *)
  val to_string : t -> string

  val of_string : string -> (t, Error.t) result
end

module Route : sig
  type t = private
    | Local_project of
        { root_index : int
        ; dependency_root_indices : int list
        ; project : Source.Portable_path.t
        ; selection : Chatml_project.Selection.request
        }
    | Local_source of
        { root_index : int
        ; member : Source.Portable_path.t
        }
    | Authoring_project of { expected : Authoring.Context.Expected.t }
    | Document_script of
        { expected : Authoring.Context.Expected.t
        ; selector : Authoring.Analysis.Target.selector
        }

  (** Indices and Expected are stable requested selectors. A fresh Host
      operation must borrow the actual configured roots or current Authoring
      connection only after its authoritative historical key miss. *)
  val local_project
    :  limits:Document_schema.Limits.t
    -> root_index:int
    -> dependency_root_indices:int list
    -> project:Source.Portable_path.t
    -> selection:Chatml_project.Selection.request
    -> (t, Error.t) result

  val local_source
    :  limits:Document_schema.Limits.t
    -> root_index:int
    -> member:Source.Portable_path.t
    -> (t, Error.t) result

  val authoring_project
    :  limits:Document_schema.Limits.t
    -> expected:Authoring.Context.Expected.t
    -> (t, Error.t) result

  val document_script
    :  limits:Document_schema.Limits.t
    -> expected:Authoring.Context.Expected.t
    -> selector:Authoring.Analysis.Target.selector
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : limits:Document_schema.Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Fixture : sig
  module Response : sig
    type t =
      | Return of Jsonaf.t
      | Fail of string
  end

  module Step : sig
    type t

    (** Pure finite JSON and scalar validation only. The Host later performs
        the existing selected Tool schema/ChatML conversion checks. *)
    val create
      :  limits:Document_schema.Limits.t
      -> tool_name:string
      -> input_schema:Jsonaf.t
      -> output_schema:Jsonaf.t
      -> expected_input:Jsonaf.t
      -> response:Response.t
      -> (t, Error.t) result

    val tool_name : t -> string
    val input_schema : t -> Jsonaf.t
    val output_schema : t -> Jsonaf.t
    val expected_input : t -> Jsonaf.t
    val response : t -> Response.t
  end

  type t

  (** [max_steps] and [max_bytes] are finite effective host limits; empty
      fixtures are valid. Aggregate admission includes every step and nested
      JSON. Decoding applies the same checks. *)
  val create
    :  limits:Document_schema.Limits.t
    -> max_steps:int
    -> max_bytes:int
    -> steps:Step.t list
    -> (t, Error.t) result

  val steps : t -> Step.t list
  val to_json : t -> Jsonaf.t

  val of_json
    :  limits:Document_schema.Limits.t
    -> max_steps:int
    -> max_bytes:int
    -> Jsonaf.t
    -> (t, Error.t) result
end

module Execution_limits : sig
  type t = private
    { fuel : int
    ; max_tasks : int
    ; wall_seconds : float
    ; max_value_bytes : int
    ; max_array_items : int
    ; max_depth : int
    ; allocation_bytes : int
    ; max_calls : int
    ; max_invocation_depth : int
    }

  (** Pure counterpart of Chatml_execution.valid_limits within the portable
      wire-integer domain; it does not grant execution or widen the Host's
      installed budget. *)
  val create
    :  fuel:int
    -> max_tasks:int
    -> wall_seconds:float
    -> max_value_bytes:int
    -> max_array_items:int
    -> max_depth:int
    -> allocation_bytes:int
    -> max_calls:int
    -> max_invocation_depth:int
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Limits : sig
  type t

  (** Effective installed finite ceilings. [request] and [receipt] include
      complete nested JSON bytes/depth/fields/nodes; output is separately
      bounded by the actual Host and may be lower than [receipt]. [response]
      admits the complete method result/View framing around a receipt or an
      approval page. The installed Host chooses adequate headroom; a result
      exceeding it rejects before serialization, never truncates. *)
  val create
    :  request:Document_schema.Limits.t
    -> receipt:Document_schema.Limits.t
    -> response:Document_schema.Limits.t
    -> approval_page:Document_schema.Limits.t
    -> max_output_bytes:int
    -> max_fixture_steps:int
    -> max_fixture_bytes:int
    -> max_approval_display_bytes:int
    -> max_approval_decision_reason_bytes:int
    -> max_approval_page:int
    -> max_event_bytes:int
    -> (t, Error.t) result

  val request : t -> Document_schema.Limits.t
  val receipt : t -> Document_schema.Limits.t
  val response : t -> Document_schema.Limits.t
  val approval_page : t -> Document_schema.Limits.t
  val max_output_bytes : t -> int
  val max_fixture_steps : t -> int
  val max_fixture_bytes : t -> int
  val max_approval_display_bytes : t -> int
  val max_approval_decision_reason_bytes : t -> int
  val max_approval_page : t -> int
  val max_event_bytes : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Capabilities : sig
  type t

  (** [format_version] is this DTO's supported schema version (currently 1),
      separate from Initialize.selected_version. Methods are the actual
      installed Host handlers for this authenticated connection, never the
      codec inventory. The server must additionally enforce selected Features.
      Construction is pure comparison data and does not install a handler.
      [create] and [of_json] share a fixed 64 KiB bootstrap Document_schema
      bound before reading advertised limits; a peer cannot choose its own
      decode budget. *)
  val max_json_bytes : int

  val create
    :  format_version:int
    -> methods:string list
    -> limits:Limits.t
    -> (t, Error.t) result

  val format_version : t -> int
  val supports : t -> Method.t -> bool
  val limits : t -> Limits.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Submit : sig
  type t

  (** All fields enter the original action/payload fingerprint; source bytes
      and a later capture fingerprint do not. Live requires Prompt and
      Workspace IDs; Check/Fixture require both absent. The Host separately
      validates the exact current source, compiler, schema and policies. *)
  val create
    :  limits:Limits.t
    -> run_id:Id.Developer_run.t
    -> key:Idempotency_key.t
    -> kind:Kind.t
    -> route:Route.t
    -> target:Target.t
    -> prompt:Id.Prompt_definition.t option
    -> workspace:Id.Workspace_definition.t option
    -> entrypoint:string
    -> input:Jsonaf.t
    -> fixtures:Fixture.t option
    -> requested_execution:Execution_limits.t option
    -> requested_max_output_bytes:int option
    -> (t, Error.t) result

  val run_id : t -> Id.Developer_run.t
  val key : t -> Idempotency_key.t
  val kind : t -> Kind.t
  val route : t -> Route.t
  val target : t -> Target.t
  val prompt : t -> Id.Prompt_definition.t option
  val workspace : t -> Id.Workspace_definition.t option
  val entrypoint : t -> string
  val input : t -> Jsonaf.t
  val fixtures : t -> Fixture.t option
  val requested_execution : t -> Execution_limits.t option
  val requested_max_output_bytes : t -> int option
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Lookup : sig
  type t = private
    { run_id : Id.Developer_run.t
    ; key : Idempotency_key.t
    }

  val create : run_id:Id.Developer_run.t -> key:Idempotency_key.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Document_schema.Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Owner : sig
  type t = Execution_owner.developer

  (** Delegates to the existing Execution_owner.developer constructor and
      validator. These comparison coordinates do not prove a live process. *)
  val create
    :  host_id:Id.Server.t
    -> run_id:Id.Developer_run.t
    -> epoch:int
    -> principal_id:Id.Principal.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module View : sig
  type phase =
    | Reserved
    | Waiting_permission
    | Execution_started
    | Terminal of
        { execution_started : bool
        ; receipt : Developer_receipt.t
        }

  type t

  (** A historical row proves its exact request and capture through distinct
      canonical fingerprints, not recoverable raw input/environment bytes.
      [Waiting_permission] is solely the pre-Start phase. A runtime shell
      approval leaves the command [Execution_started]. Kind, phase and
      receipt must agree as in the existing Store Row. *)
  val create
    :  limits:Limits.t
    -> command_id:Developer_command_id.t
    -> owner:Owner.t
    -> key:Idempotency_key.t
    -> kind:Kind.t
    -> phase:phase
    -> request_fingerprint:Chatml_source.Digest.t
    -> capture_fingerprint:Chatml_source.Digest.t
    -> (t, Error.t) result

  val command_id : t -> Developer_command_id.t
  val owner : t -> Owner.t
  val key : t -> Idempotency_key.t
  val kind : t -> Kind.t
  val phase : t -> phase
  val request_fingerprint : t -> Chatml_source.Digest.t
  val capture_fingerprint : t -> Chatml_source.Digest.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end
```

## developer_job

[implementation](../../lib/agent_protocol/developer_job.ml) · [interface](../../lib/agent_protocol/developer_job.mli)

```ocaml
(** Pure developer-owned job record. An ID or this value grants no execution,
    result-read, cancellation, or source authority. The developer actor admits
    it only against the current principal, host, epoch, capture and live launch
    parent, then persists it under the real daemon-owned run root. *)

open! Core

module Launch : sig
  type parent =
    | Run_root
    | Invocation of Id.Invocation.t
  [@@deriving equal, sexp_of]

  type t

  (** [parent_job] names the exact creating attempt, if any. A run-root launch
      need not fabricate a native invocation. The optional attempt and depth
      must be nonnegative. The recorded ancestry alone cannot derive the live
      scheduler depth. These are comparison coordinates; the actor proves the
      live run scope or active invocation and depth separately. *)
  val create
    :  parent:parent
    -> parent_job:(Id.Job.t * int) option
    -> nested_depth:int
    -> (t, Protocol_error.t) result

  val parent : t -> parent
  val parent_job : t -> (Id.Job.t * int) option
  val nested_depth : t -> int
end

module Result_value : sig
  (** Artifact metadata is a selected result descriptor, not read authority.
      The result store binds the final reference to owner/job/attempt, stores
      verified bytes and checks disclosure. No session artifact is reused. *)
  type t =
    | Inline of Completion.t
    | Artifact of
        { outcome : Stored_completion.outcome
        ; blob : Blob.Metadata.t
        }
  [@@deriving sexp_of]
end

module State : sig
  type t =
    { status : Job.status
    ; attempt : int
    ; started_at : Timestamp.t option
    ; next_run_at : Timestamp.t option
    ; completed_at : Timestamp.t option
    ; result : Result_value.t option
    ; retry_failure : Protocol_error.t option
    }
  [@@deriving sexp_of]

  (** Validates nonnegative attempt and retry coordinates. A new queued attempt
      has no prior execution state. A queued retry retains its prior attempt
      count, clears [started_at], sets [next_run_at] and records the previous
      failure in [retry_failure], separate from the terminal [result].
      Running and waiting attempts are positive, started, incomplete and have no
      result; a dependency wait requires an async tool, a deadline no earlier
      than creation and cannot target its own job ID. Success requires a claimed
      attempt, start, completion time and matching result; failure, cancellation
      and interruption may precede claim but require a completion time. A
      cancelled queued retry keeps its positive prior attempt count and absent
      current [started_at]; no next attempt is invented. This is record shape,
      not authority to cancel an unclaimed retry: the Store validates the exact
      observed transition. Inline
      completions and artifact metadata are validated. Wall-clock timestamps
      are not ordered against each other: the host clock may step backward.
      This proves record shape, not authority to make the transition. *)
  val validate
    :  job_id:Id.Job.t
    -> kind:Job.kind
    -> created_at:Timestamp.t
    -> t
    -> (unit, Protocol_error.t) result

  (** The existing canonical state JSON codec, exposed for versioned private
      result-selection records. [of_json] validates field syntax only; the
      owner must still call [with_state] on its authentic job to validate the
      state against kind, creation time and immutable claim identity. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

type t

val create
  :  owner:Execution_owner.developer
  -> capture_fingerprint:Chatml_source.Digest.t
  -> id:Id.Job.t
  -> launch:Launch.t
  -> kind:Job.kind
  -> payload:Jsonaf.t
  -> retry_policy:Job.retry_policy
  -> created_at:Timestamp.t
  -> state:State.t
  -> (t, Protocol_error.t) result

(** Recheck the same immutable identity and lifecycle shape after a proposed
    actor-owned transition. The actor checks previous/current CAS revision,
    attempt, live parent and execution policy; this pure function is no grant. *)
val with_state : t -> State.t -> (t, Protocol_error.t) result

val owner : t -> Execution_owner.developer
val capture_fingerprint : t -> Chatml_source.Digest.t
val id : t -> Id.Job.t
val launch : t -> Launch.t
val kind : t -> Job.kind
val payload : t -> Jsonaf.t
val retry_policy : t -> Job.retry_policy
val created_at : t -> Timestamp.t
val state : t -> State.t

(** Exact immutable claim identity, excluding mutable lifecycle state. The
    comparison includes owner/capture/ID, launch, kind, payload, retry policy
    and creation timestamp. It grants no authority by itself. *)
val same_immutable : t -> t -> bool

(** Version-one developer-only record codec. It preserves the exact immutable
    launch/owner/capture/payload/retry fields and validated state. Neither a
    decoded record nor a result descriptor grants execution or disclosure. *)
val to_json : t -> Jsonaf.t

val of_json : Jsonaf.t -> (t, Protocol_error.t) result
```

## developer_model_call

[implementation](../../lib/agent_protocol/developer_model_call.ml) · [interface](../../lib/agent_protocol/developer_model_call.mli)

```ocaml
(** Versioned, nonsecret intent for an externally admitted developer Model_call.
    The value is pure comparison/storage data: it grants no actor, provider,
    parent, job-claim, result-read or execution authority. *)
open! Core

type t

(** Encode exactly one supported [agent_prompt_v1] request and the complete
    selected Target. [request] preserves its original JSON including unknown
    unique-key fields. Developer admission rejects duplicate keys through the
    shared whole-tree validator, then applies the real shared recipe grammar;
    only syntax-only conversation [Model_spawn_request.decode] retains its
    historic first-duplicate-field lookup behavior. [target] is revalidated
    including nonsecret binding/revision fields and unknown target members.
    [limits] cap the COMPLETE encoded envelope (request, Target and wrapper)
    as one tree, rather than giving each subtree a full independent budget.
    The physical host separately proves that its selected provider issued
    this Target for the original actor. *)
val create
  :  request:Jsonaf.t
  -> target:Inference.Request.Target.t
  -> limits:Document_schema.Limits.t
  -> (t, Protocol_error.t) result

val request : t -> Jsonaf.t
val target : t -> Inference.Request.Target.t

(** Canonical v1 envelope with exactly [schema_version], [recipe], [request]
    and [target] members. The envelope has no secret, native Context, callback
    or Session ID; unknown nested request/Target members remain lossless. *)
val to_json : t -> Jsonaf.t

(** Apply the same aggregate envelope, recipe, full-tree bounds and Target
    validation as [create] to every persisted job on load/recovery. Unsupported
    version, unknown envelope member, duplicate key, malformed recipe or
    invalid Target rejects. *)
val of_json : Jsonaf.t -> limits:Document_schema.Limits.t -> (t, Protocol_error.t) result
```

## developer_receipt

[implementation](../../lib/agent_protocol/developer_receipt.ml) · [interface](../../lib/agent_protocol/developer_receipt.mli)

```ocaml
(** Pure bounded projections of the existing Developer Check, Fixture and Live
    terminal receipts. No Store, runtime, source handle or disclosure grant is
    retained. The server converts an already authorized Store receipt; a
    decoded value alone is never evidence of execution. *)

(** Check that a captured executable source identifier can be represented by a
    Developer diagnostic receipt. This validates protocol namespace/member
    bounds only; it grants no source authority and does not construct a
    diagnostic location. *)
val validate_source_id : Chatml_source.Id.t -> (unit, Error.t) result

module Kind : sig
  type t =
    | Check
    | Fixture_run
    | Live_run
  [@@deriving compare, equal, sexp_of]
end

module Diagnostic : sig
  module Location : sig
    type t = private
      { source : Chatml_source.Id.t
      ; digest : Chatml_source.Digest.t
      ; source_bytes : int
      ; start_byte : int
      ; end_byte : int
      }

    (** Offsets are half-open byte coordinates in this exact source/digest.
        The constructor validates ordering and bounds, not source ownership. *)
    val create
      :  source:Chatml_source.Id.t
      -> digest:Chatml_source.Digest.t
      -> source_bytes:int
      -> start_byte:int
      -> end_byte:int
      -> (t, Error.t) result
  end

  type t = private
    { code : string
    ; message : string
    ; location : Location.t option
    }

  (** Existing 1..256-byte code and at most 16-KiB message bounds. *)
  val create
    :  code:string
    -> message:string
    -> location:Location.t option
    -> (t, Error.t) result
end

module Check : sig
  type t =
    | Ready
    | Rejected of Diagnostic.t
    | Interrupted
    | Cancelled
end

module Fixture : sig
  module Failure : sig
    type t =
      | Compile of Diagnostic.t
      | Fixture_mismatch of
          { expected_step : int
          ; actual_tool : string
          }
      | Fixture_missing of { next_step : int }
      | Unsupported_effect of { operation : string }
      | Runtime of Diagnostic.t
      | Invalid_result of Diagnostic.t
      | Pending_without_owner
      | Admission_revoked
      | Output_limit
  end

  module Log : sig
    type level =
      | Debug
      | Info
      | Warn
      | Error

    type t = private
      { level : level
      ; message : string
      }

    val create : level:level -> message:string -> (t, Error.t) result
  end

  type outcome =
    | Succeeded of Jsonaf.t
    | Tool_failed of Invocation.tool_error
    | Failed of Failure.t

  type completed = private
    { graph_fingerprint : Chatml_source.Digest.t
    ; fixture_digest : Chatml_source.Digest.t
    ; tool_selection_fingerprint : Chatml_source.Digest.t option
    ; matched_steps : int
    ; logs : Log.t list
    ; outcome : outcome
    }

  (** The server supplies the authentic selected-ABI fingerprint for Tool_v1
      and omits it for One_off_v1; this pure value alone cannot prove which
      compiler target ran. Aggregate JSON admission is [create] below. *)
  val completed
    :  graph_fingerprint:Chatml_source.Digest.t
    -> fixture_digest:Chatml_source.Digest.t
    -> tool_selection_fingerprint:Chatml_source.Digest.t option
    -> matched_steps:int
    -> logs:Log.t list
    -> outcome:outcome
    -> (completed, Error.t) result

  type t =
    | Completed of completed
    | Interrupted
    | Cancelled
end

module Live : sig
  type t =
    | Succeeded of Jsonaf.t
    | Failed of Error.t
    | Limited of Error.t
    | Interrupted
    | Cancelled
end

type value =
  | Check of Check.t
  | Fixture of Fixture.t
  | Live of Live.t

type t

(** Validate every scalar and the complete nested JSON under one existing
    Document_schema limit before retaining/encoding. Unknown and duplicate
    fields reject; omitted optional fields and explicit null are distinct.
    No per-log allowance widens the aggregate receipt bound. *)
val create : limits:Document_schema.Limits.t -> value -> (t, Error.t) result

val value : t -> value
val kind : t -> Kind.t
val encoded_bytes : t -> int
val equal : t -> t -> bool
val to_json : t -> Jsonaf.t
val of_json : limits:Document_schema.Limits.t -> Jsonaf.t -> (t, Error.t) result
```

## developer_repl_wire

[implementation](../../lib/agent_protocol/developer_repl_wire.ml) · [interface](../../lib/agent_protocol/developer_repl_wire.mli)

```ocaml
(** Closed, versioned comparison DTOs for one authenticated Developer REPL
    endpoint. No Instance/Epoch/Revision/Task physical owner, source grant or
    effect capability crosses this module. All constructors and decoders apply
    the installed finite policy; the server reauthorizes every decoded call. *)

module Completion_request = Developer_repl_wire_completion.Request
module Completion_page = Developer_repl_wire_completion.Page

module Features : sig
  val repl : string
  val events : string
  val close_observed_epoch : string
end

module Observed_close_rejection : sig
  (** A settled rejection recorded under the guarded Close key. Generic lease
      expiry or an unknown comparison ID does not resolve an uncertain Close. *)
  val epoch_changed : Error.t

  val is_epoch_changed : Error.t -> bool
end

module Limits : sig
  type t = Developer_repl_wire_common.Limits.t

  (** [request], [result], [page] and [response] bound complete JSON trees,
      including IDs and framing. [page] counts a cursor repeated in [items]
      and [next] twice on the wire; the in-process page charge is not a
      transport bound. [max_registry_entries] is a server installation cap,
      admitted against the exact Host Instance/key ledger before any work. *)
  val create
    :  request:Document_schema.Limits.t
    -> result:Document_schema.Limits.t
    -> page:Document_schema.Limits.t
    -> response:Document_schema.Limits.t
    -> max_source_bytes:int
    -> max_reference_bytes:int
    -> max_output_bytes:int
    -> max_page_items:int
    -> max_event_bytes:int
    -> max_registry_entries:int
    -> (t, Error.t) result

  val request : t -> Document_schema.Limits.t
  val result : t -> Document_schema.Limits.t
  val page : t -> Document_schema.Limits.t
  val response : t -> Document_schema.Limits.t
  val max_source_bytes : t -> int
  val max_reference_bytes : t -> int
  val max_output_bytes : t -> int
  val max_page_items : t -> int
  val max_event_bytes : t -> int
  val max_registry_entries : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Wire_id : sig
  module Instance : sig
    type t = Developer_repl_wire_common.Wire_id.Instance.t

    val of_string : string -> (t, Error.t) result
    val to_string : t -> string
    val equal : t -> t -> bool
  end

  module Epoch : sig
    type t = Developer_repl_wire_common.Wire_id.Epoch.t

    val of_string : string -> (t, Error.t) result
    val to_string : t -> string
    val equal : t -> t -> bool
  end

  module Revision : sig
    type t = Developer_repl_wire_common.Wire_id.Revision.t

    val of_string : string -> (t, Error.t) result
    val to_string : t -> string
    val equal : t -> t -> bool
  end
end

module Create : sig
  type t

  (** Route/target/Prompt/Workspace and requested ceilings are canonical
      action identity, not source authority. Only Standard REPL targets are
      valid. Explicit null for an absent option rejects. *)
  val create
    :  limits:Limits.t
    -> run_id:Id.Developer_run.t
    -> key:Idempotency_key.t
    -> route:Developer_common.Route.t
    -> target:Developer_common.Target.t
    -> prompt:Id.Prompt_definition.t
    -> workspace:Id.Workspace_definition.t
    -> requested_execution:Developer_common.Execution_limits.t option
    -> requested_max_output_bytes:int option
    -> (t, Error.t) result

  val run_id : t -> Id.Developer_run.t
  val key : t -> Idempotency_key.t
  val route : t -> Developer_common.Route.t
  val target : t -> Developer_common.Target.t
  val prompt : t -> Id.Prompt_definition.t
  val workspace : t -> Id.Workspace_definition.t
  val requested_execution : t -> Developer_common.Execution_limits.t option
  val requested_max_output_bytes : t -> int option
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Submit : sig
  type t

  val create
    :  limits:Limits.t
    -> instance:Wire_id.Instance.t
    -> epoch:Wire_id.Epoch.t
    -> expected_revision:Wire_id.Revision.t
    -> key:Idempotency_key.t
    -> source:string
    -> (t, Error.t) result

  val instance : t -> Wire_id.Instance.t
  val epoch : t -> Wire_id.Epoch.t
  val expected_revision : t -> Wire_id.Revision.t
  val key : t -> Idempotency_key.t
  val source : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Lookup : sig
  type t

  val create : instance:Wire_id.Instance.t -> key:Idempotency_key.t -> t
  val instance : t -> Wire_id.Instance.t
  val key : t -> Idempotency_key.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Current_epoch : sig
  type t

  val create
    :  instance:Wire_id.Instance.t
    -> epoch:Wire_id.Epoch.t
    -> key:Idempotency_key.t
    -> t

  val instance : t -> Wire_id.Instance.t
  val epoch : t -> Wire_id.Epoch.t
  val key : t -> Idempotency_key.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Type_selector : sig
  (** [Binding_index] selects this statement's declared value bindings, zero-based
      in compiler declaration order, excluding builtins and earlier statements.
      Expressions, types, opens and failed runtime statements have none. *)
  type t =
    | Expression
    | Binding_index of int
  [@@deriving equal, sexp_of]
end

module Inspect : sig
  type t

  val create
    :  limits:Limits.t
    -> current:Current_epoch.t
    -> statement_index:int
    -> selector:Type_selector.t
    -> max_bytes:int
    -> (t, Error.t) result

  val current : t -> Current_epoch.t
  val statement_index : t -> int
  val selector : t -> Type_selector.t
  val max_bytes : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Reference_page_request : sig
  type t

  val create
    :  limits:Limits.t
    -> current:Current_epoch.t
    -> after:string option
    -> limit:int
    -> (t, Error.t) result

  val current : t -> Current_epoch.t
  val after : t -> string option
  val limit : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Task_submit : sig
  type t

  (** [fresh_epoch] is comparison data for a true new-key action. The Host
      checks durable run/key/original history first; an exact old-key retry
      never resolves these possibly stale process-local IDs. *)
  val create
    :  limits:Limits.t
    -> key:Idempotency_key.t
    -> reference:string
    -> requested_execution:Developer_common.Execution_limits.t option
    -> requested_max_output_bytes:int option
    -> fresh_epoch:(Wire_id.Instance.t * Wire_id.Epoch.t) option
    -> (t, Error.t) result

  val key : t -> Idempotency_key.t
  val reference : t -> string
  val requested_execution : t -> Developer_common.Execution_limits.t option
  val requested_max_output_bytes : t -> int option
  val fresh_epoch : t -> (Wire_id.Instance.t * Wire_id.Epoch.t) option
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module View : sig
  type t

  val create
    :  limits:Limits.t
    -> instance:Wire_id.Instance.t
    -> epoch:Wire_id.Epoch.t
    -> revision:Wire_id.Revision.t
    -> run_id:Id.Developer_run.t
    -> capture_fingerprint:Chatml_source.Digest.t
    -> (t, Error.t) result

  val instance : t -> Wire_id.Instance.t
  val epoch : t -> Wire_id.Epoch.t
  val revision : t -> Wire_id.Revision.t
  val run_id : t -> Id.Developer_run.t
  val capture_fingerprint : t -> Chatml_source.Digest.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Submission : sig
  type t

  module Location : sig
    type t

    (** Byte coordinates and exact source revision for one already owned
        diagnostic. This comparison DTO does not authenticate source bytes or
        grant read access. The server projects a genuine Source.Location. *)
    val create
      :  limits:Limits.t
      -> source:Chatml_source.Id.t
      -> digest:Chatml_source.Digest.t
      -> start_byte:int
      -> end_byte:int
      -> (t, Error.t) result

    val source : t -> Chatml_source.Id.t
    val digest : t -> Chatml_source.Digest.t
    val start_byte : t -> int
    val end_byte : t -> int
  end

  module Rendered_type : sig
    type t

    type kind =
      | Type
      | Signature
    [@@deriving equal, sexp_of]

    type truncation =
      | Node_limit
      | Edge_limit
      | Depth_limit
      | Work_limit
      | Byte_limit
    [@@deriving equal, sexp_of]

    type completeness =
      | Complete
      | Truncated of truncation
    [@@deriving equal, sexp_of]

    val create
      :  limits:Limits.t
      -> kind:kind
      -> completeness:completeness
      -> text:string
      -> (t, Error.t) result

    val kind : t -> kind
    val completeness : t -> completeness
    val text : t -> string
  end

  module Diagnostic : sig
    type t

    val create
      :  limits:Limits.t
      -> message:string
      -> location:Location.t option
      -> (t, Error.t) result

    val message : t -> string
    val location : t -> Location.t option
  end

  module Summary : sig
    (** Bounded scalar outcome, preview, diagnostic, rendered type and Task
        retention. No frozen graph, value or physical Task handle. *)
    type t

    type failure_kind =
      | Initializer
      | Runtime
      | Budget
    [@@deriving equal, sexp_of]

    type outcome =
      | Succeeded
      | Failed of failure_kind
    [@@deriving equal, sexp_of]

    type task_retention =
      | Not_a_task
      | Retained
      | Limit_reached
    [@@deriving equal, sexp_of]

    val create
      :  limits:Limits.t
      -> outcome:outcome
      -> value_preview:string option
      -> diagnostic:Diagnostic.t option
      -> expression_type:Rendered_type.t option
      -> binding_count:int
      -> task_retention:task_retention
      -> text_limited:bool
      -> (t, Error.t) result

    val outcome : t -> outcome
    val value_preview : t -> string option
    val diagnostic : t -> Diagnostic.t option
    val expression_type : t -> Rendered_type.t option
    val binding_count : t -> int
    val task_retention : t -> task_retention
    val text_limited : t -> bool
  end

  type need_more_reason =
    | Parser_eof
    | Comment_eof
    | String_eof

  type status =
    | Need_more of need_more_reason * Location.t option
    | Rejected of Diagnostic.t
    | Finished
    | Stopped of Diagnostic.t option

  type details =
    | Available
    | Output_limited

  val create
    :  limits:Limits.t
    -> status:status
    -> details:details
    -> completed_statements:int
    -> statement_count:int
    -> epoch:Wire_id.Epoch.t
    -> revision:Wire_id.Revision.t
    -> summaries:Summary.t list
    -> task_reference_count:int
    -> task_references:string list
    -> (t, Error.t) result

  val epoch : t -> Wire_id.Epoch.t
  val revision : t -> Wire_id.Revision.t
  val status : t -> status
  val details : t -> details
  val completed_statements : t -> int
  val statement_count : t -> int
  val summaries : t -> Summary.t list
  val task_reference_count : t -> int
  val task_references : t -> string list
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Type_inspection : sig
  type t

  val create
    :  limits:Limits.t
    -> revision:Wire_id.Revision.t
    -> binding_name:string option
    -> rendered:Submission.Rendered_type.t
    -> (t, Error.t) result

  val revision : t -> Wire_id.Revision.t
  val binding_name : t -> string option
  val rendered : t -> Submission.Rendered_type.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Reference_page : sig
  (** Encoded [items] and [next] each count toward [Limits.page], including
      the repeated cursor string. A nonempty remaining page must advance. *)
  type t

  val create
    :  limits:Limits.t
    -> items:string list
    -> next:string option
    -> total:int
    -> (t, Error.t) result

  val items : t -> string list
  val next : t -> string option
  val total : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Task_view : sig
  module Diagnostic : sig
    type t

    val create
      :  limits:Limits.t
      -> code:string
      -> message:string
      -> location:Submission.Location.t option
      -> (t, Error.t) result

    val code : t -> string
    val message : t -> string
    val location : t -> Submission.Location.t option
  end

  type outcome =
    | Succeeded of string option
    | Failed of
        { error : Error.t
        ; diagnostic : Diagnostic.t option
        }
    | Limited of
        { error : Error.t
        ; diagnostic : Diagnostic.t option
        }
    | Interrupted
    | Cancelled

  type phase =
    | Reserved
    | Waiting_permission
    | Execution_started
    | Terminal of
        { execution_started : bool
        ; outcome : outcome
        }

  (** This is only an authenticated Repl_task_run projection. The ordinary
      Developer_common.View decoder deliberately excludes Task rows. *)
  type t

  val create
    :  limits:Limits.t
    -> command_id:Developer_command_id.t
    -> owner:Developer_common.Owner.t
    -> key:Idempotency_key.t
    -> phase:phase
    -> request_fingerprint:Chatml_source.Digest.t
    -> capture_fingerprint:Chatml_source.Digest.t
    -> (t, Error.t) result

  val command_id : t -> Developer_command_id.t
  val owner : t -> Developer_common.Owner.t
  val key : t -> Idempotency_key.t
  val phase : t -> phase
  val request_fingerprint : t -> Chatml_source.Digest.t
  val capture_fingerprint : t -> Chatml_source.Digest.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Capabilities : sig
  type t

  val create : methods:string list -> limits:Limits.t -> (t, Error.t) result
  val supports : t -> string -> bool
  val limits : t -> Limits.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Watch_key : sig
  type t =
    | Repl of Lookup.t
    | Task of Developer_common.Lookup.t

  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Request : sig
  type t =
    | Capabilities
    | Create of Create.t
    | Submit of Submit.t
    | Observe of Lookup.t
    | Cancel_submission of Lookup.t
    | Inspect_type of Inspect.t
    | Complete of Completion_request.t
    | Task_references_page of Reference_page_request.t
    | Task_submit of Task_submit.t
    | Task_observe of Developer_common.Lookup.t
    | Task_await_terminal of Developer_common.Lookup.t
    | Task_cancel_and_wait of Developer_common.Lookup.t
    | Reset_and_wait of Current_epoch.t
    | Close_and_wait of Lookup.t
    | Close_observed_epoch_and_wait of Current_epoch.t
    | Watch of Watch_key.t
    | Unwatch of Watch_key.t

  val method_name : t -> string
  val params : t -> Jsonaf.t

  val of_method_and_params
    :  limits:Limits.t
    -> method_:string
    -> params:Jsonaf.t
    -> (t, Error.t) result

  val supported_methods : string list
end

module Response : sig
  type t =
    | Capabilities of Capabilities.t
    | Create of View.t
    | Submit of Submission.t
    | Observe of Submission.t option
    | Cancel_submission of Submission.t
    | Inspect_type of Type_inspection.t
    | Complete of Completion_page.t
    | Task_references_page of Reference_page.t
    | Task_submit of Task_view.t
    | Task_observe of Task_view.t option
    | Task_await_terminal of Task_view.t
    | Task_cancel_and_wait of Task_view.t
    | Reset_and_wait of View.t
    | Close_and_wait
    | Close_observed_epoch_and_wait
    | Watch
    | Unwatch

  val method_name : t -> string
  val to_json : t -> limits:Limits.t -> (Jsonaf.t, Error.t) result

  val of_method_and_json
    :  limits:Limits.t
    -> method_:string
    -> Jsonaf.t
    -> (t, Error.t) result
end

module Change : sig
  type kind =
    | Changed
    | Resync_required
  [@@deriving equal, sexp_of]

  type t

  val create : limits:Limits.t -> key:Watch_key.t -> kind:kind -> (t, Error.t) result
  val key : t -> Watch_key.t
  val kind : t -> kind
  val method_name : string
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end
```

## developer_repl_wire_common

[implementation](../../lib/agent_protocol/developer_repl_wire_common.ml) · [interface](../../lib/agent_protocol/developer_repl_wire_common.mli)

```ocaml
(** Closed, versioned comparison DTOs for one authenticated Developer REPL
    endpoint. No Instance/Epoch/Revision/Task physical owner, source grant or
    effect capability crosses this module. All constructors and decoders apply
    the installed finite policy; the server reauthorizes every decoded call. *)

module Features : sig
  val repl : string
  val events : string
  val close_observed_epoch : string
end

module Limits : sig
  type t

  (** [request], [result], [page] and [response] bound complete JSON trees,
      including IDs and framing. [page] counts a cursor repeated in [items]
      and [next] twice on the wire; the in-process page charge is not a
      transport bound. [max_registry_entries] is a server installation cap,
      admitted against the exact Host Instance/key ledger before any work. *)
  val create
    :  request:Document_schema.Limits.t
    -> result:Document_schema.Limits.t
    -> page:Document_schema.Limits.t
    -> response:Document_schema.Limits.t
    -> max_source_bytes:int
    -> max_reference_bytes:int
    -> max_output_bytes:int
    -> max_page_items:int
    -> max_event_bytes:int
    -> max_registry_entries:int
    -> (t, Error.t) result

  val request : t -> Document_schema.Limits.t
  val result : t -> Document_schema.Limits.t
  val page : t -> Document_schema.Limits.t
  val response : t -> Document_schema.Limits.t
  val max_source_bytes : t -> int
  val max_reference_bytes : t -> int
  val max_output_bytes : t -> int
  val max_page_items : t -> int
  val max_event_bytes : t -> int
  val max_registry_entries : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Wire_id : sig
  module Instance : sig
    type t

    val of_string : string -> (t, Error.t) result
    val to_string : t -> string
    val equal : t -> t -> bool
  end

  module Epoch : sig
    type t

    val of_string : string -> (t, Error.t) result
    val to_string : t -> string
    val equal : t -> t -> bool
  end

  module Revision : sig
    type t

    val of_string : string -> (t, Error.t) result
    val to_string : t -> string
    val equal : t -> t -> bool
  end
end

module Create : sig
  type t

  (** Route/target/Prompt/Workspace and requested ceilings are canonical
      action identity, not source authority. Only Standard REPL targets are
      valid. Explicit null for an absent option rejects. *)
  val create
    :  limits:Limits.t
    -> run_id:Id.Developer_run.t
    -> key:Idempotency_key.t
    -> route:Developer_common.Route.t
    -> target:Developer_common.Target.t
    -> prompt:Id.Prompt_definition.t
    -> workspace:Id.Workspace_definition.t
    -> requested_execution:Developer_common.Execution_limits.t option
    -> requested_max_output_bytes:int option
    -> (t, Error.t) result

  val run_id : t -> Id.Developer_run.t
  val key : t -> Idempotency_key.t
  val route : t -> Developer_common.Route.t
  val target : t -> Developer_common.Target.t
  val prompt : t -> Id.Prompt_definition.t
  val workspace : t -> Id.Workspace_definition.t
  val requested_execution : t -> Developer_common.Execution_limits.t option
  val requested_max_output_bytes : t -> int option
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Submit : sig
  type t

  val create
    :  limits:Limits.t
    -> instance:Wire_id.Instance.t
    -> epoch:Wire_id.Epoch.t
    -> expected_revision:Wire_id.Revision.t
    -> key:Idempotency_key.t
    -> source:string
    -> (t, Error.t) result

  val instance : t -> Wire_id.Instance.t
  val epoch : t -> Wire_id.Epoch.t
  val expected_revision : t -> Wire_id.Revision.t
  val key : t -> Idempotency_key.t
  val source : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Lookup : sig
  type t

  val create : instance:Wire_id.Instance.t -> key:Idempotency_key.t -> t
  val instance : t -> Wire_id.Instance.t
  val key : t -> Idempotency_key.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Current_epoch : sig
  type t

  val create
    :  instance:Wire_id.Instance.t
    -> epoch:Wire_id.Epoch.t
    -> key:Idempotency_key.t
    -> t

  val instance : t -> Wire_id.Instance.t
  val epoch : t -> Wire_id.Epoch.t
  val key : t -> Idempotency_key.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Type_selector : sig
  (** [Binding_index] selects this statement's declared value bindings, zero-based
      in compiler declaration order, excluding builtins and earlier statements.
      Expressions, types, opens and failed runtime statements have none. *)
  type t =
    | Expression
    | Binding_index of int
  [@@deriving equal, sexp_of]
end

module Inspect : sig
  type t

  val create
    :  limits:Limits.t
    -> current:Current_epoch.t
    -> statement_index:int
    -> selector:Type_selector.t
    -> max_bytes:int
    -> (t, Error.t) result

  val current : t -> Current_epoch.t
  val statement_index : t -> int
  val selector : t -> Type_selector.t
  val max_bytes : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Reference_page_request : sig
  type t

  val create
    :  limits:Limits.t
    -> current:Current_epoch.t
    -> after:string option
    -> limit:int
    -> (t, Error.t) result

  val current : t -> Current_epoch.t
  val after : t -> string option
  val limit : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Task_submit : sig
  type t

  (** [fresh_epoch] is comparison data for a true new-key action. The Host
      checks durable run/key/original history first; an exact old-key retry
      never resolves these possibly stale process-local IDs. *)
  val create
    :  limits:Limits.t
    -> key:Idempotency_key.t
    -> reference:string
    -> requested_execution:Developer_common.Execution_limits.t option
    -> requested_max_output_bytes:int option
    -> fresh_epoch:(Wire_id.Instance.t * Wire_id.Epoch.t) option
    -> (t, Error.t) result

  val key : t -> Idempotency_key.t
  val reference : t -> string
  val requested_execution : t -> Developer_common.Execution_limits.t option
  val requested_max_output_bytes : t -> int option
  val fresh_epoch : t -> (Wire_id.Instance.t * Wire_id.Epoch.t) option
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

(** Shared strict field decoding for the private REPL codecs. *)
val get
  :  Json_codec.fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a, Error.t) result

val optional
  :  Json_codec.fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a option, Error.t) result

val supported_method_names : string list
```

## developer_repl_wire_completion

[implementation](../../lib/agent_protocol/developer_repl_wire_completion.ml) · [interface](../../lib/agent_protocol/developer_repl_wire_completion.mli)

```ocaml
module Limits = Developer_repl_wire_common.Limits
module Wire_id = Developer_repl_wire_common.Wire_id

module Request : sig
  type t

  (** Read only, against one exact live revision. Path components are module
      identifiers (at most 16); prefix may be empty. Each identifier/prefix is
      ASCII and at most 128 bytes. At most 16 names may be requested. *)
  val create
    :  limits:Limits.t
    -> instance:Wire_id.Instance.t
    -> epoch:Wire_id.Epoch.t
    -> expected_revision:Wire_id.Revision.t
    -> path:string list
    -> prefix:string
    -> limit:int
    -> (t, Error.t) result

  val instance : t -> Wire_id.Instance.t
  val epoch : t -> Wire_id.Epoch.t
  val expected_revision : t -> Wire_id.Revision.t
  val path : t -> string list
  val prefix : t -> string
  val limit : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Page : sig
  type status =
    | Complete
    | Limited
    | Unavailable
  [@@deriving equal, sexp_of]

  type t

  (** Names are sorted, unique, valid ASCII identifiers. They are authoritative
      current-scope names, not draft typechecking results. [Unavailable] means
      an unselected configured module has no committed static member snapshot;
      it must have no names. No completion request initializes or checks it. *)
  val create
    :  limits:Limits.t
    -> revision:Wire_id.Revision.t
    -> names:string list
    -> status:status
    -> (t, Error.t) result

  val revision : t -> Wire_id.Revision.t
  val names : t -> string list
  val status : t -> status
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end
```

## developer_repl_wire_result

[implementation](../../lib/agent_protocol/developer_repl_wire_result.ml) · [interface](../../lib/agent_protocol/developer_repl_wire_result.mli)

```ocaml
(** Bounded REPL presentation and reference-page codecs. Shares the private request limits and IDs; no runtime resources or effect authority. *)

module Limits = Developer_repl_wire_common.Limits
module Wire_id = Developer_repl_wire_common.Wire_id

module View : sig
  type t

  val create
    :  limits:Limits.t
    -> instance:Wire_id.Instance.t
    -> epoch:Wire_id.Epoch.t
    -> revision:Wire_id.Revision.t
    -> run_id:Id.Developer_run.t
    -> capture_fingerprint:Chatml_source.Digest.t
    -> (t, Error.t) result

  val instance : t -> Wire_id.Instance.t
  val epoch : t -> Wire_id.Epoch.t
  val revision : t -> Wire_id.Revision.t
  val run_id : t -> Id.Developer_run.t
  val capture_fingerprint : t -> Chatml_source.Digest.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Submission : sig
  type t

  module Location : sig
    type t

    (** Byte coordinates and exact source revision for one already owned
        diagnostic. This comparison DTO does not authenticate source bytes or
        grant read access. The server projects a genuine Source.Location. *)
    val create
      :  limits:Limits.t
      -> source:Chatml_source.Id.t
      -> digest:Chatml_source.Digest.t
      -> start_byte:int
      -> end_byte:int
      -> (t, Error.t) result

    val source : t -> Chatml_source.Id.t
    val digest : t -> Chatml_source.Digest.t
    val start_byte : t -> int
    val end_byte : t -> int
    val to_json : t -> Jsonaf.t
    val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
  end

  module Rendered_type : sig
    type t

    type kind =
      | Type
      | Signature
    [@@deriving equal, sexp_of]

    type truncation =
      | Node_limit
      | Edge_limit
      | Depth_limit
      | Work_limit
      | Byte_limit
    [@@deriving equal, sexp_of]

    type completeness =
      | Complete
      | Truncated of truncation
    [@@deriving equal, sexp_of]

    val create
      :  limits:Limits.t
      -> kind:kind
      -> completeness:completeness
      -> text:string
      -> (t, Error.t) result

    val kind : t -> kind
    val completeness : t -> completeness
    val text : t -> string
  end

  module Diagnostic : sig
    type t

    val create
      :  limits:Limits.t
      -> message:string
      -> location:Location.t option
      -> (t, Error.t) result

    val message : t -> string
    val location : t -> Location.t option
  end

  module Summary : sig
    (** Bounded scalar outcome, preview, diagnostic, rendered type and Task
        retention. No frozen graph, value or physical Task handle. *)
    type t

    type failure_kind =
      | Initializer
      | Runtime
      | Budget
    [@@deriving equal, sexp_of]

    type outcome =
      | Succeeded
      | Failed of failure_kind
    [@@deriving equal, sexp_of]

    type task_retention =
      | Not_a_task
      | Retained
      | Limit_reached
    [@@deriving equal, sexp_of]

    val create
      :  limits:Limits.t
      -> outcome:outcome
      -> value_preview:string option
      -> diagnostic:Diagnostic.t option
      -> expression_type:Rendered_type.t option
      -> binding_count:int
      -> task_retention:task_retention
      -> text_limited:bool
      -> (t, Error.t) result

    val outcome : t -> outcome
    val value_preview : t -> string option
    val diagnostic : t -> Diagnostic.t option
    val expression_type : t -> Rendered_type.t option
    val binding_count : t -> int
    val task_retention : t -> task_retention
    val text_limited : t -> bool
  end

  type need_more_reason =
    | Parser_eof
    | Comment_eof
    | String_eof

  type status =
    | Need_more of need_more_reason * Location.t option
    | Rejected of Diagnostic.t
    | Finished
    | Stopped of Diagnostic.t option

  type details =
    | Available
    | Output_limited

  val create
    :  limits:Limits.t
    -> status:status
    -> details:details
    -> completed_statements:int
    -> statement_count:int
    -> epoch:Wire_id.Epoch.t
    -> revision:Wire_id.Revision.t
    -> summaries:Summary.t list
    -> task_reference_count:int
    -> task_references:string list
    -> (t, Error.t) result

  val epoch : t -> Wire_id.Epoch.t
  val revision : t -> Wire_id.Revision.t
  val status : t -> status
  val details : t -> details
  val completed_statements : t -> int
  val statement_count : t -> int
  val summaries : t -> Summary.t list
  val task_reference_count : t -> int
  val task_references : t -> string list
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Type_inspection : sig
  type t

  val create
    :  limits:Limits.t
    -> revision:Wire_id.Revision.t
    -> binding_name:string option
    -> rendered:Submission.Rendered_type.t
    -> (t, Error.t) result

  val revision : t -> Wire_id.Revision.t
  val binding_name : t -> string option
  val rendered : t -> Submission.Rendered_type.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Reference_page : sig
  (** Encoded [items] and [next] each count toward [Limits.page], including
      the repeated cursor string. A nonempty remaining page must advance. *)
  type t

  val create
    :  limits:Limits.t
    -> items:string list
    -> next:string option
    -> total:int
    -> (t, Error.t) result

  val items : t -> string list
  val next : t -> string option
  val total : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end
```

## developer_repl_wire_task

[implementation](../../lib/agent_protocol/developer_repl_wire_task.ml) · [interface](../../lib/agent_protocol/developer_repl_wire_task.mli)

```ocaml
(** Durable REPL Task receipt codec, sharing source locations with submission presentation. This projection grants no execution authority. *)

module Limits = Developer_repl_wire_common.Limits
module Submission = Developer_repl_wire_result.Submission

module Task_view : sig
  module Diagnostic : sig
    type t

    val create
      :  limits:Limits.t
      -> code:string
      -> message:string
      -> location:Submission.Location.t option
      -> (t, Error.t) result

    val code : t -> string
    val message : t -> string
    val location : t -> Submission.Location.t option
  end

  type outcome =
    | Succeeded of string option
    | Failed of
        { error : Error.t
        ; diagnostic : Diagnostic.t option
        }
    | Limited of
        { error : Error.t
        ; diagnostic : Diagnostic.t option
        }
    | Interrupted
    | Cancelled

  type phase =
    | Reserved
    | Waiting_permission
    | Execution_started
    | Terminal of
        { execution_started : bool
        ; outcome : outcome
        }

  (** This is only an authenticated Repl_task_run projection. The ordinary
      Developer_common.View decoder deliberately excludes Task rows. *)
  type t

  val create
    :  limits:Limits.t
    -> command_id:Developer_command_id.t
    -> owner:Developer_common.Owner.t
    -> key:Idempotency_key.t
    -> phase:phase
    -> request_fingerprint:Chatml_source.Digest.t
    -> capture_fingerprint:Chatml_source.Digest.t
    -> (t, Error.t) result

  val command_id : t -> Developer_command_id.t
  val owner : t -> Developer_common.Owner.t
  val key : t -> Idempotency_key.t
  val phase : t -> phase
  val request_fingerprint : t -> Chatml_source.Digest.t
  val capture_fingerprint : t -> Chatml_source.Digest.t
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end
```

## developer_trace_wire

[implementation](../../lib/agent_protocol/developer_trace_wire.ml) · [interface](../../lib/agent_protocol/developer_trace_wire.mli)

```ocaml
(** Closed, versioned, read-only Developer trace pages. A locator, execution ID
    or cursor is comparison data, never source-read, execution or disclosure
    authority. The installed Host authenticates every page independently. No
    source contents, prompts, values, arguments or output enter this wire. *)

module Features : sig
  val trace : string
end

module Limits : sig
  type t

  (** [request] includes the locator and cursor; [page] includes the repeated
      Header, all selected events, metadata and next cursor; [response]
      includes method framing around the whole page. Each Document_schema
      limit covers exact compact JSON bytes (including escaping), depth,
      total fields and nodes. Startup also accounts for the JSON-RPC request
      and success/error envelope around these method values against the
      negotiated Initialize capacity, including the bounded request ID.
      [max_cursor_bytes] bounds the complete encoded
      cursor object, not merely its opaque fields. All bounds are finite and
      positive. Daemon installation compares them with Initialize and the
      actual Host retention owner before advertising the method. *)
  val create
    :  request:Document_schema.Limits.t
    -> page:Document_schema.Limits.t
    -> response:Document_schema.Limits.t
    -> max_page_items:int
    -> max_cursor_bytes:int
    -> (t, Error.t) result

  val request : t -> Document_schema.Limits.t
  val page : t -> Document_schema.Limits.t
  val response : t -> Document_schema.Limits.t
  val max_page_items : t -> int
  val max_cursor_bytes : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Locator : sig
  type t =
    | Command of Developer_common.Lookup.t
    | Repl_statement of
        { instance : Developer_repl_wire.Wire_id.Instance.t
        ; epoch : Developer_repl_wire.Wire_id.Epoch.t
        ; key : Idempotency_key.t
        }
    | Repl_task of Developer_common.Lookup.t

  (** The REPL statement's epoch is historical comparison data. It is resolved
      through the installed bounded registry to the exact physical token, not
      interpreted as a current editor lease. Command and Task share durable
      run/key syntax but remain different disclosure families. *)
  val to_json : t -> Jsonaf.t

  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
  val equal : t -> t -> bool
end

module Cursor : sig
  type t

  (** A page cursor binds the complete locator, host-minted Execution_id,
      exact admitted Header submission/selection fingerprints, schema version
      and last emitted sequence. One retained Entry exists per authenticated
      association; this identity is the comparison generation, with no
      redundant ordinal. A fabricated or foreign cursor fails only after the
      Host reauthorizes and obtains the exact current snapshot. Cursors cannot
      restore an evicted recording or authorize old source access. The
      positive Int64 sequence is encoded as a decimal string, avoiding
      JSON-number precision loss. *)
  val create
    :  limits:Limits.t
    -> locator:Locator.t
    -> execution_id:string
    -> submission_fingerprint:Chatml_source.Digest.t
    -> selection_fingerprint:Chatml_source.Digest.t
    -> after_sequence:int64
    -> (t, Error.t) result

  val locator : t -> Locator.t
  val execution_id : t -> string
  val submission_fingerprint : t -> Chatml_source.Digest.t
  val selection_fingerprint : t -> Chatml_source.Digest.t
  val after_sequence : t -> int64
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Page_request : sig
  type t

  (** [limit] is positive and at most installed max_page_items. Absent cursor
      starts at the first retained event. The request locator is repeated in
      and must match any cursor, before the Host later checks physical owner
      and current source-read policy. Explicit null is not absence. *)
  val create
    :  limits:Limits.t
    -> locator:Locator.t
    -> after:Cursor.t option
    -> limit:int
    -> (t, Error.t) result

  val locator : t -> Locator.t
  val after : t -> Cursor.t option
  val limit : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : limits:Limits.t -> Jsonaf.t -> (t, Error.t) result
end

module Location : sig
  type t

  (** Native captured source identity and digest plus the original half-open
      byte span and canonical byte-based line/column coordinates. Construction
      checks shape and portable source-ID syntax; only the Host's already
      authorized native location establishes captured-source membership. An
      absent genuine authored map stays absent; no current document lookup or
      guessed coordinates are performed here. The package namespace is opaque
      bytes and uses the existing lossless portable base64 source-ID encoding;
      the validated relative member remains UTF-8. *)
  val create
    :  source:Chatml_source.Id.t
    -> digest:Chatml_source.Digest.t
    -> start_byte:int
    -> end_byte:int
    -> start_line:int
    -> start_column:int
    -> end_line:int
    -> end_column:int
    -> (t, Error.t) result

  val source : t -> Chatml_source.Id.t
  val digest : t -> Chatml_source.Digest.t
  val start_byte : t -> int
  val end_byte : t -> int
  val start_line : t -> int
  val start_column : t -> int
  val end_line : t -> int
  val end_column : t -> int
end

module Header : sig
  module Source_ref : sig
    type t

    val create
      :  id:Chatml_source.Id.t
      -> digest:Chatml_source.Digest.t
      -> byte_length:int
      -> (t, Error.t) result

    val id : t -> Chatml_source.Id.t
    val digest : t -> Chatml_source.Digest.t
    val byte_length : t -> int
  end

  type admission =
    | Submitted_capture
    | Prepared_graph
  [@@deriving equal, sexp_of]

  type t

  (** Exact immutable native Header fields only. Submitted_capture requires
      all graph/contract/environment fingerprints absent; Prepared_graph
      requires all three present. Source IDs use lossless namespace encoding,
      and duplicate/colliding inventory entries reject on construction and
      decode rather than changing source identity. *)
  val create
    :  execution_id:string
    -> admission:admission
    -> submission_fingerprint:Chatml_source.Digest.t
    -> selection_fingerprint:Chatml_source.Digest.t
    -> graph_fingerprint:Chatml_source.Digest.t option
    -> contract_fingerprint:Chatml_source.Digest.t option
    -> environment_fingerprint:Chatml_source.Digest.t option
    -> sources:Source_ref.t list
    -> (t, Error.t) result

  val execution_id : t -> string
  val admission : t -> admission
  val submission_fingerprint : t -> Chatml_source.Digest.t
  val selection_fingerprint : t -> Chatml_source.Digest.t
  val graph_fingerprint : t -> Chatml_source.Digest.t option
  val contract_fingerprint : t -> Chatml_source.Digest.t option
  val environment_fingerprint : t -> Chatml_source.Digest.t option
  val sources : t -> Source_ref.t list
end

module Event : sig
  type phase =
    | Preparation
    | Compilation
    | Dependency_initialization
    | Entry_initialization
    | Evaluation
    | Task
    | Host_wait
  [@@deriving equal, sexp_of]

  type operation =
    | Tool_call
    | Tool_spawn
    | Job_start
    | Model_call
    | Model_spawn
    | Process_run
    | Schedule
    | Job_read
    | Local_transaction
    | Other
  [@@deriving equal, sexp_of]

  type failure =
    | Parse
    | Typecheck
    | Link
    | Runtime
    | Host_operation
    | Permission
    | Resource_limit
    | Other
  [@@deriving equal, sexp_of]

  type kind =
    | Phase_started of phase
    | Phase_finished of phase
    | Statement_entered
    | Call_entered
    | Effect_attempted of operation
    | Effect_host_returned of operation
    | Effect_host_failed of operation
    | Host_wait_entered
    | Host_wait_resumed
    | Job_admitted
    | Job_terminal
    | Recovered_failure of failure
    | Unrecovered_failure of failure
  [@@deriving equal, sexp_of]

  type t

  (** Sequence is monotone in the original recorder and encoded as a decimal
      string; site filtering does not
      renumber events or remove kind/correlation. Correlation is a validated
      host-generated opaque token, never source-defined text. *)
  val create
    :  sequence:int64
    -> kind:kind
    -> site:Location.t option
    -> correlation:string option
    -> (t, Error.t) result

  val sequence : t -> int64
  val kind : t -> kind
  val site : t -> Location.t option
  val correlation : t -> string option
end

module Terminal : sig
  type disposition =
    | Succeeded
    | Failed of Event.failure
    | Cancelled
    | Denied
    | Interrupted
  [@@deriving equal, sexp_of]

  type t

  val create : receipt_version:int -> disposition:disposition -> (t, Error.t) result
  val receipt_version : t -> int
  val disposition : t -> disposition
end

module Page : sig
  type drop =
    { at_least : int64
    ; overflowed : bool
    }

  type state =
    | Incomplete
    | Complete of Terminal.t

  type t

  (** One immutable authorized snapshot. [events] retain original recorder
      sequence/order. [last_sequence] and drop/omitted-site metadata describe
      the entire snapshot at this read, not only this page. [resume] binds
      the final emitted event, or repeats [after] when the current page is
      empty. A client may pass [resume] on a later poll of an Incomplete trace
      even when [next=None], without replaying the retained prefix; an empty
      first page has no resume and is polled from its initial request.
      [next] is present only when this SAME snapshot has more retained events,
      and equals [resume]. A later read may observe a longer prefix or terminal
      but never rewinds within an Entry. No cursor points to an unreturned
      item. An item that cannot fit the complete encoded response yields a
      bounded Resource_limit error rather than an empty repeating page.

      Constructor AND decoder reject nonpositive/nonconsecutive event
      sequences, sequences above [last_sequence], an event at/before [after],
      or an [after] sequence above [last_sequence] even for an empty page,
      inconsistent locator/Header/cursor identity, a resume not at the final
      returned event (or not exactly [after] for an empty page), a [next] that
      differs from resume, is missing while more retained events remain, or
      accompanies an exhausted prefix, negative omitted-site
      counts and nonpositive drop counts. Header admission and location shape
      invariants are likewise rechecked on decoding. Event sites may be
      authentic older REPL closure sources outside this submission Header's
      source inventory; the Host's historical provenance check authorizes
      them before projection, and the wire validates their location shape. *)
  val create
    :  limits:Limits.t
    -> locator:Locator.t
    -> after:Cursor.t option
    -> header:Header.t
    -> events:Event.t list
    -> last_sequence:int64
    -> omitted_after_prefix:drop option
    -> last_retained_site_context:Location.t option
    -> omitted_site_count:int
    -> state:state
    -> resume:Cursor.t option
    -> next:Cursor.t option
    -> (t, Error.t) result

  val locator : t -> Locator.t
  val after : t -> Cursor.t option
  val header : t -> Header.t
  val events : t -> Event.t list
  val last_sequence : t -> int64
  val omitted_after_prefix : t -> drop option
  val last_retained_site_context : t -> Location.t option
  val omitted_site_count : t -> int
  val state : t -> state
  val resume : t -> Cursor.t option
  val next : t -> Cursor.t option
end

module Availability : sig
  type t =
    | Unavailable
    | Expired
    | Retained of Page.t
end

module Capabilities : sig
  type t

  (** Fixed bootstrap bound before reading peer-advertised Limits. The methods
      list is the actually installed trace family, not codec inventory. *)
  val max_json_bytes : int

  val create : methods:string list -> limits:Limits.t -> (t, Error.t) result
  val methods : t -> string list
  val limits : t -> Limits.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Request : sig
  type t =
    | Capabilities
    | Page of Page_request.t

  val method_name : t -> string
  val params : t -> Jsonaf.t

  val of_method_and_params
    :  limits:Limits.t
    -> method_:string
    -> params:Jsonaf.t
    -> (t, Error.t) result

  val supported_methods : string list
end

module Response : sig
  type t =
    | Capabilities of Capabilities.t
    | Page of Availability.t

  val method_name : t -> string

  (** Validate complete compact encoded method result, including repeated
      Header/cursor and outer framing, against installed page/response limits
      before serialization. Decode validates the same shape, bounds and
      version; unknown fields/constructors and explicit null for absent
      options reject. *)
  val to_json : t -> limits:Limits.t -> (Jsonaf.t, Error.t) result

  val of_method_and_json
    :  limits:Limits.t
    -> method_:string
    -> Jsonaf.t
    -> (t, Error.t) result
end
```

## developer_wire

[implementation](../../lib/agent_protocol/developer_wire.ml) · [interface](../../lib/agent_protocol/developer_wire.mli)

```ocaml
(** Exact method/result affinity for the portable Developer family. This is
    codec inventory, not evidence that a Host installed or selected a handler.
    A client additionally checks Initialize features, actual Capabilities and
    response method identity; an authenticated server reauthorizes every call.
    No source/effect/approval capability crosses this wire. *)

module Request : sig
  type t =
    | Capabilities
    | Submit of Developer_common.Submit.t
    | Observe of Developer_common.Lookup.t
    | Await_terminal of Developer_common.Lookup.t
    | Cancel_and_wait of Developer_common.Lookup.t
    | Approval_list of Id.Developer_run.t
    | Approval_respond of Developer_approval.Response.t
    | Approval_cancel of Id.Developer_run.t * Id.Permission.t
    | Watch of Developer_common.Lookup.t
    | Unwatch of Developer_common.Lookup.t

  val method_name : t -> string
  val params : t -> Jsonaf.t

  val of_method_and_params
    :  limits:Developer_common.Limits.t
    -> method_:string
    -> params:Jsonaf.t
    -> (t, Error.t) result

  val supported_methods : string list
end

module Response : sig
  type t =
    | Capabilities of Developer_common.Capabilities.t
    | Submit of Developer_common.View.t
    | Observe of Developer_common.View.t option
    | Await_terminal of Developer_common.View.t
    | Cancel_and_wait of Developer_common.View.t
    | Approval_list of Developer_approval.Page.t
    | Approval_respond
    | Approval_cancel
    | Watch
    | Unwatch

  (** Distinct constructors retain exact affinity even where several methods
      return the same View shape or an empty acknowledgement. *)
  val method_name : t -> string

  (** Encode only after validating the complete method result, including
      Observe framing, against the advertised aggregate response bound. *)
  val to_json : t -> limits:Developer_common.Limits.t -> (Jsonaf.t, Error.t) result

  val of_method_and_json
    :  limits:Developer_common.Limits.t
    -> method_:string
    -> Jsonaf.t
    -> (t, Error.t) result

  val supported_methods : string list
end

module Change : sig
  (** Pure bounded process-local invalidation notification. This codec
      installs no publisher, watch, durable cursor or live stdout/progress
      stream. After a hint or a missed connection, Observe of the exact key
      remains authoritative; Approval_list is a separate optional refresh
      under its own negotiated feature and current read policy. *)
  type kind =
    | Command_changed
    | Approval_changed
    | Resync_required
    (** A bounded watcher overflow or lost generation. The client must
        Observe its subscribed key; independently authorized clients may also
        refresh Approval_list. This hint neither asserts an approval exists
        nor requires approval scope to refresh a command view. It is not a
        durable replay cursor or an event payload. *)

  type t = private
    { run_id : Id.Developer_run.t
    ; key : Idempotency_key.t
    ; kind : kind
    }

  val method_name : string

  val create
    :  limits:Developer_common.Limits.t
    -> run_id:Id.Developer_run.t
    -> key:Idempotency_key.t
    -> kind:kind
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : limits:Developer_common.Limits.t -> Jsonaf.t -> (t, Error.t) result
end
```

## envelope

[implementation](../../lib/agent_protocol/envelope.ml) · [interface](../../lib/agent_protocol/envelope.mli)

```ocaml
(** Ochat JSON-RPC-style transport envelopes. *)

module Request_id : sig
  type t [@@deriving compare, sexp]

  (** [of_json json] accepts a string or number request identifier. *)
  val of_json : Jsonaf.t -> (t, Error.t) result

  (** [to_json t] returns the exact JSON identifier represented by [t]. *)
  val to_json : t -> Jsonaf.t
end

type request =
  { id : Request_id.t
  ; method_ : string
  ; params : Jsonaf.t
  }
[@@deriving sexp]

type notification =
  { method_ : string
  ; params : Jsonaf.t
  }
[@@deriving sexp]

type response =
  { id : Request_id.t
  ; outcome : (Jsonaf.t, Error.t) result
  }
[@@deriving sexp]

type t =
  | Request of request
  | Notification of notification
  | Response of response
[@@deriving sexp]

(** [request ~id ~method_ ?params ()] creates a request envelope. *)
val request : id:Request_id.t -> method_:string -> ?params:Jsonaf.t -> unit -> t

(** [notification ~method_ ?params ()] creates a notification envelope. *)
val notification : method_:string -> ?params:Jsonaf.t -> unit -> t

(** [success ~id result] creates a successful response envelope. *)
val success : id:Request_id.t -> Jsonaf.t -> t

(** [failure ~id error] creates a failed response envelope. *)
val failure : id:Request_id.t -> Error.t -> t

(** [to_json t] encodes [t] as an Ochat JSON-RPC envelope. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes one Ochat JSON-RPC envelope. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## error

[implementation](../../lib/agent_protocol/error.ml) · [interface](../../lib/agent_protocol/error.mli)

```ocaml
include module type of Protocol_error
```

## event

[implementation](../../lib/agent_protocol/event.ml) · [interface](../../lib/agent_protocol/event.mli)

```ocaml
(** Durable session events and recoverable operation-scoped live events. *)

module Durable : sig
  type kind =
    | Session_created
    | Session_state_changed
    | Session_updated
    | Attachment_owner_changed
    | History_message_deferred
    | History_appended
    | History_replaced
    | Moderator_overlay_changed
    | Moderator_notification
    | Permission_requested
    | Permission_resolved
    | Grant_created
    | Grant_revoked
    | Operation_started
    | Operation_completed
    | Operation_failed
    | Operation_cancelled
    | Operation_interrupted
    | Job_state_changed
    | Schedule_created
    | Schedule_state_changed
    | Schedule_cancelled
    | Prompt_upgraded
    | Workspace_state_changed
    | Session_error
  [@@deriving compare, equal, sexp]

  type visibility =
    | Full
    | Redacted
    | Hidden
  [@@deriving compare, equal, sexp]

  module Payload : sig
    type lifecycle_change =
      { desired_state : Session.desired_state
      ; observed_state : Session.observed_state
      }
    [@@deriving sexp]

    type prompt_upgrade =
      { prompt_id : Id.Prompt_definition.t
      ; previous_revision : Id.Prompt_revision.t
      ; current_revision : Id.Prompt_revision.t
      }
    [@@deriving sexp]

    type t =
      | Session_created of Session.t
      | Session_state_changed of lifecycle_change
      | Session_updated of Session.t
      | Attachment_owner_changed of Session.Attachment.t option
      | History_message_deferred of History.entry
      | History_appended of History.entry list
      | History_replaced of History.Window.t
      | Moderator_overlay_changed of Jsonaf.t
      | Moderator_notification of Jsonaf.t
      | Permission_requested of Permission.t
      | Permission_resolved of Permission.t
      | Grant_created of Grant.t
      | Grant_revoked of Grant.t
      | Operation_started of Operation.t
      | Operation_completed of Operation.t
      | Operation_failed of Operation.t
      | Operation_cancelled of Operation.t
      | Operation_interrupted of Operation.t
      | Job_state_changed of Job.t
      | Schedule_created of Schedule.t
      | Schedule_state_changed of Schedule.t
      | Schedule_cancelled of Schedule.t
      | Prompt_upgraded of prompt_upgrade
      | Workspace_state_changed of Workspace.t
      | Session_error of Error.t
    [@@deriving sexp]

    val kind : t -> kind
    val to_json : t -> Jsonaf.t
    val of_json : kind:kind -> Jsonaf.t -> (t, Error.t) result
  end

  type t =
    { session_id : Id.Session.t
    ; sequence : int64
    ; revision : int64
    ; timestamp : Timestamp.t
    ; kind : kind
    ; visibility : visibility
    ; payload : Jsonaf.t
    }
  [@@deriving sexp]

  (** [to_json t] encodes the parameters of a [session.event] notification. *)
  val to_json : t -> Jsonaf.t

  (** Counts-only selection state on a visible [Session_updated]. Admission checks
      session identity and exact revision/sequence anchors. No source authority is
      conveyed. An absent extra preserves a client's prior summary; null is invalid. *)
  val with_instruction_status : t -> Instruction_status.t -> (t, Error.t) result

  val instruction_status : t -> (Instruction_status.t option, Error.t) result

  (** Optional complete status projection on [Session_updated]. Older clients
      ignore this field; an empty list explicitly clears previously held state. *)
  val with_extension_status : t -> Extension_status.t list -> t

  val extension_status : t -> (Extension_status.t list option, Error.t) result

  (** [with_replacement_snapshot event snapshot] adds complete replacement state
      to a [Session_updated] event and binds its session revision/sequence to the
      event. Other event kinds are unchanged. Filter the snapshot for the reader
      before publishing it. Older payloads omit this additive field. *)
  val with_replacement_snapshot : t -> Snapshot.t -> t

  (** [replacement_snapshot event] decodes optional replacement state and rejects
      mismatched session/revision/sequence anchors. *)
  val replacement_snapshot : t -> (Snapshot.t option, Error.t) result

  (** [of_json json] decodes a durable event projection. *)
  val of_json : Jsonaf.t -> (t, Error.t) result

  (** [of_payload ... payload] constructs a full durable wire event with a
      kind derived from the closed payload variant. *)
  val of_payload
    :  session_id:Id.Session.t
    -> sequence:int64
    -> revision:int64
    -> timestamp:Timestamp.t
    -> Payload.t
    -> t

  (** [to_notification t] wraps the event in a JSON-RPC notification. *)
  val to_notification : t -> Envelope.t
end

module Recoverable : sig
  type payload =
    | Transcript of Transcript.Stream.t
    | Tool_activity of Activity.Tool.event
  [@@deriving sexp_of]

  type t = private
    { session_id : Id.Session.t
    ; operation_id : Id.Operation.t
    ; operation_sequence : int64
    ; anchor_sequence : int64
    ; timestamp : Timestamp.t
    ; invocation_id : Id.Invocation.t option
    ; parent_invocation_id : Id.Invocation.t option
    ; payload : payload
    ; original_json : Jsonaf.t option
      (** Immutable admitted received envelope, retaining unknown fields for exact
          duplicate detection. Native events have [None]. *)
    }
  [@@deriving sexp_of]

  (** Positive operation sequence, nonnegative durable anchor; complete encoded
      envelope is bounded to 16 MiB. Invocation IDs are actual host IDs only. *)
  val create
    :  session_id:Id.Session.t
    -> operation_id:Id.Operation.t
    -> operation_sequence:int64
    -> anchor_sequence:int64
    -> timestamp:Timestamp.t
    -> invocation_id:Id.Invocation.t option
    -> parent_invocation_id:Id.Invocation.t option
    -> payload
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
  val to_notification : t -> Envelope.t
end
```

## execution_owner

[implementation](../../lib/agent_protocol/execution_owner.ml) · [interface](../../lib/agent_protocol/execution_owner.mli)

```ocaml
(** Pure ownership coordinates for host-executed invocations. No constructor in
    this module authenticates a principal, admits a run, or grants an effect. *)

type conversation = private
  { session_id : Id.Session.t
  ; generation : int
  }
[@@deriving compare, equal, sexp_of]

type developer = private
  { host_id : Id.Server.t
  ; run_id : Id.Developer_run.t
  ; epoch : int
  ; principal_id : Id.Principal.t
  }
[@@deriving compare, equal, sexp_of]

type t =
  | Conversation of conversation
  | Developer of developer
[@@deriving compare, equal, sexp_of]

(** Revalidate every typed ID and nonnegative revision coordinate at an
    admission boundary. S-expression display is intentionally one-way. *)
val validate : t -> (unit, Error.t) result

val conversation : session_id:Id.Session.t -> generation:int -> (t, Error.t) result

(** The host issues these coordinates only after run/capture admission. The
    developer actor must still compare them with its current authenticated owner,
    epoch, source capture, and durable host ID at every effectful boundary.
    A host ID does not prove a live process lease. *)
val developer
  :  host_id:Id.Server.t
  -> run_id:Id.Developer_run.t
  -> epoch:int
  -> principal_id:Id.Principal.t
  -> (t, Error.t) result
```

## extension_capabilities

[implementation](../../lib/agent_protocol/extension_capabilities.ml) · [interface](../../lib/agent_protocol/extension_capabilities.mli)

```ocaml
(** Versioned host qualification, separate from record-codec support. Presence of
    this metadata does not enable any model-visible tool or authorize effects. *)

type host =
  | Daemon
  | Embedded_durable
  | Embedded_transient
  | Direct
[@@deriving compare, equal, sexp]

type journal_flush =
  | Synced
  | Buffered
  | Memory
[@@deriving compare, equal, sexp]

type t = private
  { host : host
  ; journal_flush : journal_flush
  ; available_features : string list
  }
[@@deriving sexp]

val known_features : string list

val create
  :  host:host
  -> journal_flush:journal_flush
  -> available_features:string list
  -> (t, Error.t) result

(** Filter only the extension namespace; preserve unrelated protocol features.
    Host options cannot advertise an extension that has not been qualified. *)
val filter_available : t -> string list -> string list

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## extension_status

[implementation](../../lib/agent_protocol/extension_status.ml) · [interface](../../lib/agent_protocol/extension_status.mli)

```ocaml
(** Payload-free extension lifecycle summaries. These deliberately omit arguments,
    results, errors, schemas, capability identities and arbitrary correlation text.
    Servers must still filter them by the principal's security-view scope. *)

type kind =
  | Invocation
  | Subscription
  | Delivery
  | Moderator_execution
[@@deriving compare, equal, sexp]

type t = private
  { kind : kind
  ; id : string
  ; generation : int
  ; state : string
  }
[@@deriving equal, sexp]

val invocation : Invocation.t -> t
val subscription : Subscription.t -> t
val delivery : Delivery.t -> t
val moderator_execution : Moderator_execution.t -> t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Rejects duplicate identities, including ambiguous updates in one event. *)
val list_of_json : Jsonaf.t -> (t list, Error.t) result
```

## fresh_run

[implementation](../../lib/agent_protocol/fresh_run.ml) · [interface](../../lib/agent_protocol/fresh_run.mli)

```ocaml
(** Manual one-time startup of a host-declared authored worker in a fresh child.
    The selected source and returned receipts supply data, never authority. *)

val feature : string
val max_offers : int

module Parent : sig
  type t = private
    { session : Session_ref.t
    ; generation : int
    }
  [@@deriving equal]

  val create : session:Session_ref.t -> generation:int -> (t, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Offer : sig
  (** Exactly the public portion of an eligible capture. The hash binds the
      host's complete verified capture, including undisclosed authority facts. *)
  type t = private
    { parent : Parent.t
    ; parent_revision : Id.Prompt_revision.t
    ; worker : string
    ; capture_revision : Id.Prompt_revision.t
    ; capture_sha256 : string
    ; mode : Run.Mode.t
    }
  [@@deriving equal]

  val create
    :  parent:Parent.t
    -> parent_revision:Id.Prompt_revision.t
    -> worker:string
    -> capture_revision:Id.Prompt_revision.t
    -> capture_sha256:string
    -> mode:Run.Mode.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Intent : sig
  (** Selecting the offered authored startup carries no ordinary transcript
      message. The mode and exact capture are part of the keyed original. *)
  type t = private
    { offer : Offer.t
    ; key : Idempotency_key.t
    }
  [@@deriving equal]

  val create : offer:Offer.t -> key:Idempotency_key.t -> (t, Error.t) result
  val digest : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Start_request : sig
  type t = private
    { intent : Intent.t
    ; attachment_id : Id.Attachment.t
    }

  (** Physical writer custody is checked independently of the original intent. *)
  val create : intent:Intent.t -> attachment_id:Id.Attachment.t -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Read the original admission without sending another startup intent. *)
module Receipt_query : sig
  type t = private
    { parent : Parent.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    }
  [@@deriving equal]

  val of_intent : Intent.t -> t

  (** The internal child startup uses a separate deterministic key and digest. The
      expected live revision still gates admission but is not part of this digest. *)
  val child_run_key : t -> (Idempotency_key.t, Error.t) result

  val child_run_digest : t -> child:Session_ref.t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Receipt : sig
  type phase =
    | Reserved
    | Child_created
    | Run_admitted of
        { admission : Run_receipt.t
        ; terminal : Run_receipt.t option
        }
  [@@deriving equal]

  type t = private
    { original : Receipt_query.t
    ; child : Session_ref.t
    ; phase : phase
    }
  [@@deriving equal]

  (** The child is a different session on the same host. [Reserved] is durable
      identity reservation only. [Child_created] acknowledges the reciprocal
      durable association. An admitted Run may still be unfinished. *)
  val create
    :  original:Receipt_query.t
    -> child:Session_ref.t
    -> phase:phase
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Query : sig
  type t =
    | Offers of Parent.t
    | Receipt of Receipt_query.t

  val parent : t -> Parent.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Observation : sig
  (** No retained receipt does not prove that no effects occurred. *)
  type t =
    | Offers of Offer.t list
    | Receipt of Receipt.t option

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Outcome : sig
  (** [Rejected] is definitive before an admitted reservation. [Partial] has
      known durable progress and an exact reconciliation identity. [Uncertain]
      requires checking the original receipt. An [Admitted] receipt proves Run
      admission, not that work has completed. *)
  type t =
    | Admitted of Receipt.t
    | Partial of Receipt.t * Error.t
    | Rejected of Error.t
    | Uncertain of Error.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## goal

[implementation](../../lib/agent_protocol/goal.ml) · [interface](../../lib/agent_protocol/goal.mli)

```ocaml
(** Pure persistent objective domain. This module performs no IO and grants no
    execution authority. The actor authenticates all supplied Run evidence. Goal
    identity is its stable accounting scope; objective edits never replace it.
    Construction, mutation and decoding enforce a 128 KiB owned JSON projection
    at depth 64; independently valid Run proofs can exceed this embedding bound. *)
module Objective = Goal_text.Objective

module Progress = Goal_text.Progress
module Reason = Goal_text.Reason
module Budget = Goal_budget
module Episode = Goal_episode
module Achievement_request = Goal_achievement.Request
module Achievement = Goal_achievement
module Capacity = Goal_capacity

module Hold : sig
  type t =
    | Operator_pause
    | Needs_input of Reason.t
    | Budget_gate of Budget.Dimension.t
    | Usage_uncertain of Inference.Observation.Usage.Component.t
    | Deadline_reached
    | Source_review
  [@@deriving equal, sexp_of]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Closure : sig
  type t =
    | Achieved of Achievement.t
    | Abandoned of Reason.t
  [@@deriving equal, sexp_of]
end

module State : sig
  type admission =
    | Enabled
    | Held of Hold.t
  [@@deriving equal, sexp_of]

  type t =
    | Open of admission
    | Closed of Closure.t
  [@@deriving equal, sexp_of]
end

type t [@@deriving equal, sexp_of]

(** New goals start held for explicit source review, with empty progress and
    revision zero. Source identity does not authorize running the goal. *)
val create
  :  id:Id.Goal.t
  -> session:Session_ref.t
  -> creator:Id.Principal.t
  -> source:Run_source.t
  -> objective:Objective.t
  -> budget:Budget.t
  -> (t, Error.t) result

val id : t -> Id.Goal.t
val session : t -> Session_ref.t
val creator : t -> Id.Principal.t
val source : t -> Run_source.t
val objective : t -> Objective.t
val progress : t -> Progress.t
val budget : t -> Budget.t
val state : t -> State.t
val episode : t -> Episode.t option
val achievement_request : t -> Achievement_request.t option

(** Optional immutable terminal association resolving the latest request. Its
    disposition is derived from actual Run evidence, not a writable status. *)
val request_terminal : t -> Run_receipt.t option

val request_settlement : t -> Episode.Settlement.t option

(** At most one immutable predecessor proof is retained. Other evidence remains
    Run-owned under its existing retention policy. *)
val previous_episode_settlement : t -> Episode.Settlement.t option

val revision : t -> int64

(** An unresolved achievement request freezes the objective whose completion
    was requested. Progress, holds, budgets and abandonment remain available. *)
val revise_objective : t -> Objective.t -> (t, Error.t) result

val record_progress : t -> Progress.t -> (t, Error.t) result
val change_budget : t -> Budget.t -> (t, Error.t) result
val hold : t -> Hold.t -> (t, Error.t) result

(** Pure policy change only. Actor authorization must reject clearing operator
    holds by a model and must recheck actual execution/source custody. *)
val resume : t -> (t, Error.t) result

(** Replacing an episode requires matching terminal evidence for the old one.
    An unresolved achievement request must first settle or be explicitly retired.
    When that Run already has a retained request settlement, the predecessor must
    reuse that exact settlement, including the original admission association. *)
val bind_episode
  :  t
  -> Episode.t
  -> previous:(Run.t * Run_receipt.t) option
  -> (t, Error.t) result

(** Enable and bind a new episode atomically, advancing the Goal revision
    exactly once. All [bind_episode] association and predecessor requirements
    apply. This pure transition grants no admission or execution authority. *)
val activate_episode
  :  t
  -> Episode.t
  -> previous:(Run.t * Run_receipt.t) option
  -> (t, Error.t) result

val request_achievement : t -> Achievement_request.t -> (t, Error.t) result

(** Retain adverse terminal association, preserving any existing hold (including
    an operator pause); enabled work becomes held for review. Completed evidence
    must use [achieve], never a fabricated failed request disposition. *)
val retire_request : t -> run:Run.t -> receipt:Run_receipt.t -> (t, Error.t) result

(** Settle the exact pending request, or atomically retain its embedded request
    and achievement when the actual Finish completed in the same transaction. *)
val achieve : t -> Achievement.t -> (t, Error.t) result

val abandon : t -> Reason.t -> (t, Error.t) result

(** Monotone installation/generation change; retains old episode/request sources
    verbatim and leaves the goal held. No source authority is reconstructed. *)
val adopt_source : t -> Run_source.t -> (t, Error.t) result

(** Structural update fence for persistence adoption: bounded projection, retained
    evidence, current-episode association for newly introduced requests, exact
    checked revision advance, identity and source invariants. The actor must
    authenticate evidence against its authoritative retained Run/receipt index. *)
val validate_update : t -> incoming:t -> (unit, Error.t) result

(** Storage-accounting upper bound, not domain state or authority. For an open
    goal retaining a request, reserves all bounded mutable metadata and receipt
    slots needed for completion, retirement and next-episode binding. Request
    admission rejects when this exceeds [Capacity.max_projection_bytes]. The
    actor must preflight the complete [Goal_document] carrier before staging the
    corresponding Run Finish; this pure projection cannot charge unknown data. *)
val reserved_capacity : t -> (Capacity.t, Error.t) result

val to_json : t -> Jsonaf.t

(** Required nullable fields stay distinct from malformed absent fields. Decoding
    validates stored relationships; it does not certify host receipt authenticity. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_achievement

[implementation](../../lib/agent_protocol/goal_achievement.ml) · [interface](../../lib/agent_protocol/goal_achievement.mli)

```ocaml
(** Achievement requests retain action receipt associations, never another Run
    lifecycle. Constructors validate evidence relationships, not host authority. *)
module Intent : sig
  (** Untrusted scoped native input, not a receipt or authorization. The actor
      resolves the goal from its actual Run association, never a supplied ID. *)
  type t [@@deriving equal, sexp_of]

  val create
    :  expected_goal_revision:int64
    -> evidence:Goal_text.Reason.t
    -> action:Run_action.t
    -> (t, Error.t) result

  val expected_goal_revision : t -> int64
  val evidence : t -> Goal_text.Reason.t
  val action : t -> Run_action.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Request : sig
  type t [@@deriving equal, sexp_of]

  val create
    :  episode:Goal_episode.t
    -> run:Run.t
    -> receipt:Run_receipt.t
    -> action:Run_action.t
    -> evidence:Goal_text.Reason.t
    -> (t, Error.t) result

  val episode : t -> Goal_episode.t
  val receipt : t -> Run_receipt.t
  val evidence : t -> Goal_text.Reason.t
  val requested_result : t -> Run_result_reference.t option
  val action : t -> Run_action.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t [@@deriving equal, sexp_of]

(** Requires actual matching Completed terminal evidence. An accepted Finish
    alone cannot construct achievement. The actor authenticates this evidence. *)
val create : Request.t -> run:Run.t -> receipt:Run_receipt.t -> (t, Error.t) result

(** Reconstitutes immutable proof by hashing canonical Completed(requested_result)
    against the exact terminal receipt. No caller authority is inferred. *)
val of_evidence : Request.t -> Goal_episode.Settlement.t -> (t, Error.t) result

val request : t -> Request.t
val receipt : t -> Run_receipt.t
val settlement : t -> Goal_episode.Settlement.t
val to_json : t -> Jsonaf.t

(** Decoding validates stored associations but grants no completion authority. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_budget

[implementation](../../lib/agent_protocol/goal_budget.ml) · [interface](../../lib/agent_protocol/goal_budget.mli)

```ocaml
(** Goal admission ceilings, independent of host/runtime limits. No usage or
    billing observations are retained here. Zero permits no new admission. *)
module Dimension : sig
  type t =
    | Admitted_turns
    | Admitted_attempts
    | Observed_tokens
  [@@deriving equal, sexp_of]
end

module Token_stop : sig
  type t = private
    { component : Inference.Observation.Usage.Component.t
    ; ceiling : int64
    }
  [@@deriving equal, sexp_of]

  val create
    :  component:Inference.Observation.Usage.Component.t
    -> ceiling:int64
    -> (t, Error.t) result
end

type t [@@deriving equal, sexp_of]

val create
  :  admitted_turns:int64 option
  -> admitted_attempts:int64 option
  -> observed_tokens:Token_stop.t option
  -> deadline:Timestamp.t option
  -> (t, Error.t) result

val unlimited : t
val admitted_turns : t -> int64 option
val admitted_attempts : t -> int64 option
val observed_tokens : t -> Token_stop.t option
val deadline : t -> Timestamp.t option
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_capacity

[implementation](../../lib/agent_protocol/goal_capacity.ml) · [interface](../../lib/agent_protocol/goal_capacity.mli)

```ocaml
(** Storage reservation only, never a hypothetical domain state or proof. All
    measurements include compact JSON escaping. Bounds are finite engineering
    limits independent of provider billing or execution policy. *)
type t

val max_projection_bytes : int
val max_document_bytes : int
val encoded_bytes : t -> int
val fields : t -> int
val nodes : t -> int
val measure : Jsonaf.t -> (t, Error.t) result

(** Upper bound for any goal projection retaining this request, including maximum
    bounded mutable text, budget/source/revisions and current/predecessor terminal
    receipt slots. The request is retained exactly once in the Goal wire format.
    Reject before staging its Run Finish if this exceeds the projection limit. *)
val for_request : Goal_achievement.Request.t -> (t, Error.t) result
```

## goal_command

[implementation](../../lib/agent_protocol/goal_command.ml) · [interface](../../lib/agent_protocol/goal_command.mli)

```ocaml
(** Bounded operator-command data. Decoded IDs and source claims grant
    no authority. The actor authenticates the original caller and current host
    policy independently. No command enables or schedules execution. *)
module Mutation : sig
  type t =
    | Create of
        { id : Id.Goal.t
        ; objective : Goal.Objective.t
        ; budget : Goal.Budget.t
        }
    | Revise_objective of Id.Goal.t * Goal.Objective.t
    | Record_progress of Id.Goal.t * Goal.Progress.t
    | Hold of Id.Goal.t * Goal.Hold.t
    | Change_budget of Id.Goal.t * Goal.Budget.t
    | Adopt_source of Id.Goal.t
    | Abandon of Id.Goal.t * Goal.Reason.t
  [@@deriving sexp_of]

  val goal_id : t -> Id.Goal.t
  val needs_source : t -> bool
end

type t = private
  { session_id : Id.Session.t
  ; generation : int
  ; source : Run_source.t option
  ; expected_catalog_revision : int64
  ; expected_goal_revision : int64 option
  ; key : Idempotency_key.t
  ; mutation : Mutation.t
  }

(** Source is required for create/edits/adoption and absent for safe Hold/Abandon.
    Safe controls therefore remain usable after moderator removal. Their generation
    and both applicable CAS frontiers still refer to the actual current actor.
    Abandon changes objective disposition; it does not cancel outstanding Run work. *)
val create
  :  session_id:Id.Session.t
  -> generation:int
  -> source:Run_source.t option
  -> expected_catalog_revision:int64
  -> expected_goal_revision:int64 option
  -> key:Idempotency_key.t
  -> mutation:Mutation.t
  -> (t, Error.t) result

val digest : t -> (string, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_command_receipt

[implementation](../../lib/agent_protocol/goal_command_receipt.ml) · [interface](../../lib/agent_protocol/goal_command_receipt.mli)

```ocaml
(** Immutable metadata acceptance evidence, never execution authority. A safe
    control has no source claim. Historical receipts survive source/reset changes.
    No full mutable goal snapshot is duplicated in the receipt. *)
type t = private
  { principal_id : Id.Principal.t
  ; key : Idempotency_key.t
  ; request_sha256 : string
  ; goal_id : Id.Goal.t
  ; goal_revision : int64
  ; catalog_revision : int64
  ; source : Run_source.t option
  ; accepted_at : Timestamp.t
  }
[@@deriving equal, sexp_of]

val create
  :  principal_id:Id.Principal.t
  -> key:Idempotency_key.t
  -> request_sha256:string
  -> goal_id:Id.Goal.t
  -> goal_revision:int64
  -> catalog_revision:int64
  -> source:Run_source.t option
  -> accepted_at:Timestamp.t
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_control

[implementation](../../lib/agent_protocol/goal_control.ml) · [interface](../../lib/agent_protocol/goal_control.mli)

```ocaml
(** Shared execution and metadata requests. Transport attachment lives only in
    [Request]; replace it after a reconnect while keeping the original
    immutable intent, key and revisions for retained replay. *)
module Features : sig
  val control : string
end

module Start : sig
  (** Immutable intent for a new Goal episode. The actual owner compares this
      source and the session, Goal and catalog revisions under its writer fence. *)
  type t = private
    { generation : int
    ; expected_revision : int64
    ; source : Run_source.t
    ; goal_id : Id.Goal.t
    ; expected_goal_revision : int64
    ; expected_catalog_revision : int64
    ; input : Run_input.t
    ; key : Idempotency_key.t
    }

  val create
    :  generation:int
    -> expected_revision:int64
    -> source:Run_source.t
    -> goal_id:Id.Goal.t
    -> expected_goal_revision:int64
    -> expected_catalog_revision:int64
    -> input:Run_input.t
    -> key:Idempotency_key.t
    -> (t, Error.t) result

  val run_request_sha256 : t -> session_id:Id.Session.t -> (string, Error.t) result

  (** Exact durable Goal association identity, including the Goal and catalog
      fences. Internal starts created before source fencing use [None]. *)
  val association_sha256
    :  goal_id:Id.Goal.t
    -> expected_goal_revision:int64
    -> expected_catalog_revision:int64
    -> expected_source:Run_source.t option
    -> string
end

module Request : sig
  type 'intent target = private
    { session : Session_ref.t
    ; attachment_id : Id.Attachment.t
    ; intent : 'intent
    }

  type t =
    | Command of Goal_command.t target
    | Start of Start.t target
    | Resume of Goal_resume_request.t target
    | Input_query of Goal_operator_input.Query.t target
    | Submit_input of Goal_operator_input.Intent.t target

  val command
    :  session:Session_ref.t
    -> attachment_id:Id.Attachment.t
    -> Goal_command.t
    -> (t, Error.t) result

  val start
    :  session:Session_ref.t
    -> attachment_id:Id.Attachment.t
    -> Start.t
    -> (t, Error.t) result

  val resume
    :  session:Session_ref.t
    -> attachment_id:Id.Attachment.t
    -> Goal_resume_request.t
    -> (t, Error.t) result

  val input_query
    :  session:Session_ref.t
    -> attachment_id:Id.Attachment.t
    -> Goal_operator_input.Query.t
    -> (t, Error.t) result

  val submit_input
    :  session:Session_ref.t
    -> attachment_id:Id.Attachment.t
    -> Goal_operator_input.Intent.t
    -> (t, Error.t) result

  val session : t -> Session_ref.t
  val attachment_id : t -> Id.Attachment.t
  val methods : string list
  val method_name : t -> string
  val params : t -> Jsonaf.t
  val of_method_and_params : method_:string -> params:Jsonaf.t -> (t, Error.t) result
end

module Callback_control : sig
  type disposition =
    | Held of Goal.Reason.t
    | Abandoned of Goal.Reason.t

  (** Factual joined callback ACK, with its Goal revisions and waiting state. *)
  type t =
    { goal_id : Id.Goal.t
    ; goal_revision : int64
    ; catalog_revision : int64
    ; disposition : disposition
    ; waiting : bool
    }
end

module Start_result : sig
  module Admission : sig
    (** Both digests identify the exact immutably committed Start. The Run
        receipt binds input and session fences. The association binds the Goal
        and catalog fences and source. Neither grants execution authority. *)
    type t = private
      { receipt : Run_receipt.t
      ; association_sha256 : string
      }

    val create : Run_receipt.t -> association_sha256:string -> (t, Error.t) result
  end

  (** [Activated] describes real handoff. Retained replay supplies historical
      admission. Known admission survives subsequent failure. *)
  type t =
    | Activated of Admission.t
    | Controlled of
        { admission : Admission.t
        ; control : Callback_control.t
        }
    | Settled of
        { admission : Admission.t
        ; run_revision : int64
        }
    | Retained of Admission.t
    | Admission_uncertain of Error.t
    | Activation_failed of
        { admission : Admission.t
        ; error : Error.t
        }
end

module Resume_result : sig
  type continuation =
    | Started of
        { operation_id : Id.Operation.t
        ; generation : int
        }
    | Waiting
    | Settled of
        { run_id : Id.Run.t
        ; run_revision : int64
        }
    | Controlled of Callback_control.t

  (** Acknowledgement binds the original command to the same Run. A retained
      receipt does not restore runtime custody. [Rejected] precedes a writer
      ACK and [Uncertain] leaves the first ACK unknown. *)
  type t =
    | Resumed of
        { receipt : Goal_command_receipt.t
        ; continuation : continuation
        }
    | Retained of Goal_command_receipt.t
    | Resume_failed of
        { receipt : Goal_command_receipt.t
        ; error : Error.t
        }
    | Rejected of Error.t
    | Uncertain of Error.t
end

module Result : sig
  type t =
    | Command of Goal_command_receipt.t
    | Start of Start_result.t
    | Resume of Resume_result.t
    | Input_query of Goal_operator_input.Observation.t
    | Submit_input of Goal_operator_input.Outcome.t

  val method_name : t -> string
  val payload : t -> Jsonaf.t
  val of_method_and_result : method_:string -> result:Jsonaf.t -> (t, Error.t) result
end
```

## goal_edit

[implementation](../../lib/agent_protocol/goal_edit.ml) · [interface](../../lib/agent_protocol/goal_edit.mli)

```ocaml
(** Immutable native objective/progress intent. Session and principal are
    host-derived. Generation and full source are frozen expected-fence DATA from
    an authenticated get; fresh staging compares them with the actual selected
    execution before translating this data to Goal_command. No enable, accounting
    charge or execution permission is represented here. *)
module Mutation : sig
  type t =
    | Revise_objective of Goal.Objective.t
    | Record_progress of Goal.Progress.t
  [@@deriving sexp_of]
end

type t

(** Generation and counters are nonnegative; full source generation must match.
    The key and goal identifier use their existing
    validated constructors. Wire decoding must call this same constructor. *)
val create
  :  generation:int
  -> source:Run_source.t
  -> goal_id:Id.Goal.t
  -> expected_catalog_revision:int64
  -> expected_goal_revision:int64
  -> key:Idempotency_key.t
  -> mutation:Mutation.t
  -> (t, Error.t) result

val generation : t -> int
val source : t -> Run_source.t
val goal_id : t -> Id.Goal.t
val expected_catalog_revision : t -> int64
val expected_goal_revision : t -> int64
val key : t -> Idempotency_key.t
val mutation : t -> Mutation.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_episode

[implementation](../../lib/agent_protocol/goal_episode.ml) · [interface](../../lib/agent_protocol/goal_episode.mli)

```ocaml
(** Immutable reference to an actual Workflow admission. Stored values convey no
    authority; the actor authenticates the supplied Run and receipt. *)
type t [@@deriving equal, sexp_of]

val create : run:Run.t -> admission:Run_receipt.t -> (t, Error.t) result
val admission : t -> Run_receipt.t
val session : t -> Session_ref.t
val matches_run : t -> Run.t -> bool
val validate_terminal : t -> run:Run.t -> receipt:Run_receipt.t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Action and Terminal receipts strictly advance the original Admission Run
    revision; an immediate Terminal may share its Action revision.

    Immutable bounded terminal evidence for a retired episode. This is evidence
    retained from one terminal commit, not a writable copy of Run lifecycle. *)
type episode = t [@@deriving equal, sexp_of]

module Settlement : sig
  type t [@@deriving equal, sexp_of]

  val create : episode -> run:Run.t -> receipt:Run_receipt.t -> (t, Error.t) result
  val episode : t -> episode
  val receipt : t -> Run_receipt.t
  val to_json : t -> Jsonaf.t

  (** Stores only an exact terminal receipt association, never an outcome or
      achievement classification. Decoding checks episode/source/revisions; the
      actor authenticates the receipt. [create] additionally checks its digest
      against the supplied actual terminal Run. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## goal_native_action_intent

[implementation](../../lib/agent_protocol/goal_native_action_intent.ml) · [interface](../../lib/agent_protocol/goal_native_action_intent.mli)

```ocaml
(** Canonical single native Goal action slot. This envelope changes no existing
    Resume request/intent encoding, digest or lifecycle. *)
type t =
  | Start of Goal_native_start_intent.t
  | Resume of Goal_native_resume_intent.t
[@@deriving equal, sexp]

val validate_update : t -> incoming:t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val persistence_semantics : t -> string

(** Structured tagged ownership: compatible unknown intent/phase fields survive
    through the universal carrier. Each request remains wholly owned by its
    strict current codec. This shape creates no runtime custody. *)
val shape : Document_schema.Shape.t

(** Capacity DATA only: finite later-phase alternatives with frozen immutable
    request/principal/source/key. Includes conservative byte/field/node/depth
    witnesses for bounded diagnostic subtrees and future admission receipt
    envelopes; these witnesses must never be decoded as domain evidence.
    Terminal phases have no later growth. The Session owner must merge each
    projection with the complete actual carrier and take componentwise maximum
    growth across alternatives, adding across separate actions. Whole containing
    document limits always win. *)
val capacity_projections : t -> Jsonaf.t list
```

## goal_native_control_request

[implementation](../../lib/agent_protocol/goal_native_control_request.ml) · [interface](../../lib/agent_protocol/goal_native_control_request.mli)

```ocaml
(** Native safe controls only. Identity/current actor are host-derived.
    This does not expose automatic/operator Hold reasons, budget relaxation,
    source adoption, an Enabled mutation, or achievement. *)
module Mutation : sig
  type t =
    | Hold of Goal.Reason.t
    | Abandon of Goal.Reason.t
end

type t

val create
  :  generation:int
  -> goal_id:Id.Goal.t
  -> expected_catalog_revision:int64
  -> expected_goal_revision:int64
  -> key:Idempotency_key.t
  -> mutation:Mutation.t
  -> (t, Error.t) result

val generation : t -> int
val goal_id : t -> Id.Goal.t
val expected_catalog_revision : t -> int64
val expected_goal_revision : t -> int64
val key : t -> Idempotency_key.t
val mutation : t -> Mutation.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_native_create_request

[implementation](../../lib/agent_protocol/goal_native_create_request.ml) · [interface](../../lib/agent_protocol/goal_native_create_request.mli)

```ocaml
(** Immutable metadata-create DATA. No existing Goal revision, creator,
    session identity or execution permission is supplied. The Actor derives its
    real session/principal and captures the actual installed source independently.
    This request never changes another Goal's budget/account or enables work. *)
type t

val create
  :  generation:int
  -> source:Run_source.t
  -> goal_id:Id.Goal.t
  -> expected_catalog_revision:int64
  -> objective:Goal.Objective.t
  -> budget:Goal.Budget.t
  -> key:Idempotency_key.t
  -> (t, Error.t) result

val generation : t -> int
val source : t -> Run_source.t
val goal_id : t -> Id.Goal.t
val expected_catalog_revision : t -> int64
val objective : t -> Goal.Objective.t
val budget : t -> Goal.Budget.t
val key : t -> Idempotency_key.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_native_request_codec

[implementation](../../lib/agent_protocol/goal_native_request_codec.ml) · [interface](../../lib/agent_protocol/goal_native_request_codec.mli)

```ocaml
(** Private wire rules shared only by native Goal Create and safe controls.
    Canonical decimal counters are nonnegative; objects are closed, bounded to
    32 KiB/depth 16 and reject duplicate fields through Json_codec.fields. *)
val counter : Jsonaf.t -> (int64, Protocol_error.t) result

val fields : Jsonaf.t -> names:string list -> (Json_codec.fields, Protocol_error.t) result
```

## goal_native_resume_intent

[implementation](../../lib/agent_protocol/goal_native_resume_intent.ml) · [interface](../../lib/agent_protocol/goal_native_resume_intent.mli)

```ocaml
(** Bounded immutable command handoff DATA under its actual Invocation owner.
    No decoder creates custody. Historical absence keeps legacy behavior. *)
module Phase : sig
  type t =
    | Staged
    | Accepted of Timestamp.t
    | Dispatch_claimed of
        { accepted_at : Timestamp.t
        ; claimed_at : Timestamp.t
        }
    | Discarded of string
    | Rejected of Error.t
  [@@deriving equal, sexp_of]
end

type t [@@deriving equal, sexp]

val persistence_semantics : string

val create
  :  request:Goal_resume_request.t
  -> principal_id:Id.Principal.t
  -> (t, Error.t) result

val request : t -> Goal_resume_request.t
val principal_id : t -> Id.Principal.t
val phase : t -> Phase.t
val accept : t -> now:Timestamp.t -> (t, Error.t) result
val claim : t -> now:Timestamp.t -> (t, Error.t) result
val discard : t -> reason:string -> (t, Error.t) result
val reject : t -> Error.t -> (t, Error.t) result
val validate_update : t -> incoming:t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Every validated intent reserves 3072 phase bytes within its 8192-byte carrier.
    Retained phase encodings are bounded to 2048 bytes. [discard] and [reject]
    preserve a bounded reason/error; oversized error details become an explicit
    summary preserving code and retryability. Callers retain the original primary
    error separately. Claim preserves the exact accepted timestamp; wallclock
    ordering is not an invariant. *)
```

## goal_native_start_intent

[implementation](../../lib/agent_protocol/goal_native_start_intent.ml) · [interface](../../lib/agent_protocol/goal_native_start_intent.mli)

```ocaml
(** Bounded native initial-episode handoff DATA. Decoding supplies no custody,
    admission ACK or execution permission. *)
module Phase : sig
  type t =
    | Staged
    | Accepted of Timestamp.t
    | Dispatch_claimed of
        { accepted_at : Timestamp.t
        ; claimed_at : Timestamp.t
        }
    | Admitted of
        { accepted_at : Timestamp.t
        ; claimed_at : Timestamp.t
        ; admission : Run_receipt.t
        }
    | Discarded of string
    | Rejected of Error.t
  [@@deriving equal, sexp_of]
end

type t [@@deriving equal, sexp_of]

val persistence_semantics : string

val create
  :  request:Goal_native_start_request.t
  -> principal_id:Id.Principal.t
  -> (t, Error.t) result

val request : t -> Goal_native_start_request.t
val principal_id : t -> Id.Principal.t
val phase : t -> Phase.t
val accept : t -> now:Timestamp.t -> (t, Error.t) result
val claim : t -> now:Timestamp.t -> (t, Error.t) result

(** Only Dispatch_claimed -> Admitted, retaining both exact timestamps. Checks
    Admission kind, command digest, source, key, principal, initial run revision 0
    and positive Session revision. The Actor must separately prove the actual
    preparation/Run/link and commit the association in the admission candidate.
    Wallclock ordering is not required. Admitted cannot discard/reject/rearm;
    later activation failure is separate Attempt/Status data. *)
val admit : t -> admission:Run_receipt.t -> (t, Error.t) result

val discard : t -> reason:string -> (t, Error.t) result
val reject : t -> Error.t -> (t, Error.t) result
val validate_update : t -> incoming:t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Real Input remains bounded by its codec. The intent has 12288 bytes beyond
    that input bound and depth 66, with 6144 phase bytes reserved on every entry;
    actual phases are at most 4096 bytes/depth 12. Discard/reject bound retained
    diagnostics, preserving error code/retryability in an explicit summary when
    necessary. Complete containing document limits remain authoritative. *)
```

## goal_native_start_request

[implementation](../../lib/agent_protocol/goal_native_start_request.ml) · [interface](../../lib/agent_protocol/goal_native_start_request.mli)

```ocaml
(** Immutable native initial-episode command DATA. The Actor supplies the session,
    principal and actual preparation revision; none is caller-supplied here.
    Generation must match source, revisions are nonnegative. Full input validates
    through [Run_input], including its 1 MiB/depth 64 bound. The request adds
    at most 4096 envelope bytes and one depth level. Construction and decoding
    enforce the same bounds. Unknown request fields reject. *)
type t [@@deriving equal, sexp_of]

val create
  :  generation:int
  -> source:Run_source.t
  -> goal_id:Id.Goal.t
  -> expected_goal_revision:int64
  -> expected_catalog_revision:int64
  -> input:Run_input.t
  -> key:Idempotency_key.t
  -> (t, Error.t) result

val generation : t -> int
val source : t -> Run_source.t
val goal_id : t -> Id.Goal.t
val expected_goal_revision : t -> int64
val expected_catalog_revision : t -> int64
val input : t -> Run_input.t
val key : t -> Idempotency_key.t

(** Canonical SHA256 over the complete version-tagged immutable command.
    Native Start admission uses this digest, excluding later preparation CAS. *)
val digest : t -> (string, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_operator_input

[implementation](../../lib/agent_protocol/goal_operator_input.ml) · [interface](../../lib/agent_protocol/goal_operator_input.mli)

```ocaml
(** Explicit operator input for the exact durable checkpoint of an existing
    Goal Run. Every type in this module is data. The host still owns current
    authorization, source validation, admission and execution. *)

val feature : string

module Selection : sig
  type t = private
    { session : Session_ref.t
    ; goal_id : Id.Goal.t
    ; run_id : Id.Run.t
    ; source : Run_source.t
    ; checkpoint : Id.Moderator_execution.t
    ; event_sequence : int64
    ; configuration_revision : int64
    ; catalog_revision : int64
    ; goal_revision : int64
    ; run_revision : int64
    }
  [@@deriving equal]

  val create
    :  session:Session_ref.t
    -> goal_id:Id.Goal.t
    -> run_id:Id.Run.t
    -> source:Run_source.t
    -> checkpoint:Id.Moderator_execution.t
    -> event_sequence:int64
    -> configuration_revision:int64
    -> catalog_revision:int64
    -> goal_revision:int64
    -> run_revision:int64
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Offer : sig
  type t =
    { selection : Selection.t
    ; reason : Goal_text.Reason.t
    }
  [@@deriving equal]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Intent : sig
  type t = private
    { selection : Selection.t
    ; key : Idempotency_key.t
    ; input : Goal_text.Operator_input.t
    }
  [@@deriving equal]

  val create
    :  selection:Selection.t
    -> key:Idempotency_key.t
    -> input:Goal_text.Operator_input.t
    -> (t, Error.t) result

  (** Stable across new writer attachments. Includes the unmodified input
      bytes and the exact offered selection. *)
  val digest : t -> string

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Factual receipt lookup carries the original digest, without transmitting the
    submitted text again. *)
module Receipt_query : sig
  type t = private
    { selection : Selection.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    }

  val of_intent : Intent.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Receipt : sig
  type t = private
    { selection : Selection.t
    ; principal_id : Id.Principal.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    ; history_id : History.Id.t
    ; operation_id : Id.Operation.t
    ; session_revision : int64
    }
  [@@deriving equal]

  val create
    :  intent:Intent.t
    -> principal_id:Id.Principal.t
    -> history_id:History.Id.t
    -> operation_id:Id.Operation.t
    -> session_revision:int64
    -> (t, Error.t) result

  val matches_query : t -> Receipt_query.t -> bool
  val matches_intent : t -> Intent.t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Query : sig
  type t =
    | Offer of Id.Goal.t
    | Receipt of Receipt_query.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Observation : sig
  type t =
    | Offer of Offer.t option
    | Receipt of Receipt.t option

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Outcome : sig
  (** [Admitted] acknowledges canonical input and its operation. It does not
      report a completed model turn. [Retained] describes historical admission.
      [Rejected] is a definite refusal before commit. [Uncertain] preserves the
      original intent for a read-only receipt check. *)
  type t =
    | Admitted of Receipt.t
    | Retained of Receipt.t
    | Rejected of Error.t
    | Uncertain of Error.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## goal_projection

[implementation](../../lib/agent_protocol/goal_projection.ml) · [interface](../../lib/agent_protocol/goal_projection.mli)

```ocaml
(** Rendering-neutral goal values. This alias adds a validating JSON-based sexp
    boundary for existing snapshot carriers; it grants no stored authority. *)
type t = Goal.t [@@deriving sexp]

(** Rejects an array exceeding sixteen before decoding any child. *)
val list_of_json : Jsonaf.t -> (t list, Error.t) result

(** At most sixteen retained identities and one enabled foreground goal, all
    owned by the supplied session with no future adopted source generation. *)
val validate
  :  t list
  -> session_id:Id.Session.t
  -> generation:int
  -> (unit, Error.t) result
```

## goal_query

[implementation](../../lib/agent_protocol/goal_query.ml) · [interface](../../lib/agent_protocol/goal_query.mli)

```ocaml
(** Bounded, nonactivating Goal inspection. Callers can read without attaching.
    An optional current attachment informs advisory actions only. *)
module Features : sig
  val inspect : string
end

val max_envelope_bytes : int

module Request : sig
  type target =
    | All
    | One of Id.Goal.t
  [@@deriving sexp_of]

  type t =
    { session : Session_ref.t
    ; attachment_id : Id.Attachment.t option
    ; target : target
    }
  [@@deriving sexp_of]

  val methods : string list
  val method_name : t -> string
  val params : t -> Jsonaf.t
  val of_method_and_params : method_:string -> params:Jsonaf.t -> (t, Error.t) result
end

module Availability : sig
  (** [Stopped] reflects the canonical observed Stopped lifecycle. [Active]
      requires a selected owner on an execution-enabled host. [Unavailable]
      can carry retained Goal data when no such owner is available. *)
  type t =
    | Active
    | Stopped
    | Unavailable
  [@@deriving equal, sexp_of]
end

module Run_observation : sig
  type status =
    | Admitted
    | Active
    | Waiting
    | Retained
    | Terminal
  [@@deriving equal, sexp_of]

  (** [Observed] carries the authorized Run revision from the same session
      snapshot. [Retained] is nonterminal Run evidence on a selected, stopped
      owner with execution enabled. It can supply a basis for an explicit cold
      Resume. [Terminal] can also be observed from an indexed snapshot.
      [Unavailable] makes no claim about termination, retention or authorization.
      Full Run details are available through the separately authorized [Run_query]. *)
  type t =
    | No_episode
    | Unavailable
    | Observed of
        { run_id : Id.Run.t
        ; revision : int64
        ; status : status
        }
  [@@deriving sexp_of]
end

module Usage : sig
  (** An aggregate partition. Counts cover the same attempt set in each metric.
      Actual, estimated, unknown and untracked contributions remain explicit. *)
  type t = private
    { attempts : int64
    ; untracked_attempts : int64
    ; components : Inference_query.Summary.components
    }

  val create
    :  attempts:int64
    -> untracked_attempts:int64
    -> components:Inference_query.Summary.components
    -> (t, Error.t) result
end

module Accounting : sig
  type counts =
    { turns : int64
    ; attempts : int64
    }

  (** Local and descendant partitions come from the Goal accounting owner.
      Pending counts reserve capacity but do not create observed usage. *)
  type t =
    { revision : int64
    ; local : Usage.t
    ; physical : Usage.t
    ; causal : Usage.t
    ; physical_unknown : bool
    ; historical_causal_unknown : bool
    ; admitted : counts
    ; pending : counts
    }
end

module Action : sig
  type t =
    | Revise_objective
    | Record_progress
    | Change_budget
    | Adopt_source
    | Hold
    | Abandon
    | Start
    | Resume
  [@@deriving compare, equal, sexp_of]
end

module Goal_summary : sig
  type state =
    | Open of Goal.State.admission
    | Abandoned of Goal.Reason.t
    | Achieved

  (** Objective metadata for a transcript-authorized operator. Run receipts,
      source input and achievement command evidence stay with the Run owner. *)
  type t = private
    { id : Id.Goal.t
    ; session : Session_ref.t
    ; revision : int64
    ; source : Run_source.t
    ; objective : Goal.Objective.t
    ; progress : Goal.Progress.t
    ; budget : Goal.Budget.t
    ; state : state
    ; achievement_pending : bool
    }

  val of_goal : Goal.t -> t
end

module Execution_blocker : sig
  type t =
    | Stopped
    | Source_unavailable
    | Source_changed
    | Accounting_unavailable
    | Usage_uncertain
    | Policy_hold
    | Active_run
    | No_current_run
    | Unavailable
  [@@deriving compare, sexp_of]
end

module View : sig
  type row =
    { goal : Goal_summary.t
    ; run : Run_observation.t
    ; accounting : Accounting.t option
    ; actions : Action.t list
    ; execution_blockers : Execution_blocker.t list
    }

  (** All data is from one captured authorized basis. Missing historical
      accounting stays absent. The source and actions are advisory observations
      and carry no read, write or execution authority. *)
  type t = private
    { session : Session_ref.t
    ; generation : int
    ; session_revision : int64
    ; catalog_revision : int64
    ; source : Run_source.t option
    ; availability : Availability.t
    ; can_create : bool
    ; goals : row list
    }

  val create
    :  session:Session_ref.t
    -> generation:int
    -> session_revision:int64
    -> catalog_revision:int64
    -> source:Run_source.t option
    -> availability:Availability.t
    -> can_create:bool
    -> goals:row list
    -> (t, Error.t) result
end

module Result : sig
  type outcome =
    | Available of View.t
    | Unavailable of Session_ref.t

  (** An available single-Goal lookup can contain zero rows for an absent Goal.
      Failure to authorize the session remains an error. *)
  type t =
    | List of outcome
    | Get of outcome

  val session : outcome -> Session_ref.t
  val method_name : t -> string
  val payload : t -> Jsonaf.t
  val of_method_and_result : method_:string -> result:Jsonaf.t -> (t, Error.t) result
end
```

## goal_resume_request

[implementation](../../lib/agent_protocol/goal_resume_request.ml) · [interface](../../lib/agent_protocol/goal_resume_request.mli)

```ocaml
(** Immutable explicit Resume decision DATA for the current nonterminal Goal
    episode. It grants no Run, source, constructor or continuation authority and
    never describes a new Run admission. The actual Actor authenticates the
    retained physical binding and both original authorizations separately. *)
type t [@@deriving equal, sexp_of]

(** All counters are nonnegative, [source] is validated and its generation must
    match [generation]. IDs and key use the same validation as their protocol
    constructors. These request fences remain exact across source preparation;
    later acknowledged bookkeeping does not rewrite the original request. *)
val create
  :  session_id:Id.Session.t
  -> generation:int
  -> goal_id:Id.Goal.t
  -> run_id:Id.Run.t
  -> source:Run_source.t
  -> expected_goal_revision:int64
  -> expected_catalog_revision:int64
  -> expected_run_revision:int64
  -> key:Idempotency_key.t
  -> (t, Error.t) result

val session_id : t -> Id.Session.t
val generation : t -> int
val goal_id : t -> Id.Goal.t
val run_id : t -> Id.Run.t
val source : t -> Run_source.t
val expected_goal_revision : t -> int64
val expected_catalog_revision : t -> int64
val expected_run_revision : t -> int64
val key : t -> Idempotency_key.t

(** Domain-separated SHA-256 of the complete canonical request. This is request
    identity only; no caller principal, receipt or live authority is inferred. *)
val digest : t -> (string, Error.t) result

(** Bounded complete immutable request; decoding calls the same constructor. *)
val to_json : t -> Jsonaf.t

val max_bytes : int
val max_depth : int

(** Closed request and source objects. Enforces the encoded size and depth above. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## goal_state

[implementation](../../lib/agent_protocol/goal_state.ml) · [interface](../../lib/agent_protocol/goal_state.mli)

```ocaml
(** Objective disposition and admission policy. This state is independent of
    execution's Run lifecycle and contains only immutable closure evidence. *)
module Hold : sig
  type t =
    | Operator_pause
    | Needs_input of Goal_text.Reason.t
    | Budget_gate of Goal_budget.Dimension.t
    | Usage_uncertain of Inference.Observation.Usage.Component.t
    | Deadline_reached
    | Source_review
  [@@deriving equal, sexp_of]
end

module Closure : sig
  type t =
    | Achieved of Goal_achievement.t
    | Abandoned of Goal_text.Reason.t
  [@@deriving equal, sexp_of]
end

type admission =
  | Enabled
  | Held of Hold.t
[@@deriving equal, sexp_of]

type t =
  | Open of admission
  | Closed of Closure.t
[@@deriving equal, sexp_of]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val hold_to_json : Hold.t -> Jsonaf.t
val hold_of_json : Jsonaf.t -> (Hold.t, Error.t) result
```

## goal_text

[implementation](../../lib/agent_protocol/goal_text.ml) · [interface](../../lib/agent_protocol/goal_text.mli)

```ocaml
(** Validated goal text. Bounds count UTF-8 bytes; text is preserved verbatim.
    Malformed UTF-8, NUL and controls other than tab/newline are rejected. *)
module type S = sig
  type t [@@deriving equal, sexp_of]

  val max_bytes : int
  val of_string : string -> (t, Error.t) result
  val to_string : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Nonblank, at most 8 KiB. *)
module Objective : S

(** Progress may be empty, at most 16 KiB. *)
module Progress : S

(** Nonblank reason or evidence, at most 4 KiB. *)
module Reason : S

(** Nonblank plain-text operator input, at most 16 KiB. *)
module Operator_input : S
```

## grant

[implementation](../../lib/agent_protocol/grant.ml) · [interface](../../lib/agent_protocol/grant.mli)

```ocaml
(** Durable invocation grants and revocation requests. *)

type scope =
  | Exact_session
  | Prefix_session
  | Durable_exact
[@@deriving compare, equal, sexp]

type state =
  | Active
  | Revoked
  | Expired
[@@deriving compare, equal, sexp]

type t =
  { id : Id.Grant.t
  ; session_id : Id.Session.t
  ; principal_id : Id.Principal.t
  ; tool_name : string
  ; identity_digest : string
  ; scope : scope
  ; state : state
  ; created_at : Timestamp.t
  ; expires_at : Timestamp.t option
  ; revoked_at : Timestamp.t option
  ; revocation_reason : string option
  }
[@@deriving sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

module List_request : sig
  type t =
    { page : Page.Request.t
    ; session_id : Id.Session.t option
    ; principal_id : Id.Principal.t option
    ; state : state option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Revoke_request : sig
  type t =
    { grant_id : Id.Grant.t
    ; session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; reason : string
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Revoke_result : sig
  type nonrec t =
    { grant : t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## health

[implementation](../../lib/agent_protocol/health.ml) · [interface](../../lib/agent_protocol/health.mli)

```ocaml
(** Public and administratively detailed daemon health projections. *)

type status =
  | Healthy
  | Degraded
  | Unhealthy
[@@deriving compare, equal, sexp]

module Request : sig
  type t = { include_details : bool } [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Component : sig
  type t =
    { name : string
    ; status : status
    ; message : string option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Response : sig
  type t =
    { status : status
    ; ready : bool
    ; draining : bool
    ; checked_at : Timestamp.t
    ; components : Component.t list
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## history

[implementation](../../lib/agent_protocol/history.ml) · [interface](../../lib/agent_protocol/history.mli)

```ocaml
(** Presentation-neutral canonical and moderated transcript projections.
    Entry equality preserves exact JSON payload structure and object field order. *)

type delivery_id = Id.Delivery.t [@@deriving equal, sexp]
type attachment_id = Id.Attachment.t [@@deriving sexp]

module Id : sig
  type t = History_entry.Id.t [@@deriving compare, equal, hash, sexp]

  val of_string : string -> (t, Error.t) result
  val to_string : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Content_revision : sig
  type t [@@deriving compare, equal, sexp]

  val zero : t
  val of_int64 : int64 -> (t, Error.t) result
  val to_int64 : t -> int64
  val succ : t -> (t, Error.t) result

  (** Canonical decimal strings avoid precision loss in public and stored data. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) result
end

type role =
  | System
  | User
  | Assistant
  | Tool
[@@deriving compare, equal, sexp]

type kind =
  | Message
  | Reasoning
  | Tool_call
  | Tool_output
  | Other
[@@deriving compare, equal, sexp]

(** Classification of the existing neutral semantic payload. No provider DTO
    lowering or execution occurs. Developer messages project as System while
    retaining their actual neutral role in the payload. *)
val classification : History_entry.Payload.Semantic.t -> role * kind

type provenance =
  | Canonical
  | Moderator_inserted
  | Moderator_replaced of Id.t
  | Runtime_notification of delivery_id
  | Runtime_authoring of Authoring_guidance.t
[@@deriving equal, sexp]

val provenance_to_json : provenance -> Jsonaf.t
val provenance_of_json : Jsonaf.t -> (provenance, Error.t) result

type entry =
  { id : Id.t
  ; content_revision : Content_revision.t
  ; role : role
  ; kind : kind
  ; payload : Jsonaf.t
  ; provenance : provenance
  ; redacted : bool
  }
[@@deriving equal, sexp]

val entry_to_json : entry -> Jsonaf.t

(** Validate host provenance metadata. This does not decode a provider item or
    claim the original guidance payload is still present; use the presence hook
    after applying effective-history edits to determine that. *)
val validate_entry : entry -> (unit, Error.t) result

val entry_of_json : Jsonaf.t -> (entry, Error.t) result

module Window_request : sig
  type anchor =
    { id : History_entry.Id.t
    ; content_revision : Content_revision.t
    ; generation : int
    }
  [@@deriving sexp]

  type subscribed_position =
    | Latest
    | At of anchor
    | Older of anchor
    | Continue of Page.Cursor.t
  [@@deriving sexp]

  type subscribed =
    { attachment_id : attachment_id
    ; budget : History_budget.t
    ; position : subscribed_position
    }
  [@@deriving sexp]

  type position =
    | Tail of int
    | After of History_entry.Id.t
    | Before of History_entry.Id.t
    | Cursor of Page.Cursor.t
    | Subscribed of subscribed
  [@@deriving sexp]

  type t =
    { position : position
    ; limit : int
    ; effective : bool
    }
  [@@deriving sexp]

  (** A separately read canonical page. It never changes the live subscription.
      An exact saved [At] anchor must still have the same generation and content
      revision. [Older] ends immediately before that verified anchor. *)
  val subscribed
    :  attachment_id:attachment_id
    -> budget:History_budget.t
    -> position:subscribed_position
    -> t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Window : sig
  type t =
    { entries : entry list
    ; previous_cursor : Page.Cursor.t option
    ; next_cursor : Page.Cursor.t option
    ; reached_start : bool
    ; reached_end : bool
    ; structurally_complete : bool
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## history_budget

[implementation](../../lib/agent_protocol/history_budget.ml) · [interface](../../lib/agent_protocol/history_budget.mli)

```ocaml
(** Opt-in history budget on a subscribed attachment. Bytes count each compact
    JSON public entry plus one array separator. The host can lower the budget
    to leave room for the enclosing frame. *)
val feature : string

type t = private
  { max_entries : int
  ; max_bytes : int
  }
[@@deriving equal, sexp]

val create : max_entries:int -> max_bytes:int -> (t, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## history_edit

[implementation](../../lib/agent_protocol/history_edit.ml) · [interface](../../lib/agent_protocol/history_edit.mli)

```ocaml
(** A complete replacement of one canonical user-text occurrence. This intent
    grants no writer, runtime or archive authority. Text is bounded UTF-8; empty
    text is valid. The content revision identifies the exact saved occurrence. *)
module Mode : sig
  type t =
    | Save_only
    | Edit_and_continue
  [@@deriving equal, sexp]
end

module Unsupported_target : sig
  type t =
    | Not_plain_user_text
    | Overlay_override
    | Tool_pair_crosses_boundary
    | Initial_instruction
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t [@@deriving sexp]

(** Original text segments of a canonical plain user input. Annotations, log
    probabilities, non-text parts and moderator/runtime provenance are ineligible.
    This inspects the payload only. The host separately checks the selected
    occurrence, protected prompt prefix, overlays and tool-pair boundaries. *)
val plain_user_parts
  :  History_entry.Payload.t
  -> provenance:History.provenance
  -> string list option

val create
  :  history_id:History.Id.t
  -> expected_content_revision:History.Content_revision.t
  -> text:string
  -> mode:Mode.t
  -> (t, Error.t) result

val history_id : t -> History.Id.t
val expected_content_revision : t -> History.Content_revision.t
val text : t -> string
val mode : t -> Mode.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

module Edit_request : sig
  type intent = t [@@deriving sexp]

  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_generation : int
    ; expected_revision : int64
    ; edit : intent
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  (** Decode validates nonnegative generation/session revision and complete edit. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Continue_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_generation : int
    ; expected_revision : int64
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Continuation : sig
  type unavailable =
    | Stopped
    | Runtime_unavailable
  [@@deriving equal, sexp]

  type t =
    | Not_requested
    | Started of Id.Operation.t
    | Not_started of unavailable
  [@@deriving equal, sexp]

  (** Started means a committed actual host Turn operation, never provider paid
      submission. Not_started creates no latent intent or runtime activation. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## history_text

[implementation](../../lib/agent_protocol/history_text.ml) · [interface](../../lib/agent_protocol/history_text.mli)

```ocaml
(** An admitted readable text part. Its index is its original position in one
    history item, including any intervening hidden or nontext parts. The
    caller owns item visibility, revision selection and aggregate budgets. *)
type t = private
  { index : int
  ; text : string
  }

val max_parts : int
val max_part_bytes : int
val default_slice_bytes : int
val max_slice_bytes : int

(** Admit up to 1 MiB of UTF-8 at an original index in [0, 4096). *)
val create : index:int -> text:string -> (t, Error.t) result

module Slice : sig
  type t = private
    { text : string
    ; next_offset : int option
    }
end

(** Read the half-open byte range in this part. Both endpoints must be scalar
    boundaries. The default reply budget is 4 KiB and its maximum is 16 KiB.
    A continuation always advances. A budget too small for the first scalar
    returns a resource-limit error. Empty ranges at valid boundaries succeed. *)
val read : ?max_bytes:int -> t -> start:int -> stop:int -> (Slice.t, Error.t) result

module Literal : sig
  type part := t
  type t

  val create : Search_term.t -> t

  module Match : sig
    type t = private
      { start : int
      ; stop : int
      ; snippet : Search_snippet.t
      }
  end

  (** First ASCII-insensitive literal match. Coordinates are half-open byte
      offsets in the original part. The snippet covers the entire match in
      at most 512 UTF-8 bytes. No concatenation, folding of Unicode or normalization. *)
  val find : t -> part -> (Match.t option, Error.t) result
end
```

## host_invocation

[implementation](../../lib/agent_protocol/host_invocation.ml) · [interface](../../lib/agent_protocol/host_invocation.mli)

```ocaml
(** An owner-neutral invocation record for the shared admission path. The
    conversation arm retains the entire original [Invocation.t], including
    provider/history/routing/observation/handler/publication metadata. Existing
    conversation codecs and actor transitions remain authoritative. Developer
    records have no synthetic Session ID, model call, or provider history. *)

type context =
  { id : Id.Invocation.t
  ; owner : Execution_owner.t
  ; origin : Invocation.origin
  ; parent_invocation : Id.Invocation.t option
  ; parent_job : Id.Job.t option
  ; tool_name : string
  ; implementation_revision : string
  ; capability_fingerprint : string
  ; input : Jsonaf.t
  ; created_at : Timestamp.t
  ; deadline : Timestamp.t option
  }
[@@deriving equal, sexp_of]

type t

(** Lossless adapter. Projection returns the exact original conversation record,
    not a reconstruction from [context]. *)
val of_conversation : Invocation.t -> (t, Error.t) result

val to_conversation : t -> Invocation.t option

(** Pure data construction, not admission. Only a trusted developer actor may
    persist/dispatch it after checking the exact owner and selected capture.
    Model/Moderator origins and provider-history fields have no developer form. *)
val create_developer : context -> (t, Error.t) result

val context : t -> context
val status : t -> Invocation.status
val outcome : t -> Invocation.outcome option
val validate : t -> (unit, Error.t) result
val dispatch : t -> (t, Error.t) result
val resolve : t -> Invocation.outcome -> (t, Error.t) result
val cancel : t -> reason:string -> (t, Error.t) result

(** Persist only the developer arm in the daemon-owned run document. This
    version-one value encoding rejects conversation records, unknown fields and
    Published status; developer invocations have no provider publication. Decode
    reconstructs through validated pure transitions and grants no authority. *)
val developer_to_json : t -> (Jsonaf.t, Error.t) result

val developer_of_json : Jsonaf.t -> (t, Error.t) result
```

## host_job

[implementation](../../lib/agent_protocol/host_job.ml) · [interface](../../lib/agent_protocol/host_job.mli)

```ocaml
(** Lossless internal job envelope for the shared capacity and scheduler path.
    Conversation retains the exact original Job.t, including legacy fields and
    codecs; developer has a distinct validated record and no Session ID. *)
open! Core

type t

val of_conversation : Job.t -> (t, Protocol_error.t) result
val of_developer : Developer_job.t -> (t, Protocol_error.t) result
val to_conversation : t -> Job.t option
val to_developer : t -> Developer_job.t option

module Identity : sig
  type t [@@deriving compare, equal, sexp_of]

  include Comparator.S with type t := t

  (** Owner-qualified stable job ID. Epoch/generation belongs to the owner;
      attempt remains a separate exact reservation/claim coordinate. *)
  val owner : t -> Execution_owner.t

  val job_id : t -> Id.Job.t
end

val identity : t -> Identity.t
val owner : t -> Execution_owner.t
val id : t -> Id.Job.t
val kind : t -> Job.kind
val status : t -> Job.status
val attempt : t -> int
val nested_depth : t -> int

module Lifecycle : sig
  (** One read-only classification used by capacity and the later scheduler for
      both records. [classify] requires a validated nonnegative attempt; call
      [lifecycle] for an admitted Host_job. It does not replace actor-owned
      state transitions. *)
  type t =
    | New_queued
    | Queued_retry
    | Claimed_or_waiting
    | Terminal
  [@@deriving equal, sexp_of]

  val classify : status:Job.status -> attempt:int -> t
end

val lifecycle : t -> Lifecycle.t
```

## id

[implementation](../../lib/agent_protocol/id.ml) · [interface](../../lib/agent_protocol/id.mli)

```ocaml
(** Opaque identifiers used by the Ochat agent protocol. *)

module Generator : sig
  type t

  (** [create ~bytes] creates an identifier generator backed by [bytes].
      [bytes length] must return exactly [length] bytes. *)
  val create : bytes:(int -> string) -> t

  (** [secure] uses the process cryptographic random generator. *)
  val secure : t
end

module type S = sig
  type t [@@deriving compare, equal, hash, sexp]

  (** [create ()] creates a cryptographically random identifier. *)
  val create : unit -> t

  (** [create_with generator] creates an identifier using [generator]. *)
  val create_with : Generator.t -> t

  (** [of_string value] validates and parses [value]. *)
  val of_string : string -> (t, Error.t) result

  (** [to_string t] returns the opaque wire representation of [t]. *)
  val to_string : t -> string

  (** [to_json t] encodes [t] as a JSON string. *)
  val to_json : t -> Jsonaf.t

  (** [of_json json] decodes and validates a JSON string identifier. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Server : S
module Session : S
module Session_incarnation : S
module Context_window : S
module Run : S
module Goal : S

(** Controller recurrence identity, distinct from a one-shot Schedule. An ID is
    comparison data, never admission authority. *)
module Recurrence : S

(* Developer run ownership, distinct from conversation Run and Session.
   An ID is a comparison coordinate, never authority by possession. *)
module Developer_run : S
module Attachment : S
module Operation : S
module Event_cursor : S
module Transaction : S
module Job : S
module Invocation : S
module Moderator_execution : S
module Subscription : S
module Delivery : S
module Capability : S
module Ingress_event : S
module Schedule : S
module Permission : S
module Grant : S
module Workspace_definition : S
module Workspace_instance : S
module Prompt_definition : S
module Prompt_revision : S
module Principal : S
module Blob : S
module Idempotency_record : S
module Project : S
module Collection : S

(** Authoring coordinates are separate from conversation/run/job identities.
    They are never authority by possession; every use is reauthorized against
    the authenticated principal, host and connection lease. *)
module Authoring_root : S

module Authoring_context : S
module Authoring_analysis : S
module Authoring_upload : S
module Authoring_bundle : S
```

## idempotency_key

[implementation](../../lib/agent_protocol/idempotency_key.ml) · [interface](../../lib/agent_protocol/idempotency_key.mli)

```ocaml
(** Client-generated keys used to make mutating commands safely repeatable. *)

type t [@@deriving compare, equal, hash, sexp]

(** [of_string encoded] validates a nonempty, bounded wire key. *)
val of_string : string -> (t, Error.t) result

(** [to_string t] returns the validated wire representation. *)
val to_string : t -> string

(** [of_json json] decodes a JSON string key. *)
val of_json : Jsonaf.t -> (t, Error.t) result

(** [to_json t] encodes a JSON string key. *)
val to_json : t -> Jsonaf.t
```

## inference_origin

[implementation](../../lib/agent_protocol/inference_origin.ml) · [interface](../../lib/agent_protocol/inference_origin.mli)

```ocaml
(** Immutable attribution evidence for an admitted invocation or Job. This is
    neither execution permission nor live Run ownership. Historical absence is
    represented by the enclosing optional field, never by [Unbound]. *)
type t =
  | Unbound
  | Run of Id.Run.t
[@@deriving equal, sexp]

val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## inference_query

[implementation](../../lib/agent_protocol/inference_query.ml) · [interface](../../lib/agent_protocol/inference_query.mli)

```ocaml
(** Additive protocol2 inference reads. No OpenAI, private Target, raw request,
    credentials, instructions/tool bodies or arbitrary diagnostic messages.
    These are retained-window totals, NEVER lifetime claims after retirement. *)
module Features : sig
  (** Optional method/display support, independent of authorization. These are
      ordinary initialize features, not extension capability catalog entries. *)
  val observations : string

  val configuration : string
  val diagnostics : string
  val all : string list
end

module Summary_request : sig
  type t = { session_id : Id.Session.t } [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Coverage : sig
  type limit_kind =
    | Attempt_count
    | Turn_count
    | Retained_bytes
    | Protected_future_data
  [@@deriving equal, sexp_of]

  type tracking_status =
    | Available
    | Limited of limit_kind
  [@@deriving equal, sexp_of]

  type t = private
    { before_tracking_unknown : bool
    ; retired_attempts : int64
    ; untracked_attempts : int64
    ; retired_turns : int64
    ; untracked_turns : int64
    ; tracking_status : tracking_status
    }

  val create
    :  before_tracking_unknown:bool
    -> retired_attempts:int64
    -> untracked_attempts:int64
    -> retired_turns:int64
    -> untracked_turns:int64
    -> tracking_status:tracking_status
    -> (t, Error.t) Result.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Metric : sig
  type sum =
    | Tokens of int64
    | Overflow
  [@@deriving equal, sexp_of]

  type unknown_counts =
    { not_reported : int64
    ; explicit_null : int64
    ; interrupted : int64
    ; not_submitted : int64
    ; before_tracking : int64
    }

  type t = private
    { actual : sum
    ; actual_attempts : int64
    ; estimated : sum
    ; estimated_attempts : int64
    ; mixed_estimators : bool
    ; unknown : unknown_counts
    }

  (** Nonnegative per-component contributions over retained attempts. Estimated
      contributions remain separately labelled; mixed_estimators prevents a
      fabricated uniform algorithm claim. Missing usage contributes explicit
      unknown reasons, not zero. No component total adds cache/reasoning subsets
      to input/output. Pricing/currency does not participate. *)
  val create
    :  actual:sum
    -> actual_attempts:int64
    -> estimated:sum
    -> estimated_attempts:int64
    -> mixed_estimators:bool
    -> unknown:unknown_counts
    -> (t, Error.t) Result.t

  (** Number of actual, estimated and provider-reported unknown contributions. *)
  val count : t -> (int64, Error.t) Result.t
end

module Summary : sig
  type turns =
    { pending : int64
    ; completed : int64
    ; failed : int64
    ; cancelled : int64
    ; interrupted : int64
    }

  type components =
    { input : Metric.t
    ; output : Metric.t
    ; reported_total : Metric.t
    ; cached_input : Metric.t
    ; cache_write_input : Metric.t
    ; reasoning_output : Metric.t
    }

  type t [@@deriving sexp]

  (** Bounded 8 KiB optional session summary. Component values are independent
      metrics, not six quantities to sum. Attempt and actual host-turn counts
      refer to their retained windows; coverage records discarded/untracked
      evidence and pre-tracking uncertainty. Counts/revisions nonnegative. *)
  val create
    :  retained_attempts:int64
    -> turns:turns
    -> components:components
    -> coverage:Coverage.t
    -> accounting_revision:int64
    -> (t, Error.t) Result.t

  val component_metrics : components -> Metric.t list
  val components_to_json : components -> Jsonaf.t
  val components_of_json : Jsonaf.t -> (components, Error.t) Result.t
  val retained_attempts : t -> int64
  val turns : t -> turns
  val components : t -> components
  val coverage : t -> Coverage.t
  val accounting_revision : t -> int64
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Attempt : sig
  type t

  (** Usage/Context/state rows require transcript scope AND session visibility.
      Detailed Configuration/account alias/diagnostics additionally require
      Diagnostics. The encoder never exposes hidden full
      Attempt_record JSON as a shortcut. Ordinal orders actual durable admission;
      Operation/Invocation are real host associations or absent. *)
  val create
    :  ordinal:int64
    -> generation:int
    -> scope:Transcript.Scope.t
    -> operation_id:Id.Operation.t option
    -> invocation_id:Id.Invocation.t option
    -> accounting_id:Inference.Observation.Observation_id.t
    -> state:Inference.Observation.Attempt_record.state
    -> usage:Inference.Observation.t option
    -> context:Inference.Observation.t option
    -> configuration:Inference.Observation.Configuration.t option
    -> diagnostics:Inference.Observation.t list option
    -> omitted_diagnostics:int64 option
    -> (t, Error.t) Result.t

  val ordinal : t -> int64
  val generation : t -> int
  val scope : t -> Transcript.Scope.t
  val operation_id : t -> Id.Operation.t option
  val invocation_id : t -> Id.Invocation.t option
  val accounting_id : t -> Inference.Observation.Observation_id.t
  val state : t -> Inference.Observation.Attempt_record.state
  val usage : t -> Inference.Observation.t option
  val context : t -> Inference.Observation.t option
  val configuration : t -> Inference.Observation.Configuration.t option

  (** Actual selected transport, disclosed with configuration. Initial nomination
      in Configuration is never presented as evidence of actual WS dispatch. *)
  val transport_selection : t -> Inference.Observation.t option

  val with_transport_selection
    :  t
    -> Inference.Observation.t option
    -> (t, Error.t) Result.t

  val diagnostics : t -> Inference.Observation.t list option
  val omitted_diagnostics : t -> int64 option
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Request : sig
  type t =
    { session_id : Id.Session.t
    ; page : Page.Request.t
    ; include_configuration : bool
    ; include_diagnostics : bool
    }
  [@@deriving sexp]

  (** Default page128; actual request <=advertised max_page_size (normally1000)
      checked by host, because generic Page.Request permits a larger ceiling.
      Cursors bind principal/session/generation/accounting_revision/filter/order;
      changed accounting returns explicit Conflict/restart, never mixed pages. *)
  val create
    :  session_id:Id.Session.t
    -> page:Page.Request.t
    -> include_configuration:bool
    -> include_diagnostics:bool
    -> (t, Error.t) Result.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Response : sig
  type t [@@deriving sexp]

  (** Fully measured result within the inference-query per-RPC envelope policy
      (default16 MiB), using the allowance left after measuring the actual RPC ID
      and envelope wrapper, and including the actual signed cursor. HTTP batch
      aggregate and unrelated response limits are unchanged; input limits do not
      supply this response policy. Byte admission happens before
      next-row append/serialized allocation; a valid row that cannot fit returns
      a structured error, never a non-advancing cursor loop. *)
  val create
    :  summary:Summary.t
    -> attempts:Attempt.t Page.t
    -> max_bytes:int
    -> (t, Error.t) Result.t

  val summary : t -> Summary.t
  val attempts : t -> Attempt.t Page.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> max_bytes:int -> (t, Error.t) Result.t

  module Builder : sig
    type response = t
    type t

    (** [max_bytes] is the actual remaining result-body allowance after measuring
        the RPC/envelope wrapper, at most 16 MiB. Immutable builder caches bounded
        row measurements; no complete array is rebuilt on each append. *)
    val create : summary:Summary.t -> max_bytes:int -> (t, Error.t) Result.t

    (** None means capacity with prior builder unchanged; an empty page that
        cannot fit its first valid row errors. Cursor is the actual next cursor
        after this candidate, included in the admission BEFORE append. At most
        1000 rows. No cursor can silently point past an unappended row. *)
    val add
      :  t
      -> Attempt.t
      -> next_cursor:Page.Cursor.t option
      -> (t option, Error.t) Result.t

    val finish : t -> (response, Error.t) Result.t
  end
end
```

## ingress

[implementation](../../lib/agent_protocol/ingress.ml) · [interface](../../lib/agent_protocol/ingress.mli)

```ocaml
(** Scoped external DATA admission. A registration ID is not a credential.
    The server authenticates the producer separately; callers cannot supply it. *)
module Submit_request : sig
  type t =
    { session_id : Id.Session.t
    ; registration_id : Id.Capability.t
    ; namespace : string
    ; idempotency_key : Idempotency_key.t
    ; payload : Jsonaf.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Durable acceptance acknowledgement, not handler execution or model completion.
    Matching retries return the same event identity, digest and acceptance time. *)
module Acknowledgement : sig
  type t =
    { session_id : Id.Session.t
    ; registration_id : Id.Capability.t
    ; event_id : Id.Ingress_event.t
    ; idempotency_key : Idempotency_key.t
    ; payload_sha256 : string
    ; accepted_at : Timestamp.t
    }
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## initialize

[implementation](../../lib/agent_protocol/initialize.ml) · [interface](../../lib/agent_protocol/initialize.mli)

```ocaml
(** Connection initialization and protocol capability negotiation. *)

module Implementation : sig
  type t =
    { name : string
    ; version : string
    }
  [@@deriving sexp]

  val create : name:string -> version:string -> (t, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type event_encoding =
  | Json
  | Ndjson
[@@deriving compare, equal, sexp]

module Request : sig
  type t =
    { implementation : Implementation.t
    ; protocol_min : Version.t
    ; protocol_max : Version.t
    ; features : string list
    ; event_encodings : event_encoding list
    ; max_inbound_event_bytes : int
    ; client_instance_id : string option
    }
  [@@deriving sexp]

  val create
    :  implementation:Implementation.t
    -> protocol_min:Version.t
    -> protocol_max:Version.t
    -> features:string list
    -> event_encodings:event_encoding list
    -> max_inbound_event_bytes:int
    -> ?client_instance_id:string
    -> unit
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Limits : sig
  type t =
    { max_request_bytes : int
    ; max_event_bytes : int
    ; max_page_size : int
    ; max_attachments_per_connection : int
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Event_retention : sig
  type t =
    { minimum_age_ms : int
    ; maximum_events : int
    ; oldest_replayable_sequence : int64 option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Timing : sig
  type t =
    { heartbeat_interval_ms : int
    ; owner_lease_duration_ms : int
    ; owner_renew_after_ms : int
    ; disconnect_grace_default_ms : int
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Response : sig
  type t =
    { protocol_name : string
    ; selected_version : Version.t
    ; implementation : Implementation.t
    ; server_id : Id.Server.t
    ; enabled_features : string list
    ; extensions : Extension_capabilities.t option [@sexp.option]
    ; principal : Principal.t
    ; limits : Limits.t
    ; event_retention : Event_retention.t
    ; timing : Timing.t
    ; server_time : Timestamp.t
    }
  [@@deriving sexp]

  val create
    :  protocol_name:string
    -> selected_version:Version.t
    -> implementation:Implementation.t
    -> server_id:Id.Server.t
    -> enabled_features:string list
    -> extensions:Extension_capabilities.t option
    -> principal:Principal.t
    -> limits:Limits.t
    -> event_retention:Event_retention.t
    -> timing:Timing.t
    -> server_time:Timestamp.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## inline_image

[implementation](../../lib/agent_protocol/inline_image.ml) · [interface](../../lib/agent_protocol/inline_image.mli)

```ocaml
open! Core

(** A bounded local image carried by an admitted neutral image part. Validates
    canonical base64 and the media signature. This does not parse the image,
    fetch a URL, or establish who may read the part. *)
type t

type error =
  | Unsupported
  | Invalid_encoding
  | Media_mismatch
  | Size_limit
[@@deriving equal, sexp_of]

(** Inspect only the signature of the supplied local bytes. *)
val media_type_of_contents : string -> string option

(** Accept PNG, JPEG, GIF and WebP data URLs. Check the decoded byte length
    before allocating. The caller may select up to 1 MiB per image. *)
val of_data_uri : string -> max_bytes:int -> (t, error) result

val media_type : t -> string
val contents : t -> string
```

## instruction_control

[implementation](../../lib/agent_protocol/instruction_control.ml) · [interface](../../lib/agent_protocol/instruction_control.mli)

```ocaml
open! Core

(** Transport-neutral consistency DATA. No type in this module is source,
    native execution, operator, capture-use or writer authority. Except for explicit member preview, no bodies,
    host paths, metadata descriptions or unrelated retained captures appear. *)
module Root_id : sig
  type t [@@deriving equal, sexp_of]

  (** Same bounded administrative spelling as Instruction_content.Root_id.
      Protocol cannot depend on that library: it depends on Agent_store.
      The host validates the conversion again; labels confer no root grant. *)
  val of_string : string -> (t, Protocol_error.t) result

  val to_string : t -> string
end

module Member : sig
  type t = private
    { root : Root_id.t
    ; member : Source.Portable_path.t
    ; digest : Chatml_source.Digest.t
    }
  [@@deriving equal, sexp_of]

  val create
    :  root:Root_id.t
    -> member:Source.Portable_path.t
    -> digest:Chatml_source.Digest.t
    -> t
end

module Selection : sig
  type t =
    | Project of
        { root : Root_id.t
        ; scope : Source.Portable_path.t option
        }
    | Skills of Root_id.t list
  [@@deriving sexp_of]

  (** None scope means configured root, not ambient cwd. *)
  val validate : t -> (unit, Protocol_error.t) result
end

module Source_request : sig
  type t [@@deriving sexp_of]

  (** Ordered expected manifest; no contents or asserted host completeness.
      At most 64 members; project may be empty, skills must be nonempty. *)
  val create
    :  selection:Selection.t
    -> members:Member.t list
    -> (t, Protocol_error.t) result

  val selection : t -> Selection.t
  val members : t -> Member.t list
end

module Capture : sig
  type t = private
    { source : Source_request.t
    ; capture_id : Chatml_source.Digest.t
    }
  [@@deriving sexp_of]

  (** Host projects an actual Port.capture result. A wire-decoded instance is
      only a future comparison request; it is never Port.Captured authority. *)
  val create : source:Source_request.t -> capture_id:Chatml_source.Digest.t -> t
end

(** Explicit, single-member source disclosure. The wire representation binds the
    UTF-8 bytes to the member digest, with a maximum decoded size of 256 KiB.
    Contents are omitted from diagnostic sexps. A value carries no authority. *)
module Preview : sig
  type t = private
    { member : Member.t
    ; capture_id : Chatml_source.Digest.t
    ; contents : (string[@sexp.opaque])
    }
  [@@deriving sexp_of]

  val create
    :  member:Member.t
    -> capture_id:Chatml_source.Digest.t
    -> contents:string
    -> (t, Protocol_error.t) result
end

module Action : sig
  type t =
    | Inspect
    | Refresh
    | Capture
    | Activate
    | Remove
  [@@deriving equal, sexp_of]
end

module View : sig
  type t = private
    { session_id : Id.Session.t
    ; generation : int
    ; summary : Instruction_status.t
    ; project : Source_request.t option
    ; skills : Member.t list
    ; permitted_actions : Action.t list
    }
  [@@deriving sexp_of]

  (** Stored selection, not provider activation. Selected identities require
      current transcript/session visibility and current grants for their roots.
      Permitted actions are a checked present observation, not future authority
      or a capacity/CAS promise. Mutating actions require the optional actual
      connection attachment to pass the Actor's existing writer check. *)
  val create
    :  session_id:Id.Session.t
    -> generation:int
    -> summary:Instruction_status.t
    -> project:Source_request.t option
    -> skills:Member.t list
    -> permitted_actions:Action.t list
    -> (t, Protocol_error.t) result
end

module Discovery : sig
  type t [@@deriving sexp_of]

  module Issue : sig
    type code =
      | Skipped
      | Unavailable
    [@@deriving equal, sexp_of]

    type t =
      { root : Root_id.t
      ; member : Source.Portable_path.t
      ; code : code
      }
    [@@deriving sexp_of]
  end

  (** Only granted administrative root IDs and qualified portable member
      manifests/digests. Reuse existing bounded discovery, not a filesystem scan
      performed by a client. Issues have a fixed safe tag and portable identity,
      no raw error/details or host path. *)
  val roots : t -> Root_id.t list

  val members : t -> Member.t list
  val issues : t -> Issue.t list

  val create
    :  roots:Root_id.t list
    -> members:Member.t list
    -> issues:Issue.t list
    -> (t, Protocol_error.t) result
end

module Receipt : sig
  type t = private
    { principal_id : Id.Principal.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    ; session_id : Id.Session.t
    ; generation : int
    ; revision : int64
    ; accepted_at : Timestamp.t
    }
  [@@deriving equal, sexp_of]

  (** Exact projection of Instruction_command.Receipt, with validated decoding.
      Not another receipt store or generic command-audit record. *)
  val create
    :  principal_id:Id.Principal.t
    -> key:Idempotency_key.t
    -> request_sha256:string
    -> session_id:Id.Session.t
    -> generation:int
    -> revision:int64
    -> accepted_at:Timestamp.t
    -> (t, Protocol_error.t) result
end

module Request : sig
  module Inspect : sig
    type t =
      { session_id : Id.Session.t
      ; attachment_id : Id.Attachment.t option
      }
    [@@deriving sexp_of]
  end

  module Refresh : sig
    type t =
      { session_id : Id.Session.t
      ; selection : Selection.t option
      }
    [@@deriving sexp_of]
  end

  module Capture : sig
    type t =
      { session_id : Id.Session.t
      ; source : Source_request.t
      }
    [@@deriving sexp_of]
  end

  module Preview : sig
    type t =
      { session_id : Id.Session.t
      ; attachment_id : Id.Attachment.t
      ; expected_generation : int
      ; source : Source_request.t
      ; capture_id : Chatml_source.Digest.t
      ; member : Member.t
      }
    [@@deriving sexp_of]
  end

  module Activate : sig
    type t =
      { session_id : Id.Session.t
      ; attachment_id : Id.Attachment.t
      ; expected_generation : int
      ; expected_revision : int64
      ; source : Source_request.t
      ; capture_id : Chatml_source.Digest.t
      ; key : Idempotency_key.t
      }
    [@@deriving sexp_of]
  end

  module Remove : sig
    type change =
      | All
      | Project
      | Skills of Member.t list
    [@@deriving sexp_of]

    type t =
      { session_id : Id.Session.t
      ; attachment_id : Id.Attachment.t
      ; expected_generation : int
      ; expected_revision : int64
      ; change : change
      ; key : Idempotency_key.t
      }
    [@@deriving sexp_of]
  end

  type t =
    | Inspect of Inspect.t
    | Refresh of Refresh.t
    | Capture of Capture.t
    | Preview of Preview.t
    | Activate of Activate.t
    | Remove of Remove.t
  [@@deriving sexp_of]

  (** Closed, fully bounded JSON admission before field/list projection;
      unknown/duplicate fields and malformed IDs/digests/revisions reject.
      Parameter bound is the accepted 128 KiB native profile. *)
  val methods : string list

  val session_id : t -> Id.Session.t
  val method_name : t -> string
  val params : t -> Jsonaf.t

  val of_method_and_params
    :  method_:string
    -> params:Jsonaf.t
    -> (t, Protocol_error.t) result

  (** Tagged codec is for ordinary tooling/data, not a second dispatcher. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Result : sig
  type t =
    | Inspect of View.t
    | Refresh of Discovery.t
    | Capture of Capture.t
    | Preview of Preview.t
    | Activate of Receipt.t
    | Remove of Receipt.t
  [@@deriving sexp_of]

  val method_name : t -> string
  val payload : t -> Jsonaf.t

  (** Complete result admission is capped at 512 KiB to cover 64 bounded
      1024-byte portable paths even with JSON escaping, plus safe identities.
      Only Preview contains explicit member bytes; other results contain no bodies. *)
  val of_method_and_result
    :  method_:string
    -> result:Jsonaf.t
    -> (t, Protocol_error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end
```

## instruction_status

[implementation](../../lib/agent_protocol/instruction_status.ml) · [interface](../../lib/agent_protocol/instruction_status.mli)

```ocaml
(** Body-, path-, and root-label-free durable selection summary. Counts describe
    stored selection only, not current source authority or provider activation. *)
type t = private
  { revision : int64
  ; project_selected : bool
  ; project_files : int
  ; skills : int
  ; retained_captures : int
  ; retained_receipts : int
  }
[@@deriving equal, sexp]

val create
  :  revision:int64
  -> project_selected:bool
  -> project_files:int
  -> skills:int
  -> retained_captures:int
  -> retained_receipts:int
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## invocation

[implementation](../../lib/agent_protocol/invocation.ml) · [interface](../../lib/agent_protocol/invocation.mli)

```ocaml
(** Versioned tool invocation records. These pure transitions do not grant
    authority: the actor must admit the caller and validate referenced work
    ownership before committing a resolution. Derived equality preserves exact
    JSON structure, including object field order, for immutable identity/results. *)

type origin =
  | Model
  | Moderator
  | Script
  | Delegated_agent
  | External_adapter
[@@deriving compare, equal, sexp]

type work =
  | Job of Id.Job.t
  | Subscription of Id.Subscription.t
[@@deriving compare, equal, sexp]

type tool_error =
  { code : string
  ; message : string
  ; retryable : bool
  ; details : Jsonaf.t
  }
[@@deriving equal, sexp]

type outcome =
  | Complete of Jsonaf.t
  | Pending of work * Jsonaf.t
  | Fail of tool_error
  | Cancelled of string
[@@deriving equal, sexp]

type context =
  { id : Id.Invocation.t
  ; session_id : Id.Session.t
  ; generation : int
  ; origin : origin
  ; provider_call_id : string option
  ; call_entry_id : History.Id.t option [@sexp.option]
    (** Host-only canonical call occurrence binding. Absent in legacy records;
        required by the actor's canonical publication service. Only model origin
        may carry this field. The ChatML context ABI is unchanged. *)
  ; parent_invocation : Id.Invocation.t option
  ; parent_job : Id.Job.t option
  ; tool_name : string
  ; implementation_revision : string
  ; capability_fingerprint : string
  ; input : Jsonaf.t
  ; created_at : Timestamp.t
  ; deadline : Timestamp.t option
  }
[@@deriving equal, sexp]

type status =
  | Admitted
  | Dispatching
  | Resolved of outcome
  | Published of outcome
[@@deriving equal, sexp]

(** Shared value codecs for developer-only invocation persistence. They do not
    encode a conversation context or grant transition authority. *)
val origin_to_json : origin -> Jsonaf.t

val origin_of_json : Jsonaf.t -> (origin, Error.t) result
val status_to_json : status -> Jsonaf.t
val status_of_json : Jsonaf.t -> (status, Error.t) result

type call_kind =
  | Function
  | Custom
[@@deriving sexp, equal]

type payload_fingerprint =
  { sha256 : string
  ; byte_length : int
  }
[@@deriving sexp, equal]

type preparation =
  | Passed
  | Invalid_input
  | Pre_tool_rejected
  | Pre_tool_failed
  | Session_ended
  (** Stopped before execution, potentially after rewriting the call. Original
        and final routing may differ; successful outcomes are forbidden. *)
[@@deriving equal, sexp]

(** Host-retained routing provenance. Fingerprints describe exact raw bytes;
    canonical_payload describes the separately redacted/displayed call. No extra
    plaintext arguments are retained. The final target is context.tool_name.
    [Passed] records completion of original-input/pre-tool preparation, not
    final-target authorization or successful execution. This is audit evidence,
    not authority or a claim that the handler executed. *)
type routing =
  { kind : call_kind
  ; original_name : string
  ; original_payload : payload_fingerprint
  ; final_payload : payload_fingerprint
  ; canonical_payload : payload_fingerprint option [@sexp.option]
  ; preparation : preparation
  }
[@@deriving equal, sexp]

(** Stable source identity, independent of process-local tool capability IDs. *)
type observer = Moderator_observer.t =
  { script_id : string
  ; source_sha256 : string
  }
[@@deriving equal, sexp]

type observation_status =
  | Awaiting
  | Observing
  | Observed
  | Observation_failed of string
[@@deriving equal, sexp]

(** Runtime actions requested by an observation handler. These are scheduling
    intents, separate from native tool outcomes and observer execution. *)
type follow_up =
  { request_turn : bool
  ; request_compaction : bool
  ; end_session : string option
  }
[@@deriving equal, sexp]

type follow_up_status =
  | Pending_follow_up of follow_up
  | Compaction_accepted_follow_up of follow_up
  | Applied_follow_up of follow_up
  | Discarded_follow_up of follow_up * string
[@@deriving equal, sexp]

type handler_intent =
  { follow_up : follow_up_status
  ; compaction_operation_id : Id.Operation.t option [@sexp.option]
  }
[@@deriving equal, sexp]

type observation =
  { observer : observer
  ; status : observation_status
  ; follow_up : follow_up_status option [@sexp.option]
    (** Codec 6. Present only after acknowledgement; retained after application. *)
  ; compaction_operation_id : Id.Operation.t option [@sexp.option]
    (** Codec 8. The compaction whose outcome controls the dependent turn.
        Retained after application/discard. Absent on legacy receipts. *)
  }
[@@deriving equal, sexp]

type t = private
  { context : context
  ; status : status
  ; output_entry_id : History.Id.t option [@sexp.option]
  ; routing : routing option [@sexp.option]
  ; publication_discarded : string option [@sexp.option]
    (** Durable reason that no provider result will be published. The recorded
        outcome is preserved. Present only on resolved model invocations; codec 4. *)
  ; observation : observation option [@sexp.option]
    (** Non-authorizing nested script/moderator observation intent, fixed at admission.
        Handling disposition is independent of the tool outcome; codec 5. *)
  ; parent_event : Id.Moderator_execution.t option [@sexp.option]
    (** Direct ordinary-event owner; exclusive with invocation/job parents. Codec 9.
        Requires matching moderator observation intent and actor admission. *)
  ; handler_intent : handler_intent option [@sexp.option]
    (** Codec10. Actions requested by the tool implementation, recorded atomically
        with its original outcome. Independent of post-tool observation intent. *)
  ; completion_contract : Completion_contract.t option [@sexp.option]
    (** Schema11. Immutable eventual-result policy captured from a standalone
        model tool at admission. Presence alone never requests a delivery. *)
  ; authoring_reference : Authoring_reference.t option [@sexp.option]
    (** Host-produced receipt bound to the successful disclosed output. Its
        existence alone does not mean documentation reached provider history. *)
  ; inference_origin : Inference_origin.t option [@sexp.option]
  ; native_goal_action : Goal_native_action_intent.t option [@sexp.option]
    (** Immutable original attribution, outside the authored context ABI. Missing
        historical evidence is unavailable; terminal Runs stay named. This field
        grants no live ownership or execution permission. *)
  }
[@@deriving equal, sexp]

(** Routing, when present, is fixed at admission and uses JSON codec version 3.
    Legacy records without routing remain readable. *)
val create
  :  ?routing:routing
  -> ?observer:observer
  -> ?completion_contract:Completion_contract.t
  -> ?parent_event:Id.Moderator_execution.t
  -> context
  -> (t, Error.t) result

val validate : t -> (unit, Error.t) result

(** Attach actions to a locally resolved invocation before committing it. The
    actor transition permits first attachment only with Dispatching -> Resolved;
    this pure function grants no authority to schedule the action. *)
val record_handler_intent : t -> requests:follow_up -> (t, Error.t) result

val apply_handler_intent : t -> (t, Error.t) result
val accept_handler_compaction : t -> operation_id:Id.Operation.t -> (t, Error.t) result
val discard_handler_intent : t -> reason:string -> (t, Error.t) result

(** Capture evidence on a fresh, unclassified admitted DTO. The actor must
    authenticate its actual admitting owner and reject caller-supplied claims;
    this validated transformation alone grants no authority. Existing records,
    including historical absence, cannot be retrospectively reclassified. *)
val capture_inference_origin : t -> Inference_origin.t -> (t, Error.t) result

val dispatch : t -> (t, Error.t) result

(** Records one outcome for a dispatched invocation after checking its owner
    and generation. A duplicate resolution fails, even for identical output.
    Referenced job/subscription ownership requires actor service validation. *)
val resolve
  :  ?authoring_reference:Authoring_reference.t
  -> t
  -> session_id:Id.Session.t
  -> generation:int
  -> outcome
  -> (t, Error.t) result

(** Attach trusted query evidence while preparing a successful resolution for its
    first commit. This does not mutate persisted state: [validate_transition]
    rejects adding a receipt to an already committed resolution. An identical
    prepared annotation is idempotent; replacing it or annotating publication fails. *)
val record_authoring_reference : t -> Authoring_reference.t -> (t, Error.t) result

(** Host cancellation may resolve admitted or dispatched work. It never
    replaces an already recorded outcome and does not cancel a pending job. *)
val cancel : t -> reason:string -> (t, Error.t) result

(** Marks delivery of the initial result. Idempotent after publication; no
    provider-history insertion or external effects are performed here. *)
val publish : t -> (t, Error.t) result

(** Publish a canonically bound model invocation with a retained output receipt.
    Repeating the same occurrence is idempotent; another occurrence is rejected.
    The actor must validate and atomically append the actual history entry.
    Routing records use JSON codec 3. Without routing, bound records use codec 2
    and unbound legacy records retain codec 1. *)
val publish_with_history : t -> output_entry_id:History.Id.t -> (t, Error.t) result

(** Record removal/unavailability of the canonical call without changing the
    outcome or fabricating a provider output. The host must prove that the call
    is not retained. Idempotent for the same reason; cannot later publish. *)
val discard_publication : t -> reason:string -> (t, Error.t) result

(** Pure transitions: the host must exclusively claim and durably save Observing
    before running the observer. Only terminal invocation outcomes are eligible.
    Claim is not idempotent: after interruption an Observing receipt must fail,
    never replay potentially effectful handler execution. *)
val claim_observation : t -> (t, Error.t) result

(** The host must save this receipt atomically with the prospective moderator
    state/effects. Failure leaves the tool outcome intact. These functions do not
    run handlers, authorize callers or install an observation drain. *)
val complete_observation : ?follow_up:follow_up -> t -> (t, Error.t) result

(** Mark requested runtime actions durably accepted. The host must commit this
    receipt atomically with the scheduling/stop transition, after releasing live
    moderator ownership. It does not claim that an operation finished. Idempotent;
    never reruns the handler or changes its outcome. Pending actions survive
    interruption between observation acknowledgement and scheduling.
    This primitive does not install a dispatcher or infer actions from snapshots. *)
val apply_observation_follow_up : t -> (t, Error.t) result

(** Codec 8 intermediate receipt: compaction is durably scheduled, and the
    requested turn remains pending. Save atomically with compaction admission.
    Repeating acceptance is idempotent and must not start another compaction. *)
val accept_observation_compaction
  :  t
  -> operation_id:Id.Operation.t
  -> (t, Error.t) result

(** Terminally discard unaccepted actions, e.g. when a session is stopped.
    Preserve the request and native outcome; never rearm it on restart.
    Repeating the same reason is idempotent. Save with the stop transition. *)
val discard_observation_follow_up : t -> reason:string -> (t, Error.t) result

(** May also discard an Awaiting observation whose owner is no longer available.
    Repeating the same failure is idempotent; successful handling is immutable. *)
val fail_observation : t -> reason:string -> (t, Error.t) result

(** Checks a proposed durable replacement, including immutable context and
    outcome. New records must be admitted; transitions cannot skip dispatch
    except for host cancellation. *)
val validate_transition : previous:t option -> t -> (unit, Error.t) result

val outcome_to_json : outcome -> Jsonaf.t
val validate_outcome : outcome -> (unit, Error.t) result
val work_to_json : work -> Jsonaf.t
val work_of_json : Jsonaf.t -> (work, Error.t) result
val outcome_of_json : Jsonaf.t -> (outcome, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Complete current durable record projection. Required-null option fields;
    independent of the public protocol's historical envelope variants. *)
module Storage : sig
  (** Current canonical native_goal_action field only. Older saved records must
      pass their state/delta schema conversion first; a residual old alias fails. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Native action DATA follows the actual successful resolution transition.
    Updating its phase validates immutable request/principal and monotone status;
    the Actor must independently authenticate owner, writer and physical custody. *)
val record_native_goal_action : t -> Goal_native_action_intent.t -> (t, Error.t) result
```

## job

[implementation](../../lib/agent_protocol/job.ml) · [interface](../../lib/agent_protocol/job.mli)

```ocaml
(** Durable background job state and control requests. *)

type kind =
  | Model_call
  | Nested_agent
  | Scheduled_event
  | Async_tool
  | Shell_process
  | Compaction
[@@deriving compare, equal, sexp]

(** A saved target invocation returned Pending backed by owned work. The parent
    waits without a worker, retaining its original deadline across restart.
    Job targets retain waiting-status JSON version 1 and legacy [job_id]
    S-expression encoding. Subscription targets use JSON version 2 with tagged
    [work]; their records must bind the actual creating parent job attempt. *)
type dependency =
  { invocation_id : Id.Invocation.t
  ; work : Invocation.work
  ; deadline : Timestamp.t
  ; completion_schema : Jsonaf.t option [@sexp.option]
    (** Captured from the admitted target definition, never supplied by a script. *)
  ; max_output_bytes : int
  ; max_output_depth : int
  }
[@@deriving equal, sexp]

type status =
  | Queued
  | Running
  | Waiting_permission of Id.Permission.t
  | Waiting_completion of dependency
  | Succeeded
  | Failed of Error.t
  | Cancelled
  | Interrupted of string
[@@deriving sexp]

type retry_policy =
  | Never
  | Safe_retry of
      { max_attempts : int
      ; backoff_ms : int
      }
  | Idempotent of
      { key : Idempotency_key.t
      ; max_attempts : int
      ; backoff_ms : int
      }
[@@deriving sexp]

(** Shared closed value codecs for owner-neutral job persistence. These encode
    only the named value; a developer job never acquires a Session ID by using
    them. Callers still validate the containing job and its authority. *)
val kind_to_json : kind -> Jsonaf.t

val kind_of_json : Jsonaf.t -> (kind, Error.t) result

(** Stable lowercase status label used by bounded script Job.get views. *)
val status_name : status -> string

val status_to_json : status -> Jsonaf.t
val status_of_json : Jsonaf.t -> (status, Error.t) result
val retry_to_json : retry_policy -> Jsonaf.t
val retry_of_json : Jsonaf.t -> (retry_policy, Error.t) result

type discard_reason = Authority_changed [@@deriving equal, sexp]

type delivery =
  | Not_required
  | Pending
  | Delivered of Timestamp.t
  | Discarded of
      { at : Timestamp.t
      ; reason : discard_reason
      }
[@@deriving equal, sexp]

type launch_owner =
  | Invocation of Id.Invocation.t
  | Moderator_event of Id.Moderator_execution.t
[@@deriving equal, sexp]

(** Immutable birth provenance, never a callback mutation selector or authority.
    Callback retains the exact historical invocation/event wire representation.
    Job_attempt is the immediate native Job producer and its frozen positive
    attempt; a later retry does not renew this stored birth reference. *)
module Birth_parent : sig
  type t [@@deriving equal, sexp]

  type view =
    | Callback of launch_owner
    | Job_attempt of
        { id : Id.Job.t
        ; attempt : int
        }

  val callback : launch_owner -> t
  val job_attempt : Id.Job.t -> attempt:int -> (t, Error.t) result
  val view : t -> view

  (** Callback-only host protocols reject a direct Job producer; this projection
      does not select an ancestor callback or grant mutation permission. *)
  val callback_owner : t -> launch_owner option
end

type launch =
  { owner : Birth_parent.t
  ; parent_job : (Id.Job.t * int) option [@sexp.option]
  ; nested_depth : int
  ; moderator_source : Invocation.observer option [@sexp.option]
    (** Optional source captured under the creating owner's live borrow
        (callback schema2 or direct-Job schema3). Absence never acquires the source of a subsequently loaded script. *)
  }
[@@deriving equal, sexp]

(** Immutable host-captured inference attribution evidence. A Run reference is
    resolved through its exact retained occurrence; it is not a Goal selector or
    execution permission. Missing historical evidence is represented by the
    enclosing optional field, never by [Unbound]. *)
module Inference_origin = Inference_origin

type t =
  { id : Id.Job.t
  ; session_id : Id.Session.t
  ; generation : int
  ; kind : kind
  ; payload : Jsonaf.t
  ; status : status
  ; retry_policy : retry_policy
  ; attempt : int
  ; created_at : Timestamp.t
  ; started_at : Timestamp.t option
  ; next_run_at : Timestamp.t option
  ; completed_at : Timestamp.t option
  ; result : Jsonaf.t option
  ; delivery : delivery
  ; launch : launch option [@sexp.option]
    (** Optional versioned launch provenance. Legacy jobs omit this field.
        Host admission binds the callback or direct Job-attempt producer. Callback
        schemas1/2 retain their existing encoding; schema3 names a direct Job
        owner and requires the identical parent_job pair. Only Model_call admits
        the direct Job form. User scripts cannot choose their nesting depth. *)
  ; inference_origin : Inference_origin.t option [@sexp.option]
    (** Absent historical provenance is unavailable. No decoder or ordinary
        constructor substitutes an unbound origin. A real admission owner must
        capture new evidence before the first durable Job admission. *)
  ; progress : Job_progress.t option [@sexp.option]
    (** Transient read projection only. Durable job records omit progress, and
        terminal results never depend on retaining these display updates. *)
  }
[@@deriving sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Validate artifact result ownership and discarded-delivery lifecycle, including
    values restored from non-JSON snapshots. Legacy result representations remain
    unchanged. *)
val validate_result : t -> (unit, Error.t) result

(** A discarded delivery preserves its terminal job exactly and cannot be revived.
    This checks incremental journal changes; decoding a retained snapshot does not
    require the previous pending record. *)
val validate_delivery_transition : previous:t option -> t -> (unit, Error.t) result

(** Validate native nominal IDs and immutable origin through all retained Job
    updates. Historical absence cannot be adopted retroactively; changing or
    removing an existing origin rejects. Cross-state Run evidence is checked by
    the complete Session carrier after its ordered batch. *)
val validate_inference_origin_transition
  :  previous:t option
  -> t
  -> (unit, Error.t) result

(** Read the inline completion or explicit artifact descriptor without loading
    any bytes. Validates exact artifact session/job/generation/attempt ownership. *)
val terminal_result : t -> (Stored_completion.t option, Error.t) result

(** Interpret terminal results at the completion/delivery boundary. Async_tool
    results must contain a valid Completion envelope matching their terminal
    status. Other kinds retain the legacy raw-success/error-status encoding;
    JSON that resembles an envelope is still ordinary model output. Nonterminal
    jobs return None, including queued retries retaining an earlier failure.
    Artifact results require a host loader; absence fails explicitly rather than
    treating a reference as the business result. This read neither changes delivery
    ownership nor executes work. *)
val terminal_completion
  :  ?load_artifact:(Job_artifact.t -> (Completion.t, Error.t) result)
  -> t
  -> (Completion.t option, Error.t) result

module List_request : sig
  type t =
    { session_id : Id.Session.t
    ; page : Page.Request.t
    ; status : string option
    ; kind : kind option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Get_request : sig
  type t =
    { session_id : Id.Session.t
    ; job_id : Id.Job.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Cancel_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; job_id : Id.Job.t
    ; expected_generation : int option [@sexp.option]
    ; expected_attempt : int option [@sexp.option]
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Cancel_result : sig
  type nonrec t =
    { job : t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## job_artifact

[implementation](../../lib/agent_protocol/job_artifact.ml) · [interface](../../lib/agent_protocol/job_artifact.mli)

```ocaml
(** Versioned reference to a complete serialized terminal result. The reference
    binds its blob to one session, job generation and attempt; it is not authority
    to read a different session or bypass capability/disclosure checks. *)
type t = private
  { session_id : Id.Session.t
  ; job_id : Id.Job.t
  ; generation : int
  ; attempt : int
  ; blob : Blob.Metadata.t
  }
[@@deriving sexp]

val media_type : string

val create
  :  session_id:Id.Session.t
  -> job_id:Id.Job.t
  -> generation:int
  -> attempt:int
  -> blob:Blob.Metadata.t
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val allowed_use : t -> string
```

## job_progress

[implementation](../../lib/agent_protocol/job_progress.ml) · [interface](../../lib/agent_protocol/job_progress.mli)

```ocaml
(** Best-effort transient display state. It is not a terminal result, canonical
    history or a durable replay stream. Channels retain bounded text suffixes. *)
type channel =
  | Assistant
  | Reasoning
  | Stdout
  | Stderr
  | Activity
[@@deriving compare, equal, sexp]

type item =
  { channel : channel
  ; text : string
  ; truncated : bool
  }
[@@deriving sexp]

type t =
  { sequence : int
  ; channels : item list
  }
[@@deriving sexp]

val max_update_bytes : int
val max_channel_bytes : int
val max_updates : int
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## job_result_reference

[implementation](../../lib/agent_protocol/job_result_reference.ml) · [interface](../../lib/agent_protocol/job_result_reference.mli)

```ocaml
(** Bounded reference to an exact retained terminal result, whether inline or
    artifact-backed. A reference does not grant read authority. Consumers use
    the owning session/job service, which rechecks current access and identity. *)
type t = private
  { session_id : Id.Session.t
  ; job_id : Id.Job.t
  ; generation : int
  ; attempt : int
  ; outcome : Stored_completion.outcome
  ; byte_length : int64
  ; sha256 : string
  ; artifact : Job_artifact.t option
  }
[@@deriving sexp]

val equal : t -> t -> bool
val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val of_job : Job.t -> (t, Error.t) result
val validate_job : t -> Job.t -> (unit, Error.t) result

(** Project metadata from an actual retained completion and exact occurrence.
    Validates artifact identity/length/digest; neither reads content nor grants
    authority. Unlike success-only run completion, every terminal outcome remains
    truthful in this reference. *)
val of_completion
  :  Stored_completion.t
  -> session_id:Id.Session.t
  -> job_id:Id.Job.t
  -> generation:int
  -> attempt:int
  -> (t, Error.t) result
```

## json_codec

[implementation](../../lib/agent_protocol/json_codec.ml) · [interface](../../lib/agent_protocol/json_codec.mli)

```ocaml
(** Strict JSON decoding helpers for stable protocol codecs. *)

type fields

(** [fields json] returns object fields and rejects duplicate names. *)
val fields : Jsonaf.t -> (fields, Error.t) result

(** Rejects any decoded field outside [allowed]. Use [required] for mandatory fields. *)
val check_allowed_fields : fields -> allowed:string list -> (unit, Error.t) result

(** [required fields name] returns required field [name]. *)
val required : fields -> string -> (Jsonaf.t, Error.t) result

(** [required_as fields name decode] decodes required field [name] with [decode]. *)
val required_as
  :  fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a, Error.t) result

(** [optional fields name] returns optional field [name]. *)
val optional : fields -> string -> Jsonaf.t option

(** [optional_as fields name decode] decodes optional field [name] with [decode]. *)
val optional_as
  :  fields
  -> string
  -> (Jsonaf.t -> ('a, Error.t) result)
  -> ('a option, Error.t) result

(** [to_alist fields] returns fields in their decoded order. *)
val to_alist : fields -> (string * Jsonaf.t) list

(** [string json] decodes a JSON string. *)
val string : Jsonaf.t -> (string, Error.t) result

(** [bool json] decodes a JSON boolean. *)
val bool : Jsonaf.t -> (bool, Error.t) result

(** [list decode json] decodes a JSON array with [decode]. *)
val list : (Jsonaf.t -> ('a, Error.t) result) -> Jsonaf.t -> ('a list, Error.t) result

(** [bounded_int ~min ~max json] decodes an integer in [[min, max]]. *)
val bounded_int : min:int -> max:int -> Jsonaf.t -> (int, Error.t) result

(** [bounded_int64 ~min ~max json] decodes an integer in [[min, max]]. *)
val bounded_int64
  :  min:Core.Int64.t
  -> max:Core.Int64.t
  -> Jsonaf.t
  -> (Core.Int64.t, Error.t) result

(** [enum ~name values json] decodes a closed string enum. *)
val enum : name:string -> (string * 'a) list -> Jsonaf.t -> ('a, Error.t) result

(** [validate_required_features ~supported ~required] rejects unknown required features. *)
val validate_required_features
  :  supported:Core.String.Set.t
  -> required:string list
  -> (unit, Error.t) result

(** [validate_limits ~max_depth ~max_bytes json] enforces structural depth and
    encoded-size limits. *)
val validate_limits : max_depth:int -> max_bytes:int -> Jsonaf.t -> (unit, Error.t) result

(** [canonical json] recursively sorts object fields and rejects duplicates. *)
val canonical : Jsonaf.t -> (Jsonaf.t, Error.t) result

(** [canonical_string json] returns the stable encoding of [canonical json]. *)
val canonical_string : Jsonaf.t -> (string, Error.t) result
```

## method_result

[implementation](../../lib/agent_protocol/method_result.ml) · [interface](../../lib/agent_protocol/method_result.mli)

```ocaml
(** Typed successful results for every Protocol 1.0 method. *)

module Server_info : sig
  type t =
    { server_id : Id.Server.t
    ; implementation : Initialize.Implementation.t
    ; protocol_version : Version.t
    ; features : string list
    ; transports : string list
    ; limits : Initialize.Limits.t
    ; unsafe_development_auth : bool
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Session_mutation : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module History_continue : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; continuation : History_edit.Continuation.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module History_edit : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; history_id : History.Id.t
    ; content_revision : History.Content_revision.t
    ; archived_revision : int64
    ; continuation : History_edit.Continuation.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Attach : sig
  type replay =
    | Current
    | Events of Event.Durable.t list
    | Snapshot of Snapshot.t
    | Bounded_snapshot of Jsonaf.t
  [@@deriving sexp]

  type t =
    { attachment : Session.Attachment.t
    ; replay : replay
    ; latest_event_sequence : int64
    ; reclaim_token : string option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Create : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; attachment : Attach.t option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Send_message : sig
  type disposition =
    | Started
    | Deferred
  [@@deriving compare, equal, sexp]

  type t =
    { history_id : History.Id.t
    ; disposition : disposition
    ; operation_id : Id.Operation.t option
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Export : sig
  type t =
    { blob : Blob.Metadata.t
    ; session_revision : int64
    ; latest_event_sequence : int64
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Delete : sig
  type t =
    { session_id : Id.Session.t
    ; deleted_at : Timestamp.t
    ; archive : Blob.Metadata.t option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t =
  | Provider_setup of Provider_operator.Setup_result.t
  | Provider_status of Provider_operator.Status_result.t
  | Provider_login_begin of Provider_operator.Flow_ref.t
  | Provider_login_challenge of Provider_operator.Private_challenge.t
  | Provider_login_cancel of Provider_operator.Flow_result.t
  | Provider_logout of Provider_operator.Logout_result.t
  | Provider_select of Provider_operator.Selection_result.t
  | Provider_configure_environment of Provider_operator.Configuration_result.t
  | Protocol_initialize of Initialize.Response.t
  | Command_receipt of Command_receipt.t
  | Protocol_ping of Ping.Response.t
  | Server_info of Server_info.t
  | Server_health of Health.Response.t
  | Prompt_list of Prompt.t Page.t
  | Prompt_get of Prompt.t
  | Prompt_dependencies_status of Prompt_dependency_selection.Status.t
  | Prompt_dependencies_update of Prompt_dependency_selection.Update_result.t
  | Workspace_list of Workspace.t Page.t
  | Workspace_get of Workspace.t
  | Blob_read of Blob.Chunk.t
  | Session_create of Create.t
  | Session_seed of Session_seed.Result.t
  | Session_list of Session_catalog.t Page.t
  | Session_search of Search_page.t
  | Session_search_navigate of Search_navigation.Response.t
  | Activity_list of Session_activity.t Page.t
  | Session_work of Session_work.t Page.t
  | Session_configuration_get of Session_configuration.t
  | Session_configuration_options of Session_configuration_options.t
  | Session_configuration_update of Session_configuration.t
  | Instructions of (Instruction_control.Result.t[@sexp.opaque])
  | Recovery_enable of (Recovery_window.Scope.t[@sexp.opaque])
  | Recovery_windows of (Recovery_query.Summary.t Page.t[@sexp.opaque])
  | Recovery_history of (Recovery_history_page.t[@sexp.opaque])
  | Recovery_range of (Recovery_text_range.Reply.t[@sexp.opaque])
  | Recovery_asset_read of (Recovery_asset_read.Reply.t[@sexp.opaque])
  | Recovery_context_facts of (Recovery_context_facts.Reply.t[@sexp.opaque])
  | Recovery_status of (Recovery_rollover_control.Status.t[@sexp.opaque])
  | Recovery_rollover of (Recovery_rollover_control.Receipt.t[@sexp.opaque])
  | Recovery_checkpoint_rollover of (Recovery_rollover_control.Receipt.t[@sexp.opaque])
  | Recovery_followup of (Recovery_followup.Reply.t[@sexp.opaque])
  | Recovery_note_shared_read of (Recovery_note_shared_read.Reply.t[@sexp.opaque])
  | Recovery_note_shares of (Recovery_note_share_control.Response.t[@sexp.opaque])
  | Recovery_owned_notes of (Recovery_note_read.Response.t[@sexp.opaque])
  | Recovery_note_delivery of (Recovery_note_delivery_control.Response.t[@sexp.opaque])
  | Goal_query of (Goal_query.Result.t[@sexp.opaque])
  | Goal_control of (Goal_control.Result.t[@sexp.opaque])
  | Recurrence_query of (Recurrence_query.Result.t[@sexp.opaque])
  | Recurrence_control of (Recurrence_control.Result.t[@sexp.opaque])
  | Session_get of Snapshot.t
  | Session_inference_summary of Inference_query.Summary.t
  | Session_inference_observations of Inference_query.Response.t
  | Session_attach of Attach.t
  | Session_attach_observed of Attach.t
  | Session_detach of Mutation_result.t
  | Session_renew_owner of Session.Owner_lease.t * Mutation_result.t
  | Session_start of Session_mutation.t
  | Project_create of Organization_group.Project.t
  | Project_get of Organization_group.Project.t
  | Project_list of Organization_group.Project.t Page.t
  | Project_update of Organization_group.Project.t
  | Project_delete of Organization_result.Project_deleted.t
  | Collection_create of Organization_group.Collection.t
  | Collection_get of Organization_group.Collection.t
  | Collection_list of Organization_group.Collection.t Page.t
  | Collection_update of Organization_group.Collection.t
  | Collection_delete of Organization_result.Collection_deleted.t
  | Session_update_metadata of Session_mutation.t
  | Session_update_organization of Session_mutation.t
  | Session_stop of Session_mutation.t
  | Session_cancel_operation of Session_mutation.t
  | Session_run_start of Run_receipt.t
  | Session_send_message of Send_message.t
  | Session_runs of Run_query.View.t Page.t
  | Session_run of Run_query.Outcome.t
  | Session_run_fresh_query of (Fresh_run.Observation.t[@sexp.opaque])
  | Session_run_fresh_start of (Fresh_run.Outcome.t[@sexp.opaque])
  | Session_pending_inputs of Pending_query.View.t
  | Session_pending_input of Pending_query.Outcome.t
  | Session_cancel_pending_input of Pending_control.Result.t
  | Session_replace_pending_input of Pending_control.Result.t
  | Session_compact of Session_mutation.t
  | Session_edit_history of History_edit.t
  | Session_continue_history of History_continue.t
  | Session_delete_history of Session_mutation.t
  | Session_export of Export.t
  | Session_reset of Session_mutation.t
  | Session_rebuild of Session_mutation.t
  | Session_upgrade_prompt of Session_mutation.t
  | Session_delete of Delete.t
  | Session_retained_delete of Session_lifecycle.Result.t
  | Session_restore of Session_lifecycle.Result.t
  | Session_resume of Session_lifecycle.Result.t
  | Permission_list of Permission.t Page.t
  | Permission_respond of Permission.Respond_result.t
  | Grant_list of Grant.t Page.t
  | Grant_revoke of Grant.Revoke_result.t
  | Audit_read of Audit.t Page.t
  | Job_list of Job.t Page.t
  | Job_get of Job.t
  | Job_cancel of Job.Cancel_result.t
  | Schedule_list of Schedule.t Page.t
  | Schedule_get of Schedule.t
  | Schedule_create of Schedule.Mutation_response.t
  | Schedule_cancel of Schedule.Mutation_response.t
  | Ingress_submit of Ingress.Acknowledgement.t
  | Authoring of (Authoring_wire.Response.t[@sexp.opaque])
[@@deriving sexp]

(** [method_name t] returns the request method associated with [t]. *)
val method_name : t -> string

(** [to_json t] encodes the method-specific result object.
    Private provider challenges require Public.Result authorized projection;
    generic internal encoding raises Invalid_argument without challenge content. *)
val to_json : t -> Jsonaf.t

(** [of_json ~method_ json] decodes the successful result for [method_]. *)
val of_json : method_:string -> Jsonaf.t -> (t, Error.t) result

(** [supported_methods] is the typed success-codec inventory, not a host
    capability or installed handler list. *)
val supported_methods : string list
```

## model_spawn_request

[implementation](../../lib/agent_protocol/model_spawn_request.ml) · [interface](../../lib/agent_protocol/model_spawn_request.mli)

```ocaml
(** Pure shared decoder for the existing [agent_prompt_v1] recipe. Parsing does
    not fetch prompts, credentials or history and grants no model execution. *)
open! Core

type t

val recipe_name : string

(** Preserve the conversation recipe's exact field grammar, first-field
    lookup, defaults and error strings. This syntax-only operation has no
    developer limit and changes no conversation admission behavior. *)
val decode : Jsonaf.t -> (t, string) result

(** Developer admission validates the WHOLE original tree, unique object keys
    and encoded byte count before decoding. Unlike syntax-only [decode], it
    rejects duplicate keys. The Store separately applies its per-job and
    whole-document caps; no capacity or durable mutation occurs here. *)
val admit : Jsonaf.t -> limits:Document_schema.Limits.t -> (t, Protocol_error.t) result

val original : t -> Jsonaf.t
val prompt : t -> string
val input : t -> string
val is_local : t -> bool

module Source_mode : sig
  type t =
    | File
    | Captured
  [@@deriving equal, sexp_of]
end

(** Optional [source_mode] is part of the ONE shared grammar: ["file"] is the
    default, ["captured"] must be explicit and requires [is_local=true]. An
    unknown spelling/type rejects in [decode] before any source effect.
    Existing payloads retain File behavior. A conversation executor without
    captured selected-source custody explicitly refuses Captured rather than
    ignoring it; the developer selected executor may use retained inventory.
    File checks the current original lease even when captured bytes exist.
    The value is a request, not source authority. *)
val source_mode : t -> Source_mode.t

val history_compaction : t -> bool option
val nested_prompt_id : t -> string option
```

## moderator_execution

[implementation](../../lib/agent_protocol/moderator_execution.ml) · [interface](../../lib/agent_protocol/moderator_execution.mli)

```ocaml
(** Durable execution receipts for ordinary moderator events. These are distinct
    from model operations, tool invocations and conversation deliveries. Records
    confer no authority; the actor owns source/checkpoint admission and execution. *)
type phase =
  | Session_start
  | Session_resume
  | Turn_start
  | Message_appended
  | Pre_tool_call
  | Post_tool_response
  | Turn_end
  | Internal_event
[@@deriving equal, sexp]

type job_attempt =
  { job_id : Id.Job.t
  ; attempt : int
  ; deadline : Timestamp.t option [@sexp.option]
  }
[@@deriving equal, sexp]

type context =
  { id : Id.Moderator_execution.t
  ; session_id : Id.Session.t
  ; generation : int
  ; source : Invocation.observer
  ; operation_id : Id.Operation.t option
  ; job : job_attempt option [@sexp.option]
    (** Background tool event provenance. Mutually exclusive with operation_id;
        only an actor-owned claimed job attempt may admit this context. *)
  ; phase : phase
  ; event : Jsonaf.t
    (** Captured engine event data. The actor validates its encoding and phase
        against the selected event; this pure codec only checks JSON bounds. *)
  ; checkpoint_sha256 : string
  ; created_at : Timestamp.t
  }
[@@deriving equal, sexp]

type status =
  | Running
  | Completed of string
  | Failed of Invocation.tool_error
  | Interrupted of string
[@@deriving equal, sexp]

type intent =
  | Pending
  | Waiting_compaction of Id.Operation.t
  | Applied
  | Discarded of string
[@@deriving equal, sexp]

(** Separate disposition for a consumed failed queue head. The original execution
    outcome remains unchanged. Commit this with the resulting checkpoint. *)
type retirement =
  { checkpoint_sha256 : string
  ; reason : string
  }
[@@deriving equal, sexp]

(** Cross-session provenance for a parent policy check of an already admitted
    child invocation. The host must validate the private delegation and actual
    child invocation; these identifiers grant no authority by themselves. *)
type delegation =
  { child_session_id : Id.Session.t
  ; child_generation : int
  ; child_invocation_id : Id.Invocation.t
  ; admission_sha256 : string
  }
[@@deriving equal, sexp]

module Decision : sig
  type t =
    | Approve
    | Reject of string
    | Rewrite_args of Jsonaf.t
    | Redirect of string * Jsonaf.t
  [@@deriving equal, sexp]

  val validate : t -> (unit, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Immutable facts about the consumed queue position. [origin = None] means
    explicitly unavailable original attribution; it is distinct from a receipt
    without a capture. These data grant no execution permission or Run work.
    Source identity and nonnegative ordinal are validated, including on decode. *)
module Queue_occurrence : sig
  (** [Unknown] retains absent historical evidence. [Captured None] records an
      exact head whose producer was unavailable; neither proves unrelatedness. *)
  module Producer : sig
    type t =
      | Unknown
      | Captured of Queue_producer.t option
    [@@deriving equal, sexp]
  end

  type t [@@deriving equal, sexp]

  val create
    :  source:Run_source.t
    -> ordinal:int64
    -> origin:Inference_origin.t option
    -> producer:Producer.t
    -> (t, Error.t) result

  val source : t -> Run_source.t
  val ordinal : t -> int64
  val origin : t -> Inference_origin.t option
  val producer : t -> Producer.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result

  (** Bound the complete retained child to the decoder's 4 KiB/depth8 profile
      and validate its raw producer, including unfamiliar fields, before
      universal projection. *)
  val validate_encoded_capacity : Jsonaf.t -> (unit, Error.t) result
end

type t = private
  { context : context
  ; status : status
  ; requests : Invocation.follow_up option
  ; intent : intent option
  ; compaction_operation_id : Id.Operation.t option
    (** Retained after application/discard for provenance and recovery checks. *)
  ; retirement : retirement option [@sexp.option]
  ; delegation : delegation option [@sexp.option]
  ; decision : Decision.t option [@sexp.option]
  ; queue_occurrence : Queue_occurrence.t option [@sexp.option]
  }
[@@deriving equal, sexp]

val create : context -> (t, Error.t) result

(** Create a Running Internal_event receipt with compatible source/generation,
    no Job or delegation, and an honest optional physical operation drainer.
    The actor must separately prove the exact previous queue head. Codec5
    retains an absent producer; codec6 requires its explicit null/value. New
    claims capture the exact known head producer, without transferring opaque
    Entry extensions. Older codecs remain absent. Existing receipts cannot
    adopt, remove or change the capture, including after terminalization. *)
val create_queued : queue_occurrence:Queue_occurrence.t -> context -> (t, Error.t) result

(** Only pre-tool checks without parent operation/job ownership may carry this
    provenance. Completed checks require a decision in the same receipt as the
    committed parent checkpoint. Failed/interrupted checks carry no decision.
    JSON codec4; ordinary/job receipts keep their existing codec2/3 encoding. *)
val create_delegated : delegation:delegation -> context -> (t, Error.t) result

val validate : t -> (unit, Error.t) result

val complete
  :  ?decision:Decision.t
  -> t
  -> checkpoint_sha256:string
  -> requests:Invocation.follow_up
  -> (t, Error.t) result

val fail : t -> Invocation.tool_error -> (t, Error.t) result
val interrupt : t -> reason:string -> (t, Error.t) result
val retire : t -> checkpoint_sha256:string -> reason:string -> (t, Error.t) result

(** Atomically pair intent transitions with their actual actor scheduling or
    stop transition. Waiting_compaction retains the exact dependent operation. *)
val accept_compaction : t -> operation_id:Id.Operation.t -> (t, Error.t) result

val apply_intent : t -> (t, Error.t) result
val discard_intent : t -> reason:string -> (t, Error.t) result
val validate_transition : previous:t option -> t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## moderator_observer

[implementation](../../lib/agent_protocol/moderator_observer.ml) · [interface](../../lib/agent_protocol/moderator_observer.mli)

```ocaml
(** Immutable moderator source identity. This is selector DATA, not installation
    custody or source access. Invocation keeps its public manifest alias. *)
type t =
  { script_id : string
  ; source_sha256 : string
  }
[@@deriving equal, sexp]
```

## mutation_result

[implementation](../../lib/agent_protocol/mutation_result.ml) · [interface](../../lib/agent_protocol/mutation_result.mli)

```ocaml
(** Revision and durable-event position returned by accepted session mutations. *)

type t =
  { revision : int64
  ; latest_event_sequence : int64
  }
[@@deriving sexp]

(** [to_fields t] encodes fields for embedding in a result object. *)
val to_fields : t -> (string * Jsonaf.t) list

(** [of_fields fields] decodes nonnegative revision and event sequence fields. *)
val of_fields : Json_codec.fields -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## native_goal_action_conversion

[implementation](../../lib/agent_protocol/native_goal_action_conversion.ml) · [interface](../../lib/agent_protocol/native_goal_action_conversion.mli)

```ocaml
(** Pure structural conversion of an OLD Invocation record. The caller supplies
    the bounded raw record only at its declared old schema boundary. This moves
    the complete old Resume DATA into the canonical action envelope; it never
    decodes an intent, issues custody or changes document metadata/hash evidence. *)
val invocation_record : Jsonaf.t -> (Jsonaf.t, Document_schema.Error.t) result

(** Current readers call this before admitting a known record. Even an otherwise
    ignored old alias rejects, so missing canonical DATA cannot silently erase a
    retained command. Unknown unrelated fields remain the carrier's concern. *)
val reject_old_field : Jsonaf.t -> (unit, Document_schema.Error.t) result
```

## operation

[implementation](../../lib/agent_protocol/operation.ml) · [interface](../../lib/agent_protocol/operation.mli)

```ocaml
(** Foreground operation metadata shared by transports and clients. *)

type turn_start_reason =
  | User_submit
  | Moderator_request
  | Idle_followup
  | Recovery_retry
  | Administrative
[@@deriving compare, equal, sexp]

type kind =
  | Turn of turn_start_reason
  | Compaction
[@@deriving compare, equal, sexp]

type state =
  | Starting
  | Running
  | Cancelling
  | Completed
  | Failed of Error.t
  | Cancelled
  | Interrupted of
      { reason : string
      ; retryable : bool
      }
[@@deriving sexp]

type t =
  { id : Id.Operation.t
  ; generation : int
  ; kind : kind
  ; state : state
  ; started_at : Timestamp.t
  ; updated_at : Timestamp.t
  }
[@@deriving sexp]

val is_active : t -> bool

(** [to_json t] encodes an operation summary. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes and validates an operation summary. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## organization_group

[implementation](../../lib/agent_protocol/organization_group.ml) · [interface](../../lib/agent_protocol/organization_group.mli)

```ocaml
(** Host-owned logical organization; never an execution workspace or authority grant.
    Names are nonempty UTF-8 without controls, bounded to 1024 bytes. *)
module Name : sig
  type t [@@deriving equal, sexp]

  val create : string -> (t, Error.t) result
  val to_string : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module type S = sig
  type id [@@deriving equal, sexp]

  type t = private
    { id : id
    ; creator_principal_id : Id.Principal.t
    ; name : Name.t
    ; revision : int64
    ; created_at : Timestamp.t
    ; updated_at : Timestamp.t
    }
  [@@deriving equal, sexp]

  val create
    :  id:id
    -> creator_principal_id:Id.Principal.t
    -> name:Name.t
    -> revision:int64
    -> created_at:Timestamp.t
    -> updated_at:Timestamp.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Project : S with type id = Id.Project.t
module Collection : S with type id = Id.Collection.t
```

## organization_request

[implementation](../../lib/agent_protocol/organization_request.ml) · [interface](../../lib/agent_protocol/organization_request.mli)

```ocaml
(** CRUD requests are host-qualified. The initialized connection host must match.
    Updates/deletes require a nonnegative expected revision and a bounded key.
    List order is created_at ascending, then typed ID ascending. *)
module Create : sig
  type t =
    { host_id : Id.Server.t
    ; name : Organization_group.Name.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module List : sig
  type t =
    { host_id : Id.Server.t
    ; creator_principal_id : Id.Principal.t option
    ; page : Page.Request.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module type S = sig
  type id [@@deriving sexp]

  module Get : sig
    type t =
      { host_id : Id.Server.t
      ; id : id
      }
    [@@deriving sexp]

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Update : sig
    type t =
      { host_id : Id.Server.t
      ; id : id
      ; expected_revision : int64
      ; name : Organization_group.Name.t
      ; idempotency_key : Idempotency_key.t
      }
    [@@deriving sexp]

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  module Delete : sig
    type t =
      { host_id : Id.Server.t
      ; id : id
      ; expected_revision : int64
      ; idempotency_key : Idempotency_key.t
      }
    [@@deriving sexp]

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end
end

module Project : S with type id = Id.Project.t
module Collection : S with type id = Id.Collection.t
```

## organization_result

[implementation](../../lib/agent_protocol/organization_result.ml) · [interface](../../lib/agent_protocol/organization_result.mli)

```ocaml
(** Exact organization mutation results; deletion retains the ID forever. *)
module Project_deleted : sig
  type t = private
    { id : Id.Project.t
    ; revision : int64
    ; deleted_at : Timestamp.t
    }
  [@@deriving equal, sexp]

  val create
    :  id:Id.Project.t
    -> revision:int64
    -> deleted_at:Timestamp.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Collection_deleted : sig
  type t = private
    { id : Id.Collection.t
    ; revision : int64
    ; deleted_at : Timestamp.t
    }
  [@@deriving equal, sexp]

  val create
    :  id:Id.Collection.t
    -> revision:int64
    -> deleted_at:Timestamp.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t =
  | Project_created of Organization_group.Project.t
  | Project_updated of Organization_group.Project.t
  | Project_deleted of Project_deleted.t
  | Collection_created of Organization_group.Collection.t
  | Collection_updated of Organization_group.Collection.t
  | Collection_deleted of Collection_deleted.t
[@@deriving equal, sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## page

[implementation](../../lib/agent_protocol/page.ml) · [interface](../../lib/agent_protocol/page.mli)

```ocaml
(** Opaque cursor pagination shared by list methods. *)

module Cursor : sig
  type t [@@deriving compare, equal, sexp]

  (** [of_string encoded] validates a nonempty opaque cursor. *)
  val of_string : string -> (t, Error.t) result

  (** [to_string t] returns the opaque cursor bytes. *)
  val to_string : t -> string

  (** [of_json json] decodes a cursor string. *)
  val of_json : Jsonaf.t -> (t, Error.t) result

  (** [to_json t] encodes a cursor string. *)
  val to_json : t -> Jsonaf.t
end

module Request : sig
  type t =
    { limit : int
    ; cursor : Cursor.t option
    }
  [@@deriving sexp]

  (** [create ~limit ?cursor ()] creates a page request with a positive limit. *)
  val create : limit:int -> ?cursor:Cursor.t -> unit -> (t, Error.t) result

  (** [to_fields t] encodes request fields for embedding in method parameters. *)
  val to_fields : t -> (string * Jsonaf.t) list

  (** [of_fields fields] decodes [limit] and optional [cursor]. *)
  val of_fields : Json_codec.fields -> (t, Error.t) result

  (** [to_json t] encodes a page request object. *)
  val to_json : t -> Jsonaf.t

  (** [of_json json] decodes a page request object. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type 'a t =
  { items : 'a list
  ; next_cursor : Cursor.t option
  }
[@@deriving sexp]

(** [to_json encode_item t] encodes a page response. *)
val to_json : ('a -> Jsonaf.t) -> 'a t -> Jsonaf.t

(** [of_json decode_item json] decodes a page response. *)
val of_json : (Jsonaf.t -> ('a, Error.t) result) -> Jsonaf.t -> ('a t, Error.t) result
```

## pending_control

[implementation](../../lib/agent_protocol/pending_control.ml) · [interface](../../lib/agent_protocol/pending_control.mli)

```ocaml
(** Controls for one still-pending occurrence. The authenticated submitting
    principal is captured by the host, never supplied in request parameters.
    Current writer/transcript authority and persisted submitting ownership must
    both permit the mutation. These requests grant neither provider interruption
    nor canonical-history deletion authority. *)
module Cancel_request : sig
  type t = private
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_generation : int
    ; expected_pending_revision : Pending_input.Revision.t
    ; history_id : History.Id.t
    ; expected_content_revision : History.Content_revision.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val create
    :  session_id:Id.Session.t
    -> attachment_id:Id.Attachment.t
    -> expected_generation:int
    -> expected_pending_revision:Pending_input.Revision.t
    -> history_id:History.Id.t
    -> expected_content_revision:History.Content_revision.t
    -> idempotency_key:Idempotency_key.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Replace_request : sig
  type t = private
    { target : Cancel_request.t
    ; text : string
    }
  [@@deriving sexp]

  (** Validates bounded UTF-8 text using the shared canonical edit contract.
      Empty text is valid. Host admission separately rejects non-plain targets. *)
  val create : target:Cancel_request.t -> text:string -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Result : sig
  type t =
    { pending_revision : Pending_input.Revision.t
    ; outcome : Pending_query.Outcome.t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  (** An adopted winner returns its actual public canonical occurrence; it is
      never cancelled or edited by this result. Unknown/expired outcomes remain
      unavailable and confer no retry permission. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## pending_input

[implementation](../../lib/agent_protocol/pending_input.ml) · [interface](../../lib/agent_protocol/pending_input.mli)

```ocaml
(** Pending input extends the existing durable deferred history queue. It grants
    no writer, scheduler or provider authority. All constructors and decoders
    validate generation, occurrence identity and temporal binding. *)
module Revision : sig
  type t [@@deriving compare, equal, sexp]

  val zero : t
  val of_int64 : int64 -> (t, Error.t) result
  val to_int64 : t -> int64
  val succ : t -> (t, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Timing : sig
  type t =
    | Safe_boundary
    | After_current_operation
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Terminal_proof : sig
  (** Bounded proof of the actual matching terminal root operation. Retains its
      typed identity/generation/outcome, never raw failure or interruption prose. *)
  type t [@@deriving equal, sexp]

  val of_operation : Operation.t -> (t, Error.t) result
  val operation_id : t -> Id.Operation.t
  val generation : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Binding : sig
  type t = private
    | Safe_boundary
    | Await_idle
    | After_root of
        { operation_id : Id.Operation.t
        ; generation : int
        ; terminal : Terminal_proof.t option
        }
  [@@deriving equal, sexp]

  (** Validated payload-free safe binding for authored/legacy entries. Admission
      still validates generation and complete wrapper ownership independently. *)
  val safe_boundary : t

  (** Capture only an actual active Turn root. Compaction or no root waits for
      safe idle admission; the client cannot supply an inferred operation ID. *)
  val create
    :  Timing.t
    -> generation:int
    -> operation:Operation.t option
    -> (t, Error.t) result

  (** Only an exact matching terminal proof releases an after-root barrier.
      Unrelated terminal operations leave the binding unchanged. *)
  val release : t -> Terminal_proof.t -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t [@@deriving equal, sexp]

val create
  :  entry:History.entry
  -> generation:int
  -> binding:Binding.t
  -> (t, Error.t) result

val entry : t -> History.entry
val history_id : t -> History.Id.t
val generation : t -> int
val binding : t -> Binding.t
val with_binding : t -> Binding.t -> (t, Error.t) result
val with_entry : t -> History.entry -> (t, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## pending_query

[implementation](../../lib/agent_protocol/pending_query.ml) · [interface](../../lib/agent_protocol/pending_query.mli)

```ocaml
(** Authorized nonactivating inspection of pending input. The host enforces
    current session/transcript visibility and page bounds before reading. Private
    stored ownership, custody and raw operation errors are never projected. *)
module Request : sig
  type t = private
    { session_id : Id.Session.t
    ; page : Page.Request.t
    }
  [@@deriving sexp]

  val create : session_id:Id.Session.t -> page:Page.Request.t -> (t, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Lookup_request : sig
  type t =
    { session_id : Id.Session.t
    ; history_id : History.Id.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Retirement_reason : sig
  type t =
    | Source_reset
    | Source_replaced
    | Canonical_history_retired
  [@@deriving equal, sexp]
end

module Item : sig
  type t = private
    { history : Public_history.t
    ; generation : int
    ; binding : Pending_input.Binding.t
    }
  [@@deriving sexp]

  (** Projection of the known timing and an already authorized public history
      occurrence. Never grants permission to reconstruct canonical input. *)
  val create
    :  history:Public_history.t
    -> generation:int
    -> binding:Pending_input.Binding.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Outcome : sig
  (** [Adopted.current=None] means the retained adoption is known but no current
      canonical occurrence is available. It never claims the input was rejected.
      [Unavailable] includes expired disposition evidence and unknown identity;
      it is never permission to replay the original submission. *)
  type t = private
    | Pending of Item.t
    | Adopted of
        { history_id : History.Id.t
        ; admitted_content_revision : History.Content_revision.t
        ; current : Public_history.t option
        }
    | Cancelled of History.Id.t
    | Retired of History.Id.t * Retirement_reason.t
    | Unavailable of History.Id.t
  [@@deriving sexp]

  val pending : Item.t -> t

  val adopted
    :  history_id:History.Id.t
    -> admitted_content_revision:History.Content_revision.t
    -> current:Public_history.t option
    -> (t, Error.t) result

  val cancelled : History.Id.t -> t
  val retired : History.Id.t -> reason:Retirement_reason.t -> t
  val unavailable : History.Id.t -> t
  val history_id : t -> History.Id.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module View : sig
  type t = private
    { pending_revision : Pending_input.Revision.t
    ; page : Item.t Page.t
    }
  [@@deriving sexp]

  val create
    :  pending_revision:Pending_input.Revision.t
    -> page:Item.t Page.t
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## permission

[implementation](../../lib/agent_protocol/permission.ml) · [interface](../../lib/agent_protocol/permission.mli)

```ocaml
(** Durable tool-authorization requests and compare-and-set responses. *)

type state =
  | Pending
  | Approved
  | Denied
  | Expired
  | Cancelled
[@@deriving compare, equal, sexp]

type choice =
  | Approve_once
  | Approve_session
  | Approve_prefix
  | Durable_exact
  | Deny
[@@deriving compare, equal, sexp]

(** An operation-owned legacy request or a request from an actual persisted
    tool invocation. Invocation ownership does not require a model operation. *)
type owner =
  | Operation of Id.Operation.t
  | Invocation of Id.Invocation.t
[@@deriving equal, sexp]

type t =
  { id : Id.Permission.t
  ; session_id : Id.Session.t
  ; generation : int
  ; owner : owner
  ; call_id : string
  ; tool_name : string
  ; runtime_identity : string option
  ; invocation_display : string
  ; rationale : string option
  ; effects : string list
  ; choices : choice list
  ; created_at : Timestamp.t
  ; expires_at : Timestamp.t option
  ; state : state
  ; resolution : resolution option
  }
[@@deriving sexp]

and resolution =
  { choice : choice
  ; principal_id : Id.Principal.t option
  ; resolved_at : Timestamp.t
  ; reason : string option
  }
[@@deriving sexp]

module Resolution : sig
  type t = resolution [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

val to_json : t -> Jsonaf.t

(** Accept legacy [operation_id] or [invocation_id], exactly one. The S-expression
    reader also accepts the old [operation_id] record field. *)
val of_json : Jsonaf.t -> (t, Error.t) result

module List_request : sig
  type t =
    { session_id : Id.Session.t
    ; page : Page.Request.t
    ; state : state option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Respond_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; permission_id : Id.Permission.t
    ; permission_generation : int
    ; choice : choice
    ; reason : string option
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Respond_result : sig
  type nonrec t =
    { permission : t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## ping

[implementation](../../lib/agent_protocol/ping.ml) · [interface](../../lib/agent_protocol/ping.mli)

```ocaml
(** Protocol liveness request and readiness response. *)

module Request : sig
  type t = { payload : Jsonaf.t option } [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Response : sig
  type t =
    { payload : Jsonaf.t option
    ; server_time : Timestamp.t
    ; ready : bool
    ; draining : bool
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## principal

[implementation](../../lib/agent_protocol/principal.ml) · [interface](../../lib/agent_protocol/principal.mli)

```ocaml
(** Authenticated identity and authorization summary. *)

type t =
  { id : Id.Principal.t
  ; authentication_kind : string
  ; scopes : Scope.Set.t
  ; attributes : (string * string) list
  }
[@@deriving sexp]

(** [create ~id ~authentication_kind ~scopes ~attributes] creates a principal.
    Authentication kinds use lowercase dotted identifiers and attribute keys
    must be unique and nonempty. *)
val create
  :  id:Id.Principal.t
  -> authentication_kind:string
  -> scopes:Scope.Set.t
  -> attributes:(string * string) list
  -> (t, Error.t) result

(** [has_scope t scope] reports whether [t] carries [scope]. *)
val has_scope : t -> Scope.t -> bool

(** [to_json t] encodes the transport-safe principal summary. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes a principal summary. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## projection_codec

[implementation](../../lib/agent_protocol/projection_codec.ml) · [interface](../../lib/agent_protocol/projection_codec.mli)

```ocaml
(** Shared admission boundary for protocol 2 transcript envelopes. *)
val limits : Document_schema.Limits.t

val validate : Jsonaf.t -> (unit, Error.t) result
val string_result : ('a, string) result -> ('a, Error.t) result
val optional : string -> 'a option -> ('a -> Jsonaf.t) -> (string * Jsonaf.t) list
```

## prompt

[implementation](../../lib/agent_protocol/prompt.ml) · [interface](../../lib/agent_protocol/prompt.mli)

```ocaml
(** Transport projections for configured ChatMD prompts. *)

type availability =
  | Available
  | Unavailable of { reason : string }
[@@deriving compare, equal, sexp]

type t =
  { id : Id.Prompt_definition.t
  ; name : string
  ; description : string option
  ; enabled : bool
  ; availability : availability
  ; current_revision : Id.Prompt_revision.t option
  ; allowed_workspaces : Id.Workspace_definition.t list
  ; permission_profile : string
  ; runtime_policy : string option
  }
[@@deriving sexp]

(** [to_json t] encodes a path-redacted prompt summary. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes a prompt summary. *)
val of_json : Jsonaf.t -> (t, Error.t) result

module List_request : sig
  type t =
    { page : Page.Request.t
    ; enabled : bool option
    ; available : bool option
    }
  [@@deriving sexp]

  (** [to_json t] encodes prompt-list filters and pagination. *)
  val to_json : t -> Jsonaf.t

  (** [of_json json] decodes prompt-list filters and pagination. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Get_request : sig
  type t = { prompt_id : Id.Prompt_definition.t } [@@deriving sexp]

  (** [to_json t] encodes a prompt lookup request. *)
  val to_json : t -> Jsonaf.t

  (** [of_json json] decodes a prompt lookup request. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## prompt_dependency_selection

[implementation](../../lib/agent_protocol/prompt_dependency_selection.ml) · [interface](../../lib/agent_protocol/prompt_dependency_selection.mli)

```ocaml
open! Core
module Error = Protocol_error

(** Bounded operator control of the host's installed dependency selection.
    These values contain no source authority, repository/pin overrides or native
    paths. Both methods require [configuration.admin]; construction grants none. *)
module Generation : sig
  type t [@@deriving compare, equal, sexp]

  (** Nonnegative generation of the actual persisted dependency-history index. *)
  val of_int : int -> (t, Error.t) Result.t

  val to_int : t -> int
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
  val to_json : t -> Jsonaf.t
end

module Status_request : sig
  (** The status method accepts exactly an empty JSON object. *)
  val of_json : Jsonaf.t -> (unit, Error.t) Result.t

  val to_json : unit -> Jsonaf.t
end

module Status : sig
  module History : sig
    type t =
      | Tracked of Generation.t
      | Missing
      | Invalid
    [@@deriving equal, sexp]
  end

  module Publication : sig
    type t =
      | Available
      | Busy
      | Uncertain
      | Closed
    [@@deriving equal, sexp]
  end

  type t =
    { history : History.t
    ; publication : Publication.t
    }
  [@@deriving equal, sexp]

  (** Last installed history and current admission state. Busy/Uncertain do not
      establish the generation currently on disk or authorize a new acquisition.
      A read neither repairs missing history nor retries publication. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Update_request : sig
  type t [@@deriving equal, sexp]

  (** Admit 1..1024 distinct typed definition IDs, then canonicalize typed-ID
      ordering. Count admission precedes derived allocations. Unknown/disabled
      targets and expected-generation affinity remain actual host checks before
      acquisition. The bounded existing key identifies this exact mutation. *)
  val create
    :  definitions:Id.Prompt_definition.t list
    -> expected_generation:Generation.t
    -> idempotency_key:Idempotency_key.t
    -> (t, Error.t) Result.t

  val definitions : t -> Id.Prompt_definition.t list
  val expected_generation : t -> Generation.t
  val idempotency_key : t -> Idempotency_key.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Update_result : sig
  module Target : sig
    type outcome =
      | Ready of Id.Prompt_revision.t
      | Unavailable of { reason : string }
    [@@deriving equal, sexp]

    type t =
      { definition_id : Id.Prompt_definition.t
      ; outcome : outcome
      }
    [@@deriving equal, sexp]
  end

  type t [@@deriving equal, sexp]

  (** Exactly one installed index transition: next generation is previous + 1,
      checked without overflow. Admit 1..1024 distinct target IDs and canonicalize
      their order. Unavailable reasons must be nonempty, NUL-free and <=4096 UTF-8
      bytes; the host supplies redacted diagnostics, never raw credentials/paths.
      Publication success does not claim all targets' fresh sources were usable:
      unavailable targets retain their previous successful dependency history. *)
  val create
    :  previous_generation:Generation.t
    -> generation:Generation.t
    -> targets:Target.t list
    -> (t, Error.t) Result.t

  val previous_generation : t -> Generation.t
  val generation : t -> Generation.t
  val targets : t -> Target.t list

  (** Validate the exact target set and previous generation against the request;
      clients reject a successful response that describes another mutation. *)
  val matches_request : t -> Update_request.t -> bool

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end
```

## protocol_error

[implementation](../../lib/agent_protocol/protocol_error.ml) · [interface](../../lib/agent_protocol/protocol_error.mli)

```ocaml
(** Stable errors exposed by the Ochat agent protocol. *)

open Core

type code =
  | Invalid_request
  | Method_not_found
  | Unauthenticated
  | Permission_denied
  | Session_not_found
  | Prompt_not_found
  | Workspace_not_found
  | Organization_not_found
  | Invalid_state
  | Already_resolved
  | Resource_limit
  | Workspace_unavailable
  | Prompt_unavailable
  | Manifest_unauthorized
  | Approval_required
  | Idempotency_conflict
  | Snapshot_required
  | Operation_not_found
  | Persistence_error
  | Interrupted
  | Conflict
  | Pending_input_conflict
  | Internal_error
  | Incompatible_protocol
  | Cursor_expired
  | Blob_unavailable
  | Lease_stale
  | Configuration_invalid
  | Store_locked
  | Store_schema_too_new
  | Migration_required
  | Journal_corrupt
  | Server_shutting_down
  | Command_queue_full
[@@deriving compare, equal, sexp]

type t =
  { code : code
  ; message : string
  ; retryable : bool
  ; data : Jsonaf.t
  }
[@@deriving sexp]

(** [create code ~message ~retryable ?data ()] creates a transport-safe error. *)
val create : code -> message:string -> retryable:bool -> ?data:Jsonaf.t -> unit -> t

(** [invalid_request ?data message] creates a non-retryable invalid-request error. *)
val invalid_request : ?data:Jsonaf.t -> string -> t

(** [code_to_string code] returns the stable wire representation of [code]. *)
val code_to_string : code -> string

(** [code_of_string value] parses a stable error code. *)
val code_of_string : string -> (code, t) result

(** [to_json t] encodes [t] using the stable protocol field names. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes a protocol error and rejects duplicate required fields. *)
val of_json : Jsonaf.t -> (t, t) result
```

## provider_operator

[implementation](../../lib/agent_protocol/provider_operator.ml) · [interface](../../lib/agent_protocol/provider_operator.mli)

```ocaml
open! Core

type protocol_error = Protocol_error.t

(** Nonsecret provider administration DTOs. No filesystem paths, credential bytes,
    arbitrary environment names, or inferred login authority occur in requests. *)
module Profile_id : sig
  type t [@@deriving compare, equal, sexp]

  val of_string : string -> (t, protocol_error) result
  val to_string : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Source_id : module type of Profile_id
module Flow_id : module type of Profile_id
module Revision : module type of Profile_id

module Limits : sig
  type t

  val create
    :  max_flows:int
    -> max_profiles:int
    -> max_flow_seconds:int
    -> (t, protocol_error) result

  val default : t
  val max_flows : t -> int
  val max_profiles : t -> int
  val max_flow_seconds : t -> int
end

module Operation : sig
  type t =
    | Setup
    | Status
    | Login
    | Challenge
    | Cancel
    | Logout
    | Select
    | Configure_environment
  [@@deriving equal, sexp]
end

module Error : sig
  type t =
    | Denied
    | Missing_profile
    | Invalid_request
    | Busy
    | Closed
    | Flow_expired
    | Flow_interrupted
    | Challenge_unavailable
    | Observation_changed
    | Submission_uncertain
    | Network
    | Account_denied
    | Model_denied
    | Store_unavailable
    | Unsupported
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Login_mode : sig
  type t =
    | Browser
    | Device
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

(** Qualified provider status and observed forms of the existing status, login,
    and logout methods. A feature selection does not authorize any operation. *)
val observed_feature : string

(** Nonsecret identity of a configured profile binding in one registry incarnation. *)
module Binding_revision : sig
  type t [@@deriving equal, sexp]

  val of_string : string -> (t, protocol_error) result
end

(** A nonsecret credential anchor. An absent binding has neither an epoch nor
    a revision; a known binding can have an epoch without active credentials.
    This value conveys no authority. *)
module Observation : sig
  type t = private
    { server_id : Id.Server.t
    ; profile : Profile_id.t
    ; binding_revision : Binding_revision.t
    ; auth_epoch : int64 option
    ; credential_revision : Revision.t option
    }
  [@@deriving sexp]

  val create
    :  server_id:Id.Server.t
    -> profile:Profile_id.t
    -> binding_revision:Binding_revision.t
    -> auth_epoch:int64 option
    -> credential_revision:Revision.t option
    -> (t, protocol_error) result

  val changed_error : protocol_error
  val is_changed_error : protocol_error -> bool
end

module Access : sig
  type t =
    { binding_revision : Binding_revision.t
    ; login_modes : Login_mode.t list
    ; challenge : bool
    ; cancel : bool
    ; logout : bool
    ; select : bool
    }
  [@@deriving sexp]
end

module Flow_ref : sig
  type t =
    { server_id : Id.Server.t
    ; profile : Profile_id.t
    ; flow_id : Flow_id.t
    ; expires_at : Timestamp.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Flow_result : sig
  type phase =
    | Pending
    | Completed
    | Failed of Error.t
    | Cancelled
    | Interrupted
    | Expired
  [@@deriving equal, sexp]

  type t =
    { flow : Flow_ref.t
    ; phase : phase
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Private_challenge : sig
  (** Secret-bearing owner-only live challenge. Debug sexp is always redacted;
      sexp decoding is forbidden. Never store in receipts, events, audit or status. *)
  type t [@@deriving sexp]

  val browser : authorization_uri:Uri.t -> (t, protocol_error) result
  val device : verification_uri:Uri.t -> user_code:string -> (t, protocol_error) result
  val with_browser_uri : t -> f:(Uri.t -> 'a) -> 'a option

  val with_device_prompt
    :  t
    -> f:(verification_uri:Uri.t -> user_code:string -> 'a)
    -> 'a option

  module Authorized_transport : sig
    (** Only after current scope AND exact flow ownership/expiry authorization. *)
    val to_json : t -> Jsonaf.t

    val of_json : Jsonaf.t -> (t, protocol_error) result
  end
end

module Setup_request : sig
  type t = { idempotency_key : Idempotency_key.t } [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

(** Setup revision is the nonsecret host registry incarnation, not the default
    selection revision. Selection CAS comes only from Status_result.selection. *)
module Setup_result : sig
  type t =
    { server_id : Id.Server.t
    ; revision : Revision.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Status_request : sig
  type t = { profile : Profile_id.t option } [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Selection_result : sig
  type t =
    { profile : Profile_id.t
    ; revision : Revision.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Status_result : sig
  type availability =
    | Missing
    | Configured
    | Disabled
    | Renewal_required
    | Renewal_uncertain
    | Secret_unavailable
    | Store_unavailable
  [@@deriving equal, sexp]

  type failure =
    | Network
    | Account_denied
    | Model_denied
    | Submission_uncertain
  [@@deriving equal, sexp]

  type profile =
    { profile : Profile_id.t
    ; account : string option
    ; availability : availability
    ; last_failure : failure option
    ; auth_epoch : int64 option
    ; credential_revision : Revision.t option
    ; access : Access.t option
    }
  [@@deriving sexp]

  type t =
    { server_id : Id.Server.t
    ; setup_required : bool
    ; profiles : profile list
    ; flows : Flow_result.t list
    ; selection : Selection_result.t option
    }
  [@@deriving sexp]

  (** Returns an anchor only for a visible row of observed status. *)
  val observation : t -> profile:Profile_id.t -> Observation.t option

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Login_request : sig
  type t =
    { profile : Profile_id.t
    ; mode : Login_mode.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Challenge_request : sig
  type t = { flow : Flow_ref.t } [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Cancel_request : sig
  type t =
    { flow : Flow_ref.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Logout_request : sig
  type t =
    { profile : Profile_id.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

(** Explicit negotiated forms share the legacy wire method names and result
    shapes. Strict legacy decoders reject the observed parameter shape. *)
module Observed_request : sig
  type t = private
    | Status of Status_request.t
    | Login of
        { observation : Observation.t
        ; mode : Login_mode.t
        ; idempotency_key : Idempotency_key.t
        }
    | Logout of
        { observation : Observation.t
        ; idempotency_key : Idempotency_key.t
        }
  [@@deriving sexp]

  val status : Status_request.t -> t

  val login
    :  Observation.t
    -> mode:Login_mode.t
    -> idempotency_key:Idempotency_key.t
    -> (t, protocol_error) result

  val logout
    :  Observation.t
    -> idempotency_key:Idempotency_key.t
    -> (t, protocol_error) result

  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : method_:string -> Jsonaf.t -> (t, protocol_error) result
end

module Logout_result : sig
  type drain =
    | Drained
    | Pending
  [@@deriving equal, sexp]

  type t =
    { profile : Profile_id.t
    ; auth_epoch : int64
    ; drain : drain
    ; cleanup_pending : bool
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Select_request : sig
  type t =
    { profile : Profile_id.t
    ; expected_revision : Revision.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Environment_request : sig
  type t =
    { profile : Profile_id.t
    ; source : Source_id.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end

module Configuration_result : sig
  type t =
    { profile : Profile_id.t
    ; auth_epoch : int64
    ; revision : Revision.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, protocol_error) result
end
```

## public

[implementation](../../lib/agent_protocol/public.ml) · [interface](../../lib/agent_protocol/public.mli)

```ocaml
(** Explicit public read boundary. Private snapshot/history/event/result types
    also serve durable storage and must not be changed to redact a client view. *)
module History = Public_history

module Snapshot = Public_snapshot
module Durable = Public_durable_event
module Result = Public_result
```

## public_durable_event

[implementation](../../lib/agent_protocol/public_durable_event.ml) · [interface](../../lib/agent_protocol/public_durable_event.mli)

```ocaml
(** Typed public durable events. Hidden entries preserve sequence slots without
    exposing content. Internal events and their persistence codecs stay intact. *)
module Shared_payload : sig
  type t [@@deriving sexp_of]

  (** Exhaustive admission of the shared, non-history payload alternatives.
      Rejects all history variants and the untyped internal moderator overlay.
      Native children pass the same domain codec admission as received payloads.
      Optional replacement/status fields are projected separately. *)
  val of_internal : Event.Durable.Payload.t -> (t, Error.t) result

  val value : t -> Event.Durable.Payload.t
end

type overlay =
  { effective_history : Public_history.Window.t option
  ; halted : bool
  ; halt_reason : string option
  }
[@@deriving sexp_of]

type payload =
  | History_message_deferred of Public_history.t
  | History_appended of Public_history.t list
  | Bounded_append of
      { entries : Public_history.t list
      ; discard_previous : bool
      ; deferred_entries : Public_history.t list
      }
  | History_replaced of Public_history.Window.t
  | Moderator_overlay_changed of overlay
  | Shared of Shared_payload.t
[@@deriving sexp_of]

type body =
  | Full of payload
  | Filtered of payload
  | Hidden
[@@deriving sexp_of]

type t = private
  { session_id : Id.Session.t
  ; sequence : int64
  ; revision : int64
  ; timestamp : Timestamp.t
  ; kind : Event.Durable.kind
  ; body : body
  ; instruction_status : Instruction_status.t option
  ; extension_status : Extension_status.t list option
  ; replacement_snapshot : Public_snapshot.t option
  }
[@@deriving sexp_of]

(** Copies only the event envelope. Checks kind, counters, payload session
    ownership and replacement anchors. Extension summaries are unique, validated
    and cannot name a future generation of their session update. Hidden events
    must contain neither status nor snapshot extras. Instruction status is an optional
    counts-only [Session_updated] extra, never an authorization or activation proof.
    If a replacement snapshot and extra are both present, the snapshot must carry
    the same Some status; an absent extra leaves the replacement value intact. *)
val of_internal_envelope
  :  Event.Durable.t
  -> body:body
  -> instruction_status:Instruction_status.t option
  -> extension_status:Extension_status.t list option
  -> replacement_snapshot:Public_snapshot.t option
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val to_notification : t -> Envelope.t
```

## public_history

[implementation](../../lib/agent_protocol/public_history.ml) · [interface](../../lib/agent_protocol/public_history.mli)

```ocaml
(** Read-only history projections. Public views never authorize canonical input
    or a history edit. Full payloads retain their immutable neutral evidence;
    visible and redacted bodies cannot be converted back into canonical entries. *)

module Visible : sig
  type part =
    | Text of string
    | Refusal of string
    | Image of
        { uri : string
        ; detail : string History_entry.Payload.Presence.t
        }
    | Redacted_part of { kind : string }
  [@@deriving equal, sexp_of]

  type t = private
    | Message of
        { form : History_entry.Payload.Semantic.message_form
        ; role : History_entry.Payload.Role.t
        ; content : part list
        ; phase : string History_entry.Payload.Presence.t
        }
    | Reasoning of { readable_summary : string list }
  [@@deriving equal, sexp_of]

  (** Whitelist known readable fields. Arbitrary raw content, annotations,
      logprobs and provider metadata are never copied. Unknown message parts keep
      only their position and structural kind. Other semantic families return
      [None], requiring explicit redaction. *)
  val of_semantic : History_entry.Payload.Semantic.t -> t option

  val header : t -> Transcript.Header.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Redaction : sig
  type t = private { disclosed_header : Transcript.Header.t option }
  [@@deriving equal, sexp_of]

  (** A structural header may be disclosed independently of content. *)
  val create : disclosed_header:Transcript.Header.t option -> t
end

type body =
  | Full of History_entry.Payload.t
  | Visible of Visible.t
  | Redacted of Redaction.t
  | Oversized of { encoded_bytes : int }
[@@deriving sexp_of]

type t = private
  { id : History.Id.t
  ; content_revision : History.Content_revision.t
  ; provenance : History.provenance
  ; body : body
  }
[@@deriving sexp_of]

(** The optional subscriber budget can admit an oversized identity after
    validating the principal's projected body. *)
val full
  :  ?budget:History_budget.t
  -> ?content_revision:History.Content_revision.t
  -> History_entry.t
  -> provenance:History.provenance
  -> (t, Error.t) result

val visible
  :  ?budget:History_budget.t
  -> ?content_revision:History.Content_revision.t
  -> History.Id.t
  -> provenance:History.provenance
  -> Visible.t
  -> (t, Error.t) result

val redacted
  :  ?budget:History_budget.t
  -> ?content_revision:History.Content_revision.t
  -> History.Id.t
  -> provenance:History.provenance
  -> Redaction.t
  -> (t, Error.t) result

(** Preserves the item identity and provenance while withholding a body
    whose principal-projected encoding cannot fit the admitted budget. *)
val oversized : t -> encoded_bytes:int -> (t, Error.t) result

val header : t -> Transcript.Header.t option
val full_payload : t -> History_entry.Payload.t option

(** Exact full-payload JSON comparison retains field order and numeric spelling. *)
val equal : t -> t -> bool

(** Reject repeated host IDs within a public history sequence. *)
val validate_unique_ids : t list -> (unit, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

module Window : sig
  type entry = t

  type t =
    { entries : entry list
    ; previous_cursor : Page.Cursor.t option
    ; next_cursor : Page.Cursor.t option
    ; reached_start : bool
    ; reached_end : bool
    ; structurally_complete : bool
    }
  [@@deriving sexp_of]

  (** Checks complete envelope bounds and unique host identities. *)
  val validate : t -> (unit, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## public_result

[implementation](../../lib/agent_protocol/public_result.ml) · [interface](../../lib/agent_protocol/public_result.mli)

```ocaml
(** Public success values. Only get/create/attach replace private inline history
    containers. The internal Method_result codec remains the durable receipt
    codec; projecting a result never changes a cached internal success. *)
module Non_history : sig
  type t [@@deriving sexp_of]

  (** Exhaustive method whitelist excluding get/create/attach. This excludes
      inline snapshot/history containers, not authority or disclosure: an export
      result can still reference an artifact containing history. *)
  val of_internal : Method_result.t -> (t, Error.t) result

  val value : t -> Method_result.t
end

module Attach : sig
  type replay =
    | Current
    | Events of Public_durable_event.t list
    | Snapshot of Public_snapshot.t
    | Bounded_snapshot of
        { snapshot : Public_snapshot.t
        ; budget : History_budget.t
        }
  [@@deriving sexp_of]

  type t =
    { attachment : Session.Attachment.t
    ; replay : replay
    ; latest_event_sequence : int64
    ; reclaim_token : string option
    }
  [@@deriving sexp_of]

  val replay_to_json : replay -> Jsonaf.t
  val replay_of_json : Jsonaf.t -> (replay, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Create : sig
  type t =
    { session : Session.t
    ; mutation : Mutation_result.t
    ; attachment : Attach.t option
    }
  [@@deriving sexp_of]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t =
  | Private_provider_challenge of Provider_operator.Private_challenge.t
  | Session_get of Public_snapshot.t
  | Session_attach of Attach.t
  | Session_attach_observed of Attach.t
  | Session_create of Create.t
  | Non_history of Non_history.t
[@@deriving sexp_of]

val method_name : t -> string
val to_json : t -> Jsonaf.t
val of_json : method_:string -> Jsonaf.t -> (t, Error.t) result

(** Checks complete response bounds and the same container and child invariants
    as wire admission. Validation retains the original result unchanged. *)
val validate : t -> (unit, Error.t) result
```

## public_snapshot

[implementation](../../lib/agent_protocol/public_snapshot.ml) · [interface](../../lib/agent_protocol/public_snapshot.mli)

```ocaml
(** Validated client read state, separate from the persisted internal snapshot.
    These fields and their codecs do not change session storage version 1. *)
module Fields : sig
  type t =
    { session : Session.t
    ; lifecycle : Session_lifecycle.Observation.t option [@sexp.option]
    ; canonical_history : Public_history.Window.t
    ; archived_revisions : int64 list
    ; effective_history : Public_history.Window.t option
    ; deferred_entries : Public_history.t list
    ; permissions : Permission.t list
    ; grants : Grant.t list
    ; jobs : Job.t list
    ; instruction_status : Instruction_status.t option [@sexp.option]
      (** None is legacy, unavailable or redacted; a supported empty selection is
          Some with zero counts. Contains no body, source identity or authority. *)
    ; extension_status : Extension_status.t list
    ; schedules : Schedule.t list
    ; goals : Goal_projection.t list
    ; active_tool_calls : Activity.Tool.summary list
      (** All currently running foreground tool calls, unique by activity key. *)
    ; active_agent_calls : Activity.Tool.summary list
      (** Exact classified subset of [active_tool_calls], including shell scripts.
          Nonempty activity requires the snapshot's active foreground operation. *)
    ; halted : bool
    ; halt_reason : string option
    ; failure : Error.t option
    ; revision : int64
    ; latest_event_sequence : int64
    }
  [@@deriving sexp_of]
end

type t [@@deriving sexp_of]

(** Checks positions against the session summary, ownership and counter bounds,
    and extension generations. Fields remain immutable after admission. *)
val create : Fields.t -> (t, Error.t) result

val fields : t -> Fields.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## queue_producer

[implementation](../../lib/agent_protocol/queue_producer.ml) · [interface](../../lib/agent_protocol/queue_producer.mli)

```ocaml
open! Core

(** Bounded data correlations, never execution or continuation authority.
    Job completion attempt zero records a truthful terminal disposition before
    the first claim, such as queued cancellation. Final carrier validation still
    requires the exact retained terminal Delivered Job and same attempt; this
    data creates no claim, execution or Run obligation.

    [Invocation_at_source] names an actual resolved invocation without deferred
    observation intent and the full installation at its emitted checkpoint.
    The carrier must retain that exact receipt and source; this correlation
    neither manufactures observation work nor lends its original admission.
    Observer-backed invocations keep the existing [Invocation] representation.

    [Ingress_delivery] correlates one exact retained registration receipt and
    frame. Source and original inference attribution come from that registration;
    this DATA correlation supplies no submission or callback permission. *)
type t =
  | Event of Id.Moderator_execution.t
  | Invocation of Id.Invocation.t
  | Invocation_at_source of
      { id : Id.Invocation.t
      ; source : Run_source.t
      }
  | Job_completion of
      { id : Id.Job.t
      ; generation : int
      ; attempt : int
      }
  | Schedule_delivery of
      { id : Id.Schedule.t
      ; generation : int
      ; delivery_count : int
      }
  | Ingress_delivery of
      { registration_id : Id.Capability.t
      ; event_id : Id.Ingress_event.t
      }
  | Source_setup of { basis_revision : int64 }
[@@deriving equal, sexp]

val validate : t -> (unit, Protocol_error.t) result
val to_jsonaf : t -> Jsonaf.t
val of_jsonaf : Jsonaf.t -> (t, Protocol_error.t) result
val shape : Document_schema.Shape.t
```

## recovery_asset_read

[implementation](../../lib/agent_protocol/recovery_asset_read.ml) · [interface](../../lib/agent_protocol/recovery_asset_read.mli)

```ocaml
(** Read bounded bytes from one exact canonical original. A continuation must
    pin the SHA-256 returned by the preceding authenticated read. *)
val method_name : string

val feature : string
val max_original_bytes : int
val max_chunk_bytes : int

(** Maximum serialized JSON-RPC success response, including request ID. *)
val max_envelope_bytes : int

type t = private
  { citation : Recovery_window.Citation.t
  ; part : int
  ; offset : int
  ; max_bytes : int
  ; expected_sha256 : string option
  }

(** [offset] is a zero-based byte offset. End of file is a valid offset.
    [max_bytes] defaults to 16 KiB and is at most 64 KiB. *)
val create
  :  Recovery_window.Citation.t
  -> part:int
  -> offset:int
  -> ?max_bytes:int
  -> ?expected_sha256:string
  -> unit
  -> (t, Protocol_error.t) result

val session : t -> Session_ref.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result

module Reply : sig
  type request := t

  type kind =
    | Image
    | Document
  [@@deriving equal]

  type t = private
    { citation : Recovery_window.Citation.t
    ; part : int
    ; kind : kind
    ; media_type : string
    ; byte_length : int
    ; sha256 : string
    ; offset : int
    ; bytes : string
    ; next_offset : int option
    }

  (** Project at most one chunk from an already verified complete original.
      [sha256] is the whole original's lowercase hexadecimal SHA-256. *)
  val of_verified_original
    :  request
    -> kind:kind
    -> media_type:string
    -> sha256:string
    -> string
    -> (t, Protocol_error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:request -> (unit, Protocol_error.t) result
end
```

## recovery_attempt_evidence

[implementation](../../lib/agent_protocol/recovery_attempt_evidence.ml) · [interface](../../lib/agent_protocol/recovery_attempt_evidence.mli)

```ocaml
(** Local observations about one provider attempt attached to a prepared item. *)
open! Core

type delivery =
  | Definitely_not_submitted
  | Possibly_submitted
  | Response_started

type phase =
  | Allocated
  | Running
  | Returned of delivery
  | Interrupted of delivery

type t =
  { ordinal : int64
  ; tracked : bool
  ; phase : phase
  }

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result
```

## recovery_context_facts

[implementation](../../lib/agent_protocol/recovery_context_facts.ml) · [interface](../../lib/agent_protocol/recovery_context_facts.mli)

```ocaml
(** Bounded facts about the exact current generation of a selected session.
    These observations confer no authority to read historical contents. *)
open! Core

val feature : string
val method_name : string
val max_envelope_bytes : int

type t = private
  { session : Session_ref.t
  ; generation : int
  }

val create : Session_ref.t -> generation:int -> (t, Protocol_error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result

module Target : sig
  (** Exact last included ordinary canonical message. [excerpt] admits a
      bounded ordinary text read at the first nonempty text part, if one exists. *)
  type t = private
    { citation : Recovery_window.Citation.t
    ; ordinal : int
    ; excerpt : Recovery_text_range.t option
    }

  val create
    :  Recovery_window.Citation.t
    -> ordinal:int
    -> excerpt:Recovery_text_range.t option
    -> (t, Protocol_error.t) result
end

module Reply : sig
  type request := t

  type current =
    { basis : Recovery_rollover_control.Basis.t
    ; message_count : int option
    }

  type previous =
    { scope : Recovery_window.Scope.t
    ; expired : bool
    ; message_count : int option
    }

  type commit =
    { receipt : Recovery_rollover_control.Receipt.t
    ; target : Target.t option
    }

  type view =
    | Unavailable
    | Available of
        { current : current
        ; previous : previous option
        ; commit : commit option
        }

  type t = private
    { request : request
    ; view : view
    }

  val create : request -> view -> (t, Protocol_error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:request -> (unit, Protocol_error.t) result
end
```

## recovery_followup

[implementation](../../lib/agent_protocol/recovery_followup.ml) · [interface](../../lib/agent_protocol/recovery_followup.mli)

```ocaml
(** Body-free inspection and exact-revision control of the current successor.
    Reinspect after an uncertain reply before making another decision. *)
open! Core

module Basis = Recovery_rollover_control.Basis

val feature : string
val method_name : string

type action =
  | Continue
  | Wait
  | Finish
  | Cancel

type selection =
  | Inspect of Session_ref.t
  | Apply of Basis.t * action

type t =
  { attachment_id : Id.Attachment.t
  ; selection : selection
  }

val session : t -> Session_ref.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result

module Reply : sig
  type phase =
    | Idle
    | Awaiting
    | Waiting
    | Preparing
    | Held_capacity
    | Held_capacity_unknown
    | Held_authority
    | Held_input
    | Held_interrupted
    | Admitted
    | Finished
    | Cancelled
  [@@deriving equal, sexp_of]

  type t =
    { basis : Basis.t
    ; phase : phase
    }
  [@@deriving equal, sexp_of]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

val validate : Reply.t -> request:t -> (unit, Protocol_error.t) result
```

## recovery_history_page

[implementation](../../lib/agent_protocol/recovery_history_page.ml) · [interface](../../lib/agent_protocol/recovery_history_page.mli)

```ocaml
(** Closed, bounded projection from an authorized history query. A terminal
    [Source_unavailable] page records incomplete source coverage. A continuation
    can accompany an empty page. *)
open! Core

type projection =
  | Text_parts of int list
  | Match of
      { part : int
      ; start : int
      ; stop : int
      ; snippet : Search_snippet.t
      }

type row = private
  { citation : Recovery_window.Citation.t
  ; preparation_revision : int64 option
  ; ordinal : int
  ; role : Recovery_history_request.role
  ; attempt : Recovery_attempt_evidence.t option
  ; projection : projection
  }

type coverage =
  | Complete
  | Source_unavailable
  | Row_limit
  | Position_limit
  | Work_limit
  | Reply_limit

type t = private
  { rows : row list
  ; next : Page.Cursor.t option
  ; coverage : coverage
  }

val of_json : Jsonaf.t -> (t, Protocol_error.t) result
val to_json : t -> Jsonaf.t
val validate : t -> request:Recovery_history_request.t -> (unit, Protocol_error.t) result
```

## recovery_history_request

[implementation](../../lib/agent_protocol/recovery_history_request.ml) · [interface](../../lib/agent_protocol/recovery_history_request.mli)

```ocaml
(** A bounded query of one session's local canonical or prepared history.
    Omitting the window selects the current generation for a search. Listing
    always selects an exact window. A cursor conveys no authorization. *)
open! Core

val method_name : string
val feature : string

(** Shared strict encoding budget for the history request, cursor and page. *)
module Wire : sig
  val limits
    :  max_bytes:int
    -> max_fields:int
    -> max_nodes:int
    -> Document_schema.Limits.t

  val measure
    :  limits:Document_schema.Limits.t
    -> Jsonaf.t
    -> (int, Protocol_error.t) result

  val fields : Jsonaf.t -> string list -> (Json_codec.fields, Protocol_error.t) result
end

type family =
  | Canonical
  | Effective
[@@deriving equal]

type view =
  | Ordinary
  | Selected_developer
  | Selected_tool_result
[@@deriving equal]

type role =
  | User
  | Assistant
  | Developer
  | Tool_result
[@@deriving equal, sexp_of]

type action =
  | List_items
  | Search of Search_term.t

val role_name : role -> string
val view_name : view -> string
val role_of_json : Jsonaf.t -> (role, Protocol_error.t) result

type t = private
  { session : Session_ref.t
  ; window : Recovery_window.Scope.t option
  ; family : family
  ; view : view
  ; role : role option
  ; ordinals : (int * int) option
  ; page : Page.Request.t
  ; max_reply_bytes : int
  ; action : action
  }

val create
  :  session:Session_ref.t
  -> ?window:Recovery_window.Scope.t
  -> family:family
  -> ?view:view
  -> ?role:role
  -> ?ordinals:int * int
  -> page:Page.Request.t
  -> ?max_reply_bytes:int
  -> action
  -> (t, Protocol_error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result
```

## recovery_item_version

[implementation](../../lib/agent_protocol/recovery_item_version.ml) · [interface](../../lib/agent_protocol/recovery_item_version.mli)

```ocaml
open! Core

(** A canonical version names an occurrence revision. An effective version also
    identifies how its immutable neutral projection was obtained. Its digest
    covers that member's projection; it does not attest to provider submission. *)
type origin =
  | Unchanged of History.Content_revision.t
  | Inserted of
      { incarnation : int64
      ; change_id : int
      }
  | Replaced of
      { incarnation : int64
      ; change_id : int
      ; base : History.Content_revision.t
      }
  | Captured of { session_revision : int64 }
[@@deriving compare, equal, sexp_of]

type t = private
  | Canonical of History.Content_revision.t
  | Effective of
      { origin : origin
      ; digest : Chatml_source.Digest.t
      }
[@@deriving compare, equal, sexp_of]

val canonical : History.Content_revision.t -> t

(** [incarnation] is the committed session revision establishing the current
    overlay namespace. A legacy projection lacking change provenance must use
    [Captured] with its exact source revision. *)
val effective
  :  origin:origin
  -> digest:Chatml_source.Digest.t
  -> (t, Protocol_error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result
```

## recovery_note_delivery_control

[implementation](../../lib/agent_protocol/recovery_note_delivery_control.ml) · [interface](../../lib/agent_protocol/recovery_note_delivery_control.mli)

```ocaml
(** Explicit private delivery of an exact recovery-note grant. Observe the
    selected recipient before confirmation. Neither a route nor a receipt
    grants access to note bytes. *)
open! Core

val feature : string
val max_envelope_bytes : int
val max_received : int
val max_issued : int

module Share = Recovery_note_share_control

module Recipient : sig
  type t [@@deriving equal]

  val create
    :  session:Session_ref.t
    -> nonce:Id.Session_incarnation.t
    -> generation:int
    -> (t, Protocol_error.t) result

  val session : t -> Session_ref.t
  val generation : t -> int
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Status : sig
  type t =
    | Shared
    | Expired
    | Revoked
    | Unavailable
  [@@deriving equal]
end

module Issued : sig
  type t =
    { reference : Share.Reference.t
    ; recipient : Session_ref.t
    ; selection : Share.Selection.t
    ; expires_at : Timestamp.t
    ; status : Status.t
    }
  [@@deriving equal]
end

module Received : sig
  type t =
    { reference : Share.Reference.t
    ; expires_at : Timestamp.t
    }

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Request : sig
  type create =
    { source : Share.Source.t
    ; recipient : Recipient.t
    ; expected : Share.Basis.t
    ; selection : Share.Selection.t
    ; expires_at : Timestamp.t
    ; key : Idempotency_key.t
    }

  type t =
    | Observe_recipient of
        { source : Share.Source.t
        ; recipient : Session_lifecycle.Expected.t
        }
    | Share_and_deliver of create
    | List_issued of Share.Source.t
    | List_received of Share.Source.t

  (** The request's own selected session and current attachment, including for
      the recipient-side list. This is separate from the target of a share. *)
  val selected : t -> Share.Source.t

  val methods : string list
  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_params : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
end

module Response : sig
  type t =
    | Observed_recipient of Recipient.t
    | Delivered of Share.Receipt.t
    | Issued of Issued.t list
    | Received of Received.t list

  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_json : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result
end
```

## recovery_note_read

[implementation](../../lib/agent_protocol/recovery_note_read.ml) · [interface](../../lib/agent_protocol/recovery_note_read.mli)

```ocaml
(** Selected-session reads of the current owned note catalog. Only an explicit
    read returns text. A reference to a different session is never followed. *)
module Share = Recovery_note_share_control

val feature : string
val max_notes : int
val max_note_bytes : int
val max_envelope_bytes : int

(** Shared with durable note admission. Preserves UTF-8 bytes and line endings. *)
val validate_text : string -> (unit, Protocol_error.t) result

module Request : sig
  type t =
    | List of Share.Source.t
    | Read of Share.Source.t * Share.Selection.t

  val source : t -> Share.Source.t
  val methods : string list
  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_params : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
end

module Metadata : sig
  type t = private
    { selection : Share.Selection.t
    ; path : Share.Path.t
    ; byte_length : int
    }

  val create
    :  Share.Selection.t
    -> path:Share.Path.t
    -> byte_length:int
    -> (t, Protocol_error.t) result
end

module Response : sig
  type t = private
    | Listed of
        { catalog_revision : int64
        ; notes : Metadata.t list
        }
    | Contents of
        { selection : Share.Selection.t
        ; text : string
        }

  (** Metadata is unique by ID and in strictly ascending path order. *)
  val listed : catalog_revision:int64 -> Metadata.t list -> (t, Protocol_error.t) result

  val contents : Share.Selection.t -> string -> (t, Protocol_error.t) result
  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_json : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result
end
```

## recovery_note_share_control

[implementation](../../lib/agent_protocol/recovery_note_share_control.ml) · [interface](../../lib/agent_protocol/recovery_note_share_control.mli)

```ocaml
(** Exact, metadata-only management of source-owned recovery note shares. *)
open! Core

val feature : string
val max_envelope_bytes : int

module Path : sig
  type t [@@deriving compare, equal, sexp_of]

  val of_string : string -> (t, Protocol_error.t) result
  val to_string : t -> string
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Selection : sig
  type t = private
    { id : int64
    ; revision : int64
    }
  [@@deriving equal]

  val create : id:int64 -> revision:int64 -> (t, Protocol_error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

(** The opaque route accepted by the selected recipient tool. The route
    carries no grant authority. Disclose it only to the intended recipient. *)
module Reference : sig
  type t [@@deriving compare, equal]

  val create
    :  Session_ref.t
    -> nonce:Id.Session_incarnation.t
    -> id:int64
    -> (t, Protocol_error.t) result

  val source : t -> Session_ref.t
  val id : t -> int64
  val matches : t -> source:Session_ref.t -> nonce:Id.Session_incarnation.t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Source : sig
  type t = private
    { session : Session_ref.t
    ; attachment_id : Id.Attachment.t
    ; expected_generation : int
    }

  val create
    :  Session_ref.t
    -> attachment_id:Id.Attachment.t
    -> expected_generation:int
    -> (t, Protocol_error.t) result

  val names : string list
  val fields : t -> (string * Jsonaf.t) list
  val of_fields : Json_codec.fields -> (t, Protocol_error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Basis : sig
  type t = private
    { share_revision : int64
    ; catalog_revision : int64
    }

  val create
    :  share_revision:int64
    -> catalog_revision:int64
    -> (t, Protocol_error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Request : sig
  type t =
    | Inspect of
        { source : Source.t
        ; path : Path.t option
        }
    | Share of
        { source : Source.t
        ; expected : Basis.t
        ; selection : Selection.t
        ; recipient : Session_ref.t
        ; expires_at : Timestamp.t
        ; key : Idempotency_key.t
        }
    | Revoke of
        { source : Source.t
        ; expected_share_revision : int64
        ; reference : Reference.t
        ; key : Idempotency_key.t
        }

  val source : t -> Source.t
  val methods : string list
  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_params : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result
end

module Metadata : sig
  type t =
    { basis : Basis.t
    ; selection : Selection.t option
    }
end

module Receipt : sig
  type t = private
    { reference : Reference.t
    ; share_revision : int64
    }

  val create : Reference.t -> share_revision:int64 -> (t, Protocol_error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Response : sig
  type t =
    | Inspected of Metadata.t
    | Shared of Receipt.t
    | Revoked of Receipt.t

  val method_name : t -> string
  val to_json : t -> Jsonaf.t
  val of_method_and_json : method_:string -> Jsonaf.t -> (t, Protocol_error.t) result

  (** Bind the result to the original request. Retried receipts can describe
      a historical revision even after the current ledger has advanced. *)
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result
end
```

## recovery_note_shared_read

[implementation](../../lib/agent_protocol/recovery_note_shared_read.ml) · [interface](../../lib/agent_protocol/recovery_note_shared_read.mli)

```ocaml
(** Read one intentionally chosen private share of the attached recipient. A
    reference routes a lookup and does not convey authority or grant access. *)
module Share = Recovery_note_share_control

val feature : string
val method_name : string
val max_request_bytes : int
val max_reply_bytes : int
val unavailable : unit -> Protocol_error.t

module Request : sig
  type t =
    { recipient : Share.Source.t
    ; reference : Share.Reference.t
    }

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Reply : sig
  type t = private
    { request : Request.t
    ; text : string
    }

  (** Bounded, valid UTF-8 with no NUL. Every byte of the selected note is
      returned, including line endings and any combining characters. *)
  val create : Request.t -> string -> (t, Protocol_error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result

  (** Bind the result to exactly the recipient incarnation, attachment and
      reference originally admitted by the selected client. *)
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result
end
```

## recovery_query

[implementation](../../lib/agent_protocol/recovery_query.ml) · [interface](../../lib/agent_protocol/recovery_query.mli)

```ocaml
(** Host-local recovery activation and lineage inspection. Session references
    always include a server. A continuation grants no permission. *)
val max_page_size : int

val max_page_bytes : int

module Features : sig
  val windows : string
end

module State : sig
  type t =
    | Open
    | Sealed
    | Expired
  [@@deriving equal, sexp_of]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Summary : sig
  type t =
    { scope : Recovery_window.Scope.t
    ; state : State.t
    }
  [@@deriving sexp_of]

  val page_to_json : t Page.t -> Jsonaf.t
  val page_of_json : Jsonaf.t -> (t Page.t, Error.t) result
end

module Enable : sig
  val method_name : string

  type t =
    { session : Session_ref.t
    ; attachment_id : Id.Attachment.t
    ; expected_generation : int
    }

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module List_windows : sig
  val method_name : string

  type t =
    { session : Session_ref.t
    ; generation : int option
    ; state : State.t option
    ; page : Page.Request.t
    }

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## recovery_rollover_control

[implementation](../../lib/agent_protocol/recovery_rollover_control.ml) · [interface](../../lib/agent_protocol/recovery_rollover_control.mli)

```ocaml
(** Host-local status and exact-cut publication through the owning writer. *)
open! Core

val feature : string
val checkpoint_feature : string
val max_envelope_bytes : int

module Basis : sig
  type t = private
    { scope : Recovery_window.Scope.t
    ; revision : int64
    }
  [@@deriving equal, sexp_of]

  val create : Recovery_window.Scope.t -> revision:int64 -> (t, Protocol_error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Inspect : sig
  val method_name : string

  type t =
    { session : Session_ref.t
    ; attachment_id : Id.Attachment.t option
    ; key : Idempotency_key.t option
    }

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Request : sig
  val method_name : string

  type t =
    { expected : Basis.t
    ; attachment_id : Id.Attachment.t
    ; key : Idempotency_key.t
    ; force : bool
    }

  val session : t -> Session_ref.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

(** Explicitly checkpoint the reviewed canonical cut and roll over without
    adding note selections. There is no force or archive-only option. *)
module Checkpoint_request : sig
  val method_name : string

  type t =
    { expected : Basis.t
    ; attachment_id : Id.Attachment.t
    ; key : Idempotency_key.t
    }

  val session : t -> Session_ref.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Receipt : sig
  type failure =
    | Basis_changed
    | Cancelled
    | Checkpoint_required
    | Hook_vetoed
    | Hook_failed
  [@@deriving equal, sexp_of]

  type quality =
    | Checkpointed
    | Archive_only_missing_checkpoint
    | Archive_only_unavailable_checkpoint
  [@@deriving equal, sexp_of]

  type outcome =
    | Pending
    | Committed of
        { successor : Recovery_window.Scope.t
        ; cut_revision : int64
        ; quality : quality
        }
    | Failed of failure
  [@@deriving equal, sexp_of]

  type t = private
    { expected : Basis.t
    ; outcome : outcome
    }
  [@@deriving equal, sexp_of]

  val create : Basis.t -> outcome -> (t, Protocol_error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:Request.t -> (unit, Protocol_error.t) result

  val validate_checkpoint
    :  t
    -> request:Checkpoint_request.t
    -> (unit, Protocol_error.t) result
end

module Capacity : sig
  type target = private
    { profile : string
    ; model : string
    ; configuration_revision : int64
    }
  [@@deriving equal, sexp_of]

  val target
    :  profile:string
    -> model:string
    -> configuration_revision:int64
    -> (target, Protocol_error.t) result

  type unavailable =
    | Disabled
    | Awaiting_preparation
    | Stale_preparation
    | Evidence_unavailable
  [@@deriving equal, sexp_of]

  type freshness = Session_configuration.phase =
    | Preparing
    | Effective
    | Retained
  [@@deriving equal, sexp_of]

  type evidence =
    | Measured
    | Estimated
  [@@deriving equal, sexp_of]

  type remaining =
    | Available of int64
    | Exceeded_by of int64
    | Excess_out_of_range
  [@@deriving equal, sexp_of]

  type t =
    | Unknown of
        { reason : unavailable
        ; target : target option
        }
    | Observed of
        { target : target
        ; freshness : freshness
        ; remaining : (evidence * remaining) option
        }
  [@@deriving equal, sexp_of]
end

module Status : sig
  (** Only present when the checkpoint feature was negotiated. [Can_checkpoint]
      permits an attempt at this observation. The explicit action validates the
      canonical proof and durable publication limits. *)
  type checkpoint =
    | Can_checkpoint
    | Writer_required
    | Settled_window_required
    | Durable_checkpoint_unavailable
  [@@deriving equal, sexp_of]

  type actions =
    { rollover : bool
    ; force : bool
    }
  [@@deriving equal, sexp_of]

  type view =
    | Unavailable
    | Available of
        { current : Basis.t
        ; previous : Recovery_window.Scope.t option
        ; capacity : Capacity.t
        ; receipt : Receipt.t option
        ; actions : actions
        }
  [@@deriving equal, sexp_of]

  type t = private
    { session : Session_ref.t
    ; view : view
    ; checkpoint : checkpoint option
    }
  [@@deriving equal, sexp_of]

  val create
    :  ?checkpoint:checkpoint
    -> Session_ref.t
    -> view
    -> (t, Protocol_error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
  val validate : t -> request:Inspect.t -> (unit, Protocol_error.t) result
end
```

## recovery_text_range

[implementation](../../lib/agent_protocol/recovery_text_range.ml) · [interface](../../lib/agent_protocol/recovery_text_range.mli)

```ocaml
(** Read one ordinary user or assistant text part from an exact recovery
    occurrence. Offsets count UTF-8 bytes in the original part. *)
val method_name : string

val feature : string

type t = private
  { citation : Recovery_window.Citation.t
  ; preparation_revision : int64 option
  ; part : int
  ; start : int
  ; stop : int
  ; max_bytes : int
  }

(** Effective citations require their original nonnegative preparation revision.
    The half-open range is bounded by the maximum admitted text part size. *)
val create
  :  Recovery_window.Citation.t
  -> ?preparation_revision:int64
  -> part:int
  -> start:int
  -> stop:int
  -> ?max_bytes:int
  -> unit
  -> (t, Protocol_error.t) result

val session : t -> Session_ref.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result

module Reply : sig
  type request := t

  type t = private
    { text : string
    ; next_offset : int option
    }

  val of_slice : History_text.Slice.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result

  (** Require the bytes to reach either the requested stop or the exact next
      offset. A truncated response must advance within its selected range. *)
  val validate : t -> request:request -> (unit, Protocol_error.t) result
end
```

## recovery_window

[implementation](../../lib/agent_protocol/recovery_window.ml) · [interface](../../lib/agent_protocol/recovery_window.mli)

```ocaml
open! Core

(** Maximum retained source positions across a window ledger. *)
val max_members : int

(** Host-qualified identity. [generation] identifies the admitted source lifetime;
    the opaque window ID remains independent of session and storage revisions. *)
module Scope : sig
  type t [@@deriving compare, equal, sexp_of]

  val create
    :  session:Session_ref.t
    -> generation:int
    -> window:Id.Context_window.t
    -> (t, Protocol_error.t) result

  val session : t -> Session_ref.t
  val generation : t -> int
  val window : t -> Id.Context_window.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

module Citation : sig
  type t [@@deriving equal, sexp_of]

  val create
    :  Scope.t
    -> occurrence:History.Id.t
    -> version:Recovery_item_version.t
    -> (t, Protocol_error.t) result

  val scope : t -> Scope.t
  val occurrence : t -> History.Id.t
  val version : t -> Recovery_item_version.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) result
end

(** Immutable ordered membership, independent of the physical location of each
    payload. Construction rejects foreign citations and duplicate exact members.
    Membership gives no permission to read the corresponding bytes. *)
type t

val create : Scope.t -> Citation.t list -> (t, Protocol_error.t) result
val scope : t -> Scope.t
val length : t -> int
val at : t -> ordinal:int -> Citation.t option
val ordinal : t -> Citation.t -> int option

(** The wire shape stores the common scope once. The member count is bounded
    to 65,536 and the encoded manifest to 8 MiB. Ordinals are zero-based. *)
val to_json : t -> Jsonaf.t

val of_json : Jsonaf.t -> (t, Protocol_error.t) result
```

## recovery_wire

[implementation](../../lib/agent_protocol/recovery_wire.ml) · [interface](../../lib/agent_protocol/recovery_wire.mli)

```ocaml
(** Bounded admission shared by recovery coordinates and membership manifests. *)
val limits : max_bytes:int -> max_fields:int -> max_nodes:int -> Document_schema.Limits.t

val measure
  :  limits:Document_schema.Limits.t
  -> Jsonaf.t
  -> (int, Protocol_error.t) result

val admit_coordinate : Jsonaf.t -> (unit, Protocol_error.t) result
val fields : Jsonaf.t -> string list -> (Json_codec.fields, Protocol_error.t) result

(** Canonical, nonnegative decimal strings for immutable recovery coordinates. *)
val revision_to_json : int64 -> Jsonaf.t
val revision_of_json : Jsonaf.t -> (int64, Protocol_error.t) result
```

## recurrence_control

[implementation](../../lib/agent_protocol/recurrence_control.ml) · [interface](../../lib/agent_protocol/recurrence_control.mli)

```ocaml
(** One immutable shared recurrence command. The selected source/target and all
    stale-write fences enter the intent digest. The live writer attachment is
    transport context and may change when replaying the original command. *)

module Features : sig
  val control : string

  (** Negotiates a receipt-unavailable marker on the original command error. *)
  val acknowledgement : string
end

module Acknowledgement : sig
  (** An original response could not be verified or disclosed. No receipt
      fields or renewed authority are conveyed. Preserve the original intent
      independently of the error's denial code and retryability. *)
  val unavailable : Error.t -> Error.t

  val is_unavailable : Error.t -> bool
end

module Source_basis : sig
  type t =
    { source : Run_source.t
    ; expected_lifecycle_revision : Session_lifecycle.Revision.t
    }
end

module Goal_owner : sig
  type t = private
    { goal_id : Id.Goal.t
    ; expected_goal_revision : int64
    }

  val create : goal_id:Id.Goal.t -> expected_goal_revision:int64 -> (t, Error.t) result
end

module Capture : sig
  (** Selector data only. The Factory captures the actual current source and
      pins on behalf of the original principal. Existing input is capped at
      256 KiB including attachments. The authored selector is a declared tool
      name, not a path, digest, native admission or artifact. *)
  type selector =
    | Existing of
        { session : Session_ref.t
        ; input : Session.Message_content.t
        }
    | Authored_child of
        { name : string
        ; mode : Run.Mode.t
        }

  type t = private
    { schedule : Recurrence_schedule.t
    ; policy : Recurrence_policy.t
    ; selector : selector
    ; goal_owner : Goal_owner.t option
    }

  val create
    :  schedule:Recurrence_schedule.t
    -> policy:Recurrence_policy.t
    -> selector:selector
    -> ?goal_owner:Goal_owner.t
    -> unit
    -> (t, Error.t) result
end

module Verb : sig
  type t =
    | Create
    | Edit
    | Enable
    | Pause
    | Retire
  [@@deriving equal, compare, sexp_of]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Action : sig
  type t =
    | Create of
        { id : Id.Recurrence.t
        ; basis : Source_basis.t
        ; capture : Capture.t
        }
    | Edit of
        { id : Id.Recurrence.t
        ; expected_control_revision : int64
        ; basis : Source_basis.t
        ; capture : Capture.t
        }
    | Enable of
        { id : Id.Recurrence.t
        ; expected_control_revision : int64
        ; basis : Source_basis.t
        }
    | Pause of
        { id : Id.Recurrence.t
        ; expected_control_revision : int64
        }
    | Retire of
        { id : Id.Recurrence.t
        ; expected_control_revision : int64
        }

  val id : t -> Id.Recurrence.t
  val verb : t -> Verb.t
  val expected_control_revision : t -> int64 option
end

module Intent : sig
  type t = private
    { generation : int
    ; expected_catalog_revision : int64
    ; key : Idempotency_key.t
    ; action : Action.t
    }

  val create
    :  generation:int
    -> expected_catalog_revision:int64
    -> key:Idempotency_key.t
    -> Action.t
    -> (t, Error.t) result

  (** Domain-separated canonical identity of the complete original public
      request including controller, key and selector. Attachment and captured
      private storage data are deliberately independent. *)
  val digest : t -> session:Session_ref.t -> (string, Error.t) result
end

module Request : sig
  type t = private
    { session : Session_ref.t
    ; attachment_id : Id.Attachment.t
    ; intent : Intent.t
    }

  val create
    :  session:Session_ref.t
    -> attachment_id:Id.Attachment.t
    -> Intent.t
    -> (t, Error.t) result

  val methods : string list
  val method_name : t -> string
  val params : t -> Jsonaf.t
  val of_method_and_params : method_:string -> params:Jsonaf.t -> (t, Error.t) result
end

module Receipt : sig
  (** Controller command commitment only. This receipt does not describe an
      occurrence admission or Run outcome and supplies no continuing authority. *)
  type t = private
    { session : Session_ref.t
    ; generation : int
    ; principal_id : Id.Principal.t
    ; key : Idempotency_key.t
    ; intent_sha256 : string
    ; recurrence_id : Id.Recurrence.t
    ; verb : Verb.t
    ; definition_revision : int64
    ; control_revision : int64
    ; catalog_revision : int64
    ; accepted_at : Timestamp.t
    }

  val create
    :  session:Session_ref.t
    -> generation:int
    -> principal_id:Id.Principal.t
    -> key:Idempotency_key.t
    -> intent_sha256:string
    -> recurrence_id:Id.Recurrence.t
    -> verb:Verb.t
    -> definition_revision:int64
    -> control_revision:int64
    -> catalog_revision:int64
    -> accepted_at:Timestamp.t
    -> (t, Error.t) result

  (** Verifies canonical original request identity and the revisions the
      owning command can commit. No-op control changes may retain their old
      control revision while still recording a new catalog receipt. *)
  val check_intent
    :  t
    -> session:Session_ref.t
    -> principal_id:Id.Principal.t
    -> intent:Intent.t
    -> (unit, Error.t) result
end

module Result : sig
  type t = Receipt.t

  val method_name : t -> string
  val payload : t -> Jsonaf.t
  val of_method_and_result : method_:string -> result:Jsonaf.t -> (t, Error.t) result
end
```

## recurrence_policy

[implementation](../../lib/agent_protocol/recurrence_policy.ml) · [interface](../../lib/agent_protocol/recurrence_policy.mli)

```ocaml
(** Immutable bounded configuration for the recurrence due owner. This module
    does not select missed work, compact history, advance a cursor or dispatch.
    Execution is serial; target admission may impose stricter current ceilings. *)
type t [@@deriving equal, sexp_of]

type misfire =
  | Skip
  | Coalesce
  | Catch_up of int
[@@deriving equal, sexp_of]

(** Grace is nonnegative integer milliseconds with a checked exact int64
    nanosecond representation. Catch_up is 1..32, pending 1..32, detailed history
    1..256 and calendar steps per pass 1..4096. These are finite supported maxima,
    not permission to exceed actual host capacity. Due equality remains inclusive. *)
val create
  :  misfire:misfire
  -> grace_ms:int64
  -> max_pending:int
  -> max_history:int
  -> max_calendar_steps:int
  -> (t, Error.t) result

(** Serial/coalesce, grace 60000 ms, one pending occurrence, detailed history 64 and
    calendar 256 steps per pass. No implicit infinite queue or lateness window. *)
val default : t

val misfire : t -> misfire
val grace_ms : t -> int64
val grace_ns : t -> int64
val max_pending : t -> int
val max_history : t -> int
val max_calendar_steps : t -> int
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val of_public_json : Jsonaf.t -> (t, Error.t) result
val shape : Document_schema.Shape.t
```

## recurrence_query

[implementation](../../lib/agent_protocol/recurrence_query.ml) · [interface](../../lib/agent_protocol/recurrence_query.mli)

```ocaml
(** Nonactivating recurrence inspection on the current authenticated host.
    A read may omit its attachment. Any reported actions are advisory. *)

val max_envelope_bytes : int

module Features : sig
  val inspect : string
end

module Request : sig
  type selector =
    | List
    | Get of Id.Recurrence.t
    | Status of Id.Recurrence.t
    | History of Id.Recurrence.t

  type t =
    { session : Session_ref.t
    ; attachment_id : Id.Attachment.t option
    ; selector : selector
    }

  val methods : string list
  val method_name : t -> string
  val params : t -> Jsonaf.t
  val of_method_and_params : method_:string -> params:Jsonaf.t -> (t, Error.t) result
end

module Availability : sig
  type t =
    | Active
    | Stopped
    | Unavailable
end

module Basis : sig
  type t =
    { session : Session_ref.t
    ; generation : int
    ; state_revision : int64
    ; catalog_revision : int64
    ; lifecycle_revision : Session_lifecycle.Revision.t
    ; automatic : bool
    ; source : Run_source.t option
    ; availability : Availability.t
    }
end

module Definition : sig
  type pause_reason =
    | Operator_pause
    | Controller_stop
    | Source_review
    | Recovery_review
    | Target_review

  type retire_reason =
    | Operator_retire
    | Lifecycle_changed

  type control =
    | Enabled
    | Paused of pause_reason
    | Retired of retire_reason

  type target_kind =
    | Existing_session
    | Fresh_child

  (** [control] is effective controller control. Target details, input and
      private source pins remain with the target owner. *)
  type t =
    { id : Id.Recurrence.t
    ; controller : Session_ref.t
    ; definition_revision : int64
    ; control_revision : int64
    ; control : control
    ; source : Run_source.t
    ; birth_lifecycle_revision : Session_lifecycle.Revision.t
    ; creator : Id.Principal.t
    ; created_at : Timestamp.t
    ; schedule : Recurrence_schedule.t
    ; target_kind : target_kind
    ; policy : Recurrence_policy.t
    ; actions : Recurrence_control.Verb.t list
    }
end

module Planning : sig
  type reason =
    | Not_configured
    | Not_granted
    | Expired
    | Closing
    | Lifecycle_not_automatic
    | Controller_not_running
    | Source_unavailable
    | Controller_not_loaded
    | Controller_not_selected

  type t =
    | Available
    | Unavailable of reason
end

module Totals : sig
  (** Lifetime controller coverage. Retained ranges/attempts are finite. *)
  type t =
    { consumed : int64
    ; omitted : int64
    ; withdrawn : int64
    ; settled : int64
    }
end

module Definition_id : sig
  type t =
    { controller : Session_ref.t
    ; recurrence_id : Id.Recurrence.t
    ; revision : int64
    }
end

module Occurrence_id : sig
  type t =
    { definition : Definition_id.t
    ; slot : int64
    }

  val equal : t -> t -> bool
end

module Nominal : sig
  type t =
    { occurrence : Occurrence_id.t
    ; at : Timestamp.t
    }
end

module Outcome : sig
  type t =
    | Completed
    | Failed of Error.code option
    | Cancelled
    | Limited
    | Interrupted
end

module Run_observation : sig
  type status =
    | Admitted
    | Active
    | Waiting
    | Terminal of Outcome.t

  type t =
    { id : Id.Run.t
    ; revision : int64
    ; status : status
    ; retained_outcome : Outcome.t option
    }
end

module Target : sig
  (** Denied carries no target identifier or outcome. A visible session can
      still omit Run detail when its actual Run is unavailable or not visible. *)
  type t =
    | Denied
    | Unavailable
    | Visible of
        { session : Session_ref.t
        ; session_revision : int64
        ; run : Run_observation.t option
        }
end

module Attempt : sig
  type t =
    { number : int
    ; rejection : Error.code option
    ; uncertainty : Error.code option
    ; retry_resolution_recorded : bool
    ; admission_recorded : bool
    ; terminal_recorded : bool
    ; target : Target.t
    }
end

module Occurrence : sig
  type t =
    { nominal : Nominal.t
    ; attempts : Attempt.t list
    }
end

module Protected_creation : sig
  type t =
    { nominal : Nominal.t
    ; link_recorded : bool
    ; execution_recorded : bool
    }
end

module Status : sig
  type issue =
    | Zone_unavailable
    | Coverage_unavailable
    | Timing_exhausted
    | Capacity_saturated
    | Initial_delay_missed
    | Delay_nominal_missed
    | Execution_interrupted
    | Delay_successor_exhausted

  type t =
    { entry : Definition.t
    ; planning : Planning.t
    ; planning_revision : int64
    ; pending_count : int
    ; unresolved_count : int
    ; issue : issue option
    ; totals : Totals.t
    ; ready : Nominal.t list
    ; lookahead : Nominal.t option
    ; alarm_due_at : Timestamp.t option
    ; protected_creations : Protected_creation.t list
    ; occurrences : Occurrence.t list
    }
end

module History : sig
  type kind =
    | Skipped
    | Withdrawn

  type reason =
    | Expired
    | Policy_skip
    | Superseded
    | Pending_capacity
    | Control_withdrawal

  type range =
    { definition : Definition_id.t
    ; first_slot : int64
    ; last_slot : int64
    ; kind : kind
    ; reason : reason
    }

  type t =
    { entry : Definition.t
    ; totals : Totals.t
    ; retained_ranges : range list
    ; protected_creations : Protected_creation.t list
    ; occurrences : Occurrence.t list
    }
end

module Result : sig
  type 'a view =
    { basis : Basis.t
    ; can_create : bool
    ; value : 'a
    }

  type 'a outcome =
    | Available of 'a view
    | Unavailable of Session_ref.t

  type t =
    | List of Definition.t list outcome
    | Get of Definition.t outcome
    | Status of Status.t outcome
    | History of History.t outcome

  val session : 'a outcome -> Session_ref.t
  val method_name : t -> string
  val payload : t -> Jsonaf.t
  val of_method_and_result : method_:string -> result:Jsonaf.t -> (t, Error.t) result
end
```

## recurrence_schedule

[implementation](../../lib/agent_protocol/recurrence_schedule.ml) · [interface](../../lib/agent_protocol/recurrence_schedule.mli)

```ocaml
open! Core

(** Interval origin is explicit wall-time metadata, independent of the live
    elapsed phase. Calendar begins at its actual rule's start date. *)
type t =
  | Interval of
      { rule : Recurrence_rules.Rule.Interval.t
      ; first_due : Time_ns.Alternate_sexp.t
      }
  | Calendar of Recurrence_rules.Rule.Calendar.t
[@@deriving sexp_of]

val rule : t -> Recurrence_rules.Rule.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Protocol_error.t) result
val of_public_json : Jsonaf.t -> (t, Protocol_error.t) result
val shape : Document_schema.Shape.t
```

## run

[implementation](../../lib/agent_protocol/run.ml) · [interface](../../lib/agent_protocol/run.mli)

```ocaml
(** Durable host run lifecycle. Session liveness and work execution are separate;
    successful finish does not stop a session or terminate unrelated jobs. *)
module Mode : sig
  type t =
    | Single_turn
    | Workflow
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Terminal : sig
  type t =
    | Completed of Run_result_reference.t option
    | Failed of Error.code option
    | Cancelled
    | Limited
    | Interrupted
  [@@deriving equal, sexp]

  val validate : t -> (unit, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Lifecycle : sig
  type t =
    | Admitted
    | Active
    | Waiting of Run_wake.t
    | Terminal of Terminal.t
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { id : Id.Run.t
  ; session : Session_ref.t
  ; principal_id : Id.Principal.t
  ; source : Run_source.t
  ; mode : Mode.t
  ; lifecycle : Lifecycle.t
  ; revision : int64
  ; owned_work : Run_work.t list
  ; relinquished_work : Run_work.t list
  ; terminal_work : Run_work.Terminal.t list
  ; created_at : Timestamp.t
  ; updated_at : Timestamp.t
  }
[@@deriving equal, sexp]

(** Finite record/ownership bounds; duplicates and contradictory ownership fail.
    Decoders and sexp admission share constructor validation. *)
val create
  :  id:Id.Run.t
  -> session:Session_ref.t
  -> principal_id:Id.Principal.t
  -> source:Run_source.t
  -> mode:Mode.t
  -> lifecycle:Lifecycle.t
  -> revision:int64
  -> owned_work:Run_work.t list
  -> relinquished_work:Run_work.t list
  -> terminal_work:Run_work.Terminal.t list
  -> created_at:Timestamp.t
  -> updated_at:Timestamp.t
  -> (t, Error.t) result

val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Immutable identity/source/mode and terminal receipts; revision advances once.
    Prior terminal work/disposition evidence cannot disappear or change, including
    when an underlying job advances to a later attempt. *)
val validate_transition : previous:t -> t -> (unit, Error.t) result
```

## run_action

[implementation](../../lib/agent_protocol/run_action.ml) · [interface](../../lib/agent_protocol/run_action.mli)

```ocaml
(** Revisioned authored decision, collected transactionally with the actual
    moderator checkpoint. Reading/constructing an action conveys no authority. *)
type t =
  | Continue
  | Wait of Run_wake.t
  | Finish of
      { terminal : Run.Terminal.t
      ; relinquish : Run_work.t list
        (** Pending independent work transferred to retained session ownership.
              Actor denies active callback/permission/action obligations and
              already-recorded adverse outcomes. Evidence remains immutable. *)
      }
[@@deriving equal, sexp]

val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** No action is neutral; identical requests coalesce. Incompatible surviving
    actions reject before checkpoint persistence. Task.catch discarded actions
    do not participate. *)
val combine : t option -> t option -> (t option, Error.t) result
```

## run_input

[implementation](../../lib/agent_protocol/run_input.ml) · [interface](../../lib/agent_protocol/run_input.mli)

```ocaml
(** Shared immutable Run input DATA and its existing bounded codec. This module
    depends only on message content, IDs and low-level codec/limit modules;
    it does not depend on Run, Invocation, Job or native action intent.
    [Run_start.Input] is a public alias of this same type. *)
type t =
  | User_submission of Session.Message_content.t
  | Authored_start
[@@deriving sexp]

(** Existing direct content validation used by Run_start.create. This preserves
    its original behavior; it issues no Run/source/initialization authority. *)
val validate : t -> (unit, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## run_limits

[implementation](../../lib/agent_protocol/run_limits.ml) · [interface](../../lib/agent_protocol/run_limits.mli)

```ocaml
(** Hard protocol safety ceilings, independent of lower actor/runtime quotas.
    4096 occurrences matches the existing bounded retained-work observation
    ceiling; records/results cannot retain an unbounded second work graph.
    Document bytes count encoded JSON UTF-8 bytes; depth counts JSON containers. *)
val max_occurrences : int

val max_document_bytes : int
val max_depth : int
val check_count : int -> (unit, Error.t) result

(** Validate the document against the Run byte and depth ceilings. *)
val validate_document : Jsonaf.t -> (unit, Error.t) result

val list : (Jsonaf.t -> ('a, Error.t) result) -> Jsonaf.t -> ('a list, Error.t) result
```

## run_query

[implementation](../../lib/agent_protocol/run_query.ml) · [interface](../../lib/agent_protocol/run_query.mli)

```ocaml
(** Current-authority, nonactivating shared run inspection. Full work and receipt
    views require transcript/security scopes plus session visibility and either
    the original run principal or actual session administrator authority. *)
module Request : sig
  type t = private
    { session : Session_ref.t
    ; page : Page.Request.t
    }

  val create : session:Session_ref.t -> page:Page.Request.t -> (t, Error.t) result
  val sexp_of_t : t -> Sexplib0.Sexp.t
  val t_of_sexp : Sexplib0.Sexp.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Lookup_request : sig
  type t =
    { session : Session_ref.t
    ; run_id : Id.Run.t
    }

  val sexp_of_t : t -> Sexplib0.Sexp.t
  val t_of_sexp : Sexplib0.Sexp.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module View : sig
  type t = private
    { run : Run.t
    ; result_references : Run_result_reference.t list
    ; pending_action : Run_action.t option
    ; current_permission : Id.Permission.t option
      (** Exact current offer associated with this nonterminal Run by the host.
            Omitted for older peers or absent evidence. This grants no authority. *)
    ; admission_receipt : Run_receipt.t option
    ; terminal_receipt : Run_receipt.t option
    ; session_revision : int64
    ; event_sequence : int64
    }

  (** Correlates every receipt/action with immutable run/source identity. A
      completed terminal result reference remains evidence when its content has
      expired; lookup never rewrites completion to a missing-result failure. *)
  val create
    :  run:Run.t
    -> result_references:Run_result_reference.t list
    -> pending_action:Run_action.t option
    -> admission_receipt:Run_receipt.t option
    -> terminal_receipt:Run_receipt.t option
    -> session_revision:int64
    -> event_sequence:int64
    -> (t, Error.t) result

  val with_current_permission : t -> Id.Permission.t -> (t, Error.t) result
  val sexp_of_t : t -> Sexplib0.Sexp.t
  val t_of_sexp : Sexplib0.Sexp.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Outcome : sig
  (** Unknown/expired or foreign-principal evidence is unavailable, never a claim
      that the host terminated a run. Session visibility failures remain errors. *)
  type t = private
    | Available of View.t
    | Unavailable of Id.Run.t

  val available : View.t -> t
  val unavailable : Id.Run.t -> t
  val sexp_of_t : t -> Sexplib0.Sexp.t
  val t_of_sexp : Sexplib0.Sexp.t -> t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## run_receipt

[implementation](../../lib/agent_protocol/run_receipt.ml) · [interface](../../lib/agent_protocol/run_receipt.mli)

```ocaml
(** Immutable local admission/action receipt. A receipt is evidence, never current
    execution authority. Lost transport replies are reconciled without execution. *)
module Kind : sig
  type t =
    | Admission
    | Action
    | Terminal
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { run_id : Id.Run.t
  ; principal_id : Id.Principal.t
  ; source : Run_source.t
  ; key : Idempotency_key.t
  ; request_sha256 : string
  ; kind : Kind.t
  ; run_revision : int64
  ; session_revision : int64
  ; committed_at : Timestamp.t
  }
[@@deriving equal, sexp]

val create
  :  run_id:Id.Run.t
  -> principal_id:Id.Principal.t
  -> source:Run_source.t
  -> key:Idempotency_key.t
  -> request_sha256:string
  -> kind:Kind.t
  -> run_revision:int64
  -> session_revision:int64
  -> committed_at:Timestamp.t
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## run_result_reference

[implementation](../../lib/agent_protocol/run_result_reference.ml) · [interface](../../lib/agent_protocol/run_result_reference.mli)

```ocaml
(** Authorized bounded references, never retained plaintext tool/provider output.
    Read uses owning service/current transcript projection and rechecks authority. *)
type t = private
  | Job of Job_result_reference.t
  | Operation of
      { operation_id : Id.Operation.t
      ; generation : int
      ; history_ids : History.Id.t list
      ; revision : int64
      }
[@@deriving equal, sexp]

val validate : t -> (unit, Error.t) result

(** Wraps an admitted exact job outcome reference without changing its outcome. *)
val of_job_result : Job_result_reference.t -> (t, Error.t) result

val of_job : Job.t -> (t, Error.t) result

val operation
  :  operation_id:Id.Operation.t
  -> generation:int
  -> history_ids:History.Id.t list
  -> revision:int64
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## run_source

[implementation](../../lib/agent_protocol/run_source.ml) · [interface](../../lib/agent_protocol/run_source.mli)

```ocaml
(** Captured actor installation identity, independent of checkpoint revisions.
    Epoch is monotone within a session and changes on replacement/removal/reset.
    A matching runtime restore does not grant or extend source authority. *)
type t = private
  { observer : Moderator_observer.t
  ; generation : int
  ; installation_epoch : int64
  }
[@@deriving equal, sexp]

val create
  :  observer:Moderator_observer.t
  -> generation:int
  -> installation_epoch:int64
  -> (t, Error.t) result

val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## run_start

[implementation](../../lib/agent_protocol/run_start.ml) · [interface](../../lib/agent_protocol/run_start.mli)

```ocaml
(** Explicit host-authorized run start; no caller-supplied source/run identity.
    The actor captures current compiled source and current authorization. *)
module Input = Run_input

type t = private
  { session_id : Id.Session.t
  ; attachment_id : Id.Attachment.t
  ; generation : int
  ; expected_revision : int64
  ; mode : Run.Mode.t
  ; input : Input.t
  ; key : Idempotency_key.t
  }
[@@deriving sexp]

(** Both modes accept [Authored_start]; the actor still requires a genuine
    unconsumed source-bound startup. Single_turn does not recreate a consumed
    startup or authorize caller-supplied source identity. *)
val create
  :  session_id:Id.Session.t
  -> attachment_id:Id.Attachment.t
  -> generation:int
  -> expected_revision:int64
  -> mode:Run.Mode.t
  -> input:Input.t
  -> key:Idempotency_key.t
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Durable headless Run admission identity. Transport attachments are separate
    from this identity, including when a public Goal Start requires a writer. *)
val headless_request_sha256
  :  session_id:Id.Session.t
  -> generation:int
  -> expected_revision:int64
  -> mode:Run.Mode.t
  -> input:Input.t
  -> key:Idempotency_key.t
  -> (string, Error.t) result
```

## run_wake

[implementation](../../lib/agent_protocol/run_wake.ml) · [interface](../../lib/agent_protocol/run_wake.mli)

```ocaml
(** An explicit authored operator checkpoint. The execution ID is minted by the
    owning host. It identifies a completed checkpoint, not a live stack frame or
    an automated producer occurrence. The visible reason is nonblank and bounded
    by [Goal_text.Reason]. This value conveys no authority to resume work. *)
module Operator_input : sig
  type t = private
    { checkpoint : Id.Moderator_execution.t
    ; reason : Goal_text.Reason.t
    }
  [@@deriving equal]

  val feature : string

  val create
    :  checkpoint:Id.Moderator_execution.t
    -> reason:Goal_text.Reason.t
    -> (t, Error.t) result
end

(** Exact host-issued delivered occurrence. A whole schedule/subscription ID is
    insufficient: the actor validates source/install/generation and actual owner
    against its bound timer count, job attempt or subscription delivery/epoch. *)
module Occurrence : sig
  type t =
    | Job_completion of
        { job_id : Id.Job.t
        ; attempt : int
        }
    | Delivered_timer of
        { schedule_id : Id.Schedule.t
        ; delivery_count : int
        ; creator : Job.launch_owner
        ; subscription : (Id.Subscription.t * int) option
        }
    | Subscription_delivery of
        { subscription_id : Id.Subscription.t
        ; epoch : int
        ; delivery_id : Id.Delivery.t
        ; creator : Job.launch_owner
        }
    | Operator_input of Operator_input.t
  [@@deriving equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { run_id : Id.Run.t
  ; source : Run_source.t
  ; occurrence : Occurrence.t
  }
[@@deriving equal, sexp]

val operator_input : t -> Operator_input.t option
val validate : t -> (unit, Error.t) result

val create
  :  run_id:Id.Run.t
  -> source:Run_source.t
  -> occurrence:Occurrence.t
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## run_work

[implementation](../../lib/agent_protocol/run_work.ml) · [interface](../../lib/agent_protocol/run_work.mli)

```ocaml
(** Exact retained owned occurrence. This identity does not describe its outcome;
    the actor consults the actual work owner before wait/finish/custody transfer. *)
module Key : sig
  type t =
    | Operation of Id.Operation.t
    | Retained of Session_work.Key.t
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { key : Key.t
  ; generation : int
  }
[@@deriving compare, equal, sexp]

include Core.Comparator.S with type t := t

val validate : t -> (unit, Error.t) result
val create : key:Key.t -> generation:int -> (t, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

module Terminal : sig
  type outcome =
    | Succeeded
    | Failed
    | Cancelled
    | Limited
    | Interrupted
    | Unconfirmed
  [@@deriving compare, equal, sexp]

  type work = t

  (* Immutable evidence captured from the actual owner before a later retry or
      relinquishment could replace its live status. Never rewritten to success. *)
  type t = private
    { work : work
    ; outcome : outcome
    ; revision : int64
    }
  [@@deriving equal, sexp]

  val validate : t -> (unit, Error.t) result
  val create : work:work -> outcome:outcome -> revision:int64 -> (t, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## schedule

[implementation](../../lib/agent_protocol/schedule.ml) · [interface](../../lib/agent_protocol/schedule.mli)

```ocaml
(** Durable one-shot ChatML event schedules. *)

type misfire =
  | Deliver_once_immediately
  | Skip_if_expired
  | Fail
[@@deriving compare, equal, sexp]

type status =
  | Scheduled
  | Delivering
  | Delivered
  | Cancelled
  | Failed of Error.t
[@@deriving sexp]

type due =
  | At of Timestamp.t
  | After_ms of int
[@@deriving sexp]

(** Host-captured moderator authority and optional one-time subscription epoch
    binding. A legacy schedule without this record grants no script authority. *)
type ownership =
  { source : Invocation.observer
  ; creator : Job.launch_owner
  ; subscription : (Id.Subscription.t * int) option [@sexp.option]
  }
[@@deriving equal, sexp]

type t =
  { id : Id.Schedule.t
  ; session_id : Id.Session.t
  ; generation : int
  ; payload : Jsonaf.t
  ; created_at : Timestamp.t
  ; next_due_at : Timestamp.t
  ; misfire : misfire
  ; status : status
  ; delivery_count : int
  ; last_delivery_at : Timestamp.t option
  ; ownership : ownership option [@sexp.option]
    (** Owned schedules use a version-2 JSON envelope. Legacy records retain
        their original flat encoding; old readers reject the owned envelope. *)
  ; inference_provenance : Schedule_provenance.t option [@sexp.option]
    (** Immutable original source and optional inference origin. Historical
        absence remains unavailable. Positive evidence uses JSON envelope v4;
        it grants no execution, cancellation or callback authority. *)
  ; delivery_cancellation : string option [@sexp.option]
    (** Immutable cancellation of an enqueued callback, separate from the retained
        Delivered status/count/time. Present only on owned Delivered records with
        one delivery. These records require JSON envelope version 3; prior records
        keep their existing encoding and cannot silently lose a cancellation. *)
  }
[@@deriving sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Validate owned records and their lifecycle without changing the legacy
    unowned schedule contract. Binding is allowed once while still scheduled;
    source, creator, identity, payload and due time stay immutable. An enqueued
    owned callback may acquire one immutable delivery cancellation without changing
    the schedule's delivered status, count, timestamp or payload. *)
val validate : t -> (unit, Error.t) result

val validate_transition : previous:t option -> t -> (unit, Error.t) result

module List_request : sig
  type t =
    { session_id : Id.Session.t
    ; page : Page.Request.t
    ; status : string option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Get_request : sig
  type t =
    { session_id : Id.Session.t
    ; schedule_id : Id.Schedule.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Create_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; payload : Jsonaf.t
    ; due : due
    ; misfire : misfire
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Cancel_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; schedule_id : Id.Schedule.t
    ; expected_generation : int option [@sexp.option]
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Mutation_response : sig
  type nonrec t =
    { schedule : t
    ; mutation : Mutation_result.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Complete current durable record projection. Required-null option fields;
    independent of the public protocol's historical envelope variants. *)
module Storage : sig
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## schedule_provenance

[implementation](../../lib/agent_protocol/schedule_provenance.ml) · [interface](../../lib/agent_protocol/schedule_provenance.mli)

```ocaml
(** Immutable Schedule creator evidence. Historical absence and unavailable
    origin are distinct from affirmative [Unbound]. No live authority is stored. *)
type t [@@deriving equal, sexp]

(** Required persistence semantics shared by stored Schedule creator evidence and
    moderator queue occurrence metadata. Enclosing Store state/delta readers
    explicitly recognize this feature; it grants no execution permission. *)
val persistence_semantics : string

val create
  :  source:Run_source.t
  -> origin:Inference_origin.t option
  -> (t, Error.t) result

val source : t -> Run_source.t
val origin : t -> Inference_origin.t option
val validate : t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## scope

[implementation](../../lib/agent_protocol/scope.ml) · [interface](../../lib/agent_protocol/scope.mli)

```ocaml
(** Authorization scopes carried by authenticated principals. Developer scopes
    admit only their exact Check, Fixture, Live or process-local REPL method:
    none implies another or grants source reads, configured prompt/workspace
    selection, native effects, receipt disclosure or cancellation. The REPL
    foundation requires [developer.repl]; a later explicit Task action also
    requires [developer.live.run] and its separate Root/source admission. *)

type t =
  | List_prompts
  | List_workspaces
  | Create_sessions
  | View_session_transcript
  | Send_messages
  | Own_sessions
  | Answer_approvals
  | View_security_state
  | Manage_grants
  | Read_audit
  | Stop_sessions
  | Delete_sessions
  | Administer_configuration
  | Diagnostics
  | Submit_ingress
  | Provider_view
  | Provider_manage
  | Provider_select
  | View_organization
  | Manage_organization
  | Developer_check
  | Developer_fixture_run
  | Developer_live_run
  | Developer_repl
[@@deriving compare, equal, sexp]

include Core.Comparable.S with type t := t

(** [to_string t] returns the stable lowercase dotted wire name. *)
val to_string : t -> string

(** [of_string encoded] parses a stable authorization scope. *)
val of_string : string -> (t, Error.t) result

(** [to_json t] encodes one scope as a JSON string. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes one scope. *)
val of_json : Jsonaf.t -> (t, Error.t) result

(** [set_to_json scopes] encodes scopes in stable sorted order. *)
val set_to_json : Set.t -> Jsonaf.t

(** [set_of_json json] decodes a scope array and rejects duplicates. *)
val set_of_json : Jsonaf.t -> (Set.t, Error.t) result
```

## search_hit

[implementation](../../lib/agent_protocol/search_hit.ml) · [interface](../../lib/agent_protocol/search_hit.mli)

```ocaml
(** A disclosed occurrence in current canonical history; identity is host-owned.
    Revisions are observations, not authorization or proof the hit still exists.
    The snippet contains only readable user/assistant text. Part index is the
    zero-based public message-content position, including non-text parts. *)
type t [@@deriving sexp_of]

val create
  :  session:Session_ref.t
  -> generation:int
  -> session_revision:int64
  -> history_id:History.Id.t
  -> content_revision:History.Content_revision.t
  -> part_index:int
  -> snippet:Search_snippet.t
  -> (t, Error.t) result

val session : t -> Session_ref.t
val generation : t -> int
val session_revision : t -> int64
val history_id : t -> History.Id.t
val content_revision : t -> History.Content_revision.t
val part_index : t -> int
val snippet : t -> Search_snippet.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## search_navigation

[implementation](../../lib/agent_protocol/search_navigation.ml) · [interface](../../lib/agent_protocol/search_navigation.mli)

```ocaml
(** Navigation is a fresh authorized lookup, never authority conveyed by a hit.
    The supplied snippet is ignored. The query reapplies current catalog filters;
    its pagination cursor is not part of navigation. *)
module Request : sig
  type t

  val create : query:Search_query.t -> hit:Search_hit.t -> (t, Error.t) result
  val query : t -> Search_query.t
  val hit : t -> Search_hit.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
  val sexp_of_t : t -> Sexplib.Sexp.t
  val t_of_sexp : Sexplib.Sexp.t -> t
end

(** Plain text from one readable canonical entry. Text is at most 2048 UTF-8
    bytes; [truncated] explicitly records omitted text. No raw provider data,
    reasoning, image URI or tool payload is represented. *)
module Entry : sig
  type t

  val create
    :  history_id:History.Id.t
    -> content_revision:History.Content_revision.t
    -> text:string
    -> truncated:bool
    -> (t, Error.t) result

  val history_id : t -> History.Id.t
  val content_revision : t -> History.Content_revision.t
  val text : t -> string
  val truncated : t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Response : sig
  type t = private
    | Current of
        { hit : Search_hit.t
        ; context : Entry.t list
        }
    | Changed of History.Content_revision.t
    | Unavailable

  (** Up to five chronological canonical positions around the target. Excluded
      positions are omitted, not replaced by more distant entries. The context
      includes the target and has unique IDs; its revision agrees with [hit]. *)
  val current : hit:Search_hit.t -> context:Entry.t list -> (t, Error.t) result

  val changed : History.Content_revision.t -> t
  val unavailable : t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
  val sexp_of_t : t -> Sexplib.Sexp.t
  val t_of_sexp : Sexplib.Sexp.t -> t
end
```

## search_page

[implementation](../../lib/agent_protocol/search_page.ml) · [interface](../../lib/agent_protocol/search_page.mli)

```ocaml
(** Bounded traversal progress, not a relevance-ranked or exact-count result.
    A partial page must carry a continuation and make observable scan progress;
    it may contain zero hits. Only a complete traversal sets reached_end. *)
type t [@@deriving sexp]

val create
  :  hits:Search_hit.t list
  -> next_cursor:Page.Cursor.t option
  -> reached_end:bool
  -> scanned_entries:int
  -> scanned_sessions:int
  -> (t, Error.t) result

val hits : t -> Search_hit.t list
val next_cursor : t -> Page.Cursor.t option
val reached_end : t -> bool
val scanned_entries : t -> int
val scanned_sessions : t -> int
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## search_query

[implementation](../../lib/agent_protocol/search_query.ml) · [interface](../../lib/agent_protocol/search_query.mli)

```ocaml
(** Conversation search reuses catalog selectors. Page limit counts hits (1–100),
    while scan_limit bounds examined canonical entries (1–512), including misses.
    Ordering is Created_at/Ascending with the catalog's stable session-ID ties,
    then canonical entry order. A zero-hit partial page can have a continuation.
    Query JSON is bounded to 64 KiB with at most 128 label filters.
    Cursors belong to search and cannot be reused for catalog listing. *)
type t [@@deriving sexp]

val create
  :  server_id:Id.Server.t
  -> term:Search_term.t
  -> catalog:Session.List_request.t
  -> scan_limit:int
  -> (t, Error.t) result

val server_id : t -> Id.Server.t
val term : t -> Search_term.t
val catalog : t -> Session.List_request.t
val scan_limit : t -> int
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## search_snippet

[implementation](../../lib/agent_protocol/search_snippet.ml) · [interface](../../lib/agent_protocol/search_snippet.mli)

```ocaml
(** Plain text with one highlighted literal occurrence. Offsets and lengths count
    UTF-8 bytes, relative to [text], and both ends are Unicode scalar boundaries.
    At most 2048 bytes; no HTML or terminal rendering interpretation is implied.
    Truncation flags describe omitted source text, never an incomplete search. *)
type t [@@deriving equal, sexp_of]

val create
  :  text:string
  -> highlight_start:int
  -> highlight_length:int
  -> truncated_before:bool
  -> truncated_after:bool
  -> (t, Error.t) result

val text : t -> string
val highlight_start : t -> int
val highlight_length : t -> int
val truncated_before : t -> bool
val truncated_after : t -> bool
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## search_term

[implementation](../../lib/agent_protocol/search_term.ml) · [interface](../../lib/agent_protocol/search_term.mli)

```ocaml
(** A nonempty UTF-8 literal of at most 256 bytes. ASCII letters match without
    regard to case; every other UTF-8 byte matches exactly. No normalization,
    regular expressions, tokenization or locale-sensitive folding. *)
type t [@@deriving equal, sexp_of]

val create : string -> (t, Error.t) result
val text : t -> string
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## session

[implementation](../../lib/agent_protocol/session.ml) · [interface](../../lib/agent_protocol/session.mli)

```ocaml
(** Session specifications, lifecycle projections, attachments, and core requests. *)

type execution_host =
  | Daemon
  | Embedded
[@@deriving compare, equal, sexp]

type stop_mode =
  | Graceful
  | Cancel
[@@deriving compare, equal, sexp]

type liveness =
  | Detached
  | Owner_bound of
      { disconnect_grace_ms : int
      ; stop_mode : stop_mode
      }
  | Process_bound
[@@deriving compare, equal, sexp]

type persistence =
  | Durable
  | Transient
[@@deriving compare, equal, sexp]

type desired_state =
  | Running
  | Stopped
[@@deriving compare, equal, sexp]

type observed_state =
  | Stopped
  | Queued_for_slot
  | Starting
  | Recovering
  | Idle
  | Running_turn of Id.Operation.t
  | Compacting of Id.Operation.t
  | Waiting_for_permission of Id.Permission.t
  | Stopping
  | Failed of Error.t
[@@deriving sexp]

type attachment_mode =
  | Owner_read_write
  | Read_write
  | Read_only
[@@deriving compare, equal, sexp]

(** Stable lifecycle codecs used by snapshots and durable event payloads. *)
val desired_state_to_string : desired_state -> string

val desired_state_of_json : Jsonaf.t -> (desired_state, Error.t) result
val observed_state_to_json : observed_state -> Jsonaf.t
val observed_state_of_json : Jsonaf.t -> (observed_state, Error.t) result

module Prompt_ref : sig
  type t =
    | Catalog of Id.Prompt_definition.t
    | Local_path of string
    | Generated of Id.Prompt_revision.t
    (** Pinned generated definition, identified in session summaries. This is not
        an execution grant; ordinary session.create cannot admit this reference.
        Generated creation requires the scoped delegation service. *)
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Workspace_request : sig
  type t =
    | Configured of Id.Workspace_definition.t
    | Current
    | Local_path of string
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Spec : sig
  type t =
    { execution_host : execution_host
    ; prompt : Prompt_ref.t
    ; workspace : Workspace_request.t
    ; liveness : liveness
    ; persistence : persistence
    ; permission_profile : string option
    ; start_immediately : bool
    ; display_name : string option
    ; labels : (string * string) list
    }
  [@@deriving sexp]

  (** [create ...] validates host/liveness/persistence combinations and metadata. *)
  val create
    :  execution_host:execution_host
    -> prompt:Prompt_ref.t
    -> workspace:Workspace_request.t
    -> liveness:liveness
    -> persistence:persistence
    -> ?permission_profile:string
    -> start_immediately:bool
    -> ?display_name:string
    -> labels:(string * string) list
    -> unit
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t

  (** Structural decoding retains historical metadata strings; authored creation
      additionally uses [create], including at Create_request decoding. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** Optional status-visible aggregate. This local sexp codec preserves presence;
    value decoding uses the same bounded validated safe summary JSON codec. It is
    not a generic deserializer for provider/private Presence payloads. *)
module Inference_summary : sig
  type t = Inference_query.Summary.t History_entry.Payload.Presence.t

  val sexp_of_t : t -> Core.Sexp.t
  val t_of_sexp : Core.Sexp.t -> t
end

type t =
  { id : Id.Session.t
  ; creator : Id.Principal.t option
  ; created_at : Timestamp.t
  ; updated_at : Timestamp.t
  ; generation : int
  ; spec : Spec.t
  ; desired_state : desired_state
  ; observed_state : observed_state
  ; prompt_revision : Id.Prompt_revision.t option
  ; workspace_instance : Id.Workspace_instance.t option
  ; active_operation : Operation.t option
  ; revision : int64
  ; metadata_revision : int64 [@sexp.default 0L]
  ; organization : Session_organization.Values.t
        [@sexp.default Session_organization.Values.empty]
    (** Nonnegative organization counter. Streaming changes advance [revision]
        while leaving this counter intact. Legacy summaries default to zero. *)
  ; latest_event_sequence : int64
  ; inference_summary : Inference_summary.t
        [@sexp.default History_entry.Payload.Presence.Absent]
  }
[@@deriving sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

module Owner_lease : sig
  type t =
    { generation : int64
    ; expires_at : Timestamp.t
    ; disconnect_grace_until : Timestamp.t option
    ; principal_id : Id.Principal.t option [@sexp.option]
    ; reclaim_token_sha256 : string option [@sexp.option]
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Attachment : sig
  type t =
    { id : Id.Attachment.t
    ; session_id : Id.Session.t
    ; mode : attachment_mode
    ; owner_lease : Owner_lease.t option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Create_request : sig
  type t =
    { spec : Spec.t
    ; requested_mode : attachment_mode option
    ; subscribe : bool
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module List_request : sig
  type t =
    { page : Page.Request.t
    ; desired_state : desired_state option
    ; prompt_id : Id.Prompt_definition.t option
    ; workspace_id : Id.Workspace_definition.t option
    ; owner_principal_id : Id.Principal.t option
    ; organization : Session_organization.Query.t
    ; labels : (string * string) list
    ; sort : Session_catalog_query.Sort.t
    ; archive : Session_catalog_query.Archive_filter.t
    ; creator_principal_id : Id.Principal.t option
    ; active_owner_principal_id : Id.Principal.t option
    }
  [@@deriving sexp]

  (** Validate native selectors and sort label keys without a JSON round trip. *)
  val normalize : t -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Get_request : sig
  type t =
    { session_id : Id.Session.t
    ; history : History.Window_request.t option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Attach_request : sig
  type t =
    { session_id : Id.Session.t
    ; requested_mode : attachment_mode
    ; subscribe : bool
    ; after_sequence : int64 option
    ; history_budget : History_budget.t option [@sexp.option]
    ; reclaim_token : string option
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Detach_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Renew_owner_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; lease_generation : int64
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Start_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; queue_if_limited : bool
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Stop_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; mode : stop_mode
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Cancel_operation_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; operation_id : Id.Operation.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Message_content : sig
  type kind =
    | Plain_text
    | Chatmd
  [@@deriving compare, equal, sexp]

  type t =
    { kind : kind
    ; text : string
    ; attachments : Blob.Input.t list
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Send_message_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; content : Message_content.t
    ; timing : Pending_input.Timing.t [@sexp.default Pending_input.Timing.Safe_boundary]
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Compact_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_revision : int64 option
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Delete_history_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; history_id : History.Id.t
    ; expected_revision : int64
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

(** An absent attachment requests retained access under current principal
    visibility and method scopes. A supplied attachment must remain current.
    Encoding omits absence; explicit JSON null is invalid. No execution admission. *)
module Export_request : sig
  type format =
    | Chatmd
    | Json
  [@@deriving compare, equal, sexp]

  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t option
    ; format : format
    ; revision : int64 option
    ; history : History.Window_request.t option
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Reset_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_revision : int64
    ; keep_history : bool
    ; keep_tasks : bool
    ; keep_cache : bool
    ; keep_workspace : bool
    ; keep_grants : bool
    ; keep_labels : bool
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Rebuild_request : sig
  type prompt_choice =
    | Pinned
    | Current_catalog
  [@@deriving compare, equal, sexp]

  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_revision : int64
    ; prompt_choice : prompt_choice
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Upgrade_prompt_request : sig
  (** A strict request targets the current catalog revision of the session's
      installed prompt definition. Negotiate [current_catalog_feature] first. *)
  val current_catalog_feature : string

  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_revision : int64
    ; target_revision : Id.Prompt_revision.t
    ; allow_migration : bool
    ; require_current_catalog : bool
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  module Moderator_consent : sig
    val required : Error.t
    val is_required : Error.t -> bool
  end

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Delete_request : sig
  type policy =
    | Archive
    | Remove
  [@@deriving compare, equal, sexp]

  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_revision : int64
    ; policy : policy
    ; confirmation : string
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val policy_to_string : policy -> string
  val policy_of_json : Jsonaf.t -> (policy, Error.t) result
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## session_activity

[implementation](../../lib/agent_protocol/session_activity.ml) · [interface](../../lib/agent_protocol/session_activity.mli)

```ocaml
(** Payload-free attention observed from existing session/work owners. Reading is
    not acknowledgement; unresolved rows never disappear because a client read them. *)
module Reason : sig
  type t =
    | Approval
    | Input_required
    | Failure
    | Completion_pending
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Attention : sig
  type entity =
    | Permission of Id.Permission.t
    | Operation of Id.Operation.t
    | Work of Session_work.Key.t
    | Session
  [@@deriving compare, equal, sexp]

  type t = private
    { entity : entity
    ; reason : Reason.t
    ; unresolved : bool
    ; expired : bool
    }
  [@@deriving sexp]

  val create
    :  entity:entity
    -> reason:Reason.t
    -> unresolved:bool
    -> expired:bool
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
  val compare_key : t -> t -> int
end

module Transient : sig
  (** Unloaded/restarted snapshots have no durable active-call/progress authority. *)
  type t =
    | Unavailable
    | Live of
        { tool_calls : int
        ; agent_calls : int
        }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { summary : Session_activity_summary.t
  ; attention : Attention.t list
  ; work_count : int
  ; transient : Transient.t
  ; usage : Inference_query.Summary.t
  }
[@@deriving sexp]

val create
  :  summary:Session_activity_summary.t
  -> attention:Attention.t list
  -> work_count:int
  -> transient:Transient.t
  -> usage:Inference_query.Summary.t
  -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## session_activity_summary

[implementation](../../lib/agent_protocol/session_activity_summary.ml) · [interface](../../lib/agent_protocol/session_activity_summary.mli)

```ocaml
(** Safe command-center session projection. Explicitly excludes Session.Spec,
    raw errors, prompt/workspace configuration, tool arguments/results and
    operation interruption text. Metadata is intentionally visible. *)
module Observed : sig
  type t =
    | Stopped
    | Queued_for_slot
    | Starting
    | Recovering
    | Idle
    | Running_turn
    | Compacting
    | Waiting_for_permission
    | Stopping
    | Failed
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Operation : sig
  (** Exact foreground lifecycle without raw failure/interruption payloads. *)
  module Status : sig
    type t =
      | Starting
      | Running
      | Cancelling
      | Completed
      | Failed
      | Cancelled
      | Interrupted
    [@@deriving compare, equal, sexp]

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Error.t) result
  end

  type t = private
    { id : Id.Operation.t
    ; generation : int
    ; kind : Operation.kind
    ; status : Status.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { session : Session_ref.t
  ; display_name : string option
  ; labels : (string * string) list
  ; creator : Id.Principal.t option
  ; created_at : Timestamp.t
  ; updated_at : Timestamp.t
  ; generation : int
  ; revision : int64
  ; metadata_revision : int64
  ; latest_event_sequence : int64
  ; execution_host : Session.execution_host
  ; liveness : Session.liveness
  ; persistence : Session.persistence
  ; desired_state : Session.desired_state
  ; observed : Observed.t
  ; archived : bool
  ; effective_organization : Session_organization.Values.t
  ; active_owner_principal_id : Id.Principal.t option
  ; active_operation : Operation.t option
  }
[@@deriving sexp]

(** Copies only named safe fields from the already-authorized checked catalog.
    Validates revisions/generation and metadata structural invariants. *)
val of_catalog : Session_catalog.t -> server_id:Id.Server.t -> (t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## session_catalog

[implementation](../../lib/agent_protocol/session_catalog.ml) · [interface](../../lib/agent_protocol/session_catalog.mli)

```ocaml
(** Catalog projection: archive state is registry-owned, and active ownership
    is evaluated at query time. Neither field is persisted in Session.t. Missing
    legacy wire fields decode to [false]/[None], never to creator ownership. *)
type t =
  { session : Session.t
  ; active_owner_principal_id : Id.Principal.t option
  ; archived : bool
  ; lifecycle_revision : Session_lifecycle.Revision.t
  ; admission : Session_lifecycle.Result.Admission.t
  ; effective_organization : Session_organization.Values.t
  }
[@@deriving sexp]

(** Bind the original catalog row revisions to the verified server that supplied
    them. Refreshing the row before building this witness loses the selection. *)
val lifecycle_expected
  :  t
  -> server_id:Id.Server.t
  -> (Session_lifecycle.Expected.t, Error.t) result

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
```

## session_catalog_query

[implementation](../../lib/agent_protocol/session_catalog_query.ml) · [interface](../../lib/agent_protocol/session_catalog_query.mli)

```ocaml
(** Catalog ordering uses bytewise display-name comparison and ascending typed
    session-id tie breaking, independently of the primary direction. *)
module Sort : sig
  type field =
    | Created_at
    | Updated_at
    | Display_name
  [@@deriving compare, equal, sexp]

  type direction =
    | Ascending
    | Descending
  [@@deriving compare, equal, sexp]

  type t =
    { field : field
    ; direction : direction
    }
  [@@deriving compare, equal, sexp]

  val default : t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Archive_filter : sig
  type t =
    | Active
    | Archived
    | All
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## session_configuration

[implementation](../../lib/agent_protocol/session_configuration.ml) · [interface](../../lib/agent_protocol/session_configuration.mli)

```ocaml
open! Core
module Error = Protocol_error

(** Nonsecret configuration intent. Patches preserve unknown private target data;
    constructing a patch grants no profile/account or tool authority. *)
module Patch : sig
  type t [@@deriving sexp]

  (** [settings] are explicit overrides, including absent/null/value. Duplicate
      names, empty patches and oversized data reject at construction/decoding. *)
  val create
    :  ?model:string
    -> ?profile:string
    -> settings:Inference.Request.Setting.t list
    -> unit
    -> (t, Error.t) Result.t

  val model : t -> string option
  val profile : t -> string option
  val settings : t -> Inference.Request.Setting.t list
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

(** Effective is a host capture, never a second mutable settings store. Preparing
    is scoped to a live root request and is cleared on failure/cancellation.
    All Configuration values use the existing explicit safe whitelist. *)
type phase =
  | Preparing
  | Effective
  | Retained
[@@deriving equal, sexp]

type capture =
  { operation_id : Id.Operation.t
  ; revision : int64
  ; phase : phase
  ; configuration : (Inference.Observation.Configuration.t[@sexp.opaque])
  }
[@@deriving sexp]

type t =
  { revision : int64
  ; selected : (Inference.Observation.Configuration.t option[@sexp.opaque])
  ; capture : capture option
  ; pending : bool
  }
[@@deriving sexp]

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) Result.t

module Get_request : sig
  type t = { session_id : Id.Session.t } [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Update_request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_generation : int
    ; expected_revision : int64
    ; patch : Patch.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end
```

## session_configuration_options

[implementation](../../lib/agent_protocol/session_configuration_options.ml) · [interface](../../lib/agent_protocol/session_configuration_options.mli)

```ocaml
open! Core
module Error = Protocol_error

val feature : string

module Choice : sig
  type effort =
    | No_reasoning
    | Minimal
    | Low
    | Medium
    | High
    | Extra_high
  [@@deriving compare, equal, sexp]

  type t [@@deriving compare, equal, sexp]

  (** An operator-declared model and optional explicit reasoning override.
      Omitting the override retains the selected settings. An explicit effort
      writes the complete reasoning setting, including its optional summary. *)
  val create : model:string -> ?effort:effort -> unit -> (t, Error.t) Result.t

  val model : t -> string
  val effort_of_string : string -> (effort, Error.t) Result.t
  val effort : t -> effort option
  val patch : t -> (Session_configuration.Patch.t, Error.t) Result.t

  (** Preserve the existing optional reasoning summary when materializing a
      candidate for a specific session. Unknown members cannot be projected. *)
  val retain_reasoning
    :  t
    -> settings:Inference.Request.Setting.t list
    -> (t, Error.t) Result.t
end

val maximum_choices : int

module Request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; generation : int
    ; revision : int64
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

type readiness =
  | Unknown
  | Configured
  | Action_required
  | Unavailable
[@@deriving equal, sexp]

type t = private
  { generation : int
  ; revision : int64
  ; choices : Choice.t list option
  ; readiness : readiness
  }
[@@deriving sexp]

(** [None] means the host has no applicable declaration or the attachment
    cannot edit configuration. [Some []] means none of the declared choices
    survived current host preparation. [Configured] describes credential
    metadata only. It does not attest a successful request. *)
val create
  :  generation:int
  -> revision:int64
  -> choices:Choice.t list option
  -> readiness:readiness
  -> (t, Error.t) Result.t

val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) Result.t
```

## session_lifecycle

[implementation](../../lib/agent_protocol/session_lifecycle.ml) · [interface](../../lib/agent_protocol/session_lifecycle.mli)

```ocaml
open! Core

(** Host-qualified lifecycle requests, independent of actor/store implementation.
    Restoring retains all session/workspace content but grants no execution. *)
module Revision : sig
  type t [@@deriving compare, equal, sexp]

  val zero : t
  val one : t
  val of_int64 : int64 -> (t, Protocol_error.t) Result.t
  val to_int64 : t -> int64
  val succ : t -> (t, Protocol_error.t) Result.t
end

module Expected : sig
  type t [@@deriving equal, sexp]

  val create
    :  reference:Session_ref.t
    -> generation:int
    -> session_revision:int64
    -> lifecycle_revision:Revision.t
    -> (t, Protocol_error.t) Result.t

  val reference : t -> Session_ref.t
  val generation : t -> int
  val session_revision : t -> int64
  val lifecycle_revision : t -> Revision.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) Result.t
end

module Request : sig
  (** Method determines Restore or Resume. The identity/generation/revisions and
      original idempotency key are part of the immutable original request digest.
      No attachment is required for an archived unloaded session. *)
  type t [@@deriving sexp]

  val create : expected:Expected.t -> idempotency_key:Idempotency_key.t -> t
  val expected : t -> Expected.t
  val idempotency_key : t -> Idempotency_key.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) Result.t
end

(** A bounded, nonowner attachment to an observed active incarnation. Session
    revision is a floor. Ordinary content advances within the same lifecycle do
    not invalidate selection. *)
module Observed_attach : sig
  val feature : string

  module Mode : sig
    type t =
      | Read_only
      | Read_write
    [@@deriving sexp]

    val attachment_mode : t -> Session.attachment_mode
  end

  type t = private
    { expected : Expected.t
    ; mode : Mode.t
    ; history_budget : History_budget.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val create
    :  expected:Expected.t
    -> mode:Mode.t
    -> history_budget:History_budget.t
    -> idempotency_key:Idempotency_key.t
    -> t

  val reference : t -> Session_ref.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) Core.Result.t
end

(** An exact, explicit action on a stopped retained session. Both generation
    and revisions must still match. The host checks authority and archived or
    explicit-resume eligibility under its lifecycle reservation. *)
module Retained_delete : sig
  val feature : string
  val method_name : string

  type t = private
    { expected : Expected.t
    ; policy : Session.Delete_request.policy
    ; confirmation : string
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  (** [confirmation] must equal the session ID in [expected]. *)
  val create
    :  expected:Expected.t
    -> policy:Session.Delete_request.policy
    -> confirmation:string
    -> idempotency_key:Idempotency_key.t
    -> (t, Protocol_error.t) Result.t

  val reference : t -> Session_ref.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) Result.t
end

module Result : sig
  module Status : sig
    type t =
      | Active
      | Archived
      | Removed
    [@@deriving equal, sexp]

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Protocol_error.t) Core.Result.t
  end

  module Admission : sig
    type t =
      | Automatic
      | Explicit_resume_required
    [@@deriving equal, sexp]

    val to_json : t -> Jsonaf.t
    val of_json : Jsonaf.t -> (t, Protocol_error.t) Core.Result.t
  end

  module Action : sig
    type t =
      | Archive
      | Restore
      | Resume
      | Remove
    [@@deriving equal, sexp]
  end

  module Disposition : sig
    type t =
      | Applied
      | Already_current
    [@@deriving equal, sexp]
  end

  (** Validating create/decoder enforces legal status/action/admission pairs,
      nonnegative anchors and nonzero archived/removed lifecycle revisions.
      Exposes actual current disposition rather than inventing replacement state. *)
  type t [@@deriving sexp]

  val expected : t -> Expected.t
  val latest_event_sequence : t -> int64
  val status : t -> Status.t
  val admission : t -> Admission.t
  val action : t -> Action.t
  val disposition : t -> Disposition.t
  val completed_at : t -> Timestamp.t

  val create
    :  reference:Session_ref.t
    -> generation:int
    -> session_revision:int64
    -> latest_event_sequence:int64
    -> lifecycle_revision:Revision.t
    -> status:Status.t
    -> admission:Admission.t
    -> action:Action.t
    -> disposition:Disposition.t
    -> completed_at:Timestamp.t
    -> (t, Protocol_error.t) Core.Result.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) Core.Result.t

  (** Validate the original reference/action, canonical position and lifecycle outcome. *)
  val matches_retained_delete : t -> Retained_delete.t -> bool

  val matches_resume : t -> Request.t -> bool
end

module Observation : sig
  (** Current nonactivating observation; never an execution capability. *)
  type t [@@deriving sexp]

  val create
    :  expected:Expected.t
    -> status:Result.Status.t
    -> admission:Result.Admission.t
    -> (t, Protocol_error.t) Core.Result.t

  val expected : t -> Expected.t
  val status : t -> Result.Status.t
  val admission : t -> Result.Admission.t
  val matches_session : t -> Session.t -> bool
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Protocol_error.t) Core.Result.t
end
```

## session_metadata

[implementation](../../lib/agent_protocol/session_metadata.ml) · [interface](../../lib/agent_protocol/session_metadata.mli)

```ocaml
(** Organization metadata confers no execution authority. Stored values retain
    historical strings under their document bounds; label keys are unique.
    Authored patches separately bound names to 1024 bytes, 128 label operations,
    keys to 256 bytes and values to 4096 bytes and reject malformed text. *)
module Values : sig
  type t = private
    { display_name : string option
    ; labels : (string * string) list
    }
  [@@deriving equal, sexp]

  val create
    :  display_name:string option
    -> labels:(string * string) list
    -> (t, Error.t) Result.t
end

module Patch : sig
  type name_change =
    | Keep
    | Set of string
    | Clear
  [@@deriving equal, sexp]

  type t [@@deriving sexp]

  (** Duplicate keys and overlapping set/remove operations are invalid. *)
  val create
    :  name:name_change
    -> set_labels:(string * string) list
    -> remove_labels:string list
    -> (t, Error.t) Result.t

  val apply : t -> Values.t -> (Values.t, Error.t) Result.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Request : sig
  type t =
    { session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_metadata_revision : int64
    ; patch : Patch.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end
```

## session_organization

[implementation](../../lib/agent_protocol/session_organization.ml) · [interface](../../lib/agent_protocol/session_organization.mli)

```ocaml
(** Host-qualified historical membership, independent of execution workspace,
    prompt, provider, grants and session-content authority. IDs in [Values] need
    not remain live; current existence/visibility belongs to the host projection. *)
module Values : sig
  type t = private
    { project_id : Id.Project.t option
    ; collection_ids : Id.Collection.t list
    }
  [@@deriving equal, sexp]

  val empty : t

  (** Reject duplicates and more than 128 collections. Normalize collection IDs
      by [Id.Collection.compare]; project and collection namespaces remain typed. *)
  val create
    :  project_id:Id.Project.t option
    -> collection_ids:Id.Collection.t list
    -> (t, Error.t) result

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Patch : sig
  type project_change =
    | Keep
    | Set of Id.Project.t
    | Clear
  [@@deriving equal, sexp]

  type t [@@deriving sexp]

  (** Each operation list is bounded to 128 distinct IDs; overlapping add/remove
      is invalid. Apply enforces the total 128 collection bound. *)
  val create
    :  project:project_change
    -> add_collections:Id.Collection.t list
    -> remove_collections:Id.Collection.t list
    -> (t, Error.t) result

  (** Clear/remove absent IDs are no-ops; never resolves current host objects. *)
  val apply : t -> previous:Values.t -> (Values.t, Error.t) result

  (** Set/add references requiring group ownership authorization before fresh
      admission, receipt lookup or idempotent replay. Cleanup has no references. *)
  val requested_groups : t -> Values.t

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Request : sig
  type t =
    { host_id : Id.Server.t
    ; session_id : Id.Session.t
    ; attachment_id : Id.Attachment.t
    ; expected_metadata_revision : int64
    ; patch : Patch.t
    ; idempotency_key : Idempotency_key.t
    }
  [@@deriving sexp]

  (** Decode rejects negative revision and malformed/bounded patch values. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Query : sig
  module Project : sig
    type t =
      | Any
      | Unassigned
      | Project of Id.Project.t
    [@@deriving equal, sexp]
  end

  type t = private
    { project : Project.t
    ; collection_all_of : Id.Collection.t list
    }
  [@@deriving equal, sexp]

  val default : t

  (** Reject duplicate or more than 128 collection filters; normalize typed IDs. *)
  val create
    :  project:Project.t
    -> collection_all_of:Id.Collection.t list
    -> (t, Error.t) result

  (** [Any] and no collections needs no additional organization read grant. *)
  val requires_organization_view : t -> bool

  val matches : t -> effective:Values.t -> bool
  val to_fields : t -> (string * Jsonaf.t) list
  val of_fields : Json_codec.fields -> (t, Error.t) result
end
```

## session_ref

[implementation](../../lib/agent_protocol/session_ref.ml) · [interface](../../lib/agent_protocol/session_ref.mli)

```ocaml
(** Persistent host-qualified identity; carries no connection or execution grant. *)
type t [@@deriving compare, equal, sexp_of]

val create : server_id:Id.Server.t -> session_id:Id.Session.t -> t
val server_id : t -> Id.Server.t
val session_id : t -> Id.Session.t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Snapshot lifecycle observations use this decoder. Both string IDs are
    admitted through their validated constructors; decoding grants no authority. *)
val t_of_sexp : Sexplib0.Sexp.t -> t
```

## session_seed

[implementation](../../lib/agent_protocol/session_seed.ml) · [interface](../../lib/agent_protocol/session_seed.mli)

```ocaml
open! Core
module Error = Protocol_error

(** New stopped conversation with an already-converted neutral transcript.
    This command conveys no runtime, source, workspace or tool authority. *)
module Transcript : sig
  type t [@@deriving sexp]

  (** Validate complete neutral payloads, distinct IDs and ordered relations.
      Entries must be nonredacted Canonical entries at content revision zero;
      their role/kind must agree with the neutral payload owner. Provider item IDs,
      opaque call IDs, field order and numeric spellings remain unchanged. Missing
      archived calls remain legal under the existing relation validator.

      Bound input before derived allocations. Positive [max_entries] and
      [max_work_steps] cover this invocation, including semantic validation;
      [limits] bounds compact JSON bytes, depth, fields and nodes. Checkpoint
      exceptions propagate unchanged. This operation invokes no Converter.
      The actual new session namespace is checked separately by its state owner. *)
  val create
    :  History.entry list
    -> next_history_sequence:int64
    -> limits:Document_schema.Limits.t
    -> max_entries:int
    -> max_work_steps:int
    -> checkpoint:(unit -> unit)
    -> (t, Error.t) Result.t

  val entries : t -> History.entry list
  val next_history_sequence : t -> int64
  val to_json : t -> Jsonaf.t

  (** Strict admission under the existing 16 MiB transport/durable document
      ceiling. The sexp reader applies the same invariant checks. No client
      provenance becomes a private invocation, authorization or operation receipt. *)
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Code_selection : sig
  type t =
    | Catalog of
        { definition_id : Id.Prompt_definition.t
        ; expected_revision : Id.Prompt_revision.t
        }
    | Retained of Session_lifecycle.Expected.t
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Request : sig
  type t [@@deriving sexp]

  (** Validate an authored Catalog prompt selector and Configured workspace,
      [start_immediately=false] and ordinary Spec metadata/host combinations.
      Catalog selection must agree with [spec.prompt]; Retained selection is
      checked against the actual retained definition by the host. No initial
      attachment or subscription exists in this request.

      The original command binds the complete seed, selector, Spec and key;
      existing request and receipt ceilings still apply. There is no hidden
      upload table or truncated history. A different key is a new conversation. *)
  val create
    :  Session.Spec.t
    -> code:Code_selection.t
    -> transcript:Transcript.t
    -> idempotency_key:Idempotency_key.t
    -> (t, Error.t) Result.t

  val spec : t -> Session.Spec.t
  val code : t -> Code_selection.t
  val transcript : t -> Transcript.t
  val idempotency_key : t -> Idempotency_key.t
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) Result.t
end

module Result : sig
  type t = { session_id : Id.Session.t } [@@deriving sexp]

  (** Persisted stopped identity. Activation/attachment is a subsequent separately
      authorized command. The ordinary receipt summary is Created_session. *)
  val to_json : t -> Jsonaf.t

  val of_json : Jsonaf.t -> (t, Error.t) Core.Result.t
end
```

## session_storage_semantics

[implementation](../../lib/agent_protocol/session_storage_semantics.ml) · [interface](../../lib/agent_protocol/session_storage_semantics.mli)

```ocaml
(** Explicit feature names understood by stored session state/delta children.
    Store transaction and snapshot envelopes do not support these semantics on
    themselves. These constants convey no runtime or admission authority. *)
val delegated_usage : string

val goal_descendants : string
val policy_canonical_usage : string
val goal_policy_contributions : string
val recurrence_run_origin : string
val ingress_provenance : string
val queue_occurrence_producer : string
val supported_children : string list

(** Captured current-installation lifecycle pointer; no execution authority. *)
val moderator_lifecycle : string

(** Typed source-bound local recovery ledger, independent of ordinary history. *)
val recovery_windows : string

val recovery_installed_originals : string
val recovery_effective : string
val recovery_effective_archive : string
val recovery_effective_attempt : string

(** Exact membership survives withdrawal. Older reducers must reject even a journal-only edit or deletion. *)
val recovery_withdrawals : string

(** Durable immutable Goal association on a captured recurrence definition. *)
val recurrence_controller_goal : string

val recovery_notes : string
val recovery_note_shares : string
val recovery_reminders : string
val recovery_rollover : string
val recovery_rollover_commit : string
val recovery_checkpoint_rollover : string
val recovery_rollover_batch : string
val recovery_rollover_continuation : string
val recovery_rollover_hooks : string
val recovery_checkpoint_opportunity : string
val recovery_authored_checkpoint : string
val recovery_capacity_rollover : string
val recovery_rollover_turn_retirement : string
```

## session_work

[implementation](../../lib/agent_protocol/session_work.ml) · [interface](../../lib/agent_protocol/session_work.mli)

```ocaml
(** Payload-free work occurrence projections. Current security-view and transcript
    visibility are required by the server; decoding grants no control capability. *)
module Key : sig
  type t =
    | Job of
        { id : Id.Job.t
        ; attempt : int
        }
    | Schedule of Id.Schedule.t
    | Invocation of Id.Invocation.t
    | Subscription of Id.Subscription.t
    | Delivery of Id.Delivery.t
    | Moderator_execution of Id.Moderator_execution.t
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Status : sig
  type t =
    | Accepted
    | Running
    | Waiting_approval
    | Waiting_work
    | Succeeded
    | Failed
    | Cancelled
    | Interrupted
    | Unsupported
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Delivery_state : sig
  type t =
    | Not_applicable
    | Pending
    | Acknowledged
    | Discarded
  [@@deriving compare, equal, sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end

type t = private
  { session : Session_ref.t
  ; generation : int
  ; key : Key.t
  ; status : Status.t
  ; delivery : Delivery_state.t
  ; revision : int64
  }
[@@deriving sexp]

val create
  :  session:Session_ref.t
  -> generation:int
  -> key:Key.t
  -> status:Status.t
  -> delivery:Delivery_state.t
  -> revision:int64
  -> (t, Error.t) result

val compare_key : t -> t -> int
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

module Query : sig
  type t =
    { session : Session_ref.t
    ; page : Page.Request.t
    }
  [@@deriving sexp]

  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## snapshot

[implementation](../../lib/agent_protocol/snapshot.ml) · [interface](../../lib/agent_protocol/snapshot.mli)

```ocaml
(** Principal-projected session state used by all connected clients. *)

type t =
  { session : Session.t
  ; lifecycle : Session_lifecycle.Observation.t option [@sexp.option]
  ; canonical_history : History.Window.t
  ; archived_revisions : int64 list [@sexp.list]
  ; effective_history : History.Window.t option
  ; deferred_entries : History.entry list
  ; permissions : Permission.t list
  ; grants : Grant.t list
  ; jobs : Job.t list
  ; instruction_status : Instruction_status.t option [@sexp.option]
    (** None is legacy, unavailable or redacted; a supported empty selection is
          Some with zero counts. Contains no body, source identity or authority. *)
  ; extension_status : Extension_status.t list [@sexp.list]
  ; schedules : Schedule.t list
  ; goals : Goal_projection.t list [@sexp.list]
  ; active_tool_calls : Jsonaf.t list
  ; active_agent_calls : Jsonaf.t list
  ; halted : bool
  ; halt_reason : string option
  ; failure : Error.t option
  ; revision : int64
  ; latest_event_sequence : int64
  }
[@@deriving sexp]

(** [to_json t] encodes a rendering-neutral client snapshot. *)
val to_json : t -> Jsonaf.t

(** [of_json json] rejects snapshots whose top-level revision differs from the
    embedded session summary. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## stored_completion

[implementation](../../lib/agent_protocol/stored_completion.ml) · [interface](../../lib/agent_protocol/stored_completion.mli)

```ocaml
(** Explicit async-job completion storage. Inline values retain their existing
    Completion encoding. Artifact envelopes occur only at this storage boundary,
    never by interpreting an arbitrary business JSON object's shape. *)
type outcome =
  | Succeeded
  | Failed
  | Cancelled
  | Expired
[@@deriving equal, sexp]

type t =
  | Inline of Completion.t
  | Artifact of
      { outcome : outcome
      ; reference : Job_artifact.t
      }
[@@deriving sexp]

val outcome : t -> outcome
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Bind an actual validated completion to a prepared artifact, verifying its
    serialized length and digest. Does not grant read or publication authority. *)
val artifact : Job_artifact.t -> Completion.t -> (t, Error.t) result

(** Compare a validated completion with an inline value or the artifact's outcome,
    byte length and digest. Does not read files or run effects. *)
val matches : t -> Completion.t -> (bool, Error.t) result

(** Load and revalidate an artifact's exact outcome and content. The host loader
    must enforce ownership, disclosure, bounded reads and raw byte verification. *)
val materialize
  :  load:(Job_artifact.t -> (Completion.t, Error.t) result)
  -> t
  -> (Completion.t, Error.t) result
```

## stream_error

[implementation](../../lib/agent_protocol/stream_error.ml) · [interface](../../lib/agent_protocol/stream_error.mli)

```ocaml
(** Attachment-scoped terminal notification for a failed event subscription.
    This has no durable sequence and cannot substitute for a missing event.
    The server supplies a sanitized error; the client must obtain a fresh
    snapshot before treating the session projection as current again. *)
type t = private
  { session_id : Id.Session.t
  ; attachment_id : Id.Attachment.t
  ; error : Error.t
  }
[@@deriving sexp_of]

val create : session_id:Id.Session.t -> attachment_id:Id.Attachment.t -> Error.t -> t
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
val to_notification : t -> Envelope.t
```

## subscription

[implementation](../../lib/agent_protocol/subscription.ml) · [interface](../../lib/agent_protocol/subscription.mli)

```ocaml
(** Durable moderator subscription identity and terminal state. Workflow-specific
    state lives in the moderator. These functions do not execute timers or jobs. *)
type context =
  { id : Id.Subscription.t
  ; session_id : Id.Session.t
  ; generation : int
  ; invocation_id : Id.Invocation.t
  ; source : Invocation.observer option [@sexp.option]
    (** Codec 2 binds the creating moderator source. Codec 1 records decode with
        None and must not acquire current-moderator authority implicitly. *)
  ; parent_job : (Id.Job.t * int) option [@sexp.option]
    (** Codec 3 pins the actor-owned creating job attempt. Absence on older
        records must not be upgraded to the current attempt implicitly. *)
  ; kind : string
  ; created_at : Timestamp.t
  ; deadline : Timestamp.t
  ; completion_schema : Jsonaf.t option
  ; wake : Completion.wake
  ; ingress_capability : Id.Capability.t option
  }
[@@deriving equal, sexp]

type t = private
  { context : context
  ; epoch : int
  ; timer_id : Id.Schedule.t option
  ; job_id : Id.Job.t option
  ; result : Completion.t option
  ; completed_at : Timestamp.t option
  }
[@@deriving equal, sexp]

val create : context -> (t, Error.t) result
val validate : t -> (unit, Error.t) result

val arm
  :  t
  -> expected_epoch:int
  -> timer_id:Id.Schedule.t option
  -> job_id:Id.Job.t option
  -> (t, Error.t) result

(** First terminal commit wins. A repeat returns the retained winner and [false].
    A stale epoch cannot complete a still-active subscription. Expiry cannot be
    recorded before the deadline. Actual work cancellation is a host action. *)
val finish
  :  t
  -> expected_epoch:int
  -> now:Timestamp.t
  -> Completion.t
  -> (t * bool, Error.t) result

val validate_transition : previous:t option -> t -> (unit, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result

(** Complete current durable record projection. Required-null option fields;
    independent of the public protocol's historical envelope variants. *)
module Storage : sig
  val to_json : t -> Jsonaf.t
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```

## timestamp

[implementation](../../lib/agent_protocol/timestamp.ml) · [interface](../../lib/agent_protocol/timestamp.mli)

```ocaml
(** RFC 3339 UTC timestamps used by the agent protocol. *)

type t [@@deriving compare, equal, sexp]

(** [now ()] returns the current wall-clock time. *)
val now : unit -> t

(** [of_time_ns time] converts [time] without losing nanosecond precision. *)
val of_time_ns : Core.Time_ns.t -> t

(** [to_time_ns t] returns the underlying absolute time. *)
val to_time_ns : t -> Core.Time_ns.t

(** [diff_ns t since] returns the signed nanosecond difference without narrowing
    it to a Time_ns span. The difference of two timestamps fits in int64. *)
val diff_ns : t -> t -> int64

(** [add_ms t delay_ms] adds a nonnegative millisecond delay. Rejects negative
    delays and unrepresentable endpoints without wrapping or float rounding. *)
val add_ms : t -> int -> (t, Error.t) result

(** [of_string encoded] parses an RFC 3339 timestamp with an uppercase UTC [Z] suffix. *)
val of_string : string -> (t, Error.t) result

(** [to_string t] returns an RFC 3339 UTC timestamp. *)
val to_string : t -> string

(** [of_json json] decodes an RFC 3339 UTC JSON string. *)
val of_json : Jsonaf.t -> (t, Error.t) result

(** [to_json t] encodes [t] as an RFC 3339 UTC JSON string. *)
val to_json : t -> Jsonaf.t
```

## version

[implementation](../../lib/agent_protocol/version.ml) · [interface](../../lib/agent_protocol/version.mli)

```ocaml
(** Ochat agent protocol versions and feature negotiation. *)

type t =
  { major : int
  ; minor : int
  }
[@@deriving compare, equal, sexp]

(** [initial] is the initial Ochat agent protocol version, [1.0]. *)
val initial : t

(** [current] is protocol [2.0], with neutral public transcript projections.
    This release rejects version-1 connections explicitly; storage is separate. *)
val current : t

(** Minimum negotiated version for ingress submission and its scope vocabulary. *)
val ingress_minimum : t

(** [create ~major ~minor] creates a non-negative protocol version. *)
val create : major:int -> minor:int -> (t, Error.t) result

(** [negotiate ~client_min ~client_max ~supported] selects the highest mutually
    supported version. The client range must stay within one major version. *)
val negotiate : client_min:t -> client_max:t -> supported:t list -> (t, Error.t) result

(** [validate_feature feature] accepts lowercase dotted feature identifiers. *)
val validate_feature : string -> (string, Error.t) result

(** [to_json t] encodes [t] using explicit [major] and [minor] fields. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes a protocol version. *)
val of_json : Jsonaf.t -> (t, Error.t) result
```

## workspace

[implementation](../../lib/agent_protocol/workspace.ml) · [interface](../../lib/agent_protocol/workspace.mli)

```ocaml
(** Transport projections for configured workspace definitions. *)

type kind =
  | Physical
  | Temporary
[@@deriving compare, equal, sexp]

type temporary_location =
  | System_tmp
  | Session_dir
[@@deriving compare, equal, sexp]

type cleanup =
  | On_session_stop
  | On_session_delete
  | Retain
[@@deriving compare, equal, sexp]

type access =
  | Read_only
  | Shared_write
  | Exclusive
[@@deriving compare, equal, sexp]

type overflow =
  | Reject
  | Queue
[@@deriving compare, equal, sexp]

type availability =
  | Available
  | Unavailable of { reason : string }
[@@deriving compare, equal, sexp]

type prompt_limit =
  { prompt_id : Id.Prompt_definition.t
  ; max_root_agents : int
  ; overflow : overflow
  }
[@@deriving sexp]

type t =
  { id : Id.Workspace_definition.t
  ; name : string
  ; kind : kind
  ; temporary_location : temporary_location option
  ; cleanup : cleanup option
  ; access : access
  ; conflict_domain : string option
  ; prompt_limits : prompt_limit list
  ; availability : availability
  }
[@@deriving sexp]

(** [to_json t] encodes a workspace summary without native filesystem paths. *)
val to_json : t -> Jsonaf.t

(** [of_json json] decodes and validates a workspace summary. *)
val of_json : Jsonaf.t -> (t, Error.t) result

module List_request : sig
  type t =
    { page : Page.Request.t
    ; kind : kind option
    ; access : access option
    ; available : bool option
    }
  [@@deriving sexp]

  (** [to_json t] encodes workspace-list filters and pagination. *)
  val to_json : t -> Jsonaf.t

  (** [of_json json] decodes workspace-list filters and pagination. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end

module Get_request : sig
  type t = { workspace_id : Id.Workspace_definition.t } [@@deriving sexp]

  (** [to_json t] encodes a workspace lookup request. *)
  val to_json : t -> Jsonaf.t

  (** [of_json json] decodes a workspace lookup request. *)
  val of_json : Jsonaf.t -> (t, Error.t) result
end
```
