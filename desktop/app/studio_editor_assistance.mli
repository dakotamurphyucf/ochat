type t

type completion_kind =
  | Suggestions
  | Checked_template

type command =
  | Completions of completion_kind * Gpuio_eio.Editor_document.Completion.Appearance.t
  | Symbol_information
  | Go_to_definition
  | Find_references
  | Open_external_script of string option
  | Select_script of string option

type reference = private
  { kind : Gpuio.Editor_navigation.Kind.t
  ; destination : Studio_analysis.Service.Assistance.destination
  }

type references = private
  { rows : reference list
  ; partial : bool
  ; byte_offset : int
  }

type symbol = private
  { display : Agent_protocol.Authoring.Analysis.Query.Display.t
  ; environment : string
  ; script_id : string option
  }

type content =
  | Symbol of symbol
  | Reference_list of references
  | Script_choices of
      { ids : string list
      ; external_only : bool
      }

type popover = private
  { content : content
  ; anchor : Gpuio.Editor_geometry.t option
  }

module Explicit : sig
  type admission =
    | Admitted
    | Retired
    | Unavailable
  [@@deriving equal]

  (** Classify an observation already matched to the requested native caller and
      document revision. The invocation must still own its original selection. *)
  val admit
    :  current:bool
    -> selection:Gpuio.Text_input.Selection.t
    -> Gpuio.Editor_assistance.Context.t
    -> admission
end

module Feedback : sig
  type t

  val message : string -> t

  val definition_refusal
    :  string
    -> context:Gpuio.Editor_assistance.Context.t
    -> still_requested:(unit -> bool)
    -> t

  (** Whether feedback survives an observation that would otherwise clear it. The
      observation must already belong to the current native caller and revision. *)
  val survives_observation
    :  t
    -> active:(unit -> bool)
    -> trigger:Gpuio.Editor_assistance.Trigger.t
    -> Gpuio.Editor_assistance.Context.t
    -> bool
end

module First_pointer : sig
  type t =
    | Awaiting_eligibility
    | Eligible
  [@@deriving equal]

  (** A movement before the first eligible native observation may be sampled
      once after that observation. Losing focus later cannot re-arm that move. *)
  val observe : t -> Gpuio.Editor_assistance.Context.t -> current_move:bool -> t * bool

  type move

  (** Identity of one real movement eligible for deferred sampling. *)
  val new_move : unit -> move

  (** Whether the scheduled sample still owns the queued movement. *)
  val owns : queued:move -> current:move option -> bool
end

val create
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.Mono.t
  -> Studio_analysis.t
  -> t

(** This owns the sole native assistance reader on the selected retained
    document. Switching the admitted source or placement retires the previous
    native generation and any outstanding user operation. *)
val activate : t -> unit Bonsai.Effect.t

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
val cancel_pointer_start : t -> Studio_analysis.Documents.Tab.t -> unit Bonsai.Effect.t
val message : t -> string option Bonsai.Cont.t
val popover : t -> popover option Bonsai.Cont.t

val reveal_reference
  :  t
  -> view:Gpuio_eio.Editor_document.View.t
  -> Studio_analysis.Documents.Tab.t
  -> references
  -> reference
  -> unit Bonsai.Effect.t

val close_popover
  :  t
  -> view:Gpuio_eio.Editor_document.View.t
  -> Studio_analysis.Documents.Tab.t
  -> unit Bonsai.Effect.t

val dismiss_popover : t -> unit Bonsai.Effect.t
