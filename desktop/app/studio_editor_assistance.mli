type t

type completion_kind =
  | Suggestions
  | Checked_template

type command =
  | Completions of completion_kind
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

val create
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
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
