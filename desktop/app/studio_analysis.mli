(** Latest analysis for the mounted Studio selection on the UI domain.
    Requests retain only observation stamps until admission. The native
    document stays the sole owner of editable bytes. *)

module Documents = Studio_workspace_native.Workspace_documents
module Service = Studio_analysis_backend.Analysis_service
module Highlights = Studio_source_highlighting.Source_highlights

type t
type request
type receipt

type editor = private
  { tab : Documents.Tab.t
  ; guard : Gpuio.Editor_document.Guard.t
  ; attachment : Gpuio.Editor_document.Attachment.t
  }

val result : receipt -> Service.t

(** The native owner of an exact admitted result source. A consumer must
    recheck the guard and attachment before selecting, highlighting or editing. *)
val editor : receipt -> Agent_protocol.Authoring.Source.t -> editor option

(** The source authority must survive an intentional in-workspace tab switch. *)
val authority_current : receipt -> bool

val highlights : receipt -> Highlights.t
val classified_highlights : receipt -> Highlights.t option

type state =
  | Idle
  | Updating
  | Refreshing
  | Unavailable of Agent_protocol.Error.t
  | Ready of receipt

val create : Gpuio_eio.App.t -> clock:_ Eio.Time.Mono.t -> t
val changes : t -> int Bonsai.Cont.t

(** Scope and its authority check are supplied by Studio's workspace owner.
    [authority_current] must not yield and is rechecked at UI publication. *)
val request
  :  Documents.t
  -> scope:Studio_analysis_scope.t
  -> authority_epoch:int
  -> authority_current:(unit -> bool)
  -> request option

val equal_request : request -> request -> bool

(** A pointer movement can precede the first attachment observation. Otherwise
    require the full same source request, including document and authority. *)
val equal_pending_pointer : request -> request -> bool

val submit : t -> request option -> unit Bonsai.Effect.t
val state : t -> request option -> state
val is_current : t -> receipt -> bool

(** The current retained source placement from this request. Caret and focus
    are witnessed separately by its native assistance observation. *)
val active_editor : request -> editor option

val request_is_current : request -> bool
val request_scope_current : request -> bool

val captured_script
  :  request
  -> (Agent_protocol.Authoring.Source.t * Chatml_source.Digest.t) option

(** Keep the Project, host, principal and original source revisions across an
    intended tab activation. Callers separately guard the permitted selection
    transition and the destination attachment. *)
val request_authority_current : request -> bool

(** Reuse the analysis request's source admission and current placement before
    issuing assistance RPCs. The result is discarded if any participating
    native source revision or attachment changes during the callback. *)
val with_source
  :  t
  -> ?script:Studio_document_scripts.selection
  -> clock:_ Eio.Time.Mono.t
  -> request
  -> current:(unit -> bool)
  -> f:(Service.prepared -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result

(** Fence a retained-source operation against the current mounted editor. *)
val with_editor
  :  clock:_ Eio.Time.Mono.t
  -> request
  -> current:(unit -> bool)
  -> f:(current:(unit -> bool) -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result

(** Keep the ordinary admitted context for a verified external source after its
    original editor gives up focus. [retained] is owned by the mounted external
    placement and retires the context on deselection. The original authored
    guard and workspace authority must remain current throughout [f]. *)
val with_external_source
  :  clock:_ Eio.Time.Mono.t
  -> request
  -> current:(unit -> bool)
  -> retained:(unit -> bool)
  -> script:Studio_document_scripts.selection
  -> f:(Service.prepared -> ('a, Agent_protocol.Error.t) result)
  -> ('a, Agent_protocol.Error.t) result

val script_choices
  :  clock:_ Eio.Time.Mono.t
  -> request
  -> current:(unit -> bool)
  -> (Studio_document_scripts.declaration list, Agent_protocol.Error.t) result

module For_testing : sig
  (** Delay a real typed reply before the native readback and delivery fence. *)
  val create
    :  Gpuio_eio.App.t
    -> clock:_ Eio.Time.Mono.t
    -> after_response:(Service.t -> unit)
    -> t
end
