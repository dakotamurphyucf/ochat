(** Latest analysis for the mounted Studio selection on the UI domain.
    Requests retain only observation stamps until admission. The native
    document stays the sole owner of editable bytes. *)

module Documents = Studio_workspace_native.Workspace_documents
module Service = Studio_analysis_backend.Analysis_service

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

type state =
  | Idle
  | Updating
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
val submit : t -> request option -> unit Bonsai.Effect.t
val state : t -> request option -> state

module For_testing : sig
  (** Delay a real typed reply before the native readback and delivery fence. *)
  val create
    :  Gpuio_eio.App.t
    -> clock:_ Eio.Time.Mono.t
    -> after_response:(Service.t -> unit)
    -> t
end
