(** One retained working copy's publication and its currently rebound Project. *)
module P = Agent_protocol

module Publication = Studio_publication
module Runtime = Ochat_desktop_session.Session_runtime

module View : sig
  type stage =
    | Dispatching
    | Outcome_unknown
    | Staging
    | Validating
    | Published of P.Id.Authoring_bundle.t
    | Ready of P.Id.Authoring_bundle.t
    | Rejected
    | Expired

  type t =
    { stage : stage
    ; revision : Chatml_source.Digest.t
    ; original_key : P.Idempotency_key.t option
    ; message : string option
    ; busy : bool
    ; has_ready : bool
    ; can_review_independent : bool
    }
end

type verified =
  { summary : Studio_testing.Run_capture.Summary.t
  ; can_check : bool
  ; label : string
  }

type t

val create
  :  runtime:Runtime.t
  -> scope:Gpuio_eio.Scope.t
  -> clock:float Eio.Time.clock_ty Eio.Time.clock
  -> original:Agent_client.Connection.t
  -> parent:P.Authoring.Context.Expected.t
  -> changed:(unit -> unit)
  -> t

val view : t -> approval_epoch:int -> View.t option
val connection_available : t -> bool
val can_review : t -> independent:bool -> bool

val publish
  :  t
  -> Publication.Saved.t
  -> independent:bool
  -> current:(unit -> bool)
  -> verify_saved:(unit -> (unit, string) result)
  -> unit Bonsai.Effect.t

val check : t -> current:(unit -> bool) -> unit Bonsai.Effect.t
val resume : t -> current:(unit -> bool) -> unit Bonsai.Effect.t
val can_open_published : t -> approval_epoch:int -> bool

val open_published
  :  t
  -> approval_epoch:int
  -> current:(unit -> bool)
  -> unit Bonsai.Effect.t

(** Retire active Testing observation when the current local runtime
    approval is lost. The exact command remains available to authorized recovery. *)
val retire_testing : t -> unit

val dismiss : t -> unit Bonsai.Effect.t
val verified : t -> approval_epoch:int -> verified option

val check_verified
  :  t
  -> approval_epoch:int
  -> current:(unit -> bool)
  -> unit Bonsai.Effect.t

(** The precise still-online rebound capture and its existing Testing owner.
    The caller checks the corresponding import and host approval epoch. *)
val testing
  :  t
  -> approval_epoch:int
  -> (Agent_client.Connection.t
     * Studio_testing.Testing_service.t
     * Studio_testing.Run_capture.t)
       option
