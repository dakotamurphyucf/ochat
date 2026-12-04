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

  type retained =
    { stage : stage
    ; key : P.Idempotency_key.t
    ; revision : Chatml_source.Digest.t
    ; message : string option
    ; busy : bool
    }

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
val retained_view : t -> approval_epoch:int -> View.retained option
val connection_available : t -> bool

module Review : sig
  type t

  val original_key : t -> P.Idempotency_key.t option
end

(** The choice applies only to this active attempt and approval epoch. *)
val review : t -> approval_epoch:int -> independent:bool -> Review.t option

val review_current : t -> Review.t -> approval_epoch:int -> bool

val publish
  :  t
  -> Publication.Saved.t
  -> review:Review.t
  -> current:(unit -> bool)
  -> verify_saved:(unit -> (unit, string) result)
  -> unit Bonsai.Effect.t

val check : t -> approval_epoch:int -> current:(unit -> bool) -> unit Bonsai.Effect.t

val check_retained
  :  t
  -> key:P.Idempotency_key.t
  -> current:(unit -> bool)
  -> unit Bonsai.Effect.t

val resume : t -> current:(unit -> bool) -> unit Bonsai.Effect.t
val can_open_published : t -> approval_epoch:int -> bool

val open_published
  :  t
  -> approval_epoch:int
  -> current:(unit -> bool)
  -> unit Bonsai.Effect.t

(** Retire observation when the current local runtime approval is lost.
    Both services retain their pending custody for authorized recovery. *)
val retire_services : t -> unit

val retry_services
  :  t
  -> approval_epoch:int
  -> current:(unit -> bool)
  -> unit Bonsai.Effect.t

val dismiss : t -> unit Bonsai.Effect.t
val verified : t -> approval_epoch:int -> verified option

val check_verified
  :  t
  -> approval_epoch:int
  -> current:(unit -> bool)
  -> unit Bonsai.Effect.t

(** The precise still-online rebound capture and its admitted role owner.
    The caller checks the corresponding import and host approval epoch. *)
val execution_capture
  :  t
  -> approval_epoch:int
  -> (Studio_host_services.t * Studio_testing.Run_capture.t) option

val execution_saved
  :  t
  -> approval_epoch:int
  -> Studio_testing.Run_capture.t
  -> Studio_publication.Saved.t option

(** The current approval's service owner, including a disconnected binding
    whose original REPL and Testing receipts are still in custody. *)
val services : t -> approval_epoch:int -> Studio_host_services.t option
