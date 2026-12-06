(** Presentation and action dispatch over the currently authorized Testing
    owner. Visibility is a separate lifetime from admitted service work. *)

module Service = Studio_testing.Testing_service
module Model = Studio_testing.Testing_model
module Run = Studio_testing.Run_capture
module P = Agent_protocol

(** An explicit opener is consumed once, including across view reactivation.
    Ordinary Studio entry has no pending Testing request. *)
module Open_request : sig
  type t

  val create : unit -> t
  val changes : t -> int Bonsai.Cont.t
  val issue : t -> unit
  val take : t -> int -> bool
end

module Access : sig
  type t =
    { scope : Gpuio_eio.Scope.t
    ; connection : Agent_client.Connection.t
    ; service : Service.t
    ; host_name : string
    ; capture : Run.t option
    ; capture_reason : string
    ; draft_edits_excluded : bool
    ; current : unit -> bool
    ; verify : unit -> (unit, P.Error.t) result
    ; verify_capture : unit -> (unit, P.Error.t) result
    }

  val same_owner : t -> t -> bool
  val same_capture : t -> t -> bool
end

type t

val create : unit -> t
val changes : t -> int Bonsai.Cont.t

val view
  :  t
  -> access:(Access.t, string) result
  -> fixture:Service.Plan.t option
  -> live:Service.Plan.t option
  -> Model.t

val dismiss_live : t -> unit Bonsai.Effect.t
val receipt_current : Access.t -> Service.Receipt_link.t -> bool

(** [visible] fences delayed widget events, and [current] on the access
    independently checks the editor's still-selected host and capture.
    [selection_current] checks the configured input across asynchronous
    Submit prechecks. [verify_live] rechecks the exact Live prompt/workspace. *)
val act
  :  t
  -> Access.t
  -> shown:Model.t
  -> visible:(unit -> bool)
  -> selection_current:(unit -> bool)
  -> verify_live:(unit -> (unit, P.Error.t) result) option
  -> on_receipt:(Service.Receipt_link.t -> unit Bonsai.Effect.t)
  -> Model.action
  -> unit Bonsai.Effect.t
