open! Core

(** Host-only selection ports. Callbacks may yield while acquiring metadata
    locks and synchronizing disk state; execute outside the actor mailbox.
    No inference dispatch/login is performed. Credentials remain resolved by
    the existing dispatcher; resolution rechecks the captured profile binding. *)
type t =
  { select_profile :
      current:Inference.Request.Target.t
      -> profile:string
      -> (Inference.Request.Target.t, Agent_protocol.Error.t) Result.t
  ; approve :
      current:Inference.Request.Target.t
      -> proposed:Inference.Request.Target.t
      -> (unit, Agent_protocol.Error.t) Result.t
  ; resolve :
      Inference.Request.Target.t
      -> (Inference_runtime.Context.t, Agent_protocol.Error.t) Result.t
  }

(** Prepare the canonical and deferred inputs that a future root can adopt. *)
val history : Session_state.t -> (History_entry.t list, Agent_protocol.Error.t) Result.t

val may_append_history : Session_state.t -> bool

(** A pure check at the current state boundary. A change that invalidates
    possible tail output waits until that history is settled and can be
    validated exactly. *)
val require_open_history
  :  Inference_runtime.Context.t
  -> current:Inference.Request.Target.t
  -> may_append:bool
  -> (unit, Agent_protocol.Error.t) Result.t

(** Resolve/approve outside the mailbox, check both retained and unsettled history, then
    explicit options via adapter preparation without dispatch. The returned
    Context supplies the existing pure current-binding check at final admission.
    This allocates no actor attempt/ledger row. *)
val validate
  :  t
  -> current:Inference.Request.Target.t
  -> proposed:Inference.Request.Target.t
  -> history:History_entry.t list
  -> may_append:bool
  -> (Inference_runtime.Context.t, Agent_protocol.Error.t) Result.t
