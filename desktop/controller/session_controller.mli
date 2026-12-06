(** One app-owned session with a retained latest shared projection. All
    operations run on the runtime's Eio domain. Windows own their bindings and
    draft input, and can retire a binding independently from session lifetime. *)

module Selection : sig
  type t =
    | Create of Agent_protocol.Session.Spec.t
    | Attach of Agent_protocol.Session_ref.t
    | Select_retained of Agent_protocol.Session_lifecycle.Expected.t
    | Select_retained_writer of Agent_protocol.Session_lifecycle.Expected.t
    | Attach_verified of Agent_protocol.Session_lifecycle.Expected.t
    | Attach_verified_writer of Agent_protocol.Session_lifecycle.Expected.t
    | Create_verified of
        { spec : Agent_protocol.Session.Spec.t
        ; prompt_revision : Agent_protocol.Id.Prompt_revision.t
        }
end

module Prompt_upgrade : sig
  type t =
    { generation : int
    ; revision : int64
    ; prompt_id : Agent_protocol.Id.Prompt_definition.t
    ; target : Agent_protocol.Id.Prompt_revision.t
    }
  [@@deriving equal]
end

module Pending : sig
  type t

  val identity : t -> Agent_client.Connection.Pending_identity.t
  val is_send : t -> bool
  val is_attachment : t -> bool
  val is_start_run : t -> bool
  val is_delete : t -> policy:Agent_protocol.Session.Delete_request.policy -> bool
  val is_configuration_update : t -> bool
  val prompt_upgrade : t -> Prompt_upgrade.t option
  val is_permission_response : t -> id:Agent_protocol.Id.Permission.t -> bool
end

module Outcome : sig
  type 'a t =
    | Accepted of 'a
    | Rejected of Agent_protocol.Error.t
    | Uncertain of Pending.t
end

module State : sig
  type t
  type revision

  type view =
    | Opening
    | Unattached of Agent_protocol.Session_ref.t * Agent_protocol.Error.t option
    | Created_unattached of Agent_protocol.Session_ref.t * Agent_protocol.Error.t option
    | Ready of
        { projection : Agent_client.Projection.t
        ; mode : Agent_protocol.Session.attachment_mode
        }
    | Recovering of Agent_client.Projection.t option * Agent_client.Reconnect.status
    | Failed of Agent_protocol.Error.t
    | Access_fenced of Agent_protocol.Error.t
    | Detached

  val revision : t -> revision
  val compare_revision : revision -> revision -> int
  val session : t -> Agent_protocol.Session_ref.t option
  val view : t -> view
  val pending : t -> Pending.t list

  (** A custody-only signal. A failed observation or access fence does not
      clear previously observed work. It discloses no session or operation. *)
  val observed_work : t -> bool

  (** An authority fence prevented verification of an in-flight mutation or
      original receipt. No receipt data is retained in the observation. *)
  val fenced_command : t -> bool

  (** The previous connection retired. A fresh connection must prove the
      original borrowed approval, authority and session incarnation before a
      new view can be published. An authority rejection clears this affordance. *)
  val can_reconnect_verified : t -> bool
end

type t

type borrowed_labels =
  { agent : string option
  ; workspace : string option
  }

val borrowed_labels : t -> borrowed_labels option

(** A verified Create committed, but its observed incarnation or source no
    longer matches the original admission, and no command receipt remains
    outstanding. A caller may release the Create reservation and require a
    fresh catalog selection. *)
val creation_requires_selection : t -> Agent_protocol.Error.t option

val observed_incarnation : t -> Agent_protocol.Session_lifecycle.Expected.t option
val has_receipt_custody : t -> bool

(** After permanent approval revocation, an initial Attach receipt only tracks
    a connection-scoped attachment. Keep all other or unclassified custody. *)
val has_receipt_custody_after_revocation : t -> bool

(** A fresh, explicitly selected reconnect failed verification. Definitive
    authority or incarnation failures retire the old retry affordance while
    preserving receipt custody. Transient failures allow another attempt. *)
val reject_verified_reconnect : t -> Agent_protocol.Error.t -> unit

module Binding : sig
  type t

  val read : t -> State.t option

  (** Returns the newest observation after [revision], or [None] when the
      binding retires. Keep one waiter and reread at actual UI delivery. *)
  val await_after : t -> State.revision -> State.t option

  val close : t -> unit
end

module Request : sig
  type 'a t

  (** A closed binding, different binding, or changed authority suppresses
      delivery. Waiting is separate from the app-owned request. *)
  val await : 'a t -> for_binding:Binding.t -> 'a option

  (** Recheck before applying any result queued in the native scheduler. *)
  val is_current : 'a t -> for_binding:Binding.t -> bool
end

(** Default [history_budget] requests up to 24 entries and 512 KiB. The live
    projection carries the effective negotiated bounds. Exact selection errors
    and the asynchronous create/attach result appear in [State]. *)
val open_session
  :  clock:_ Eio.Time.clock
  -> runtime:Session_runtime.t
  -> selection:Selection.t
  -> mode:Agent_protocol.Session.attachment_mode
  -> ?history_budget:Agent_protocol.History_budget.t
  -> ?max_inbound_event_bytes:int
  -> ?reconnect_policy:Agent_client.Reconnect.policy
  -> ?can_dispatch:(unit -> (unit, Agent_protocol.Error.t) result)
  -> unit
  -> (t, Agent_protocol.Error.t) result

(** Move original opaque receipts only to a fresh verified attachment of the
    same runtime and session. Wait for any active old mutation to settle
    before transferring custody. Does not reissue a mutation. *)
val take_receipts : t -> from:t -> (unit, Agent_protocol.Error.t) result

val bind : t -> (Binding.t, Agent_protocol.Error.t) result

val submit
  :  t
  -> binding:Binding.t
  -> Agent_protocol.Session.Message_content.t
  -> ( Agent_protocol.Method_result.Send_message.t Outcome.t Request.t
       , Agent_protocol.Error.t )
       result

val cancel
  :  t
  -> binding:Binding.t
  -> generation:int
  -> operation_id:Agent_protocol.Id.Operation.t
  -> (Agent_protocol.Session.t Outcome.t Request.t, Agent_protocol.Error.t) result

val start
  :  t
  -> binding:Binding.t
  -> queue_if_limited:bool
  -> (Agent_protocol.Session.t Outcome.t Request.t, Agent_protocol.Error.t) result

val reconcile
  :  t
  -> binding:Binding.t
  -> Pending.t
  -> ( (Agent_protocol.Command_receipt.t, Agent_protocol.Error.t) result Request.t
       , Agent_protocol.Error.t )
       result

(** Read this exact original permanent removal on a new verified connection.
    The actor and its attachment may already have been removed. *)
val reconcile_removal
  :  t
  -> binding:Binding.t
  -> Pending.t
  -> (Agent_protocol.Command_receipt.t, Agent_protocol.Error.t) result

val retry_attachment
  :  ?can_dispatch:(unit -> (unit, Agent_protocol.Error.t) result)
  -> t
  -> binding:Binding.t
  -> (unit Outcome.t Request.t, Agent_protocol.Error.t) result

(** Retry an unfinished attachment only while the originating view is selected.
    Already admitted attach results and receipts remain in owner custody. *)
val retry_selected_attachment
  :  t
  -> view:Binding.t
  -> receipt_binding:Binding.t
  -> (unit Outcome.t Request.t, Agent_protocol.Error.t) result

val detach
  :  t
  -> binding:Binding.t
  -> (unit Outcome.t Request.t, Agent_protocol.Error.t) result

(** A bounded read of the selected attachment. One read can wait for active
    work to finish. Retiring its binding or attachment prevents dispatch. The
    caller keeps its own reading anchor. *)
val history_page
  :  t
  -> binding:Binding.t
  -> position:Agent_protocol.History.Window_request.subscribed_position
  -> ( (Agent_client.Session_handle.history_page, Agent_protocol.Error.t) result Request.t
       , Agent_protocol.Error.t )
       result

type writer_reselection =
  | Reuse_writer
  | Reattach_writer

(** Verify the current grant and active lifecycle using a fresh read-only
    connection, then prove the original writer is still current on its own
    connection. Reuse leaves the watched projection untouched. Reattachment
    is required when the grant changes or the host is ahead with no event to
    deliver. *)
val verify_writer_reselection
  :  t
  -> binding:Binding.t
  -> expected:Agent_protocol.Session_lifecycle.Expected.t
  -> require_writer:bool
  -> still_selected:(unit -> bool)
  -> ( (writer_reselection, Agent_protocol.Error.t) result Request.t
       , Agent_protocol.Error.t )
       result

(** Retire all bindings, settle client cleanup, and wait for the controller
    fibers to join. The app runtime also calls this lifecycle on quit. *)
val close : t -> unit

(** True only for the controller's original physical runtime lifetime. The
    same server and principal can be admitted on a new lifetime. *)
val uses_runtime : t -> Session_runtime.t -> bool

(** Sample the exact live attachment and physical Initialize without waiting.
    This is a discovery observation. Actual command admission checks them again. *)
val command_observation
  :  t
  -> binding:Binding.t
  -> Agent_client.Session_handle.Command_observation.t option

(** Verify the originating view and hosted runtime at explicit navigation. *)
val verify_command_navigation
  :  t
  -> binding:Binding.t
  -> (unit, Agent_protocol.Error.t) result

(** Execute a shared Continue or Cancel in the controller's normal mutation
    lane. The view grants admission and the retained owner owns the receipt. *)
val dispatch_desktop_control
  :  t
  -> view:Binding.t
  -> receipt_binding:Binding.t
  -> Agent_client.Session_commands.Control.t
  -> ( Agent_client.Session_commands.Control.Outcome.t Outcome.t Request.t
       , Agent_protocol.Error.t )
       result

(** A selection issued to one mounted binding. Reacquire it after
    an authorized reattach. Queued work stays on the original physical request
    lane and reads are suppressed when their selected binding or basis retires.
    Receipt custody remains with the controller even if a view closes. *)
module Selected : sig
  type controller = t
  type t

  val acquire : controller -> binding:Binding.t -> (t, Agent_protocol.Error.t) result

  (** Verify the runtime's current authority in the request lane, where its
      physical client still matches. [still_selected] must never suspend and is
      rechecked after that verification. *)
  val acquire_current
    :  controller
    -> binding:Binding.t
    -> still_selected:(unit -> bool)
    -> (t, Agent_protocol.Error.t) result

  val reference : t -> Agent_protocol.Session_ref.t
  val generation : t -> int

  (** The admitted identifier for building recovery requests. The active
      selected capability is still required at actual admission. *)
  val attachment_id : t -> Agent_protocol.Id.Attachment.t

  val is_current : t -> bool
  val can_inspect_full_history : t -> bool
  val can_review_prompt_upgrade : t -> bool

  val can_write
    :  t
    -> _ Agent_client.Reconnect.Selected.write
    -> (unit, Agent_protocol.Error.t) result

  val read
    :  t
    -> 'a Agent_client.Reconnect.Selected.read
    -> (('a, Agent_protocol.Error.t) result Request.t, Agent_protocol.Error.t) result

  (** Admit a background observation after work already occupying the session
      lane. At most one selected observation and one bounded history read may
      wait behind existing work. A retired selection does not consume a slot
      or dispatch a request. Immediate [read] and mutation admission are
      unchanged. *)
  val read_when_available
    :  t
    -> 'a Agent_client.Reconnect.Selected.read
    -> (('a, Agent_protocol.Error.t) result Request.t, Agent_protocol.Error.t) result

  (** Dispatch still requires this exact mounted selection. An optional
      same-controller [receipt_binding] delivers settlement to its app owner
      after view retirement. It grants no authority to send a command.
      [on_prepare] records the allocated idempotency key for correlation only.
      It does not prove dispatch. [on_accept] records the validated response for app custody before
      presentation delivery. It must not yield or publish view state. *)
  val write
    :  t
    -> ?receipt_binding:Binding.t
    -> ?on_prepare:(Agent_protocol.Idempotency_key.t -> unit)
    -> ?on_accept:('a -> unit)
    -> 'a Agent_client.Reconnect.Selected.write
    -> ('a Outcome.t Request.t, Agent_protocol.Error.t) result

  (** Successful detach retires the manager. A retryable conflict keeps the
      original lease and key. Settlement is delivered to the app owner. *)
  val detach
    :  t
    -> receipt_binding:Binding.t
    -> (unit Outcome.t Request.t, Agent_protocol.Error.t) result

  (** Await settlement with the original receipt owner even if its visible
      authority changes as the attachment closes. *)
  val await_detach
    :  unit Outcome.t Request.t
    -> for_binding:Binding.t
    -> unit Outcome.t option

  (** Preserve the owner's exact outcome even if removal retired its attachment.
      Only app receipt custody may use this delivery. *)
  val await_delete
    :  Agent_protocol.Method_result.Delete.t Outcome.t Request.t
    -> for_binding:Binding.t
    -> Agent_protocol.Method_result.Delete.t Outcome.t option

  (** Apply the reviewed policy to this writer alone. An unresolved delete
      occupies the lane for both policies until its original receipt settles. *)
  val delete
    :  t
    -> receipt_binding:Binding.t
    -> expected_revision:int64
    -> policy:Agent_protocol.Session.Delete_request.policy
    -> ( Agent_protocol.Method_result.Delete.t Outcome.t Request.t
         , Agent_protocol.Error.t )
         result

  (** Intentionally send a new message while keeping each reviewed uncertain send
      available for reconciliation. The supplied tokens must cover exactly the
      selected controller's outstanding sends. Recheck this set and the caller's
      non-suspending draft/history consent at admission and after authority
      verification, immediately before dispatch. A fresh request key is allocated. *)
  val send_separately
    :  t
    -> reviewed:Pending.t list
    -> still_confirmed:(unit -> bool)
    -> ?on_prepare:(Agent_protocol.Idempotency_key.t -> unit)
    -> receipt_binding:Binding.t
    -> on_accept:(Agent_protocol.Method_result.Send_message.t -> unit)
    -> Agent_protocol.Pending_input.Timing.t
    -> Agent_protocol.Session.Message_content.t
    -> ( Agent_protocol.Method_result.Send_message.t Outcome.t Request.t
         , Agent_protocol.Error.t )
         result

  val goals : t -> (Agent_client.Goal_controls.t, Agent_protocol.Error.t) result
  val fresh_runs : t -> (Agent_client.Fresh_runs.t, Agent_protocol.Error.t) result

  val recurrences
    :  t
    -> (Agent_client.Recurrence_controls.t, Agent_protocol.Error.t) result

  val instructions
    :  t
    -> (Agent_client.Instruction_controls.t, Agent_protocol.Error.t) result

  val runs : t -> (Agent_client.Run_views.t, Agent_protocol.Error.t) result

  val recovery_windows
    :  t
    -> (Agent_client.Recovery_windows.Selected.t, Agent_protocol.Error.t) result
end
