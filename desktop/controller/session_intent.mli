(** In-memory bookkeeping for the one app-owned command lane. Original
    commands stay opaque and can move only through Connection adoption. *)

module Prompt_upgrade : sig
  type t =
    { generation : int
    ; revision : int64
    ; prompt_id : Agent_protocol.Id.Prompt_definition.t
    ; target : Agent_protocol.Id.Prompt_revision.t
    }
  [@@deriving equal]
end

module Mutation : sig
  type t =
    | Create
    | Attach
    | Guarded_attach
    | Start
    | Stop
    | Send
    | Cancel
    | Delete of Agent_protocol.Session.Delete_request.policy
    | Detach
    | Cancel_pending
    | Replace_pending
    | Edit_history of
        { id : Agent_protocol.History.Id.t
        ; expected_content_revision : Agent_protocol.History.Content_revision.t
        ; mode : Agent_protocol.History_edit.Mode.t
        }
    | Continue_history
    | Update_configuration of { expected_revision : int64 }
    | Upgrade_prompt of Prompt_upgrade.t
    | Update_metadata
    | Update_organization
    | Respond_permission of Agent_protocol.Id.Permission.t
    | Start_run
end

module Pending : sig
  type t

  val identity : t -> Agent_client.Connection.Pending_identity.t
  val original : t -> Agent_client.Connection.pending_command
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

type t

val create : unit -> t
val all : t -> Pending.t list
val clear : t -> unit
val transfer : t -> from:t -> unit
val contains : t -> Pending.t -> bool
val has_mutation : t -> Mutation.t -> bool

(** Resolve an attempted mutation against the newly retained intents owned by
    Connection. The desktop admits at most one command of a given method in
    this interval. Inconsistent correlation leaves those intents available
    for readback and refuses further admissions of their method. *)
val settle
  :  t
  -> Mutation.t
  -> ?key:Agent_protocol.Idempotency_key.t
  -> before:Agent_client.Connection.pending_command list
  -> pending:(unit -> Agent_client.Connection.pending_command list)
  -> ('a, Agent_protocol.Error.t) result
  -> 'a Outcome.t

type settlement =
  | Unresolved
  | Settled
  | Failed of Mutation.t * Agent_protocol.Error.t
  | Recovered_create of Agent_protocol.Id.Session.t
  | Recovered_attach
  | Recovered_detach

(** Retire an original only on a matching terminal receipt. The receipt
    carries no attachment authority. *)
val accept
  :  t
  -> Pending.t
  -> reference:Agent_protocol.Session_ref.t option
  -> Agent_protocol.Command_receipt.t
  -> (settlement, Agent_protocol.Error.t) result
