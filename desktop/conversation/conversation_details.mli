(** Read-only identity for the exact mounted session. A view can
    recompute it from the newest observation without retaining protocol data. *)

module Access : sig
  type t =
    | Owner
    | Writer
    | Reader
  [@@deriving equal]

  val label : t -> string
end

type labels

(** Capture friendly names against the observed pin and workspace instance. *)
val labels
  :  reference:Agent_protocol.Session_ref.t
  -> agent:string
  -> workspace:string
  -> Ochat_desktop_session.Session_controller.State.t option
  -> labels

module Host : sig
  type t

  val id : t -> Agent_protocol.Id.Server.t
  val name : t -> string
end

type facts = private
  { access : Access.t
  ; agent : string
  ; workspace : string
  ; host : Host.t
  ; session : Agent_protocol.Id.Session.t
  ; workspace_id : Agent_protocol.Id.Workspace_instance.t option
  ; pin : Agent_protocol.Id.Prompt_revision.t option
  ; desired : Agent_protocol.Session.desired_state
  }

type t =
  | Current of facts
  | Reconnecting of Host.t
  | Disconnected of Host.t
  | Unavailable

(** Only a synchronized observation of [reference] supplies current facts.
    Optional fresh pin and host names are checked against their exact identities. During
    transport recovery only that host identity and connection status appear. *)
val observe
  :  reference:Agent_protocol.Session_ref.t
  -> labels:labels
  -> ?pin_label:Agent_protocol.Id.Prompt_revision.t * string
  -> ?host_name:Agent_protocol.Id.Server.t * string
  -> Ochat_desktop_session.Session_controller.State.t option
  -> t

val fingerprint : Agent_protocol.Id.Prompt_revision.t -> string
