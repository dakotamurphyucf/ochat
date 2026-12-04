(** Preflight on an already verified physical client. These reads create no
    attachment and never start, resume, or restore a session. *)
module P = Agent_protocol

val attachment_mode
  :  Agent_protocol.Principal.t
  -> requested:Agent_protocol.Session.attachment_mode
  -> require_writer:bool
  -> ( Agent_protocol.Session_lifecycle.Observed_attach.Mode.t
       , Agent_protocol.Error.t )
       result

val same_grant
  :  Agent_protocol.Initialize.Response.t
  -> Agent_protocol.Initialize.Response.t
  -> bool

val inspect
  :  Agent_client.Connection.t
  -> initialized_as:P.Initialize.Response.t
  -> P.Session_ref.t
  -> (P.Session_lifecycle.Expected.t * P.Session.t, P.Error.t) result

type labels =
  { agent : string option
  ; workspace : string option
  }

val describe
  :  Agent_client.Connection.t
  -> principal:P.Principal.t
  -> P.Session.t
  -> labels

val compare_observed
  :  current:P.Session_lifecycle.Expected.t
  -> expected:P.Session_lifecycle.Expected.t
  -> (unit, P.Error.t) result

val check_catalog
  :  Agent_client.Connection.t
  -> P.Session.Spec.t
  -> prompt_revision:P.Id.Prompt_revision.t
  -> (unit, P.Error.t) result

(** Admission for one verified Create, including the incarnation used on its
    first guarded Attach dispatch. The controller owns command receipt custody. *)
module Created : sig
  type t

  val create : spec:P.Session.Spec.t -> prompt_revision:P.Id.Prompt_revision.t -> t

  (** Observe the exact session on this already initialized connection and
      validate it. An observation does not itself admit an Attach dispatch. *)
  val inspect
    :  t
    -> Agent_client.Connection.t
    -> initialized_as:P.Initialize.Response.t
    -> P.Session_ref.t
    -> (P.Session_lifecycle.Expected.t, P.Error.t) result

  (** Record the first admitted observation immediately before guarded Attach. *)
  val record_attach_dispatch : t -> P.Session_lifecycle.Expected.t -> unit

  val selection_failure : t -> P.Error.t option
end
