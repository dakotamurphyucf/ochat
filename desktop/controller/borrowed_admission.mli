(** Preflight on an already verified physical client. These reads create no
    attachment and never start, resume, or restore a session. *)
module P = Agent_protocol

val inspect
  :  Agent_client.Connection.t
  -> initialized_as:P.Initialize.Response.t
  -> P.Session_ref.t
  -> (P.Session_lifecycle.Expected.t, P.Error.t) result

val compare_observed
  :  current:P.Session_lifecycle.Expected.t
  -> expected:P.Session_lifecycle.Expected.t
  -> (unit, P.Error.t) result

val check_catalog
  :  Agent_client.Connection.t
  -> P.Session.Spec.t
  -> prompt_revision:P.Id.Prompt_revision.t
  -> (unit, P.Error.t) result

val check_created : expected:P.Session.Spec.t -> P.Session.t -> (unit, P.Error.t) result
