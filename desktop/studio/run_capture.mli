(** Exact Developer source selection from a fresh, authorized authoring context. *)

module Protocol = Agent_protocol
module Developer = Protocol.Developer_common

module Source : sig
  type t =
    | Saved
    | Published of Protocol.Id.Authoring_bundle.t
  [@@deriving equal, sexp_of]
end

module Selection : sig
  type t =
    | Project
    | Script of Protocol.Authoring.Analysis.Target.selector
  [@@deriving equal, sexp_of]
end

module Summary : sig
  type t = private
    { host : Protocol.Id.Server.t
    ; source : Source.t
    ; basis : Chatml_source.Digest.t
    ; environment : string
    ; target : Developer.Target.t
    ; entrypoint : string
    }
  [@@deriving equal, sexp_of]
end

type t

(** The caller opens [context] on [authoring] after reobserving a saved working
    copy or verifying and authorizing rebind of an immutable published bundle.
    Only the initial, unoverlaid generation on that client is eligible. *)
val create
  :  authoring:Agent_client.Authoring.t
  -> context:Protocol.Authoring.Context.t
  -> selection:Selection.t
  -> target:Developer.Target.t
  -> entrypoint:string
  -> (t, Protocol.Error.t) result

(** Open and keep an exact verified context. The caller owns the physical
    connection. Failed verification, construction or cancellation closes the
    tentative context before releasing custody. *)
val open_checked
  :  Agent_client.Authoring.t
  -> request:Protocol.Authoring.Context.Open_request.t
  -> selection:Selection.t
  -> target:Developer.Target.t
  -> entrypoint:string
  -> verify:
       (Agent_client.Authoring.t
        -> Protocol.Authoring.Context.t
        -> (unit, Protocol.Error.t) result)
  -> (t, Protocol.Error.t) result

val equal : t -> t -> bool
val summary : t -> Summary.t

(** Recheck the original owner and context before constructing a request.
    The server independently validates the context at admission. *)
val route
  :  t
  -> authoring:Agent_client.Authoring.t
  -> limits:Document_schema.Limits.t
  -> (Developer.Route.t, Protocol.Error.t) result

val close : t -> (unit, Protocol.Error.t) result

(** An independently authorized read of one exact original capture member.
    A retired or superseded context cannot be reopened through this value. *)
val read_source
  :  t
  -> connection:Agent_client.Connection.t
  -> Chatml_source.Id.t
  -> (Protocol.Authoring.Source_read.Read_result.t, Protocol.Error.t) result
