open! Core

(** The operator explicitly chooses both existing paths. Nothing is inferred from
    Finder's working directory, the bundle or a retained session label. *)
module Source : sig
  type t [@@deriving equal]

  val create
    :  env:Eio_unix.Stdenv.base
    -> workspace:string
    -> prompt_file:string
    -> (t, string) Result.t

  val workspace_name : t -> string
  val agent_name : t -> string
end

(** Explicit operator launch inputs. The selected source and catalog do not
    confer developer authority. *)
type startup =
  { catalog_path : string option
  ; developer_policy_path : string option
  }

type t

val source : t -> Source.t
val principal : t -> Agent_protocol.Id.Principal.t
val runtime : t -> Ochat_desktop_session.Session_runtime.t

(** Open the app's ordinary local runtime and join its clients when the
    callback returns. Invalid launch configuration fails before publishing a host. *)
val with_open
  :  ?daemon_options:Agent_server.Daemon.options
  -> env:Eio_unix.Stdenv.base
  -> startup
  -> Source.t
  -> f:(t -> ('a, Agent_protocol.Error.t) Result.t)
  -> ('a, Agent_protocol.Error.t) Result.t

(** Own a durable Embedded host for the committed application lifetime. On
    scope cancellation, join the controller clients before closing the host.
    [on_open] runs in the active UI scheduler after successful admission. *)
val run_scoped
  :  scope:Gpuio_eio.Scope.t
  -> env:Eio_unix.Stdenv.base
  -> startup
  -> Source.t
  -> on_open:(t -> unit)
  -> (unit, Agent_protocol.Error.t) Result.t

val new_session
  :  t
  -> name:string
  -> (Agent_protocol.Session.Spec.t, Agent_protocol.Error.t) Result.t

module Retained : sig
  type t =
    { expected : Agent_protocol.Session_lifecycle.Expected.t
    ; session : Agent_protocol.Session.t
    }
end

type selected =
  { expected : Agent_protocol.Session_lifecycle.Expected.t
  ; agent : string
  ; workspace : string
  }

(** First page in descending update order. More entries remain represented by the
    cursor for the later full catalog. Queries use a verified temporary client. *)
val sessions : t -> (Retained.t Agent_protocol.Page.t, Agent_protocol.Error.t) Result.t

(** An exact nonactivating lifecycle read for a saved route, even when it falls
    outside the first page. Labels derive from the authorized session's frozen
    identities. The runtime rechecks this anchor during selection. *)
val retained
  :  t
  -> Agent_protocol.Session_ref.t
  -> (selected, Agent_protocol.Error.t) Result.t

(** Read the exact onboard store, without selecting a source or opening a
    live controller. This capability never attaches or starts work. *)
val read_retained_history
  :  env:Eio_unix.Stdenv.base
  -> home:string
  -> reference:Agent_protocol.Session_ref.t
  -> principal:Agent_protocol.Id.Principal.t
  -> generation:int
  -> (Agent_protocol.Public.Snapshot.t, Agent_protocol.Error.t) result
