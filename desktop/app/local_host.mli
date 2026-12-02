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

type t

val source : t -> Source.t
val principal : t -> Agent_protocol.Id.Principal.t
val runtime : t -> Ochat_desktop_session.Session_runtime.t

(** Own a durable Embedded host for the committed application lifetime. On
    scope cancellation, join the controller clients before closing the host.
    [catalog_path], when supplied, is an operator-selected bounded catalog file.
    [on_open] runs in the active UI scheduler after successful admission. *)
val run_scoped
  :  scope:Gpuio_eio.Scope.t
  -> env:Eio_unix.Stdenv.base
  -> catalog_path:string option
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
