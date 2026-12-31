(** User-owned executable choices for Desktop. Use from an Eio task. Nothing
    here owns processes, sessions, service records, storage roots or endpoints.
    Only the local installation and process adapters supply these callbacks. *)
open! Core

module Role : sig
  type t =
    | Stdio
    | Server
  [@@deriving equal, sexp_of]

  val all : t list
  val installed_name : t -> string
end

module Rejection : sig
  (** The role-specific probe classifies failures without retaining child
      output. [Cannot_execute] includes ACL and platform execution denials. *)
  type t =
    | Cannot_execute
    | Wrong_role
    | Incompatible
    | Probe_failed
  [@@deriving equal, sexp_of]
end

module Error : sig
  type t =
    | Invalid_home
    | Invalid_path
    | Settings_unavailable
    | Settings_busy
    | Settings_invalid
    | Save_unconfirmed
    | Preference_changed
    | Not_installed
    | Ambiguous of string list
    | Missing of string
    | Inaccessible of string
    | Not_regular of string
    | Not_executable of string
    | Rejected of string * Rejection.t
    | File_changed
    | Revalidation_required
  [@@deriving equal, sexp_of]

  (** Local recovery text. Display paths separately and keep them out of logs. *)
  val message : t -> string
end

module Choice : sig
  type t = private
    | Automatic
    | Explicit of string
  [@@deriving equal]

  val automatic : t

  (** Pure draft validation. Accept an absolute UTF-8 file name verbatim.
      No tilde expansion, tokenization, shell evaluation or filesystem access. *)
  val explicit : string -> (t, Error.t) result
end

type t

(** Use only the app's trusted native home and full filesystem capability.
    Automatic checks the user local bin, Homebrew, /usr/local/bin and the
    default user opam switch. No environment, project or shell lookup. *)
val create : env:Eio_unix.Stdenv.base -> home:string option -> (t, Error.t) result

(** Reads one private preference without inspecting or running its target.
    Only absence of this role's file defaults to Automatic. *)
val load : t -> role:Role.t -> (Choice.t, Error.t) result

(** File preflight only. Neither this nor [load] executes a candidate. *)
val locate : t -> role:Role.t -> choice:Choice.t -> (string, Error.t) result

module Identity : sig
  (** File observation bound to exact path and role. Persist alongside a
      managed service's validation, separately from its stable service ID.
      Detects ordinary replacements, not an attestation or an OS exec lock. *)
  type t [@@deriving equal]

  val to_string : t -> string
  val of_string : string -> t option
end

module Verified : sig
  type t

  val role : t -> Role.t
  val choice : t -> Choice.t
  val path : t -> string
  val identity : t -> Identity.t
end

(** A deliberate check of a draft, with no preference mutation. The probe
    owns bounded execution, cleanup and protocol validation for the exact
    absolute file. It may return facts such as a supported version. *)
type 'a probe = role:Role.t -> executable:string -> ('a, Rejection.t) result

val verify
  :  t
  -> role:Role.t
  -> choice:Choice.t
  -> probe:'a probe
  -> (Verified.t * 'a, Error.t) result

(** Compare [expected] against this role's saved choice under its own lease.
    Save rechecks the verified file. Reset needs no working installation.
    After cancellation or [Save_unconfirmed], reload before retrying. *)
val save : t -> expected:Choice.t -> Verified.t -> (unit, Error.t) result

val reset : t -> role:Role.t -> expected:Choice.t -> (unit, Error.t) result

type target =
  | Local_stdio
  | Managed_server of Identity.t

(** Resolve the saved choice anew for each launch. A managed server needs
    the identity from its explicitly approved validation before any probe.
    Recheck the preference and file after the probe. Invoke [run] once on
    success with the absolute executable and [executable :: args]. The
    consumer should dispatch immediately with Eio.Process.spawn ~executable
    and that argv, owning its switch, environment, cwd, streams and errors.
    Callbacks run outside leases. Exceptions and cancellation propagate. *)
val launch
  :  t
  -> target:target
  -> probe:'a probe
  -> args:string list
  -> run:(executable:string -> argv:string list -> 'a -> 'b)
  -> ('b, Error.t) result

module For_testing : sig
  (** Use only the temporary home's local bin and default switch, excluding
      machine-wide package installations. *)
  val isolated : t -> t
end
