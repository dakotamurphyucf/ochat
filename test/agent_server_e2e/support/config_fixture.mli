open Core

(** Generated daemon configuration, prompt, workspace, and credentials. *)

type t

(** The exact scopes installed for this fixture's all-scope token and local
    same-user socket. This comparison set grants nothing by itself. *)
val all_scopes : Agent_protocol.Scope.Set.t

type snapshot_policy =
  | Periodic
  | Journal_replay

(** [create environment ~name ~http_port] creates one isolated configuration
    fixture with physical and temporary workspaces and two bearer credentials.
    [Periodic] is the default and requests snapshots every ten events or 1,000
    milliseconds. [Journal_replay] keeps the initial snapshot and per-command
    journal sync, isolating scenarios whose assertions are independent of periodic
    snapshot retention. *)
val create
  :  ?snapshot_policy:snapshot_policy
  -> Temporary_environment.t
  -> name:string
  -> http_port:int
  -> t

(** [configuration t ?data_dir ?unix_socket ?http_port ()] renders normalized
    version 1 source using the supplied server-path overrides. *)
val configuration
  :  t
  -> ?data_dir:string
  -> ?unix_socket:string
  -> ?http_port:int
  -> unit
  -> string

(** [write_configuration t ~name contents] writes an absolute configuration
    path beneath the fixture directory. *)
val write_configuration : t -> name:string -> string -> string

(** [config_path t] is the default valid configuration path. *)
val config_path : t -> string

(** [data_dir t] is the configured durable data root. *)
val data_dir : t -> string

(** [unix_socket t] is the configured private Unix-socket path. *)
val unix_socket : t -> string

(** [http_port t] is the configured loopback HTTP port. *)
val http_port : t -> int

(** [admin_token t] carries the diagnostics scope. *)
val admin_token : t -> string

(** [public_token t] authenticates without the diagnostics scope. *)
val public_token : t -> string

(** Principal actually written for the current public token before daemon
    startup. Rewriting its scopes also refreshes this comparison identity. *)
val public_principal : t -> Agent_protocol.Id.Principal.t

(** Replace the public credential grants before daemon startup. This rewrites
    fixture principal identities; it is not a live scope-change operation. *)
val grant_public_scopes : t -> Agent_protocol.Scope.t list -> unit

(** [grant_public_all_scopes t] rewrites the fixture token file so the public
    credential has full scopes under its distinct principal identity. *)
val grant_public_all_scopes : t -> unit

(** Install the fixture's public token under a specific principal and optional
    deadline before starting a daemon. The fixture still owns the actual token. *)
val configure_public_credential
  :  t
  -> principal:Agent_protocol.Id.Principal.t
  -> scopes:Agent_protocol.Scope.t list
  -> expires_at:Agent_protocol.Timestamp.t option
  -> unit

(** [prompt_path t] is the fixture ChatMD root. *)
val prompt_path : t -> string

(** [physical_workspace t] is the configured physical workspace. *)
val physical_workspace : t -> string

(** [environment t] is the owning temporary environment. *)
val environment : t -> Temporary_environment.t
