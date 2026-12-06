(** Exact saved-source inventory from one local working copy. A capture carries
    immutable bytes, selected manifest, target and environment. Execution
    additionally requires admission by the selected runtime. *)
open Core

module Files = Workspace_files
module Path = Source.Portable_path

type project
type t

type selection =
  | Standalone of Path.t
  | Project of
      { manifest : Path.t
      ; entry : (string * string) option
      ; requested_environment : string option
      ; effective_environment : string
      }

(** A selected entry pairs its exact declared name and compiler target. *)
val selection : t -> selection

val read_project : Files.t -> Path.t -> (project, string) Result.t
val project_name : project -> string
val entries : project -> string list
val entry_target : project -> string -> string option
val environments : project -> string list
val declaration : project -> Path.t

(** Re-read the bounded working-copy root's declarations before renaming a
    root member. Unreadable declarations cannot certify a non-entry. *)
val check_rename : Files.t -> Path.t -> (unit, string) Result.t

val standalone : Files.t -> Files.Observation.t -> (t, string) Result.t

(** Reacquire complete bounded inventory twice, comparing exact source IDs,
    selected paths and bytes. The observed declaration must still match the
    user's selection. External writers may edit again after observation. *)
val capture
  :  Files.t
  -> project
  -> entry:string option
  -> environment:string option
  -> (t, string) Result.t

val members : t -> Chatml_source.t list
val fingerprint : t -> Chatml_source.Digest.t

(** Resolve the exact captured identity and digest to its verified path under
    this copy, including the portable layout of relative dependencies. *)
val member
  :  t
  -> Chatml_source.Id.t
  -> digest:Chatml_source.Digest.t
  -> (Path.t * Chatml_source.t) option

(** Capture an entry including every relative Project dependency through this
    same retained authorized directory. The immutable generated lock is used
    for route/selection evidence without entering the uploaded body inventory. *)
val capture_portable
  :  Files.t
  -> project
  -> entry:string
  -> environment:string option
  -> contract:Chatml.Chatml_compiler_contract.t
  -> policy:Chatml_project_prepare.Policy.t
  -> limits:Chatml_project_prepare.Limits.t
  -> clock:_ Eio.Time.Mono.t
  -> (t, string) Result.t

val portable_lock : t -> Chatml_project.Lock.t option
