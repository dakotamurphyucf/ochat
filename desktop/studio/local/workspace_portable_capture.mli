open Core

type t =
  { sources : Chatml_source.t list
  ; lock : Chatml_project.Lock.t
  ; lock_source : Chatml_source.t
  }

val capture
  :  Workspace_files.t
  -> manifest:Source.Portable_path.t
  -> entry:string
  -> environment:string option
  -> contract:Chatml.Chatml_compiler_contract.t
  -> policy:Chatml_project_prepare.Policy.t
  -> limits:Chatml_project_prepare.Limits.t
  -> clock:_ Eio.Time.Mono.t
  -> (t, string) Result.t

val verify : t -> Workspace_files.t -> (unit, string) Result.t

val member_path
  :  Chatml_source.Id.t
  -> sources:Chatml_source.t list
  -> lock:Chatml_project.Lock.t
  -> Source.Portable_path.t option
