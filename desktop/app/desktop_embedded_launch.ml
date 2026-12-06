open! Core
module Pool = Desktop_session_pool

type t = unit ref

let create () = ref ()
let is_current t = Option.exists ~f:(phys_equal t)

type 'host completion =
  | Superseded
  | Startup_failed
  | Runtime_joined of 'host

let complete t ~current ~host =
  if not (is_current t current)
  then Superseded
  else (
    match host with
    | None -> Startup_failed
    | Some host -> Runtime_joined host)
;;

let retire_owners owners ~uses_runtime ~mounted =
  Pool.retire_origin owners ~origin:Pool.Origin.embedded ~retain:(fun owner ->
    not (uses_runtime owner));
  Option.exists mounted ~f:uses_runtime
;;

let retire_catalog browser =
  Option.iter (Library_browser.authority browser) ~f:(fun authority ->
    match (Library_service.Scope.identity authority).approval with
    | Embedded -> Library_browser.clear browser
    | Named _ -> ())
;;
