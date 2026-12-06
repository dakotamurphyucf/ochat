(** One app-scoped local directory selected through the native picker.
    A runtime's authoring root or a capture identifier cannot construct it. *)
module Files = Studio_workspace_files.Workspace_files

type t

val name : t -> string
val files : t -> Files.t
val scope : t -> Gpuio_eio.Scope.t
val retire : t -> unit

(** Start a retained directory under [parent]. [admit] runs on the native UI
    domain after the actual directory opens. It takes custody of the copy or
    returns false to release it. A superseded picker must return false. *)
val start
  :  parent:Gpuio_eio.Scope.t
  -> env:Eio_unix.Stdenv.base
  -> Gpuio.File_path.t
  -> admit:(t -> bool)
  -> failed:(unit -> unit)
  -> unit

(** Install inside the one verified selected parent and retain the returned
    owner in the same switch. Never reopen the delivered directory by name. *)
val start_copy
  :  parent:Gpuio_eio.Scope.t
  -> env:Eio_unix.Stdenv.base
  -> Gpuio.File_path.t
  -> name:Files.Copy_name.t
  -> install:(sw:Eio.Switch.t -> destination:Files.t -> (Files.t, string) result)
  -> admit:(t -> bool)
  -> failed:(string -> unit)
  -> unit
