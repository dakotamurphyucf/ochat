(** A validated local editor draft and its original saved checkpoint. This
    record contains private source bytes. The recovery owner must re-admit the
    directory and the original source authority before reading it. *)
type t

val create
  :  backing:string
  -> saved:string
  -> draft:Gpuio.Editor_document.Contents.t
  -> selection:Gpuio.Text_input.Selection.t
  -> (t, string) result

val backing : t -> string
val saved : t -> string
val draft : t -> Gpuio.Editor_document.Contents.t
val selection : t -> Gpuio.Text_input.Selection.t
val encode : t -> string
val decode : string -> (t, string) result
