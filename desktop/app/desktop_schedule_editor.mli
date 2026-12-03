(** Native text editors feed committed draft text to the schedule validator. *)

type t

type read_error =
  | Composing
  | Unavailable

val label : Desktop_schedule_form.Field.t -> string

val create
  :  Gpuio_eio.App.Window.t
  -> Desktop_schedule_form.Field.t Bonsai.Cont.t
  -> read_only:bool Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> t Bonsai.Cont.t

(** [on_draft] receives [None] while the native editor holds marked text. *)
val view
  :  t
  -> style:Gpuio.Style.t
  -> initial_text:string
  -> on_draft:(string option -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t Gpuio.View.t

val read_draft : t -> (string, read_error) result Bonsai.Effect.t
