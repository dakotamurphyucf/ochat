open! Core

(** Controlled native day checkboxes for the selected calendar pattern. The
    caller owns and validates the recurrence draft. Each toggle updates the
    latest draft rather than the one used to render a checkbox. *)
val days
  :  Desktop_schedule_form.t
  -> disabled:bool
  -> compact:bool
  -> update:((Desktop_schedule_form.t -> Desktop_schedule_form.t) -> unit Bonsai.Effect.t)
  -> unit Bonsai.Effect.t Gpuio.View.t option

(** One retained popover per schedule review. The native calendar owns the
    pending selection until Apply, while the schedule owns the optional last
    date. Cancel dismisses the popover, and Clear explicitly removes the value. *)
val last_date
  :  Gpuio_eio.App.Window.t
  -> draft:Desktop_schedule_form.t Bonsai.Cont.t
  -> disabled:bool Bonsai.Cont.t
  -> update:
       ((Desktop_schedule_form.t -> Desktop_schedule_form.t) -> unit Bonsai.Effect.t)
         Bonsai.Cont.t
  -> Bonsai.Cont.graph
  -> (compact:bool -> unit Bonsai.Effect.t Gpuio.View.t) Bonsai.Cont.t
