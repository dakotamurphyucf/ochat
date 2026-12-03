(** Review draft on a verified controller basis. A refreshed basis retains the
    entered draft, and never supplies a withheld selector or input. *)
module P = Agent_protocol

module Q = P.Recurrence_query
module Id : Core.Unique_id.Id

type t

type capture_error =
  | Invalid_draft
  | Review_unavailable of string

val create : basis:Q.Basis.t -> Q.Definition.t option -> t
val id : t -> Id.t
val replacement : t -> P.Id.Recurrence.t option
val definition_revision : t -> int64 option
val source : t -> P.Run_source.t option
val draft : t -> Desktop_schedule_form.t
val busy : t -> bool
val needs_refresh : t -> bool
val error : t -> string option
val can_edit : Q.Definition.t -> bool
val can_submit : t -> bool

val capture
  :  t
  -> reference:P.Session_ref.t
  -> Desktop_schedule_form.t
  -> (Q.Basis.t * P.Recurrence_control.Action.t, capture_error) result

val update : t -> (Desktop_schedule_form.t -> Desktop_schedule_form.t) -> unit
val start : t -> unit
val form_error : t -> string -> unit
val reject : t -> P.Error.t -> message:string -> unit
val refresh : t -> Q.Definition.t list Q.Result.view option -> unit
