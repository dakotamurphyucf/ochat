open! Core
module P = Agent_protocol
module Rules = Recurrence_rules.Rule

(** Draft for creating or replacing an operator recurrence. A replacement
    starts with the disclosed timing and policy. The host never discloses the
    original target selector, input, or private pins to this form. *)
type t

module Target : sig
  type t =
    | Controller
    | Authored_worker
  [@@deriving equal, enumerate]
end

module Rule : sig
  type t =
    | Fixed_rate
    | Fixed_delay
    | Daily
    | Weekdays
    | Month_days
  [@@deriving equal, enumerate]
end

module Late : sig
  type t =
    | Coalesce
    | Skip
    | Catch_up
  [@@deriving equal, enumerate]
end

module Field : sig
  type t =
    | Message
    | Worker
    | Period
    | First_due
    | Start_date
    | Time
    | Zone
    | Grace
  [@@deriving compare, equal, enumerate, sexp_of]

  include Comparator.S with type t := t
end

module Validation : sig
  type scope =
    | Target
    | Field of Field.t
    | Calendar
    | Policy

  type error =
    { scope : scope
    ; message : string
    }
end

val show_error : t -> Validation.error -> bool
val create : P.Recurrence_query.Definition.t option -> t
val target : t -> Target.t option
val rule : t -> Rule.t
val mode : t -> P.Run.Mode.t
val gap : t -> Rules.Calendar.gap
val repeated_time : t -> Rules.Calendar.repeat
val late : t -> Late.t
val weekdays : t -> Day_of_week.Set.t
val month_days : t -> Int.Set.t
val end_date : t -> Date.t option
val catch_up : t -> int
val catch_up_limit : int

(** The editable text fields mounted for the current target and rule. *)
val fields : t -> Field.t list

val text : t -> Field.t -> string

(** Record a change to the committed native field value. Re-reading an unchanged
    field does not mark it as edited. *)
val edit_text : t -> Field.t -> string -> t

val choose_target : t -> Target.t -> t
val choose_rule : t -> Rule.t -> t
val choose_mode : t -> P.Run.Mode.t -> t
val choose_gap : t -> Rules.Calendar.gap -> t
val choose_repeated_time : t -> Rules.Calendar.repeat -> t
val choose_late : t -> Late.t -> t
val choose_catch_up : t -> int -> t
val toggle_weekday : t -> Day_of_week.t -> t
val toggle_month_day : t -> int -> t
val choose_end_date : t -> Date.t option -> t

(** Validate exact current form values. The controller target, if chosen, always
    uses [reference]. Authored worker names are case-sensitive declared names. *)
val capture
  :  t
  -> reference:P.Session_ref.t
  -> (P.Recurrence_control.Capture.t, Validation.error list) result
