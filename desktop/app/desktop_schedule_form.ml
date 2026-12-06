open! Core
module P = Agent_protocol
module Rules = Recurrence_rules.Rule
module Calendar = Rules.Calendar
module Policy = P.Recurrence_policy

module Target = struct
  type t =
    | Controller
    | Authored_worker
  [@@deriving equal, enumerate]
end

module Rule = struct
  type t =
    | Fixed_rate
    | Fixed_delay
    | Daily
    | Weekdays
    | Month_days
  [@@deriving equal, enumerate]
end

module Late = struct
  type t =
    | Coalesce
    | Skip
    | Catch_up
  [@@deriving equal, enumerate]
end

module Field = struct
  module T = struct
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
  end

  include T
  include Comparator.Make (T)
end

module Validation = struct
  type scope =
    | Target
    | Field of Field.t
    | Calendar

  type error =
    { scope : scope
    ; message : string
    }

  let issue scope message = [ { scope; message } ]

  module Let_syntax = struct
    let bind = Result.bind
    let map = Result.map

    let both left right =
      match left, right with
      | Ok left, Ok right -> Ok (left, right)
      | Error left, Error right -> Error (left @ right)
      | Error issues, Ok _ | Ok _, Error issues -> Error issues
    ;;
  end
end

type t =
  { target : Target.t option
  ; rule : Rule.t
  ; mode : P.Run.Mode.t
  ; gap : Calendar.gap
  ; repeated_time : Calendar.repeat
  ; late : Late.t
  ; text : (Field.t, string, Field.comparator_witness) Map.t
  ; weekdays : Day_of_week.Set.t
  ; month_days : Int.Set.t
  ; end_date : Date.t option
  ; catch_up : int
  ; edited : (Field.t, Field.comparator_witness) Set.t
  ; calendar_edited : bool
  ; policy : Policy.t
  }

let target t = t.target
let rule t = t.rule
let mode t = t.mode
let gap t = t.gap
let repeated_time t = t.repeated_time
let late t = t.late
let weekdays t = t.weekdays
let month_days t = t.month_days
let end_date t = t.end_date
let catch_up t = t.catch_up
let catch_up_limit = 32
let choose_target t target = { t with target = Some target }
let choose_rule t rule = { t with rule }
let choose_mode t mode = { t with mode }
let choose_gap t gap = { t with gap }
let choose_repeated_time t repeated_time = { t with repeated_time }
let choose_late t late = { t with late }

let choose_catch_up t catch_up =
  if Int.between catch_up ~low:1 ~high:catch_up_limit then { t with catch_up } else t
;;

let toggle set value =
  if Set.mem set value then Set.remove set value else Set.add set value
;;

let toggle_weekday t day =
  { t with weekdays = toggle t.weekdays day; calendar_edited = true }
;;

let toggle_month_day t day =
  if Int.between day ~low:1 ~high:31
  then { t with month_days = toggle t.month_days day; calendar_edited = true }
  else t
;;

let choose_end_date t end_date = { t with end_date; calendar_edited = true }
let text t field = Map.find t.text field |> Option.value ~default:""
let set_text t field value = { t with text = Map.set t.text ~key:field ~data:value }

let edit_text t field value =
  if String.equal (text t field) value
  then t
  else { (set_text t field value) with edited = Set.add t.edited field }
;;

let show_error t (issue : Validation.error) =
  let edited = Set.mem t.edited in
  match issue.scope with
  | Target -> false
  | Field field -> edited field
  | Calendar ->
    t.calendar_edited || List.exists [ Field.Start_date; Time; Zone ] ~f:edited
;;

let fields t =
  let target_fields =
    match t.target with
    | None -> []
    | Some Controller -> [ Field.Message ]
    | Some Authored_worker -> [ Worker ]
  in
  let rule_fields =
    match t.rule with
    | Fixed_rate | Fixed_delay -> [ Field.Period; First_due ]
    | Daily | Weekdays | Month_days -> [ Start_date; Time; Zone ]
  in
  target_fields @ rule_fields @ [ Field.Grace ]
;;

let create definition =
  let policy =
    Option.value_map
      definition
      ~default:Policy.default
      ~f:(fun (row : P.Recurrence_query.Definition.t) -> row.policy)
  in
  let late, attempts =
    match Policy.misfire policy with
    | Coalesce -> Late.Coalesce, 1
    | Skip -> Skip, 1
    | Catch_up count -> Catch_up, count
  in
  let text =
    Map.of_alist_exn
      (module Field)
      [ Period, "60"
      ; Time, "09:00"
      ; Zone, "UTC"
      ; Grace, Int64.to_string (Policy.grace_ms policy)
      ]
  in
  let t =
    { target = Option.some_if (Option.is_none definition) Target.Controller
    ; rule = Fixed_rate
    ; mode = Workflow
    ; gap = Skip
    ; repeated_time = Earlier
    ; late
    ; text
    ; weekdays = Day_of_week.Set.of_list Day_of_week.weekdays
    ; month_days = Int.Set.singleton 1
    ; end_date = None
    ; catch_up = attempts
    ; edited = Set.empty (module Field)
    ; calendar_edited = false
    ; policy
    }
  in
  match
    Option.map definition ~f:(fun (row : P.Recurrence_query.Definition.t) -> row.schedule)
  with
  | None -> t
  | Some (Interval { rule; first_due }) ->
    let period_ms = Rules.Period.milliseconds (Rules.Interval.period rule) in
    (* Preserve exact, potentially fractional minutes without converting to a float. *)
    let rule =
      match Rules.Interval.mode rule with
      | Fixed_rate -> Rule.Fixed_rate
      | Fixed_delay -> Fixed_delay
    in
    { t with rule }
    |> fun t ->
    set_text t Period (Int64.to_string period_ms ^ " ms")
    |> fun t ->
    set_text t First_due (P.Timestamp.of_time_ns first_due |> P.Timestamp.to_string)
  | Some (Calendar calendar) ->
    let rule, weekdays, month_days =
      match Calendar.pattern calendar with
      | Daily -> Rule.Daily, t.weekdays, t.month_days
      | Weekdays days -> Rule.Weekdays, Day_of_week.Set.of_list days, t.month_days
      | Month_days days -> Rule.Month_days, t.weekdays, Int.Set.of_list days
    in
    let t =
      { t with
        rule
      ; weekdays
      ; month_days
      ; end_date = Calendar.end_date calendar
      ; gap = Calendar.gap calendar
      ; repeated_time = Calendar.repeat calendar
      }
    in
    List.fold
      [ Field.Start_date, Date.to_string (Calendar.start_date calendar)
      ; Time, Time_ns.Ofday.to_string_trimmed (Calendar.ofday calendar)
      ; Zone, Calendar.zone calendar
      ]
      ~init:t
      ~f:(fun t (field, value) -> set_text t field value)
;;

let parsed text scope message ~f =
  match Option.try_with (fun () -> f (String.strip text)) with
  | Some value -> Ok value
  | None -> Error (Validation.issue scope message)
;;

let period t =
  let open Validation in
  let value = String.strip (text t Period) in
  let scope = Validation.Field Period in
  let message =
    "Enter a positive interval in minutes or whole milliseconds (for example, 45000 ms)."
  in
  let%bind ms =
    match String.chop_suffix value ~suffix:" ms" with
    | Some value -> parsed value scope message ~f:Int64.of_string
    | None ->
      let%bind minutes = parsed value scope message ~f:Int64.of_string in
      if Int64.(minutes > zero && minutes <= max_value / 60_000L)
      then Ok Int64.(minutes * 60_000L)
      else Error (Validation.issue scope message)
  in
  Result.map_error (Rules.Period.create_ms ms) ~f:(fun _ ->
    Validation.issue scope message)
;;

let date text field =
  parsed text (Field field) "Enter the date as YYYY-MM-DD." ~f:Date.of_string
;;

let calendar_rule t =
  match t.rule with
  | Daily -> Ok Calendar.Daily
  | Weekdays ->
    (match Set.to_list t.weekdays with
     | [] -> Error (Validation.issue Calendar "Choose at least one weekday.")
     | days -> Ok (Calendar.Weekdays days))
  | Month_days ->
    (match Set.to_list t.month_days with
     | [] -> Error (Validation.issue Calendar "Choose at least one day of the month.")
     | days -> Ok (Calendar.Month_days days))
  | Fixed_rate | Fixed_delay ->
    Error (Validation.issue Calendar "Choose a calendar rule.")
;;

let calendar t =
  let open Validation in
  let zone = String.strip (text t Zone) in
  let%bind pattern = calendar_rule t
  and ofday =
    parsed
      (text t Time)
      (Field Time)
      "Enter local time as HH:MM."
      ~f:Time_ns.Ofday.of_string
  and start_date = date (text t Start_date) Start_date
  and () =
    Recurrence_rules.Zone.validate_name zone
    |> Result.map_error ~f:(fun _ ->
      Validation.issue (Field Zone) "Enter an IANA time zone, such as America/Chicago.")
  in
  let%map rule =
    Calendar.create
      ~gap:t.gap
      ~repeat:t.repeated_time
      ?end_date:t.end_date
      ~pattern
      ~ofday
      ~zone
      ~start_date
      ()
    |> Result.map_error ~f:(fun _ ->
      Validation.issue
        Calendar
        "Check the local time and date order in this calendar rule.")
  in
  P.Recurrence_schedule.Calendar rule
;;

let schedule t =
  let open Validation in
  match t.rule with
  | (Fixed_rate | Fixed_delay) as rule ->
    let mode =
      if Rule.equal rule Fixed_rate then Rules.Interval.Fixed_rate else Fixed_delay
    in
    let%map period = period t
    and first_due =
      P.Timestamp.of_string (String.strip (text t First_due))
      |> Result.map_error ~f:(fun _ ->
        Validation.issue (Field First_due) "Enter the first due time as UTC, ending in Z.")
    in
    P.Recurrence_schedule.Interval
      { rule = Rules.Interval.create ~mode ~period
      ; first_due = P.Timestamp.to_time_ns first_due
      }
  | Daily | Weekdays | Month_days -> calendar t
;;

let policy t =
  let open Validation in
  let misfire =
    match t.late with
    | Coalesce -> Policy.Coalesce
    | Skip -> Skip
    | Catch_up -> Catch_up t.catch_up
  in
  let%bind grace_ms =
    parsed (text t Grace) (Field Grace) "Enter grace in milliseconds." ~f:Int64.of_string
  in
  Policy.create
    ~misfire
    ~grace_ms
    ~max_pending:(Policy.max_pending t.policy)
    ~max_history:(Policy.max_history t.policy)
    ~max_calendar_steps:(Policy.max_calendar_steps t.policy)
  |> Result.map_error ~f:(fun _ ->
    let max_grace_ms = Int64.(max_value / 1_000_000L) in
    Validation.issue
      (Field Grace)
      (sprintf "Enter grace from 0 to %Ld milliseconds." max_grace_ms))
;;

let capture t ~reference =
  let module C = P.Recurrence_control.Capture in
  let open Validation in
  let%bind selector =
    match t.target with
    | None -> Error (Validation.issue Target "Choose the replacement target.")
    | Some Controller ->
      let text = text t Message in
      if String.is_empty (String.strip text)
      then
        Error
          (Validation.issue (Field Message) "Provide a message for the existing session.")
      else
        Ok
          (C.Existing
             { session = reference
             ; input = { kind = Plain_text; text; attachments = [] }
             })
    | Some Authored_worker ->
      let name = text t Worker in
      if String.is_empty (String.strip name)
      then Error (Validation.issue (Field Worker) "Enter the exact declared worker name.")
      else Ok (C.Authored_child { name; mode = t.mode })
  and schedule = schedule t
  and policy = policy t in
  C.create ~schedule ~policy ~selector ()
  |> Result.map_error ~f:(fun _ ->
    match selector with
    | Existing _ ->
      Validation.issue (Field Message) "Check the existing session message size."
    | Authored_child _ ->
      Validation.issue (Field Worker) "Enter a valid declared worker name.")
;;
