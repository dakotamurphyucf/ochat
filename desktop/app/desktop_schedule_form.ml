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
      | End_date
      | Time
      | Zone
      | Weekday_names
      | Month_dates
      | Catch_up
      | Grace
    [@@deriving compare, equal, enumerate, sexp_of]
  end

  include T
  include Comparator.Make (T)
end

type t =
  { target : Target.t option
  ; rule : Rule.t
  ; mode : P.Run.Mode.t
  ; gap : Calendar.gap
  ; repeated_time : Calendar.repeat
  ; late : Late.t
  ; text : (Field.t, string, Field.comparator_witness) Map.t
  ; weekdays : string
  ; month_days : string
  ; policy : Policy.t
  }

let target t = t.target
let rule t = t.rule
let mode t = t.mode
let gap t = t.gap
let repeated_time t = t.repeated_time
let late t = t.late
let choose_target t target = { t with target = Some target }
let choose_rule t rule = { t with rule }
let choose_mode t mode = { t with mode }
let choose_gap t gap = { t with gap }
let choose_repeated_time t repeated_time = { t with repeated_time }
let choose_late t late = { t with late }

let text t = function
  | Field.Weekday_names -> t.weekdays
  | Month_dates -> t.month_days
  | field -> Map.find t.text field |> Option.value ~default:""
;;

let set_text t field value =
  match field with
  | Field.Weekday_names -> { t with weekdays = value }
  | Month_dates -> { t with month_days = value }
  | field -> { t with text = Map.set t.text ~key:field ~data:value }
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
    | Daily -> [ Start_date; End_date; Time; Zone ]
    | Weekdays -> [ Weekday_names; Start_date; End_date; Time; Zone ]
    | Month_days -> [ Month_dates; Start_date; End_date; Time; Zone ]
  in
  target_fields
  @ rule_fields
  @ [ Field.Grace ]
  @ if Late.equal t.late Catch_up then [ Field.Catch_up ] else []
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
      ; Catch_up, Int.to_string attempts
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
    ; weekdays = "Mon, Tue, Wed, Thu, Fri"
    ; month_days = "1"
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
      | Weekdays days ->
        ( Rule.Weekdays
        , List.map days ~f:Day_of_week.to_string |> String.concat ~sep:", "
        , t.month_days )
      | Month_days days ->
        ( Rule.Month_days
        , t.weekdays
        , List.map days ~f:Int.to_string |> String.concat ~sep:", " )
    in
    let t =
      { t with
        rule
      ; weekdays
      ; month_days
      ; gap = Calendar.gap calendar
      ; repeated_time = Calendar.repeat calendar
      }
    in
    List.fold
      [ Field.Start_date, Date.to_string (Calendar.start_date calendar)
      ; ( End_date
        , Option.value_map (Calendar.end_date calendar) ~default:"" ~f:Date.to_string )
      ; Time, Time_ns.Ofday.to_string_trimmed (Calendar.ofday calendar)
      ; Zone, Calendar.zone calendar
      ]
      ~init:t
      ~f:(fun t (field, value) -> set_text t field value)
;;

let parsed text problem ~f =
  match Option.try_with (fun () -> f (String.strip text)) with
  | Some value -> Ok value
  | None -> Error problem
;;

let period t =
  let open Result.Let_syntax in
  let value = String.strip (text t Period) in
  let problem =
    "Enter a positive interval in minutes or whole milliseconds (for example, 45000 ms)."
  in
  let%bind ms =
    match String.chop_suffix value ~suffix:" ms" with
    | Some value -> parsed value problem ~f:Int64.of_string
    | None ->
      let%bind minutes = parsed value problem ~f:Int64.of_string in
      if Int64.(minutes > zero && minutes <= max_value / 60_000L)
      then Ok Int64.(minutes * 60_000L)
      else Error problem
  in
  Result.map_error (Rules.Period.create_ms ms) ~f:(fun _ -> problem)
;;

let date text = parsed text "Enter the date as YYYY-MM-DD." ~f:Date.of_string

let calendar t rule =
  let open Result.Let_syntax in
  let days field = String.split (text t field) ~on:',' in
  let%bind pattern =
    match (rule : Rule.t) with
    | Daily -> Ok Calendar.Daily
    | Weekdays ->
      let%map days =
        List.map (days Weekday_names) ~f:(fun day ->
          parsed
            day
            "Enter comma-separated weekdays, such as Mon, Wed, Fri."
            ~f:Day_of_week.of_string)
        |> Result.all
      in
      Calendar.Weekdays days
    | Month_days ->
      let%map days =
        List.map (days Month_dates) ~f:(fun day ->
          parsed day "Enter comma-separated days from 1 to 31." ~f:Int.of_string)
        |> Result.all
      in
      Calendar.Month_days days
    | Fixed_rate | Fixed_delay -> Error "Choose a calendar rule."
  in
  let%bind ofday =
    parsed (text t Time) "Enter local time as HH:MM." ~f:Time_ns.Ofday.of_string
  in
  let%bind start_date = date (text t Start_date) in
  let%bind end_date =
    match String.strip (text t End_date) with
    | "" -> Ok None
    | value -> Result.map (date value) ~f:Option.some
  in
  let%map rule =
    Calendar.create
      ~gap:t.gap
      ~repeat:t.repeated_time
      ?end_date
      ~pattern
      ~ofday
      ~zone:(String.strip (text t Zone))
      ~start_date
      ()
    |> Result.map_error ~f:(fun _ ->
      "Check the time zone, local time, dates and unique days in this calendar rule.")
  in
  P.Recurrence_schedule.Calendar rule
;;

let schedule t =
  let open Result.Let_syntax in
  match t.rule with
  | (Fixed_rate | Fixed_delay) as rule ->
    let mode =
      if Rule.equal rule Fixed_rate then Rules.Interval.Fixed_rate else Fixed_delay
    in
    let%bind period = period t in
    let%map first_due =
      P.Timestamp.of_string (String.strip (text t First_due))
      |> Result.map_error ~f:(fun _ -> "Enter the first due time as UTC, ending in Z.")
    in
    P.Recurrence_schedule.Interval
      { rule = Rules.Interval.create ~mode ~period
      ; first_due = P.Timestamp.to_time_ns first_due
      }
  | (Daily | Weekdays | Month_days) as rule -> calendar t rule
;;

let policy t =
  let open Result.Let_syntax in
  let%bind misfire =
    match t.late with
    | Coalesce -> Ok Policy.Coalesce
    | Skip -> Ok Skip
    | Catch_up ->
      let%map count =
        parsed (text t Catch_up) "Enter a catch-up limit from 1 to 32." ~f:Int.of_string
      in
      Policy.Catch_up count
  in
  let%bind grace_ms =
    parsed (text t Grace) "Enter grace in milliseconds." ~f:Int64.of_string
  in
  Policy.create
    ~misfire
    ~grace_ms
    ~max_pending:(Policy.max_pending t.policy)
    ~max_history:(Policy.max_history t.policy)
    ~max_calendar_steps:(Policy.max_calendar_steps t.policy)
  |> Result.map_error ~f:(fun _ -> "Check the grace period and catch-up limit.")
;;

let capture t ~reference =
  let module C = P.Recurrence_control.Capture in
  let open Result.Let_syntax in
  let%bind selector =
    match t.target with
    | None -> Error "Choose the replacement target."
    | Some Controller ->
      let text = text t Message in
      if String.is_empty (String.strip text)
      then Error "Provide a message for the existing session."
      else
        Ok
          (C.Existing
             { session = reference
             ; input = { kind = Plain_text; text; attachments = [] }
             })
    | Some Authored_worker ->
      let name = text t Worker in
      if String.is_empty (String.strip name)
      then Error "Enter the exact declared worker name."
      else Ok (C.Authored_child { name; mode = t.mode })
  in
  let%bind schedule = schedule t in
  let%bind policy = policy t in
  C.create ~schedule ~policy ~selector ()
  |> Result.map_error ~f:(fun _ -> "Check the target name and input size.")
;;
