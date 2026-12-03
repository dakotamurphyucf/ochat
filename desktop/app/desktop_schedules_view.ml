open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Q = P.Recurrence_query
module Rules = Recurrence_rules.Rule
module Calendar = Rules.Calendar
module Model = Desktop_schedules
module Theme = Desktop_theme
open Desktop_schedule_card

let target_kind = function
  | Q.Definition.Existing_session -> "Existing session"
  | Fresh_child -> "Fresh run · authored worker"
;;

let control = function
  | Q.Definition.Enabled -> Theme.Success, "Enabled"
  | Paused _ -> Attention, "Paused"
  | Retired _ -> Muted, "Retired"
;;

let pause_reason = function
  | Q.Definition.Enabled | Retired _ | Paused Operator_pause -> None
  | Paused Controller_stop -> Some "The controller is stopped."
  | Paused Source_review -> Some "Review the current controller source."
  | Paused Recovery_review -> Some "Review the recovered definition before enabling it."
  | Paused Target_review -> Some "Edit the paused definition to select a current target."
;;

let rule_name = function
  | P.Recurrence_schedule.Interval { rule; _ } ->
    (match Rules.Interval.mode rule with
     | Fixed_rate -> "Fixed rate"
     | Fixed_delay -> "Fixed delay")
  | Calendar calendar ->
    (match Calendar.pattern calendar with
     | Daily -> "Daily calendar"
     | Weekdays _ -> "Weekday calendar"
     | Month_days _ -> "Day of month calendar")
;;

let zone = function
  | P.Recurrence_schedule.Interval _ -> "UTC"
  | Calendar calendar -> Calendar.zone calendar
;;

let timing = function
  | P.Recurrence_schedule.Interval { rule; first_due } ->
    let ms = Rules.Interval.period rule |> Rules.Period.milliseconds in
    let interval =
      if Int64.(ms % 60_000L = zero)
      then sprintf "%Ld min" Int64.(ms / 60_000L)
      else sprintf "%Ld ms" ms
    in
    [ fact "Interval" interval
    ; fact "First due (UTC)" (P.Timestamp.of_time_ns first_due |> P.Timestamp.to_string)
    ]
  | Calendar calendar ->
    let days =
      match Calendar.pattern calendar with
      | Daily -> []
      | Weekdays days ->
        [ fact "Days" (List.map days ~f:Day_of_week.to_string |> String.concat ~sep:", ")
        ]
      | Month_days days ->
        [ fact "Days" (List.map days ~f:Int.to_string |> String.concat ~sep:", ") ]
    in
    let gap =
      match Calendar.gap calendar with
      | Skip -> "Skip"
      | At_gap_end -> "End of gap"
    in
    let repeat =
      match Calendar.repeat calendar with
      | Earlier -> "Earlier"
      | Later -> "Later"
      | Both -> "Both"
    in
    days
    @ [ fact "First date" (Calendar.start_date calendar |> Date.to_string)
      ; fact "Local time" (Calendar.ofday calendar |> Time_ns.Ofday.to_string_trimmed)
      ; fact "Daylight saving" (gap ^ " · " ^ repeat)
      ]
    @ Option.to_list
        (Option.map (Calendar.end_date calendar) ~f:(fun last ->
           fact "Last date" (Date.to_string last)))
;;

let late_policy policy =
  let outcome =
    match P.Recurrence_policy.misfire policy with
    | Coalesce -> "Coalesce missed"
    | Skip -> "Skip missed"
    | Catch_up count -> sprintf "Catch up · up to %d" count
  in
  let grace = P.Recurrence_policy.grace_ms policy in
  let grace =
    if Int64.(grace % 60_000L = zero)
    then sprintf "%Ld min" Int64.(grace / 60_000L)
    else sprintf "%Ld ms" grace
  in
  outcome ^ " · " ^ grace ^ " grace"
;;

let planning = function
  | Q.Planning.Available -> "Host planner available"
  | Unavailable Not_configured -> "This host has no recurrence planner configured."
  | Unavailable Not_granted -> "Planning requires a current host grant."
  | Unavailable Expired -> "The planner grant expired."
  | Unavailable Closing -> "The host planner is closing."
  | Unavailable Lifecycle_not_automatic ->
    "This controller disallows automatic execution."
  | Unavailable Controller_not_running ->
    "Start the controller to allow future scheduling."
  | Unavailable Source_unavailable -> "The controller source is unavailable."
  | Unavailable Controller_not_loaded -> "The controller is not loaded on its host."
  | Unavailable Controller_not_selected -> "The planner has not selected this controller."
;;

let issue = function
  | Q.Status.Zone_unavailable -> "The host could not load the schedule’s time zone."
  | Coverage_unavailable -> "Host time zone coverage is unavailable for this rule."
  | Timing_exhausted -> "The host reached the end of the schedule’s timing."
  | Capacity_saturated -> "The pending occurrence limit was reached."
  | Initial_delay_missed -> "The initial fixed-delay occurrence was missed."
  | Delay_nominal_missed -> "A fixed-delay occurrence was missed."
  | Execution_interrupted -> "An occurrence’s execution was interrupted."
  | Delay_successor_exhausted ->
    "The host could not establish a subsequent fixed-delay slot."
;;

let matched id (status : Q.Status.t) = P.Id.Recurrence.equal id status.entry.id

let definition
      model
      access
      ~compact
      ~named
      ~host
      ~selected
      ~can_write
      details
      (entry : Q.Definition.t)
  =
  let can verb =
    can_write && List.mem entry.actions verb ~equal:P.Recurrence_control.Verb.equal
  in
  let tone, state = control entry.control in
  let click label action = btn ~compact label (fun () -> action model access entry.id) in
  let operational_controls =
    match entry.control with
    | Enabled ->
      [ btn ~compact ~enabled:(can Pause) "Pause" (fun () ->
          Model.pause model access entry.id)
      ; btn ~compact ~enabled:false "Edit" ignore
      ]
    | Paused _ ->
      [ btn ~compact ~enabled:(can Enable) "Resume" (fun () ->
          Model.resume model access entry.id)
      ; btn ~compact ~enabled:(can Edit) "Edit" (fun () ->
          Model.edit model access entry.id)
      ]
    | Retired _ -> []
  in
  let name = rule_name entry.schedule in
  let identity = View.row ~style:row_style [ heading name; badge tone state ] in
  if selected
  then
    card
      ([ identity
       ; fact "Target" (target_kind entry.target_kind)
       ; fact "Controller source" entry.source.observer.script_id
       ; fact "Source installation" (Int64.to_string entry.source.installation_epoch)
       ]
       @ timing entry.schedule
       @ [ fact "Time zone" (zone entry.schedule)
         ; fact "Late policy" (late_policy entry.policy)
         ; fact
             "Pending limit"
             (Int.to_string (P.Recurrence_policy.max_pending entry.policy))
         ; fact "Revision" (Int64.to_string entry.definition_revision)
         ; muted
             (if named
              then
                host
                ^ " can continue while OChat is closed. Admission requires its \
                   configured execution grant."
              else
                "Recurring execution follows the lifetime and configuration of the \
                 embedded host.")
         ]
       @ (match details with
          | Model.Observed (status, _) when matched entry.id status ->
            let time =
              Option.map status.alarm_due_at ~f:(fun timestamp ->
                fact "Next host alarm (UTC)" (P.Timestamp.to_string timestamp))
            in
            [ muted (planning status.planning) ]
            @ Option.to_list
                (Option.map status.issue ~f:(fun value -> muted (issue value)))
            @ Option.to_list time
          | _ -> [])
       @ Option.to_list
           (Option.map (pause_reason entry.control) ~f:(fun reason -> muted reason))
       @
       if List.is_empty operational_controls
       then []
       else [ View.row ~style:row_style operational_controls ])
  else
    card
      [ identity
      ; muted (target_kind entry.target_kind)
      ; click "Inspect schedule" Model.inspect
      ]
;;

let rows mounted ~compact ~named =
  let model, access = Desktop_conversation.schedules mounted in
  let host = Desktop_conversation.host_name mounted in
  let current = Model.present model access in
  let can_create =
    current.can_write
    &&
    match current.catalog with
    | Verified view -> view.can_create
    | _ -> false
  in
  let action name fn = btn ~compact ~kind:Quiet name (fun () -> fn model access) in
  let header =
    ( key "schedule-header"
    , View.row
        ~style:row_style
        [ heading "Schedules"
        ; btn ~compact ~enabled:can_create "Create schedule" (fun () ->
            Model.create model access)
        ] )
  in
  let checking = current.checking_original in
  let feedback =
    List.filter_opt
      [ Option.map current.notice ~f:(fun message -> key "schedule-notice", muted message)
      ; Option.some_if
          (current.can_check_original || checking)
          ( key "schedule-original"
          , btn
              ~compact
              ~enabled:(not checking)
              (if checking then "Checking schedule request…" else "Check original request")
              (fun () -> Model.check_original model access) )
      ]
  in
  let catalog =
    match current.catalog with
    | Checking -> [ key "schedule-list-status", muted "Reading schedules…" ]
    | Unavailable error -> [ key "schedule-list-status", muted error ]
    | Verified { value = []; _ } ->
      [ key "schedule-list-status", muted "No schedules on this conversation." ]
    | Verified view ->
      List.map view.value ~f:(fun entry ->
        let selected =
          Option.exists current.selected ~f:(P.Id.Recurrence.equal entry.id)
        in
        ( key ("definition-" ^ P.Id.Recurrence.to_string entry.id)
        , definition
            model
            access
            ~compact
            ~named
            ~host
            ~selected
            ~can_write:current.can_write
            current.details
            entry ))
  in
  let details =
    match current.details with
    | No_definition -> []
    | Reading ->
      [ key "schedule-details-status", muted "Reading host occurrence history…" ]
    | Failed error -> [ key "schedule-details-status", muted error ]
    | Observed (status, history) ->
      Desktop_schedule_occurrence_view.rows
        model
        access
        ~host
        ~compact
        ~zone:(zone status.entry.schedule)
        status
        history
  in
  [ header; key "schedule-refresh", action "Refresh schedules" Model.refresh ]
  @ feedback
  @ catalog
  @ details
;;
