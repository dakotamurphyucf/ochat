open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Date_picker = Gpuio_eio.Date_picker
module Editor = Desktop_schedule_editor
module Form = Desktop_schedule_form
module Model = Desktop_schedules
module Review = Model.Review
module Field = Form.Field
module Validation = Form.Validation
module P = Agent_protocol
module Calendar = Form.Rules.Calendar
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn
let label = Theme.text ~size:13. ~weight:600 ~tone:Secondary
let gap n = style [ Gap (px n); Min_width (px 0.) ]

let warning message =
  View.column
    ~style:
      (style
         [ Min_width (px 0.)
         ; Padding (px 8.)
         ; Background (Background.solid (Color.rgb_exn 0x3a2f31))
         ; Border_left_width 2.
         ; Border_color (Color.rgb_exn 0xe7aa77)
         ])
    [ View.text
        ~style:
          (style
             [ Font_size 12.
             ; Font_weight 500
             ; Foreground (Color.rgb_exn 0xffdcbd)
             ; Line_height (Length.percent_exn 148.)
             ; Min_width (px 0.)
             ; White_space Normal
             ])
        message
    ]
;;

let feedback issues ~for_scope =
  List.filter_map issues ~f:(fun (issue : Validation.error) ->
    if for_scope issue.scope then Some (warning issue.message) else None)
;;

let input model access review editors ~compact ~issues field =
  let name = Editor.label field in
  Option.map (Map.find editors field) ~f:(fun editor ->
    let input_style = New_session.input_style ~compact in
    let input_style =
      if Field.equal field Message
      then Style.merge [ input_style; style [ Min_height (px 91.) ] ]
      else input_style
    in
    let view =
      Editor.view
        editor
        ~style:input_style
        ~initial_text:(Form.text (Review.draft review) field)
        ~on_draft:(fun text ->
          Effect.of_thunk (fun () ->
            Model.update model access review (fun draft ->
              Form.edit_text draft field text)))
    in
    View.column
      ~key:(key ("schedule-field-" ^ name))
      ~style:(gap 5.)
      ([ label name; view ]
       @ feedback issues ~for_scope:(function
         | Field input -> Field.equal input field
         | Target | Calendar | Policy -> false)))
;;

let choice model access review ~compact name ~choices ~selected ~equal ~choose =
  let choice_id value = Choice.Id.of_string value |> Or_error.ok_exn in
  let choices =
    List.map choices ~f:(fun (id, caption, value) -> choice_id id, caption, value)
  in
  let options =
    List.map choices ~f:(fun (id, label, _) ->
      Choice.create ~id ~label () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let selected =
    Option.bind selected ~f:(fun selected ->
      List.find_map choices ~f:(fun (id, _, value) ->
        Option.some_if (equal selected value) id))
  in
  let config =
    Choice.Config.create ~label:name ~options ~selected ~disabled:(Review.busy review) ()
    |> Or_error.ok_exn
  in
  View.column
    ~key:(key ("schedule-choice-field-" ^ name))
    ~style:(gap 5.)
    [ label name
    ; View.select
        ~key:(key ("schedule-choice-" ^ name))
        ~style:(New_session.input_style ~compact)
        ~config
        ~on_select:(fun id ->
          Effect.of_thunk (fun () ->
            Option.iter
              (List.find_map choices ~f:(fun (choice, _, value) ->
                 Option.some_if (Choice.Id.equal choice id) value))
              ~f:(fun value ->
                Model.update model access review (fun draft -> choose draft value))))
        ()
    ]
;;

let day_checks model access review ~compact name ~count choices ~selected ~toggle =
  let min_height = if compact then 44. else 30. in
  let check (caption, full_name, day) =
    View.checkbox
      ~key:(key ("schedule-day-" ^ full_name))
      ~style:
        (style
           (Theme.text_style ~size:12. ~weight:500 ~tone:Secondary
            @ [ Min_width (px (if compact then 48. else 44.))
              ; Min_height (px min_height)
              ; Radius 6.
              ]))
      ~accessible_name:full_name
      ~disabled:(Review.busy review)
      ~state:(if Set.mem selected day then Checked else Unchecked)
      ~on_toggle:(fun () ->
        Effect.of_thunk (fun () ->
          Model.update model access review (fun draft -> toggle draft day)))
      caption
  in
  View.column
    ~key:(key ("schedule-days-" ^ name))
    ~style:(gap 4.)
    (label name
     :: List.map (List.chunks_of choices ~length:count) ~f:(fun days ->
       View.row ~style:(style [ Gap (px 8.); Wrap Wrap ]) (List.map days ~f:check)))
;;

let catch_up_choices =
  List.init Form.catch_up_limit ~f:(fun index ->
    let number = index + 1 in
    let caption = Int.to_string number in
    caption, caption, number)
;;

let last_date_view model access review picker ~compact =
  let value = Form.end_date (Review.draft review) in
  let overlay = Overlay.Config.create ~label:"Choose last date" ~width:328. () in
  let trigger_label =
    Option.value_map value ~default:"Choose last date" ~f:(fun date ->
      "Last date " ^ Date.to_string date)
  in
  View.column
    ~key:(key "schedule-last-date")
    ~style:(gap 5.)
    [ label "Last date (optional)"
    ; View.row
        ~style:(style [ Gap (px 8.); Wrap Wrap ])
        ((Date_picker.view
            ~style:(style [ Background (Background.solid Theme.raised) ])
            ~trigger_style:(Theme.button_style ~kind:Default ~compact)
            ~overlay:(Or_error.ok_exn overlay)
            ~label:trigger_label
            ~apply_label:"Apply last date"
            ~cancel_label:"Cancel date selection"
            picker
          |> fun view -> View.with_key view (key "schedule-last-date-picker"))
         :: Option.to_list
              (Option.map value ~f:(fun _ ->
                 Theme.button
                   ~kind:Quiet
                   ~compact
                   ~enabled:(not (Review.busy review))
                   ~label:"Clear last date"
                   ~on_press:(fun () ->
                     Effect.of_thunk (fun () ->
                       Model.update model access review (fun draft ->
                         Form.choose_end_date draft None)))
                   ())))
    ]
;;

let last_date_picker window item ~changes graph =
  let open Cont.Let_syntax in
  let today = Date.today ~zone:Time_float.Zone.utc in
  let months =
    let%arr _, _, _, review = item
    and _revision = changes in
    let draft = Review.draft review in
    match Form.rule draft with
    | Fixed_rate | Fixed_delay -> Date.Map.empty
    | Daily | Weekdays | Month_days ->
      let first_date =
        Option.try_with (fun () -> Date.of_string (Form.text draft Start_date))
      in
      let date =
        Option.first_some (Form.end_date draft) first_date
        |> Option.filter ~f:Gpuio.Calendar.is_supported_date
        |> Option.value ~default:today
      in
      let month = Gpuio.Calendar.Month.of_date date |> Or_error.ok_exn in
      Date.Map.singleton (Gpuio.Calendar.Month.first_day month) ()
  in
  Cont.assoc
    (module Date)
    months
    ~f:(fun first_day _ graph ->
      let initial_month = Gpuio.Calendar.Month.of_date first_day |> Or_error.ok_exn in
      let config =
        let%arr _, _, _, review = item
        and _revision = changes in
        Gpuio.Calendar.Config.create
          ~label:"Last date calendar"
          ~disabled:(Review.busy review)
          ~auto_focus:true
          ()
        |> Or_error.ok_exn
      in
      let value =
        let%arr _, _, _, review = item
        and _revision = changes in
        Option.value_map
          (Form.end_date (Review.draft review))
          ~default:Gpuio.Calendar.Selection.empty
          ~f:(fun date -> Gpuio.Calendar.Selection.single date |> Or_error.ok_exn)
      in
      let on_change =
        let%arr _, model, access, review = item in
        fun selection ->
          Effect.of_thunk (fun () ->
            match (selection : Gpuio.Calendar.Selection.t) with
            | Empty ->
              Model.update model access review (fun draft ->
                Form.choose_end_date draft None)
            | Single date ->
              Model.update model access review (fun draft ->
                Form.choose_end_date draft (Some date))
            | Range_start _ | Range _ -> ())
      in
      Date_picker.create window ~config ~value ~initial_month ~on_change graph)
    graph
;;

let summary text =
  View.column
    ~style:
      (style
         [ Min_width (px 0.)
         ; Padding (px 8.)
         ; Radius 6.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (Background.solid Theme.canvas)
         ])
    [ View.text
        ~style:
          (style
             (Theme.mono_style ~size:11. ~weight:500 ~tone:Secondary
              @ [ User_select true; Min_width (px 0.); White_space Normal ]))
        text
    ]
;;

let source_summary mounted review =
  match Review.source review with
  | None -> "Current controller source unavailable"
  | Some source ->
    sprintf
      "%s · %s · installation %Ld"
      (Desktop_conversation.host_name mounted)
      source.observer.script_id
      source.installation_epoch
;;

let target_name mounted =
  let module Controller = Desktop_conversation.Controller in
  Option.bind (Desktop_conversation.state mounted) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { projection; _ } ->
      let snapshot = Agent_client.Projection.snapshot projection in
      (P.Public.Snapshot.fields snapshot).session.spec.display_name
    | _ -> None)
  |> Option.value ~default:"Selected conversation"
;;

let collect editors draft =
  let open Effect.Let_syntax in
  let unavailable () =
    Effect.return (Error "A schedule field is not ready yet. Try saving again.")
  in
  let rec read draft = function
    | [] -> Effect.return (Ok draft)
    | field :: remaining ->
      (match Map.find editors field with
       | None -> unavailable ()
       | Some editor ->
         let%bind snapshot = Editor.read_draft editor in
         (match snapshot with
          | Ok text -> read (Form.edit_text draft field text) remaining
          | Error Unavailable -> unavailable ()
          | Error Composing ->
            Effect.return (Error "Finish composing text before saving the schedule.")))
  in
  read draft (Form.fields draft)
;;

let render mounted model access review editors last_date ~layout ~resources =
  let compact = Workbench.Layout.compact layout in
  let draft = Review.draft review in
  let availability = Model.save_availability model access review in
  let dismiss () = Effect.of_thunk (fun () -> Model.dismiss model access review) in
  let input field =
    input model access review editors ~compact ~issues:availability.issues field
  in
  let choice name = choice model access review ~compact name in
  let rule = Form.rule draft in
  let target = Form.target draft in
  let show_calendar =
    match rule with
    | Fixed_rate | Fixed_delay -> false
    | Daily | Weekdays | Month_days -> true
  in
  let target_fields =
    match target with
    | None | Some Controller -> []
    | Some Authored_worker ->
      Option.to_list (input Worker)
      @ [ choice
            "Mode"
            ~choices:
              [ "single-turn", "Single turn", P.Run.Mode.Single_turn
              ; "workflow", "Workflow", Workflow
              ]
            ~selected:(Some (Form.mode draft))
            ~equal:P.Run.Mode.equal
            ~choose:Form.choose_mode
        ; Theme.text
            ~size:12.
            ~tone:Muted
            "The host captures the declared worker when you save."
        ]
  in
  let window_width = Workbench.Layout.width layout in
  let paired_fields name children =
    let key = key name in
    if Float.(window_width <= 440.)
    then View.column ~key ~style:(gap 14.) children
    else
      View.row
        ~key
        ~style:(gap 9.)
        (List.map children ~f:(fun child ->
           View.column
             ~style:(style [ Grow 1.; Basis (px 0.); Min_width (px 0.) ])
             [ child ]))
  in
  let date_and_time =
    match input Start_date, input Time with
    | Some date, Some time -> [ paired_fields "schedule-date-time" [ date; time ] ]
    | _ -> []
  in
  let calendar_timing =
    date_and_time
    @ Option.to_list
        (Option.map last_date ~f:(last_date_view model access review ~compact))
    @ Option.to_list (input Zone)
  in
  let timing =
    match rule with
    | Fixed_rate | Fixed_delay ->
      Option.to_list (input Period) @ Option.to_list (input First_due)
    | Daily -> calendar_timing
    | Weekdays ->
      let choices =
        List.map (Day_of_week.weekdays @ Day_of_week.weekends) ~f:(fun day ->
          let name = Day_of_week.to_string_long day in
          String.prefix name 3, name, day)
      in
      day_checks
        model
        access
        review
        ~compact
        "Weekdays"
        ~count:(if compact then 4 else 7)
        choices
        ~selected:(Form.weekdays draft)
        ~toggle:Form.toggle_weekday
      :: calendar_timing
    | Month_days ->
      let choices =
        List.init 31 ~f:(fun index ->
          let day = index + 1 in
          Int.to_string day, sprintf "Day %d" day, day)
      in
      day_checks
        model
        access
        review
        ~compact
        "Days of the month"
        ~count:(if compact then 5 else 7)
        choices
        ~selected:(Form.month_days draft)
        ~toggle:Form.toggle_month_day
      :: calendar_timing
  in
  let daylight_saving =
    if show_calendar
    then
      [ paired_fields
          "schedule-daylight-saving"
          [ choice
              "DST gap"
              ~choices:[ "skip", "Skip", Calendar.Skip; "end", "End of gap", At_gap_end ]
              ~selected:(Some (Form.gap draft))
              ~equal:Calendar.equal_gap
              ~choose:Form.choose_gap
          ; choice
              "DST repeat"
              ~choices:
                [ "earlier", "Earlier", Calendar.Earlier
                ; "later", "Later", Later
                ; "both", "Both", Both
                ]
              ~selected:(Some (Form.repeated_time draft))
              ~equal:Calendar.equal_repeat
              ~choose:Form.choose_repeated_time
          ]
      ]
    else []
  in
  let title, identity =
    match Review.replacement review, Review.definition_revision review with
    | Some id, Some revision ->
      ( "Edit paused schedule"
      , Some
          (summary
             (sprintf
                "%s · revision %Ld · Paused"
                (P.Id.Recurrence.to_string id)
                revision)) )
    | _ -> "Create schedule", None
  in
  let replacement =
    Option.map identity ~f:(fun _ ->
      Theme.text
        ~size:12.
        ~tone:Secondary
        "Choose the replacement target and supply its input. The original target details \
         are private.")
  in
  let content =
    Option.to_list replacement
    @ [ choice
          "Run target"
          ~choices:
            [ ( "controller"
              , "Existing session · " ^ target_name mounted
              , Form.Target.Controller )
            ; "worker", "Fresh run · authored worker", Authored_worker
            ]
          ~selected:target
          ~equal:Form.Target.equal
          ~choose:Form.choose_target
      ; summary (source_summary mounted review)
      ]
    @ target_fields
    @ [ choice
          "Rule"
          ~choices:
            [ "fixed-rate", "Fixed rate", Form.Rule.Fixed_rate
            ; "fixed-delay", "Fixed delay", Fixed_delay
            ; "daily", "Daily calendar", Daily
            ; "weekday", "Weekday calendar", Weekdays
            ; "month", "Day of month calendar", Month_days
            ]
          ~selected:(Some rule)
          ~equal:Form.Rule.equal
          ~choose:Form.choose_rule
      ]
    @ daylight_saving
    @ timing
    @ feedback availability.issues ~for_scope:(function
      | Calendar -> true
      | Target | Field _ | Policy -> false)
    @ [ choice
          "Missed occurrences"
          ~choices:
            [ "coalesce", "Coalesce missed", Form.Late.Coalesce
            ; "skip", "Skip missed", Skip
            ; "catch-up", "Catch up", Catch_up
            ]
          ~selected:(Some (Form.late draft))
          ~equal:Form.Late.equal
          ~choose:Form.choose_late
      ]
    @ (if Form.Late.equal (Form.late draft) Catch_up
       then
         [ choice
             "Maximum catch-up slots"
             ~choices:catch_up_choices
             ~selected:(Some (Form.catch_up draft))
             ~equal:Int.equal
             ~choose:Form.choose_catch_up
         ]
       else [])
    @ List.filter_map [ Field.Message; Grace ] ~f:input
    @ feedback availability.issues ~for_scope:(function
      | Policy -> true
      | Target | Field _ | Calendar -> false)
    @ Option.to_list
        (Option.map (Review.error review) ~f:(fun issue ->
           View.column
             ~style:(gap 5.)
             ([ warning issue ]
              @
              if Review.needs_refresh review
              then
                [ Theme.button
                    ~kind:Quiet
                    ~compact
                    ~label:"Refresh schedule basis"
                    ~enabled:(not (Review.busy review))
                    ~on_press:(fun () ->
                      Effect.of_thunk (fun () -> Model.refresh_review model access review))
                    ()
                ]
              else [])))
  in
  let confirm () =
    let open Effect.Let_syntax in
    let%bind latest = collect editors draft in
    Effect.of_thunk (fun () ->
      match latest with
      | Ok latest -> Model.save model access review latest
      | Error error -> Model.form_error model access review error)
  in
  Confirmation_sheet.create_with_content
    ~key:(key ("schedule-review-" ^ Review.Id.to_string (Review.id review)))
    ~title
    ~standard:true
    ~subtitle:
      "The host stores this definition paused. Enable it when you are ready to admit \
       future runs."
    ?identity
    ~close:(resources, "Close schedule editor")
    ~width:(Float.clamp_exn (window_width -. 28.) ~min:1. ~max:510.)
    ~body_max_height:(if compact then 431. else 522.)
    ~content:(View.column ~style:(gap 9.) content)
    ~cancel:dismiss
    ~confirm_label:(if Review.busy review then "Saving…" else "Save paused")
    ~confirm
    ~confirm_enabled:availability.enabled
    ~destructive:false
    ~compact
    ()
;;

let component state ~window ~changes graph =
  let open Cont.Let_syntax in
  let reviews =
    let%arr _revision = changes in
    Option.bind (Desktop_state.mounted state) ~f:(fun mounted ->
      let model, access = Desktop_conversation.schedules mounted in
      Option.map (Model.review model access) ~f:(fun review ->
        Review.id review, (mounted, model, access, review)))
    |> Option.value_map
         ~default:(Map.empty (module Review.Id))
         ~f:(fun (id, item) -> Map.singleton (module Review.Id) id item)
  in
  let sheets =
    Cont.assoc
      (module Review.Id)
      reviews
      ~f:(fun _ item graph ->
        let fields =
          let%arr _, _, _, review = item
          and _revision = changes in
          List.map (Form.fields (Review.draft review)) ~f:(fun field -> field, ())
          |> Map.of_alist_exn (module Field)
        in
        let editors =
          Cont.assoc
            (module Field)
            fields
            ~f:(fun field _ graph ->
              let read_only =
                let%arr _, _, _, review = item
                and _revision = changes in
                Review.busy review
              in
              Editor.create window field ~read_only graph)
            graph
        in
        let last_date = last_date_picker window item ~changes graph in
        let%arr mounted, model, access, review = item
        and editors = editors
        and last_date = last_date
        and _revision = changes in
        let last_date = Map.min_elt last_date |> Option.map ~f:snd in
        render mounted model access review editors last_date)
      graph
  in
  let%arr sheets = sheets in
  fun ~layout ~resources ->
    Map.min_elt sheets |> Option.map ~f:(fun (_, sheet) -> sheet ~layout ~resources)
;;
