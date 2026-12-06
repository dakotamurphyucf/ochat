open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Calendar_controls = Desktop_schedule_calendar_controls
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
            match text with
            | None -> Model.mark_composing model access review
            | Some text ->
              Model.update model access review (fun draft ->
                Form.edit_text draft field text)))
    in
    View.column
      ~key:(key ("schedule-field-" ^ name))
      ~style:(gap 5.)
      ([ label name; view ]
       @ feedback issues ~for_scope:(function
         | Field input -> Field.equal input field
         | Target | Calendar -> false)))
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

let catch_up_choices =
  List.init Form.catch_up_limit ~f:(fun index ->
    let number = index + 1 in
    let caption = Int.to_string number in
    caption, caption, number)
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
  let timing =
    match rule with
    | Fixed_rate | Fixed_delay ->
      Option.to_list (input Period) @ Option.to_list (input First_due)
    | Daily | Weekdays | Month_days ->
      let days =
        Calendar_controls.days
          draft
          ~disabled:(Review.busy review)
          ~compact
          ~update:(fun f ->
            Effect.of_thunk (fun () -> Model.update model access review f))
      in
      Option.to_list days
      @ date_and_time
      @ [ last_date ~compact ]
      @ Option.to_list (input Zone)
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
      | Target | Field _ -> false)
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
                    ~enabled:(Review.can_refresh review)
                    ~on_press:(fun () ->
                      Effect.of_thunk (fun () -> Model.refresh_review model access review))
                    ()
                ]
              else [])))
  in
  let confirm () =
    let open Effect.Let_syntax in
    let%bind collection =
      Effect.of_thunk (fun () -> Model.begin_save model access review ~expected:draft)
    in
    match collection with
    | None -> Effect.Ignore
    | Some collection ->
      let%bind latest = collect editors draft in
      Effect.of_thunk (fun () -> Model.save model access review collection latest)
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
        let draft =
          let%arr _, _, _, review = item
          and _revision = changes in
          Review.draft review
        in
        let disabled =
          let%arr _, _, _, review = item
          and _revision = changes in
          Review.busy review
        in
        let update =
          let%arr _, model, access, review = item in
          fun f -> Effect.of_thunk (fun () -> Model.update model access review f)
        in
        let last_date =
          Calendar_controls.last_date window ~draft ~disabled ~update graph
        in
        let%arr mounted, model, access, review = item
        and editors = editors
        and last_date = last_date
        and _revision = changes in
        render mounted model access review editors last_date)
      graph
  in
  let%arr sheets = sheets in
  fun ~layout ~resources ->
    Map.min_elt sheets |> Option.map ~f:(fun (_, sheet) -> sheet ~layout ~resources)
;;
