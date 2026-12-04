open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Date_picker = Gpuio_eio.Date_picker
module Form = Desktop_schedule_form
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn
let label = Theme.text ~size:13. ~weight:600 ~tone:Secondary
let gap n = style [ Gap (px n); Min_width (px 0.) ]

let day_checks ~disabled ~compact name ~count choices ~selected ~toggle ~update =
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
      ~disabled
      ~state:(if Set.mem selected day then Checked else Unchecked)
      ~on_toggle:(fun () -> update (fun draft -> toggle draft day))
      caption
  in
  View.column
    ~key:(key ("schedule-days-" ^ name))
    ~style:(gap 4.)
    (label name
     :: List.map (List.chunks_of choices ~length:count) ~f:(fun days ->
       View.row ~style:(style [ Gap (px 8.); Wrap Wrap ]) (List.map days ~f:check)))
  |> fun view ->
  let accessibility =
    Accessibility.create ~role:Group ~label:name () |> Or_error.ok_exn
  in
  View.with_accessibility view accessibility |> Or_error.ok_exn
;;

let days draft ~disabled ~compact ~update =
  let checklist name ~count choices ~selected ~toggle =
    day_checks ~disabled ~compact name ~count choices ~selected ~toggle ~update
  in
  match Form.rule draft with
  | Weekdays ->
    let choices =
      List.map (Day_of_week.weekdays @ Day_of_week.weekends) ~f:(fun day ->
        let name = Day_of_week.to_string_long day in
        String.prefix name 3, name, day)
    in
    Some
      (checklist
         "Weekdays"
         ~count:(if compact then 4 else 7)
         choices
         ~selected:(Form.weekdays draft)
         ~toggle:Form.toggle_weekday)
  | Month_days ->
    let choices =
      List.init 31 ~f:(fun index ->
        let day = index + 1 in
        Int.to_string day, sprintf "Day %d" day, day)
    in
    Some
      (checklist
         "Days of the month"
         ~count:(if compact then 5 else 7)
         choices
         ~selected:(Form.month_days draft)
         ~toggle:Form.toggle_month_day)
  | Fixed_rate | Fixed_delay | Daily -> None
;;

let last_date_view picker value ~disabled ~update ~compact =
  let overlay = Overlay.Config.create ~label:"Choose last date" ~width:328. () in
  let trigger_label =
    Option.value_map value ~default:"Choose last date" ~f:(fun date ->
      "Last date " ^ Date.to_string date)
  in
  let trigger =
    (* The popover's relative anchor does not supply an intrinsic flex width. *)
    let full_width = Length.percent_exn 100. in
    View.column
      ~style:(style [ Width (px 184.); Max_width full_width; Shrink 0. ])
      [ Date_picker.view
          ~style:(style [ Background (Background.solid Theme.raised) ])
          ~trigger_style:
            (Style.merge
               [ Theme.button_style ~kind:Default ~compact
               ; style [ Width full_width; White_space No_wrap ]
               ])
          ~overlay:(Or_error.ok_exn overlay)
          ~label:trigger_label
          ~apply_label:"Apply last date"
          ~cancel_label:"Cancel date"
          picker
      ]
  in
  let clear =
    Option.map value ~f:(fun _ ->
      Theme.button
        ~kind:Quiet
        ~compact
        ~enabled:(not disabled)
        ~label:"Clear last date"
        ~on_press:(fun () -> update (fun draft -> Form.choose_end_date draft None))
        ())
  in
  let actions = trigger :: Option.to_list clear in
  let controls =
    if compact
    then View.column ~style:(style [ Gap (px 4.); Align_items Start ]) actions
    else View.row ~style:(style [ Gap (px 8.); Align_items Center ]) actions
  in
  View.column
    ~key:(key "schedule-last-date")
    ~style:(gap 5.)
    [ label "Last date (optional)"; controls ]
;;

let last_date window ~draft ~disabled ~update graph =
  let open Cont.Let_syntax in
  let today = Date.today ~zone:Time_float.Zone.utc in
  let initial_month = Gpuio.Calendar.Month.of_date today |> Or_error.ok_exn in
  let config =
    let%arr disabled = disabled in
    Gpuio.Calendar.Config.create ~label:"Last date calendar" ~disabled ~auto_focus:true ()
    |> Or_error.ok_exn
  in
  let value =
    let%arr draft = draft in
    Option.value_map
      (Form.end_date draft)
      ~default:Gpuio.Calendar.Selection.empty
      ~f:(fun date -> Gpuio.Calendar.Selection.single date |> Or_error.ok_exn)
  in
  let on_change =
    let%arr update = update in
    function
    | Gpuio.Calendar.Selection.Empty ->
      update (fun draft -> Form.choose_end_date draft None)
    | Single date -> update (fun draft -> Form.choose_end_date draft (Some date))
    | Range_start _ | Range _ -> Effect.Ignore
  in
  let picker = Date_picker.create window ~config ~value ~initial_month ~on_change graph in
  let ready =
    let%arr picker = picker in
    Option.is_some (Date_picker.draft picker)
  in
  let show_initial_month =
    let%arr picker = picker
    and draft = draft in
    function
    | false -> Effect.Ignore
    | true ->
      let date =
        Option.first_some
          (Form.end_date draft)
          (Option.try_with (fun () ->
             Date.of_string (String.strip (Form.text draft Start_date))))
      in
      (match
         Option.bind date ~f:(fun date -> Gpuio.Calendar.Month.of_date date |> Result.ok)
       with
       | Some month ->
         Date_picker.command picker (Show_month month) |> Effect.map ~f:ignore
       | None -> Effect.Ignore)
  in
  (* The first observation of each opening carries the native lease and
     revision. Navigation after that opening does not reset the cursor. *)
  Cont.Edge.on_change ready ~equal:Bool.equal ~callback:show_initial_month graph;
  let%arr picker = picker
  and draft = draft
  and disabled = disabled
  and update = update in
  last_date_view picker (Form.end_date draft) ~disabled ~update
;;
