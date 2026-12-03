open! Core
open Gpuio
open Ochat_desktop_ui
module Options = Agent_protocol.Session_configuration_options
module Theme = Desktop_theme
module Effect = Bonsai.Effect

type action = unit -> Workbench.action

type selection =
  | Fixed of string option
  | Available of
      { label : string
      ; selected : Options.Choice.t option
      ; choices : Options.Choice.t list
      ; disabled : bool
      ; choose : Options.Choice.t -> Workbench.action
      }

type feedback =
  | Loading
  | Saving
  | Saved
  | Committed_before_latest
  | Conflict
  | Rejected
  | Unconfirmed
  | Read_unavailable
  | No_supported_change

type t =
  { model : string option
  ; effective : (string * Agent_protocol.Session_configuration.phase) option
  ; selection : selection
  ; proposed : Options.Choice.t option
  ; readiness : Options.readiness
  ; feedback : feedback option
  ; retry : action option
  ; check_receipt : action option
  }

let key = Key.of_string_exn
let px = Length.px_exn
let percent = Length.percent_exn
let style = Style.create_exn
let blue = Color.rgb_exn 0x90c0ff
let row_key = key "model-configuration"
let model_label t = t.model

let effort_label = function
  | Options.Choice.No_reasoning -> "No reasoning"
  | Minimal -> "Minimal reasoning"
  | Low -> "Low reasoning"
  | Medium -> "Medium reasoning"
  | High -> "High reasoning"
  | Extra_high -> "Extra-high reasoning"
;;

let model_with_effort ~model = function
  | None -> model
  | Some effort -> model ^ " · " ^ effort_label effort
;;

let choice_label value =
  model_with_effort ~model:(Options.Choice.model value) (Options.Choice.effort value)
;;

let text ?(tone = Theme.Secondary) ~size value =
  View.text
    ~style:
      (style
         (Theme.text_style ~tone ~size ~weight:500
          @ [ Min_width (px 0.); Text_overflow Ellipsis; White_space No_wrap ]))
    value
;;

let control ~label ~selected ~choices ~disabled ~choose =
  let option_id value =
    let suffix =
      Option.value_map (Options.Choice.effort value) ~default:"model" ~f:effort_label
    in
    Choice.Id.of_string (Options.Choice.model value ^ "/" ^ suffix) |> Or_error.ok_exn
  in
  let current_id = Choice.Id.of_string "current" |> Or_error.ok_exn in
  let entries = List.map choices ~f:(fun value -> option_id value, value) in
  let real_choices =
    List.map entries ~f:(fun (id, value) ->
      Choice.create ~id ~label:(choice_label value) () |> Or_error.ok_exn)
  in
  let choices, selected_id =
    match selected with
    | Some value -> real_choices, option_id value
    | None ->
      let entry =
        Choice.create ~id:current_id ~label ~disabled:true () |> Or_error.ok_exn
      in
      entry :: real_choices, current_id
  in
  let options = Choice.Collection.create choices |> Or_error.ok_exn in
  let config =
    Choice.Config.create
      ~label:"Next request model"
      ~options
      ~selected:(Some selected_id)
      ~disabled
      ()
    |> Or_error.ok_exn
  in
  let control_style =
    style
      [ Width (percent 100.)
      ; Min_width (px 0.)
      ; Min_height (px 32.)
      ; Padding_top (px 5.)
      ; Padding_bottom (px 5.)
      ; Padding_left (px 7.)
      ; Padding_right (px 7.)
      ; Border_width 1.
      ; Border_color Theme.line
      ; Radius 6.
      ; Font_size 13.
      ; Background (Background.solid Theme.canvas)
      ; Foreground (Theme.color Primary)
      ]
    |> fun s -> Style.with_state_exn s Focused [ Border_color Theme.focus ]
  in
  View.select
    ~key:(key "configuration-next-request")
    ~style:control_style
    ~config
    ~on_select:(fun id ->
      match List.Assoc.find entries id ~equal:Choice.Id.equal with
      | Some value -> choose value
      | None -> Effect.Ignore)
    ()
;;

let detail label value =
  let metadata = Accessibility.create ~role:Group ~label () |> Or_error.ok_exn in
  View.with_accessibility
    (View.row
       ~style:(style [ Gap (px 8.); Justify_content Space_between; Align_items Center ])
       [ Theme.text ~size:12. ~tone:Muted label; text ~size:12. value ])
    metadata
  |> Or_error.ok_exn
;;

let feedback = function
  | Loading -> "Reading host configuration…", Theme.Muted
  | Saving -> "Saving for the next request…", Theme.Muted
  | Saved -> "Saved for the next request.", Theme.Success
  | Committed_before_latest ->
    "Original change saved. Showing newer host settings.", Theme.Secondary
  | Conflict -> "Host settings changed. Review and retry your selection.", Theme.Attention
  | Rejected -> "The host did not accept this selection.", Theme.Attention
  | Unconfirmed ->
    "Save unconfirmed. Check the original request receipt.", Theme.Attention
  | Read_unavailable -> "Model configuration is unavailable from this host.", Theme.Muted
  | No_supported_change ->
    "No other settings are available for this session.", Theme.Muted
;;

let card ~resources t =
  let effective =
    match t.effective with
    | None -> detail "Effective" "Unavailable"
    | Some (model, Preparing) -> detail "Preparing" model
    | Some (model, (Effective | Retained)) -> detail "Effective" model
  in
  let readiness =
    match t.readiness with
    | Options.Action_required ->
      [ Theme.text ~size:12. ~tone:Attention "Host provider · Sign-in required" ]
    | Unavailable ->
      [ Theme.text ~size:12. ~tone:Attention "Host provider · Unavailable" ]
    | Configured | Unknown -> []
  in
  let selection =
    match t.selection with
    | Fixed value -> [ detail "Next request" (Option.value value ~default:"Unavailable") ]
    | Available { label; selected; choices; disabled; choose } ->
      [ Theme.text ~size:12. ~tone:Muted "Next request"
      ; control ~label ~selected ~choices ~disabled ~choose
      ]
  in
  let proposal =
    Option.to_list
      (Option.map t.proposed ~f:(fun value ->
         detail "Your selection" (choice_label value)))
  in
  let status =
    Option.to_list
      (Option.map t.feedback ~f:(fun state ->
         let label, tone = feedback state in
         Theme.text ~size:12. ~tone label))
  in
  let action label =
    Option.map ~f:(fun on_press -> Theme.button ~label ~on_press ~compact:true ())
  in
  let actions =
    List.filter_opt
      [ action "Retry selection" t.retry; action "Check save receipt" t.check_receipt ]
  in
  View.column
    ~style:
      (style [ Gap (px 7.); Min_width (px 0.); Margin_top (px 6.); Padding_top (px 8.) ])
    ([ View.row
         ~style:(style [ Gap (px 7.); Align_items Center ])
         [ Resources.icon resources Cpu ~size:15. ~color:blue ()
         ; Theme.text ~size:13.5 ~weight:660 "Model configuration"
         ]
     ; effective
     ]
     @ readiness
     @ selection
     @ proposal
     @ status
     @ actions)
;;

let shortcut ~resources ~key ~model ~focus ~open_details =
  let label = Option.value model ~default:"Model configuration" in
  let button =
    View.button_with_content
      ~key
      ~style:(Theme.button_style ~kind:Quiet ~compact:true)
      ~accessible_name:"Open model configuration"
      ~on_click:open_details
      (View.row
         ~style:(style [ Align_items Center; Gap (px 5.); Max_width (px 160.) ])
         [ Resources.icon resources Cpu ~size:13. ~color:(Theme.color Muted) ()
         ; text ~tone:Secondary ~size:11.5 label
         ])
    |> Or_error.ok_exn
  in
  if focus
  then View.focus_scope ~config:(Focus_scope.create ~auto_focus:true ()) [ button ]
  else button
;;
