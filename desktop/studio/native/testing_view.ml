open! Core
open Gpuio
open Dock_style
open Studio_testing
module Model = Testing_model
module Service = Testing_service
module Protocol = Agent_protocol
module Receipt = Protocol.Developer_receipt
module Theme = Ochat_desktop_ui.Desktop_theme
module Confirmation_sheet = Ochat_desktop_ui.Confirmation_sheet
module Resources = Ochat_desktop_ui.Resources

module Receipt_action = struct
  type t =
    | Receipt
    | Trace
    | Unavailable
end

let mode_name = function
  | Model.Mode.Check -> "Check"
  | Fixture -> "Fixture"
  | Live -> "Live"
;;

let kind_mode = function
  | Service.Developer.Kind.Check -> Model.Mode.Check
  | Fixture_run -> Fixture
  | Live_run -> Live
;;

let mode_id mode = Choice.Id.of_string (mode_name mode) |> Or_error.ok_exn
let modes = [ Model.Mode.Check; Fixture; Live ]
let attention = Color.rgb_exn 0xecc488

let basis_text (capture : Run_capture.Summary.t) =
  let digest = Chatml_source.Digest.to_hex capture.basis in
  String.prefix digest 12
;;

let source_text (capture : Run_capture.Summary.t) =
  match capture.source with
  | Saved -> "Saved " ^ basis_text capture
  | Published _ -> "Published " ^ basis_text capture ^ " · verified"
;;

let capture_host host_name (capture : Run_capture.Summary.t) =
  match host_name capture.host with
  | Some name -> name
  | None -> Protocol.Id.Server.to_string capture.host
;;

let description t mode =
  match Model.admission t with
  | Unavailable reason -> reason
  | Capture _ when not (Service.Snapshot.online (Model.snapshot t)) ->
    "Host offline. Reconnect to resume Testing."
  | Capture _ when not (Model.mode_allowed t mode) ->
    (match mode with
     | Live -> "Live is unavailable. This host has not granted Live execution."
     | Check | Fixture -> "This host has not granted the selected Testing mode.")
  | Capture _ ->
    (match mode, Model.Admission.plan (Model.admission t) mode with
     | Check, _ -> "Compile this capture without running its initializers."
     | Fixture, Some _ ->
       "Run this capture with deterministic input and fixture capabilities."
     | Fixture, None -> "Select configured deterministic fixture input for this capture."
     | Live, Some _ ->
       "Review the captured source and host before running with Live capabilities."
     | Live, None -> "Select an authorized prompt and workspace for this Live capture.")
;;

let evidence_pill label =
  View.row
    ~style:
      (style
         [ Padding (px 2.)
         ; Padding_left (px 6.)
         ; Padding_right (px 6.)
         ; Radius 5.
         ; fill (Color.rgb_exn 0x242834)
         ; Border_width 1.
         ; Border_color (Color.rgb_exn 0x3b4150)
         ])
    [ Theme.mono ~size:11. label ]
;;

let evidence t ~host_name =
  let properties : Style.Property.t list =
    [ Min_height (px 43.)
    ; Padding_top (px 4.)
    ; Padding_bottom (px 4.)
    ; Justify_content Space_between
    ]
  in
  let children =
    match Model.admission t with
    | Unavailable _ -> [ Theme.text ~size:12. ~weight:620 "Runnable capture unavailable" ]
    | Capture { capture; draft_edits_excluded; _ } ->
      let capture = Run_capture.summary capture in
      let identity =
        wrapped_row
          [ Theme.text ~size:12. ~weight:620 (source_text capture)
          ; Theme.text ~size:12. ~tone:Muted (capture_host host_name capture)
          ; evidence_pill capture.environment
          ]
      in
      if draft_edits_excluded
      then [ identity; Theme.text ~size:12. ~tone:Muted "Draft edits excluded" ]
      else [ identity ]
  in
  wrapped_row ~key:(key "testing-evidence") ~properties children
;;

let mode_chooser t ~on_action =
  let selected = Model.mode t in
  let options =
    List.map modes ~f:(fun mode ->
      Choice.create ~id:(mode_id mode) ~label:(mode_name mode) () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let config =
    Choice.Config.create
      ~label:"Execution mode"
      ~options
      ~selected:(Some (mode_id selected))
      ()
    |> Or_error.ok_exn
  in
  let label mode =
    let active = Model.Mode.equal selected mode in
    let ink = if active then Color.rgb_exn 0xdeebff else Theme.color Muted in
    let label_style =
      style
        (Theme.text_style ~size:12. ~weight:570 ~tone:Muted
         @ [ Foreground ink
           ; Border_width 1.
           ; Border_color (if active then Color.rgb_exn 0x465779 else opacity line 0.)
           ; fill (if active then Color.rgb_exn 0x26334d else opacity body 0.)
           ; Radius 5.
           ; Line_height (Length.percent_exn 100.)
           ; Padding_top (px 1.)
           ; Padding_bottom (px 1.)
           ; Padding_left (px 7.)
           ; Padding_right (px 7.)
           ])
    in
    mode_id mode, View.text ~style:label_style (mode_name mode)
  in
  let indicator_style =
    Style.with_state_exn
      (style [ Border_width 1.; Border_color (Theme.color Muted); fill body ])
      Checked
      [ Border_color testing; fill body ]
  in
  let mark_style = style [ Foreground testing ] in
  let appearance =
    Control_appearance.create ~size:9. ~gap:2. ~indicator_style ~mark_style ()
    |> Or_error.ok_exn
  in
  View.radio_group_with_labels
    ~key:(key "testing-mode")
    ~style:
      (style
         [ Direction Row
         ; Align_items Center
         ; Gap (px 2.)
         ; Padding (px 2.)
         ; Radius 7.
         ; Border_width 1.
         ; Border_color line
         ; fill (Color.rgb_exn 0x12141c)
         ])
    ~appearance
    ~config
    ~labels:(List.map modes ~f:label)
    ~on_select:(fun id ->
      let mode =
        List.find modes ~f:(fun mode -> Choice.Id.equal (mode_id mode) id)
        |> Option.value ~default:selected
      in
      on_action (Model.Select_mode mode))
    ()
  |> Or_error.ok_exn
;;

let render_run t ~compact ~on_action =
  let label =
    match Model.mode t with
    | Check -> "Run check"
    | Fixture -> "Run fixture"
    | Live -> "Review Live run"
  in
  let base =
    Style.merge
      [ Theme.button_style ~kind:Default ~compact
      ; style
          [ Height (px (if compact then 36. else 32.))
          ; Min_height (px (if compact then 36. else 32.))
          ; Font_size 12.
          ; Font_weight 650
          ; Border_color (opacity testing 0.34)
          ; Foreground testing
          ; fill (Color.rgb_exn 0x29303d)
          ]
      ]
  in
  let style = Style.with_state_exn base Hovered [ fill (Color.rgb_exn 0x363f51) ] in
  View.button
    ~key:(key "testing-run")
    ~style
    ~disabled:(not (Model.ready t))
    ~accessible_name:label
    ~on_click:(fun () -> on_action Model.Run_selected)
    ("▷  " ^ label)
;;

let status ?(color = attention) ?(weight = 620) label =
  let node =
    View.text
      ~key:(key "testing-status")
      ~style:
        (style
           (Theme.text_style ~size:12. ~weight ~tone:Attention @ [ Foreground color ]))
      label
  in
  let semantics = Accessibility.create ~role:Status () |> Or_error.ok_exn in
  View.with_accessibility node semantics |> Or_error.ok_exn
;;

let error_text (error : Protocol.Error.t) =
  match error.code with
  | Permission_denied | Manifest_unauthorized -> "Host access denied"
  | Unauthenticated -> "Host sign-in required"
  | Interrupted | Server_shutting_down -> "Host connection interrupted"
  | Conflict | Lease_stale -> "Capture changed. Reopen the saved or published capture."
  | Operation_not_found -> "The host has no matching receipt"
  | Resource_limit | Command_queue_full -> "The host reached a run limit"
  | _ -> error.message
;;

let named_button ~key:name ~label ~on_press =
  Theme.button ~key:(key name) ~kind:Quiet ~label ~on_press ()
;;

let phase_text view =
  let module View = Service.Developer.View in
  match View.phase view with
  | Reserved -> "Admitted · queued"
  | Waiting_permission -> "Waiting for permission"
  | Execution_started -> "Running"
  | Terminal _ -> "Terminal receipt found"
;;

let activity t ~host_name ~on_action =
  let display label attempt actions =
    let capture = Service.Attempt.capture attempt in
    wrapped_row
      ~key:(key "testing-activity")
      ~properties:[ Min_height (px 28.) ]
      ([ status label
       ; Theme.text
           ~size:12.
           ~tone:Muted
           (String.concat
              ~sep:" · "
              [ source_text capture; capture_host host_name capture; capture.environment ])
       ]
       @ actions)
  in
  let snapshot = Model.snapshot t in
  let activity = Service.Snapshot.activity snapshot in
  let online = Service.Snapshot.online snapshot in
  let local_error () =
    Option.to_list
      (Option.map (Model.error t) ~f:(fun error -> status (error_text error)))
  in
  match activity with
  | Idle when Model.submitting t -> [ status "Submitting…" ]
  | Idle -> local_error ()
  | Submitting attempt -> [ display "Submitting…" attempt [] ]
  | Rejected (attempt, error) -> [ display (error_text error) attempt [] ]
  | Submission_unknown { attempt; error; observed } ->
    let lookup = Service.Attempt.lookup attempt in
    let evidence =
      match observed with
      | None -> error_text error
      | Some view -> phase_text view
    in
    let actions =
      if not online
      then []
      else
        [ named_button
            ~key:"testing-read-original"
            ~label:"Read original"
            ~on_press:(fun () -> on_action (Model.Read_original lookup))
        ; named_button
            ~key:"testing-retry-original"
            ~label:"Retry same request"
            ~on_press:(fun () -> on_action (Model.Retry_original lookup))
        ]
    in
    let extras =
      Option.to_list
        (Option.map (Model.error t) ~f:(fun failure ->
           Theme.text ~size:12. ~tone:Muted (error_text failure)))
    in
    display ("Submit status unknown · " ^ evidence) attempt actions :: extras
  | Tracked { attempt; view; observation } ->
    (match Service.Developer.View.phase view with
     | Terminal _ ->
       if Model.submitting t then [ status "Submitting…" ] else local_error ()
     | Reserved | Waiting_permission | Execution_started ->
       let label =
         if not online
         then "Host offline · last known " ^ String.lowercase (phase_text view)
         else (
           match observation with
           | Current -> phase_text view
           | Cancelling -> "Cancel requested"
           | Observation_unavailable error -> "Status unavailable · " ^ error_text error
           | Cancellation_unconfirmed error ->
             "Cancellation unconfirmed · " ^ error_text error)
       in
       let actions =
         match observation with
         | _ when not online -> []
         | Cancelling -> []
         | _ ->
           [ named_button ~key:"testing-cancel" ~label:"Cancel" ~on_press:(fun () ->
               on_action (Model.Cancel (Service.Attempt.lookup attempt)))
           ]
       in
       [ display label attempt actions ])
;;

let outcome receipt : string * Resources.Icon.t * Color.t =
  match Receipt.value receipt with
  | Check Ready | Fixture (Completed { outcome = Succeeded _; _ }) | Live (Succeeded _) ->
    "Passed", Circle_check, repl
  | Check Cancelled | Fixture Cancelled | Live Cancelled ->
    "Cancelled", Circle_minus, attention
  | Check Interrupted | Fixture Interrupted | Live Interrupted ->
    "Interrupted", Circle_alert, attention
  | Check (Rejected _)
  | Fixture (Completed { outcome = Tool_failed _ | Failed _; _ })
  | Live (Failed _) -> "Failed", Circle_x, problems
  | Live (Limited _) -> "Limited", Circle_alert, attention
;;

let result t ~resources ~receipt_action ~on_action =
  let%map.Option link, receipt = Service.Snapshot.last_receipt (Model.snapshot t) in
  let attempt = Service.Receipt_link.attempt link in
  let capture = Service.Attempt.capture attempt in
  let mode = kind_mode (Service.Attempt.kind attempt) in
  let same_selection =
    Model.Mode.equal mode (Model.mode t)
    &&
    match Model.admission t with
    | Capture { capture = selected; _ } ->
      Run_capture.Summary.equal capture (Run_capture.summary selected)
    | Unavailable _ -> false
  in
  let previous =
    if same_selection
    then []
    else [ Theme.text ~size:12. ~tone:Muted ("Previous " ^ mode_name mode ^ " result") ]
  in
  let button =
    let label =
      match receipt_action link with
      | Receipt_action.Receipt -> Some "View receipt"
      | Trace -> Some "View trace"
      | Unavailable -> None
    in
    Option.map label ~f:(fun label ->
      let action_style =
        Style.merge
          [ Theme.button_style ~kind:Quiet ~compact:false
          ; style [ Foreground testing; Font_size 12.; Min_height (px 28.) ]
          ]
      in
      View.button
        ~key:(key "testing-view-receipt")
        ~style:action_style
        ~accessible_name:label
        ~on_click:(fun () -> on_action (Model.Open_receipt link))
        (label ^ " ↗"))
  in
  let label, icon, color = outcome receipt in
  let receipt_id =
    Service.Receipt_link.command_id link |> Protocol.Developer_command_id.to_string
  in
  let receipt_identity =
    let accessible_id =
      Accessibility.create ~description:("Receipt " ^ receipt_id) () |> Or_error.ok_exn
    in
    Theme.mono ~size:11. (basis_text capture ^ " · " ^ String.prefix receipt_id 12)
    |> fun node -> View.with_accessibility node accessible_id |> Or_error.ok_exn
  in
  let outcome =
    View.row
      ~style:(style [ Align_items Center; Gap (px 5.) ])
      [ Resources.icon resources icon ~size:15. ~color ()
      ; status ~color ~weight:650 label
      ]
  in
  let identity = wrapped_row ([ outcome; receipt_identity ] @ previous) in
  wrapped_row
    ~key:(key "testing-result")
    ~properties:
      [ Min_height (px 42.)
      ; Justify_content Space_between
      ; Margin_top (px 10.)
      ; Padding_top (px 3.)
      ; Padding_bottom (px 3.)
      ; Padding_left (px 9.)
      ; Padding_right (px 9.)
      ; fill raised
      ; Border_width 1.
      ; Border_color line
      ; Radius 7.
      ]
    (identity :: Option.to_list button)
;;

let review_sheet t ~compact ~host_name ~live_names ~on_action =
  let%map.Option review = Model.review t in
  let capture = Model.Review.capture review in
  let leading =
    View.row
      ~style:
        (style
           [ Width (px 42.)
           ; Height (px 42.)
           ; Shrink 0.
           ; Justify_content Center
           ; Align_items Center
           ; Radius 13.
           ; Border_width 1.
           ; Border_color (Color.rgb_exn 0x625580)
           ; Background (Theme.gradient ~angle:146. 0x463a61 0x36314c)
           ])
      [ Theme.text ~size:23. ~tone:Accent "▷" ]
  in
  let capture_card =
    wrapped_row
      ~properties:
        [ Justify_content Space_between
        ; Padding (px 9.)
        ; Radius 5.
        ; Border_width 1.
        ; Border_color Theme.line
        ; fill Theme.raised
        ]
      [ wrapped_row
          [ Theme.text ~size:13. ~weight:650 (source_text capture)
          ; Theme.mono ~size:11. capture.environment
          ]
      ; Theme.text ~size:12. ~tone:Secondary (capture_host host_name capture)
      ]
  in
  let target = Service.Developer.Target.to_string capture.target in
  let operation =
    sprintf
      "Run %s (%s) using the selected host’s Live execution policy."
      capture.entrypoint
      target
  in
  let grant =
    wrapped_row
      [ Theme.text ~size:12. ~tone:Secondary "Host grant"
      ; Theme.mono ~size:12. (Protocol.Scope.to_string Developer_live_run)
      ]
  in
  let draft_note =
    Option.some_if
      (Model.Review.draft_edits_excluded review)
      (View.row
         ~style:
           (style
              [ Padding_top (px 4.)
              ; Padding_bottom (px 4.)
              ; Padding_left (px 8.)
              ; Padding_right (px 8.)
              ; Border_left_width 2.
              ; Border_color (Theme.color Attention)
              ; Radius 4.
              ; fill (Color.rgb_exn 0x3a2f31)
              ])
         [ Theme.text ~size:12. ~tone:Attention "Unsaved draft edits stay in the editor."
         ])
  in
  let content =
    let prompt, workspace = Model.Review.live_target review in
    let target =
      Option.map (live_names prompt workspace) ~f:(fun (prompt, workspace) ->
        Theme.text
          ~size:12.
          ~tone:Secondary
          (sprintf "Prompt %s · Workspace %s" prompt workspace))
    in
    View.column
      ~style:(style [ Gap (px 9.) ])
      ([ Theme.text ~size:13. ~tone:Secondary operation ]
       @ Option.to_list target
       @ [ grant; capture_card ]
       @ Option.to_list draft_note)
  in
  Confirmation_sheet.create_with_content
    ~key:(key "testing-live-review")
    ~title:"Review Live run"
    ~leading
    ~width:416.
    ~content
    ~cancel:(fun () -> on_action Model.Dismiss_live)
    ~confirm_label:"Run Live"
    ~confirm:(fun () -> on_action (Model.Confirm_live review))
    ~confirm_enabled:(Model.ready t)
    ~destructive:false
    ~compact
    ()
;;

let render
      ?configure
      ?focus_request
      ?(live_names = fun _ _ -> None)
      t
      ~resources
      ~compact
      ~host_name
      ~receipt_action
      ~on_action
  =
  let mode = mode_chooser t ~on_action in
  let mode =
    Option.value_map focus_request ~default:mode ~f:(fun request ->
      (* Native auto-focus runs on scope entry. Only the mode selector gets a
         new placement for an explicit opener, leaving editors and modals retained. *)
      View.focus_scope
        ~key:(key ("testing-mode-focus-" ^ Int.to_string request))
        ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:true ())
        [ mode ])
  in
  let controls =
    wrapped_row
      ~key:(key "testing-controls")
      ~properties:
        [ Justify_content Space_between; Margin_bottom (px 8.); Column_gap (px 10.) ]
      [ mode; render_run t ~compact ~on_action ]
  in
  let details =
    View.column
      ~key:(key "testing-details")
      (activity t ~host_name ~on_action
       @ Option.to_list (result t ~resources ~receipt_action ~on_action))
  in
  let children =
    [ evidence t ~host_name
    ; controls
    ; Theme.text ~size:12. ~tone:Muted (description t (Model.mode t))
    ]
    @ Option.to_list configure
    @ [ details ]
    @ Option.to_list (review_sheet t ~compact ~host_name ~live_names ~on_action)
  in
  let inset = if compact then 10. else 14. in
  View.column
    ~key:(key "testing-content")
    ~style:
      (style
         [ Grow 1.
         ; Min_height (px 0.)
         ; Min_width (px 0.)
         ; Padding_left (px inset)
         ; Padding_right (px inset)
         ; Padding_bottom (px 10.)
         ; Overflow_y Scroll
         ; fill body
         ])
    [ View.column ~style:(style [ Shrink 0. ]) children ]
  |> fun view ->
  let accessibility =
    Accessibility.create ~role:Group ~label:"Testing results and controls" ()
    |> Or_error.ok_exn
  in
  View.with_accessibility view accessibility |> Or_error.ok_exn
;;
