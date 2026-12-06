open! Core
open Gpuio
open Studio_testing_native.Dock_style
module Theme = Ochat_desktop_ui.Desktop_theme
module Resources = Ochat_desktop_ui.Resources
module Service = Studio_trace.Trace_service
module Receipt = Studio_trace.Trace_receipt
module Source = Studio_trace.Trace_source
module Wire = Service.Wire
module Snapshot = Service.Snapshot

let purple = Color.rgb_exn 0xc8b8ff
let badge = Color.rgb_exn 0x322c46
let pct = Length.percent_exn
let ok = Or_error.ok_exn

let receipt_id receipt =
  Receipt.locator receipt
  |> Wire.Locator.to_json
  |> Jsonaf.to_string
  |> Chatml_source.Digest.of_contents ~checkpoint:Fn.id
  |> Chatml_source.Digest.to_hex
  |> Choice.Id.of_string
  |> ok
;;

let outcome = function
  | Receipt.Pending -> Theme.Attention, "Pending"
  | Passed -> Success, "Passed"
  | Failed -> Danger, "Failed"
  | Cancelled -> Attention, "Cancelled"
  | Interrupted -> Attention, "Interrupted"
;;

let receipt_picker_style =
  style
    (Theme.text_style ~size:12. ~weight:620 ~tone:Primary
     @ [ Min_height (px 29.)
       ; Padding_left (px 8.)
       ; Padding_right (px 8.)
       ; Radius 5.
       ; Border_width 1.
       ; Border_color (Color.rgb_exn 0x424456)
       ; fill raised
       ])
  |> fun base ->
  Style.with_state_exn base Hovered [ fill (Color.rgb_exn 0x292b3b) ]
  |> fun base -> Style.with_state_exn base Focused [ Border_color purple ]
;;

let toolbar snapshot ~on_select =
  let receipts = Snapshot.receipts snapshot in
  let options =
    List.map receipts ~f:(fun receipt ->
      Choice.create ~id:(receipt_id receipt) ~label:(Receipt.label receipt) () |> ok)
    |> Choice.Collection.create
    |> ok
  in
  let selected = Snapshot.selected snapshot in
  let dropdown =
    View.select
      ~key:(key "trace-receipt")
      ~style:receipt_picker_style
      ~config:
        (Choice.Config.create
           ~label:"Execution receipt"
           ~options
           ~selected:(Option.map selected ~f:receipt_id)
           ()
         |> ok)
      ~on_select:(fun id ->
        let receipt =
          List.find_exn receipts ~f:(fun receipt ->
            Choice.Id.equal id (receipt_id receipt))
        in
        on_select (Receipt.locator receipt))
      ()
  in
  let caption =
    Option.value_map selected ~default:[] ~f:(fun receipt ->
      let tone, label = outcome (Receipt.outcome receipt) in
      [ Theme.text ~size:12. ~weight:650 ~tone label
      ; View.text
          ~style:
            (style
               (Theme.mono_style ~size:11. ~weight:500 ~tone:Muted
                @ [ fill raised
                  ; Border_width 1.
                  ; Border_color line
                  ; Radius 4.
                  ; Padding_left (px 5.)
                  ; Padding_right (px 5.)
                  ; Text_overflow Ellipsis
                  ]))
          (Receipt.capture receipt).environment
      ])
  in
  wrapped_row
    ~properties:[ Justify_content Space_between ]
    [ dropdown; wrapped_row caption ]
;;

let phase = function
  | Wire.Event.Preparation -> "Preparation"
  | Compilation -> "Compilation"
  | Dependency_initialization -> "Dependency initialization"
  | Entry_initialization -> "Entrypoint initialization"
  | Evaluation -> "Evaluation"
  | Task -> "Task"
  | Host_wait -> "Host wait"
;;

let operation = function
  | Wire.Event.Tool_call -> "Tool call"
  | Tool_spawn -> "Tool spawn"
  | Job_start -> "Job start"
  | Model_call -> "Model call"
  | Model_spawn -> "Model spawn"
  | Process_run -> "Process run"
  | Schedule -> "Schedule"
  | Job_read -> "Job read"
  | Local_transaction -> "Local transaction"
  | Other -> "Operation"
;;

let failure = function
  | Wire.Event.Parse -> "Parse"
  | Typecheck -> "Typecheck"
  | Link -> "Link"
  | Runtime -> "Runtime"
  | Host_operation -> "Host operation"
  | Permission -> "Permission"
  | Resource_limit -> "Resource limit"
  | Other -> "Other"
;;

let event_text = function
  | Wire.Event.Phase_started value -> phase value, "Started"
  | Phase_finished value -> phase value, "Finished"
  | Statement_entered -> "Statement entered", ""
  | Call_entered -> "Call entered", ""
  | Effect_attempted value -> operation value, "Attempted"
  | Effect_host_returned value -> operation value, "Returned"
  | Effect_host_failed value -> operation value, "Failed"
  | Host_wait_entered -> "Host wait", "Waiting"
  | Host_wait_resumed -> "Host wait", "Resumed"
  | Job_admitted -> "Job admitted", ""
  | Job_terminal -> "Job settled", ""
  | Recovered_failure value -> "Recovered failure", failure value
  | Unrecovered_failure value -> "Execution failure", failure value
;;

let displayed_site location =
  let source = Wire.Location.source location in
  let path = Chatml_source.Id.relative_path source in
  let line = Wire.Location.start_line location in
  let column = Wire.Location.start_column location + 1 in
  ( sprintf "%s:%d:%d" (Filename.basename path) line column
  , sprintf
      "%s:%d:%d · UTF-8 bytes %d–%d"
      path
      line
      column
      (Wire.Location.start_byte location)
      (Wire.Location.end_byte location) )
;;

let site_style =
  style
    (Theme.mono_style ~size:11. ~weight:550 ~tone:Accent
     @ [ Foreground purple
       ; fill (opacity purple 0.)
       ; Border_width 1.
       ; Border_color (opacity purple 0.)
       ; Radius 4.
       ; Max_width (pct 60.)
       ; Min_width (px 0.)
       ; Padding (px 4.)
       ; Text_overflow Ellipsis_start
       ])
  |> fun base ->
  Style.with_state_exn base Hovered [ fill (opacity purple 0.15) ]
  |> fun base ->
  Style.with_state_exn base Pressed [ fill (opacity purple 0.24) ]
  |> fun base -> Style.with_state_exn base Focused [ Border_color purple ]
;;

let row ~on_site ~first event =
  let sequence = Wire.Event.sequence event in
  let label, detail = event_text (Wire.Event.kind event) in
  let source =
    match Wire.Event.site event with
    | None -> Theme.mono ~size:11. ~tone:Muted detail
    | Some location ->
      let label, description = displayed_site location in
      View.button
        ~key:(key (sprintf "trace-site-%Ld" sequence))
        ~style:site_style
        ~accessible_name:label
        ~on_click:(fun () -> on_site sequence)
        (label ^ " ↗")
      |> fun view ->
      View.with_accessibility view (Accessibility.create ~description () |> ok) |> ok
  in
  let sequence =
    View.text
      ~style:
        (style
           (Theme.mono_style ~size:11. ~weight:500 ~tone:Accent
            @ [ fill badge
              ; Foreground purple
              ; Radius 4.
              ; Min_width (px 19.)
              ; Padding (px 3.)
              ]))
      (Int64.to_string sequence)
  in
  let title =
    View.row
      ~style:(style [ Align_items Center; Gap (px 9.); Min_width (px 0.) ])
      [ sequence; Theme.text ~size:12. ~weight:630 label ]
  in
  View.row
    ~style:
      (style
         [ Align_items Center
         ; Justify_content Space_between
         ; Min_height (px 36.)
         ; Gap (px 9.)
         ; Padding_left (px 9.)
         ; Padding_right (px 9.)
         ; Border_top_width (if first then 0. else 1.)
         ; Border_color line
         ])
    [ title; source ]
;;

let notes page =
  let dropped =
    Option.map (Service.Page.dropped page) ~f:(fun drop ->
      sprintf "Trace truncated · at least %Ld later events omitted" drop.at_least)
  in
  let omitted_sites = Service.Page.omitted_sites page in
  let omitted =
    Option.some_if (omitted_sites > 0) (sprintf "%d sites unavailable" omitted_sites)
  in
  let status =
    match Service.Page.terminal page with
    | None -> "Trace incomplete"
    | Some terminal ->
      (match Wire.Terminal.disposition terminal with
       | Succeeded -> "Recorded observations"
       | Failed reason -> "Execution failed · " ^ failure reason
       | Cancelled -> "Execution cancelled"
       | Denied -> "Execution denied"
       | Interrupted -> "Execution interrupted")
  in
  let provenance =
    Option.map (Service.Page.terminal page) ~f:(fun _ -> "From the execution receipt")
  in
  String.concat ~sep:" · " ([ status ] @ List.filter_opt [ provenance; dropped; omitted ])
;;

let navigation ~name ~text ~enabled on_click =
  View.button
    ~key:(key name)
    ~style:(Theme.button_style ~kind:Quiet ~compact:false)
    ~accessible_name:name
    ~disabled:(not enabled)
    ~on_click
    text
;;

let source_notice snapshot =
  let message ~tone label =
    Theme.text ~size:11. ~tone label
    |> fun view ->
    View.with_accessibility view (Accessibility.create ~role:Status () |> ok) |> ok
  in
  match Snapshot.source snapshot with
  | Closed | Historical_excerpt _ -> None
  | Reading | Authorized _ -> Some (message ~tone:Muted "Reading captured source")
  | Denied -> Some (message ~tone:Attention "Captured source access denied")
  | Expired -> Some (message ~tone:Attention "Captured source expired")
  | Unavailable -> Some (message ~tone:Attention "Captured source unavailable")
  | Failed error ->
    Some (message ~tone:Attention ("Captured source unavailable · " ^ error.message))
;;

let page_content snapshot page ~on_previous ~on_next ~on_resume ~on_site =
  let controls =
    View.row
      ~style:(style [ Align_items Center; Gap (px 4.) ])
      ([ navigation
           ~name:"Previous trace page"
           ~text:"‹"
           ~enabled:(Service.Page.previous page && not (Snapshot.busy snapshot))
           on_previous
       ; Theme.text ~size:11. ~tone:Muted (sprintf "Page %d" (Service.Page.number page))
       ; navigation
           ~name:"Next trace page"
           ~text:"›"
           ~enabled:(Service.Page.next page && not (Snapshot.busy snapshot))
           on_next
       ]
       @
       if Service.Page.incomplete page && not (Service.Page.next page)
       then
         [ Theme.button
             ~kind:Quiet
             ~enabled:(not (Snapshot.busy snapshot))
             ~label:"Resume trace"
             ~on_press:on_resume
             ()
         ]
       else [])
  in
  let events =
    if List.is_empty (Service.Page.events page)
    then [ Theme.text ~size:12. ~tone:Secondary "No events recorded yet" ]
    else List.mapi (Service.Page.events page) ~f:(fun i -> row ~on_site ~first:(i = 0))
  in
  [ View.column
      ~style:(style [ fill raised; Border_width 1.; Border_color line; Radius 7. ])
      events
  ; wrapped_row
      ~properties:[ Justify_content Space_between; Min_height (px 33.) ]
      [ Option.value
          (source_notice snapshot)
          ~default:(Theme.text ~size:11. ~tone:Muted (notes page))
      ; controls
      ]
  ]
;;

let message text description ~resources actions =
  wrapped_row
    ~properties:[ Min_height (px 56.); Gap (px 10.) ]
    ([ Resources.icon resources Activity ~size:18. ~color:purple ()
     ; View.column
         [ Theme.text ~size:12. ~weight:650 text
         ; Theme.text ~size:11. ~tone:Muted description
         ]
     ]
     @ actions)
;;

let render
      snapshot
      ~width
      ~resources
      ~on_select
      ~on_previous
      ~on_next
      ~on_resume
      ~on_site
      ~on_testing
  =
  let message = message ~resources in
  let refresh = Theme.button ~kind:Quiet ~label:"Refresh trace" ~on_press:on_resume () in
  let content =
    match Snapshot.status snapshot with
    | Page page -> page_content snapshot page ~on_previous ~on_next ~on_resume ~on_site
    | No_receipt ->
      [ message
          "No execution receipts yet"
          "Run Check or Fixture to inspect an execution receipt."
          [ Theme.button ~kind:Quiet ~label:"Open testing" ~on_press:on_testing () ]
      ]
    | Offline ->
      [ message "Build host offline" "Reconnect to read the selected trace." [] ]
    | Unauthorized ->
      [ message
          "Trace access denied"
          "The current host grants do not allow this trace."
          []
      ]
    | Unsupported ->
      [ message "Trace unavailable" "The host does not support execution trace pages." []
      ]
    | Reading -> [ message "Reading trace" "Waiting for the build host." [] ]
    | No_recording ->
      (match Option.map (Snapshot.selected snapshot) ~f:Receipt.kind with
       | Some Check ->
         [ message "Check receipt" "No execution trace was recorded for this Check." [] ]
       | _ ->
         [ message
             "No trace recorded"
             "The execution receipt is still available."
             [ refresh ]
         ])
    | Expired ->
      [ message "Trace expired" "The execution receipt is still available." [] ]
    | Unavailable ->
      [ message "Trace unavailable" "The host could not read this recording." [ refresh ]
      ]
    | Failed error -> [ message "Trace read failed" error.message [ refresh ] ]
  in
  let toolbar =
    if List.is_empty (Snapshot.receipts snapshot)
    then []
    else [ toolbar snapshot ~on_select ]
  in
  View.column
    ~style:(style [ Grow 1.; Min_height (px 0.); Min_width (px 0.); Overflow_y Scroll ])
    [ View.column
        ~style:
          (style
             [ Shrink 0.
             ; Gap (px 7.)
             ; Padding_top (px 7.)
             ; Padding_bottom (px 7.)
             ; Padding_left (px (if Float.(width <= 570.) then 10. else 14.))
             ; Padding_right (px (if Float.(width <= 570.) then 10. else 14.))
             ])
        (toolbar @ content)
    ]
  |> fun view ->
  let accessibility =
    Accessibility.create ~role:Group ~label:"Trace events and controls" () |> ok
  in
  View.with_accessibility view accessibility |> ok
;;

let excerpt_content evidence =
  let text =
    View.text
      ~key:(key "captured-source-text")
      ~style:
        (style
           (Theme.mono_style ~size:10.5 ~weight:500 ~tone:Primary @ [ User_select true ]))
      (Source.excerpt evidence)
  in
  let frame =
    style
      [ fill body
      ; Border_width 1.
      ; Border_color line
      ; Radius 4.
      ; Padding (px 10.)
      ; Max_height (px 148.)
      ; Overflow_y Scroll
      ]
  in
  let start_byte = Source.start_in_excerpt evidence in
  let end_byte = Source.end_in_excerpt evidence in
  if Int.equal start_byte end_byte
  then View.column ~style:frame [ text ]
  else (
    let range =
      Highlight.Range.create
        ~start_byte:(Int64.of_int start_byte)
        ~end_byte:(Int64.of_int end_byte)
      |> ok
    in
    let tint = opacity traces 0.23 in
    let appearance =
      Highlight.Appearance.create ~color:tint ~active_color:tint () |> ok
    in
    let spec = Highlight.Spec.create ~ranges:[ range ] ~appearance () |> ok in
    let config = Highlight.Config.create [ spec ] |> ok in
    View.highlight_scope ~style:frame ~config [ text ])
;;

let excerpt evidence ~receipt ~width ~resources ~dismiss =
  let _, description = displayed_site (Source.location evidence) in
  let line_endings =
    match Source.line_endings evidence with
    | No_breaks -> ""
    | Lf -> " · LF"
    | Cr_lf -> " · CRLF"
    | Cr -> " · CR"
    | Mixed -> " · Mixed line endings"
  in
  let description = description ^ line_endings in
  let digest =
    Source.location evidence |> Wire.Location.digest |> Chatml_source.Digest.to_hex
  in
  let capture = Receipt.capture receipt in
  let capture_label =
    match capture.source with
    | Saved -> "Saved"
    | Published _ -> "Published"
  in
  let revision = Chatml_source.Digest.to_hex capture.basis in
  let evidence_line =
    Theme.mono
      ~size:11.
      ~tone:Muted
      (sprintf "%s %s · %s" capture_label (String.prefix revision 12) capture.environment)
    |> fun view ->
    View.with_accessibility
      view
      (Accessibility.create
         ~description:("Capture revision " ^ revision ^ " · Source digest " ^ digest)
         ()
       |> ok)
    |> ok
  in
  let icon =
    View.row
      ~style:
        (style
           [ Width (px 34.)
           ; Height (px 34.)
           ; Radius 8.
           ; Align_items Center
           ; Justify_content Center
           ; Border_width 1.
           ; Border_color (Color.rgb_exn 0x53506a)
           ; fill (Color.rgb_exn 0x322e45)
           ])
      [ Resources.icon resources Terminal ~size:17. ~color:purple () ]
  in
  let heading =
    View.column
      ~style:(style [ Align_items Start; Gap (px 10.) ])
      [ icon; Theme.text ~size:17. ~weight:680 "Captured source" ]
  in
  let body =
    View.column
      ~style:(style [ Gap (px 8.) ])
      [ Theme.text ~size:12. ~tone:Secondary description
      ; evidence_line
      ; excerpt_content evidence
      ; Theme.text ~size:12. ~tone:Secondary "Read-only source from the selected receipt."
      ]
  in
  let done_style =
    style
      (Theme.text_style ~size:12. ~weight:550 ~tone:Primary
       @ [ Min_height (px 32.)
         ; Min_width (px 53.)
         ; Padding_left (px 10.)
         ; Padding_right (px 10.)
         ; Radius 6.
         ; Border_width 1.
         ; Border_color line
         ; fill (Color.rgb_exn 0x242731)
         ])
    |> fun base ->
    Style.with_state_exn base Hovered [ fill (Color.rgb_exn 0x2d3040) ]
    |> fun base ->
    Style.with_state_exn base Pressed [ fill (Color.rgb_exn 0x34394a) ]
    |> fun base ->
    Style.with_state_exn base Focused [ Border_color (Color.rgb_exn 0x786d9f) ]
  in
  let footer =
    View.row
      ~style:(style [ Justify_content End; Padding_top (px 4.) ])
      [ View.button
          ~key:(key "captured-source-done")
          ~style:done_style
          ~config:
            (Button.Config.create
               ~focus:(Focusable (Tab_order.create ~index:(-1) () |> ok))
               ())
          ~on_click:dismiss
          "Done"
      ]
  in
  let config =
    Overlay.Config.create
      ~label:"Captured source"
      ~width:(Float.clamp_exn (width -. 28.) ~min:1. ~max:416.)
      ()
    |> ok
  in
  let backdrop = Color.rgba ~red:11 ~green:12 ~blue:22 ~alpha:150 |> ok in
  View.dialog
    ~key:(key "captured-source")
    ~config
    ~backdrop
    ~style:
      (style
         [ Padding (px 0.)
         ; Background (Theme.gradient ~angle:145. 0x202231 0x1c1e2a)
         ; Radius 13.
         ; Border_width 1.
         ; Border_color (Color.rgb_exn 0x393c4e)
         ; Max_height (pct 92.)
         ; Overflow_y Scroll
         ])
    ~on_dismiss:(fun _ -> dismiss ())
    (Some
       (View.column
          ~style:(style [ Padding (px 19.); Gap (px 9.) ])
          [ heading; body; footer ]))
;;
