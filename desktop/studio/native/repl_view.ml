open! Core
open Gpuio
open Gpuio.Style.Property
module Dock_style = Studio_testing_native.Dock_style
open Dock_style
module Service = Studio_repl.Repl_service
module Transcript = Studio_repl.Repl_transcript
module Wire = Service.Wire
module Theme = Ochat_desktop_ui.Desktop_theme
module Resources = Ochat_desktop_ui.Resources
module Capture = Service.Capture

type action =
  | Move of Repl_placement.t
  | Close_tab
  | Create
  | Close
  | Reset
  | Submit
  | Run_task of Transcript.Task.t
  | Cancel_statement
  | Cancel_task
  | Stop_waiting
  | Retry
  | Inspect of Transcript.Entry.t
  | Complete
  | Accept_completion of string
  | Transcript_viewport of Virtual_list.Viewport.t
  | Show_latest

type details =
  | No_details
  | Inspected of string
  | Completions of string list

type trace_target =
  | Statement of Transcript.Entry.t
  | Task of Transcript.Task.t

let rgb = Color.rgb_exn
let transparent = opacity body 0.
let ok = Or_error.ok_exn
let inert : Style.Property.t list = [ Shrink 0.; Min_width (px 0.) ]
let grow : Style.Property.t list = [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ]

let button
      ?(primary = false)
      ?(quiet = false)
      ?foreground
      ?width
      ?(height = 28.)
      ?(enabled = true)
      ?name
      label
      on_click
  =
  let background = if primary then 0x203c3a else 0x242834 in
  let text = if primary then 0xb4f8e6 else 0xe6e9f2 in
  let border = if primary then 0x3f716c else 0x3b4150 in
  let base =
    style
      (Theme.text_style ~size:12. ~weight:630 ~tone:Primary
       @ (match width with
          | Some width -> [ Width (px width); Shrink 0. ]
          | None -> [ Padding_left (px 8.); Padding_right (px 8.) ])
       @ [ Min_height (px height)
         ; Radius 6.
         ; Foreground
             (Option.value
                foreground
                ~default:(if quiet then Theme.color Secondary else rgb text))
         ]
       @ [ Border_width 1.
         ; Border_color (if quiet then transparent else rgb border)
         ; fill (if quiet then transparent else rgb background)
         ])
  in
  let decorated =
    Style.with_state_exn
      base
      Hovered
      [ fill (rgb (if primary then 0x2a5550 else 0x292e3a)) ]
    |> fun style ->
    Style.with_state_exn
      style
      Pressed
      [ fill (rgb (if primary then 0x305e58 else 0x343946)) ]
    |> fun style ->
    Style.with_state_exn style Focused [ Border_color repl ]
    |> fun style ->
    Style.with_state_exn style Disabled [ Foreground (Theme.color Muted); Opacity 0.61 ]
  in
  View.button
    ~style:decorated
    ?accessible_name:name
    ~disabled:(not enabled)
    ~on_click
    label
;;

let ax view role label =
  Accessibility.create ~role ~label () |> ok |> View.with_accessibility view |> ok
;;

let pill text =
  View.text
    ~style:
      (style
         (Theme.mono_style ~size:11. ~weight:500 ~tone:Secondary
          @ [ fill (rgb 0x242834)
            ; Border_width 1.
            ; Border_color (rgb 0x3b4150)
            ; Radius 5.
            ; Padding_left (px 6.)
            ; Padding_right (px 6.)
            ]))
    text
;;

let short text = String.prefix text 8

let identity ~label ~description ?(tone = Theme.Primary) ?(weight = 500) id =
  let fingerprint =
    Chatml_source.Digest.of_contents id ~checkpoint:Fn.ignore
    |> Chatml_source.Digest.to_hex
    |> short
  in
  let compact = label ^ " " ^ fingerprint in
  let exact = description ^ " " ^ id in
  let anchor =
    Theme.text ~weight ~tone ~size:12. compact
    |> fun text ->
    View.with_accessibility
      text
      (Accessibility.create ~role:Label ~label:compact ~description:exact () |> ok)
    |> ok
  in
  let width = 40 in
  let length = String.length id in
  let lines =
    List.init
      ((length + width - 1) / width)
      ~f:(fun index ->
        let pos = index * width in
        String.sub id ~pos ~len:(Int.min width (length - pos)))
  in
  View.tooltip
    ~config:(Tooltip.Config.create ~label:exact ~width:310. () |> ok)
    ~anchor
    ~content:
      (View.column
         (Theme.text ~size:12. description :: List.map lines ~f:(Theme.mono ~size:11.)))
    ()
;;

let operation (snapshot : Service.Snapshot.t) = Service.Snapshot.operation snapshot

let is_idle snapshot =
  match operation snapshot with
  | Idle -> true
  | Sending _ | Uncertain _ -> false
;;

let header_parts
      ~placement
      ~compact
      ~resources
      ~active
      ~capture
      ~host_name
      ~enabled
      ~close_enabled
      ~on_action
  =
  let controls =
    let icon ?(enabled = true) name glyph action =
      let size = if compact then 30. else 27. in
      button ~quiet:true ~width:size ~height:size ~enabled ~name glyph (fun () ->
        on_action action)
    in
    let act ?(primary = false) ?(quiet = false) ?(enabled = true) label action =
      button ~primary ~quiet ~enabled label (fun () -> on_action action)
    in
    let placement_controls =
      match placement with
      | Repl_placement.Hidden | Docked ->
        [ (if compact
           then icon "Open REPL as tab" "⇥" (Move Editor_tab)
           else
             button
               ~quiet:true
               ~foreground:repl
               ~name:"Open REPL as tab"
               "⇥  Open as tab"
               (fun () -> on_action (Move Editor_tab)))
        ; icon "Expand REPL" "↗" (Move (Expanded Dock))
        ]
      | Editor_tab ->
        [ act "Dock REPL" (Move Docked); icon "Expand REPL" "↗" (Move (Expanded Tab)) ]
      | Expanded Dock -> [ act ~primary:true "Return to dock" (Move Docked) ]
      | Expanded Tab -> [ act ~primary:true "Return to tab" (Move Editor_tab) ]
    in
    Option.value_map active ~default:[] ~f:(fun instance ->
      let new_capture =
        Option.exists capture ~f:(fun capture ->
          not (Capture.Summary.equal capture (Service.Instance.captured instance)))
      in
      (if new_capture
       then
         [ button
             ~enabled:close_enabled
             ~name:"Close REPL to use the new capture"
             "New capture"
             (fun () -> on_action Close)
         ]
       else [])
      @ [ icon ~enabled "Complete" "⌘" Complete
        ; icon ~enabled "Reset REPL" "↶" Reset
        ; icon ~enabled:close_enabled "Close REPL" "⊗" Close
        ])
    @ placement_controls
  in
  let evidence =
    match active, capture with
    | Some instance, _ ->
      let capture = Service.Instance.captured instance in
      let wire = Service.Instance.wire instance in
      [ identity
          ~label:"REPL"
          ~description:"REPL instance ID"
          ~weight:620
          (Wire.Wire_id.Instance.to_string (Wire.View.instance wire))
      ; pill (short (Chatml_source.Digest.to_hex capture.basis))
      ; Theme.text ~tone:Secondary ~size:12. (host_name capture.host)
      ; pill capture.environment
      ; identity
          ~label:"Epoch"
          ~description:"REPL epoch ID"
          ~tone:Secondary
          (Wire.Wire_id.Epoch.to_string (Wire.View.epoch wire))
      ]
    | None, Some capture ->
      let source =
        match capture.source with
        | Saved -> "Saved"
        | Published _ -> "Published · verified"
      in
      [ Theme.text ~weight:620 ~size:12. source
      ; pill (short (Chatml_source.Digest.to_hex capture.basis))
      ; Theme.text ~tone:Secondary ~size:12. (host_name capture.host)
      ; pill capture.environment
      ]
    | None, None ->
      [ Theme.text ~tone:Secondary ~size:12. "No admitted capture selected" ]
  in
  let heading =
    match placement with
    | Hidden | Docked -> []
    | Editor_tab | Expanded _ ->
      let size = if Repl_placement.expanded placement then 24. else 18. in
      [ View.row
          ~style:(style [ Gap (px 9.); Align_items Center ])
          [ Resources.icon resources Terminal ~size ~color:repl ()
          ; Theme.text ~size:(size +. 1.) ~weight:640 "ChatML REPL"
          ]
      ]
  in
  let metadata =
    View.column
      ~style:(style [ Gap (px 7.); Grow 1.; Min_width (px 120.) ])
      (heading @ [ wrapped_row evidence ])
  in
  let actions =
    wrapped_row
      ~key:(key "studio-repl-header-actions")
      ~properties:
        (inert
         @ [ Justify_content End
           ; Max_width (Length.percent_exn 100.)
           ; Column_gap (px 4.)
           ])
      controls
  in
  metadata, actions
;;

let code ?ink ~size ~tone text =
  let style =
    style
      (Theme.mono_style ~size ~weight:500 ~tone
       @ [ Min_width (px 0.)
         ; User_select true
         ; White_space Normal
         ; Line_height (Length.percent_exn 155.)
         ; Selection_color (rgb 0x48736e)
         ])
  in
  match Option.bind ink ~f:Result.ok with
  | Some content -> View.styled_text ~style content
  | None -> View.text ~style text
;;

let task_view tasks reference =
  List.find tasks ~f:(fun item ->
    Transcript.Task.equal reference (Service.Task.reference item))
;;

let task_line ~can_run ~can_cancel ~on_action ~trace tasks reference =
  let activate action label enabled =
    button ~primary:true ~height:27. ~enabled label (fun () -> on_action action)
  in
  let label = Transcript.Task.label reference in
  let icon, status, control =
    match task_view tasks reference with
    | None -> "▷", "Ready", [ activate (Run_task reference) ("Run " ^ label) can_run ]
    | Some task when not (Service.Task.observation_available task) ->
      "○", "Status unavailable", [ activate Cancel_task "Cancel Task" can_cancel ]
    | Some task ->
      (match Wire.Task_view.phase (Service.Task.view task) with
       | Reserved -> "○", "Admitted", [ activate Cancel_task "Cancel Task" can_cancel ]
       | Waiting_permission ->
         "○", "Waiting for permission", [ activate Cancel_task "Cancel Task" can_cancel ]
       | Execution_started ->
         "○", "Running", [ activate Cancel_task "Cancel Task" can_cancel ]
       | Terminal { outcome; _ } ->
         (match outcome with
          | Succeeded _ -> "⊙", "Succeeded", []
          | Failed _ -> "⊗", "Failed", []
          | Limited _ -> "⊗", "Limited", []
          | Interrupted -> "⊗", "Interrupted", []
          | Cancelled -> "⊗", "Cancelled", []))
  in
  wrapped_row
    ~properties:[ Min_height (px 26.); Shrink 0. ]
    ((Theme.text ~size:15. ~tone:Success icon
      :: Theme.text ~size:12. ~weight:650 label
      :: Theme.text ~size:12. ~tone:Secondary ("· " ^ status)
      :: control)
     @ Option.to_list
         (Option.map (trace (Task reference)) ~f:(button ~quiet:true "View Task trace")))
;;

let task_result ~size tasks reference =
  Option.bind (task_view tasks reference) ~f:(fun task ->
    match Wire.Task_view.phase (Service.Task.view task) with
    | Terminal { outcome; _ } ->
      let tone, result =
        match outcome with
        | Succeeded value ->
          ( (Success : Theme.tone)
          , Option.value_map value ~default:"Task succeeded" ~f:(fun value ->
              "Task succeeded " ^ Transcript.preview value) )
        | Failed { error; _ } ->
          Attention, "Task failed · " ^ Transcript.preview error.message
        | Limited { error; _ } ->
          Attention, "Task limited · " ^ Transcript.preview error.message
        | Interrupted -> Attention, "Task interrupted"
        | Cancelled -> Secondary, "Task cancelled"
      in
      Some
        (View.column
           ~style:(style [ Padding_top (px 7.); Min_width (px 0.) ])
           [ View.row
               ~style:(style [ Gap (px 8.); Align_items Center ])
               [ Theme.text ~size:18. ~tone:Success "›"
               ; code ~size ~tone:Primary ("Run " ^ Transcript.Task.label reference)
               ]
           ; View.row
               ~style:(style [ Padding_left (px 22.); Min_width (px 0.) ])
               [ code ~size ~tone result ]
           ])
    | Reserved | Waiting_permission | Execution_started -> None)
;;

let transcript
      ~size
      ~expanded
      ~snapshot
      ~viewport
      ~has_reading_anchor
      ~scroll
      ~enabled
      ~authorized
      ~on_action
      ~trace
  =
  let transcript = Service.Snapshot.transcript snapshot in
  let tasks = Service.Snapshot.tasks snapshot in
  let can_run = enabled && not (List.exists tasks ~f:Service.Task.active) in
  let can_cancel = authorized && Service.Snapshot.online snapshot in
  let entries = Transcript.entries transcript in
  let main_task =
    match List.find tasks ~f:Service.Task.active with
    | Some task -> Some (Service.Task.reference task)
    | None ->
      List.find_map (List.rev entries) ~f:(fun entry ->
        List.last (Transcript.Entry.tasks entry))
  in
  let render_task = task_line ~can_run ~can_cancel ~on_action ~trace tasks in
  let row entry =
    let source = Transcript.Entry.source entry in
    let entry_tasks = Transcript.Entry.tasks entry in
    let output =
      List.map (Transcript.Entry.output entry) ~f:(fun row ->
        let ink =
          match row with
          | Transcript.Output.Message _ -> None
          | Value { typ; value; annotations } ->
            Some (Repl_ink.result ~typ ~value ~suffix:annotations)
        in
        code ?ink ~size ~tone:Secondary (Transcript.Output.text row))
    in
    let traces =
      List.filter_map entry_tasks ~f:(fun reference ->
        let in_footer = Option.exists main_task ~f:(Transcript.Task.equal reference) in
        match task_result ~size tasks reference with
        | Some result ->
          Some
            (View.column
               (result
                :: Option.to_list
                     (Option.map
                        (if in_footer then None else trace (Task reference))
                        ~f:(button ~quiet:true "View Task trace"))))
        | None -> if in_footer then None else Some (render_task reference))
    in
    let inspect =
      if Transcript.Entry.can_inspect_expression entry && enabled
      then
        [ button ~quiet:true ~width:23. ~height:22. ~name:"Inspect type" "ⓘ" (fun () ->
            on_action (Inspect entry))
        ]
      else []
    in
    let key =
      key (Agent_protocol.Idempotency_key.to_string (Transcript.Entry.key entry))
    in
    ( key
    , View.column
        ~style:
          (style
             [ Padding_bottom (px (if expanded then 13. else 7.)); Min_width (px 0.) ])
        ([ View.row
             ~style:(style [ Gap (px 8.); Align_items Center; Min_width (px 0.) ])
             ([ Theme.text ~size:18. ~tone:Success "›"
              ; code ~ink:(Repl_ink.expression source) ~size ~tone:Primary source
              ]
              @ inspect
              @ Option.to_list
                  (Option.map
                     (trace (Statement entry))
                     ~f:(button ~quiet:true "View statement trace")))
         ; View.column
             ~style:(style [ Padding_left (px 22.); Min_width (px 0.); Gap (px 2.) ])
             output
         ]
         @ traces) )
  in
  let rows =
    match entries with
    | [] ->
      [ ( key "note"
        , Theme.mono
            ~size
            ~tone:Secondary
            "Submit a ChatML expression to see its type and value." )
      ]
    | entries -> List.map entries ~f:row
  in
  let config =
    Virtual_list.Config.create
      ~height:(Estimated 77.)
      ~overscan:180.
      ~max_active:24
      ~scroll:Follow_tail_when_at_end
      ()
    |> ok
  in
  let view =
    View.virtual_list
      ~key:(key "studio-repl-transcript")
      ~style:(style grow)
      ~config
      ?scroll
      ~on_viewport:(fun state -> on_action (Transcript_viewport state))
      rows
    |> ok
    |> fun view -> ax view Log "REPL transcript"
  in
  let lost = Transcript.discarded transcript in
  let captions =
    (if lost > 0
     then
       [ Theme.text
           ~size:11.
           ~tone:Muted
           (sprintf "%d earlier entries left the retained window" lost)
       ]
     else [])
    @
    if
      has_reading_anchor
      || Option.exists viewport ~f:(fun (view : Virtual_list.Viewport.t) ->
        not view.at_end)
    then [ button "Latest output" (fun () -> on_action Show_latest) ]
    else []
  in
  let log =
    View.column
      ~key:(key "studio-repl-log")
      ~style:(style (grow @ [ Min_height (px 32.); Overflow_y Hidden ]))
      ((if List.is_empty captions then [] else [ wrapped_row ~properties:inert captions ])
       @ [ view ])
  in
  log, Option.map main_task ~f:render_task
;;

let status
      ~snapshot
      ~busy
      ~authorized
      ~close_supported
      ~retry_available
      ~notice
      ~on_action
  =
  let control ?(enabled = true) label event =
    button ~enabled label (fun () -> on_action event)
  in
  let action_status =
    match operation snapshot with
    | Service.Operation.Idle -> []
    | Sending kind ->
      [ Theme.text ~size:12. ~tone:Attention "Waiting for host"
      ; control "Stop waiting" Stop_waiting
      ]
      @
        (match kind with
        | Statement -> [ control ~enabled:authorized "Cancel statement" Cancel_statement ]
        | Run_task -> [ control ~enabled:authorized "Cancel Task" Cancel_task ]
        | Create | Reset | Close -> [])
    | Uncertain (kind, _) ->
      [ Theme.text ~size:12. ~tone:Attention "Original outcome unconfirmed"
      ; button ~enabled:(retry_available && not busy) "Retry original" (fun () ->
          on_action Retry)
      ]
      @
        (match kind with
        | Statement -> [ control ~enabled:authorized "Cancel statement" Cancel_statement ]
        | Run_task -> [ control ~enabled:authorized "Cancel Task" Cancel_task ]
        | Create | Reset | Close -> [])
  in
  let notice = Option.first_some notice (Service.Snapshot.notice snapshot) in
  let message =
    match Service.Snapshot.withheld snapshot with
    | Some _ as withheld -> withheld
    | None when not (Service.Snapshot.online snapshot) ->
      Some "Developer host disconnected. This capture is retained."
    | None when not authorized -> Some "The host has no active REPL grant"
    | None ->
      Option.first_some
        notice
        (if (not close_supported) && Option.is_some (Service.Snapshot.instance snapshot)
         then Some "This host does not support closing the observed REPL epoch"
         else None)
  in
  let message =
    Option.to_list
      (Option.map message ~f:(fun text ->
         ax (Theme.text ~size:12. ~tone:Attention text) Status text))
  in
  match message @ action_status with
  | [] -> None
  | children ->
    Some (wrapped_row ~key:(key "studio-repl-status") ~properties:inert children)
;;

let render
      ~placement
      ~focus_header
      ~width
      ~short_window
      ~resources
      ~snapshot
      ~capture
      ~setup
      ~host_name
      ~create_available
      ~authorized
      ~close_supported
      ~retry_available
      ~working
      ~has_draft
      ~notice
      ~details
      ~viewport
      ~has_reading_anchor
      ~scroll
      ~input
      ~on_action
      ~trace
  =
  let active = Service.Snapshot.instance snapshot in
  let withheld = Option.is_some (Service.Snapshot.withheld snapshot) in
  let capture = if withheld then None else capture in
  let details = if withheld then No_details else details in
  let expanded = Repl_placement.expanded placement in
  let compact = Float.(width <= 420.) in
  let narrow = Float.(width <= 570.) in
  let docked = Repl_placement.equal placement Docked in
  let short_dock = docked && short_window in
  let compact_dock = docked && (narrow || short_dock) in
  let inset =
    match placement with
    | _ when Float.(width <= 570.) ->
      if Repl_placement.equal placement Docked then 10. else 12.
    | Expanded _ -> Float.clamp_exn (0.04 *. width) ~min:15. ~max:54.
    | Editor_tab -> 20.
    | Docked | Hidden -> 14.
  in
  let enabled =
    authorized && Service.Snapshot.online snapshot && is_idle snapshot && not working
  in
  let has_instance = Option.is_some active in
  let enter_header view =
    Option.value_map focus_header ~default:view ~f:(fun request ->
      View.focus_scope
        ~key:(key (sprintf "studio-repl-header-focus-%d" request))
        ~style:
          (style (inert @ if narrow then [] else [ Width (Length.percent_exn 100.) ]))
        ~config:(Focus_scope.create ~auto_focus:true ())
        [ view ])
  in
  let input_size = if expanded then if Float.(width <= 570.) then 14. else 15. else 13. in
  let input_style =
    style
      (Theme.mono_style ~size:input_size ~weight:500 ~tone:Primary
       @ [ Grow 1.
         ; Min_width (px 0.)
         ; Height (px (if expanded then 43. else 36.))
         ; Border_width 1.
         ; Border_color (rgb 0x414857)
         ; Radius 6.
         ; fill (rgb 0x191d27)
         ; Selection_color (rgb 0x48736e)
         ; Padding_left (px 8.)
         ; Padding_right (px 8.)
         ])
    |> fun style -> Style.with_state_exn style Focused [ Border_color repl ]
  in
  let composer =
    Option.map input ~f:(fun input ->
      View.row
        ~key:(key "studio-repl-form")
        ~style:
          (style
             ((if has_instance then [] else [ Display Hidden ])
              @ [ Gap (px 8.)
                ; Align_items Center
                ; Min_width (px 0.)
                ; Border_top_width 1.
                ; Border_color line
                ; Padding_top (px 7.)
                ; Shrink 0.
                ]))
        [ Theme.text ~size:22. ~tone:Success "❯"
        ; input input_style
        ; button
            ~primary:true
            ~height:(if expanded then 43. else 36.)
            ~enabled:(enabled && has_draft)
            ~name:"Submit"
            (if compact then "Submit" else "Submit ↵")
            (fun () -> on_action Submit)
        ])
  in
  let continuation =
    Option.to_list
      (Option.map (Service.Snapshot.continuation snapshot) ~f:(fun text ->
         wrapped_row
           ~properties:inert
           [ Theme.text ~size:12. ~tone:Secondary "Continue expression"
           ; code ~size:12. ~tone:Secondary (Transcript.preview ~max_bytes:256 text)
           ]))
  in
  let detail =
    match details with
    | No_details -> []
    | Inspected text -> [ Theme.mono ~size:12. ~tone:Secondary text ]
    | Completions [] ->
      [ Theme.text ~size:12. ~tone:Muted "No current-scope completions" ]
    | Completions names ->
      List.map names ~f:(fun name ->
        button name (fun () -> on_action (Accept_completion name)))
  in
  let body, task =
    if has_instance
    then
      transcript
        ~size:input_size
        ~expanded
        ~snapshot
        ~viewport
        ~has_reading_anchor
        ~scroll
        ~enabled
        ~authorized
        ~on_action
        ~trace
    else if withheld
    then View.column ~style:(style grow) [], None
    else
      ( View.column
          ~style:(style (grow @ [ Gap (px 8.); Align_items Start; Padding_top (px 8.) ]))
          [ Theme.text ~size:13. ~weight:650 "Open a captured REPL"
          ; Theme.text
              ~size:12.
              ~tone:Secondary
              "Create an instance on this revision before submitting ChatML."
          ; button
              ~primary:true
              ~enabled:(enabled && create_available)
              "Create REPL"
              (fun () -> on_action Create)
          ]
      , None )
  in
  let metadata, actions =
    header_parts
      ~placement
      ~compact
      ~resources
      ~active
      ~capture
      ~host_name
      ~enabled
      ~close_enabled:(enabled && close_supported)
      ~on_action
  in
  let status =
    status
      ~snapshot
      ~busy:working
      ~authorized
      ~close_supported
      ~retry_available
      ~notice
      ~on_action
  in
  let draft_details =
    continuation
    @
    if List.is_empty detail
    then []
    else [ wrapped_row ~key:(key "studio-repl-assistance") ~properties:inert detail ]
  in
  let chrome, draft_details =
    if short_dock && has_instance
    then (
      (* Share the first row with the placement actions when the source and
         dock are competing for height. Capture details remain scrollable. *)
      let capture =
        View.column
          ~key:(key "studio-repl-capture")
          ~style:(style (grow @ [ Max_height (px 44.); Overflow_y Scroll ]))
          [ metadata ]
      in
      ( View.row
          ~key:(key "studio-repl-action-row")
          ~style:(style (inert @ [ Gap (px 5.); Align_items Center ]))
          [ capture; enter_header actions ]
        :: (Option.to_list status @ Option.to_list setup)
      , draft_details ))
    else if narrow
    then (
      (* Wrap and scroll capture details without clipping the placement actions.
         The transcript, latest Task and composer are independent siblings. *)
      let scroll key_name ~max_height ?(min_height = 0.) children =
        View.column
          ~key:(key key_name)
          ~style:
            (style
               [ Max_height max_height
               ; Min_height (px min_height)
               ; Min_width (px 0.)
               ; Shrink 1.
               ; Overflow_y Scroll
               ; Gap (px 5.)
               ])
          children
      in
      let draft_details =
        if List.is_empty draft_details
        then []
        else
          [ scroll
              "studio-repl-draft-details"
              ~max_height:(Length.percent_exn 17.)
              draft_details
          ]
      in
      let chrome =
        if has_instance
        then (
          let full_row = px 44. in
          let ancillary =
            match Option.to_list status @ Option.to_list setup with
            | [] -> []
            | children ->
              [ View.column
                  ~style:
                    (style
                       [ Grow 1.
                       ; Min_width (px 0.)
                       ; Max_height full_row
                       ; Gap (px 4.)
                       ; Overflow_y Scroll
                       ])
                  children
              ]
          in
          [ scroll
              "studio-repl-capture"
              ~min_height:(if compact_dock then 41. else 63.)
              ~max_height:(px (if compact_dock then 44. else 92.))
              [ metadata ]
          ; View.row
              ~key:(key "studio-repl-action-row")
              ~style:
                (style (inert @ [ Gap (px 5.); Align_items Center; Justify_content End ]))
              (ancillary @ [ enter_header actions ])
          ])
        else
          [ scroll
              "studio-repl-controls"
              ~max_height:(Length.percent_exn 55.)
              (metadata :: (Option.to_list status @ Option.to_list setup))
          ; enter_header actions
          ]
      in
      chrome, draft_details)
    else
      ( enter_header
          (wrapped_row
             ~key:(key "studio-repl-header")
             ~properties:
               (inert
                @ [ Min_height (px 43.); Padding_bottom (px 5.); Justify_content End ])
             [ metadata; actions ])
        :: (Option.to_list status @ Option.to_list setup)
      , draft_details )
  in
  let glow =
    if expanded
    then
      Resources.repl_glow
        resources
        ~style:
          (style
             [ Position Absolute
             ; Top (px 0.)
             ; Left (px 0.)
             ; Width (Length.percent_exn 100.)
             ; Height (Length.percent_exn 100.)
             ])
      |> Option.to_list
    else []
  in
  let shortcuts =
    let bind ~key:name ~modifiers ~id ~label ~enabled action =
      let shortcut =
        Shortcut.create ~key:name ~modifiers ~text_input:Always ~priority:Override ()
        |> ok
      in
      Command.create
        ~id:(Command.Id.of_string id |> ok)
        ~label
        ~enabled
        ~shortcuts:[ shortcut ]
        ~on_invoke:(fun () -> on_action action)
        ()
      |> ok
    in
    [ bind
        ~key:"space"
        ~modifiers:[ Control ]
        ~id:"ochat.repl.complete"
        ~label:"Complete expression"
        ~enabled:(enabled && has_draft)
        Complete
    ]
    @
    match placement with
    | Expanded origin ->
      let label, destination =
        match origin with
        | Dock -> "Return to dock", Repl_placement.Docked
        | Tab -> "Return to tab", Repl_placement.Editor_tab
      in
      [ bind
          ~key:"escape"
          ~modifiers:[]
          ~id:"ochat.repl.return"
          ~label
          ~enabled:true
          (Move destination)
      ]
    | Hidden | Docked | Editor_tab -> []
  in
  let gap = px (if compact_dock then 2. else 5.) in
  let output =
    (* The log and optional controls can scroll without moving the latest Task
       or the retained composer. Keep the same native parent on resize. *)
    View.column
      ~key:(key "studio-repl-output")
      ~style:(style (grow @ [ Gap gap; Overflow_y Scroll ]))
      (chrome @ [ body ] @ draft_details)
  in
  View.column
    ~key:(key "studio-repl")
    ~style:
      (style
         ((if Repl_placement.visible placement then [] else [ Display Hidden ])
          @ grow
          @ [ Align_items Center; fill Dock_style.body ]))
    (glow
     @ [ View.command_scope
           ~key:(key "studio-repl-console-column")
           ~commands:(Command.Registry.create shortcuts |> ok)
           ~style:
             (style
                (grow
                 @ [ Width (Length.percent_exn 100.)
                   ; Max_width (px 1050.)
                   ; Padding_left (px inset)
                   ; Padding_right (px inset)
                   ; Padding_top
                       (px
                          (if compact_dock
                           then 3.
                           else if expanded
                           then 24.
                           else if Repl_placement.equal placement Editor_tab
                           then 16.
                           else 5.))
                   ; Padding_bottom
                       (px
                          (if compact_dock
                           then 5.
                           else if expanded
                           then 22.
                           else if Repl_placement.equal placement Editor_tab
                           then 18.
                           else 10.))
                   ; Gap gap
                   ; Overflow_y Hidden
                   ]))
           ([ output ] @ Option.to_list task @ Option.to_list composer)
       ])
;;
