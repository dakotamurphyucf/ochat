open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Form = Library_organizer
module Runtime = Library_manage_runtime
module Theme = Desktop_theme
module Input = Gpuio_eio.Text_input

let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let key = Key.of_string_exn
let rgb = Color.rgb_exn
let solid value = Background.solid (rgb value)
let plum = 0xc5b0f5
let mint = 0x9ad8cb
let peach = 0xefbb96

let panel children =
  View.column
    ~style:
      (style
         [ Grow 1.
         ; Padding (px 13.)
         ; Gap (px 10.)
         ; Radius 11.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (solid 0x201f2b)
         ])
    children
;;

let icon resources token size color =
  Resources.icon resources token ~size ~color:(rgb color) ()
;;

let copy ?(tone = Theme.Secondary) message =
  View.text
    ~style:
      (style
         (Theme.text_style ~size:12. ~weight:500 ~tone
          @ [ Width (pct 100.); Min_width (px 0.); White_space Normal ]))
    message
;;

let heading resources token tone title =
  View.row
    ~style:(style [ Align_items Center; Gap (px 7.) ])
    [ icon resources token 16. tone; Theme.text ~size:14. ~weight:650 title ]
;;

let button resources ~compact ~enabled ~token ~label ~on_press =
  View.button_with_content
    ~key:(key label)
    ~accessible_name:label
    ~disabled:(not enabled)
    ~style:(Theme.button_style ~kind:Default ~compact)
    ~on_click:on_press
    (View.row
       ~style:(style [ Align_items Center; Gap (px 6.) ])
       [ icon resources token 14. 0xc5c8d7; Theme.text ~size:12. label ])
  |> Or_error.ok_exn
;;

let runtime_action resources runtime ~compact ~enabled (action : Runtime.action) =
  let label, token =
    match action with
    | Attach -> "Attach to edit", Resources.Icon.Link
    | Detach -> "Detach", Unplug
    | Start -> "Start session", Power
    | Stop -> "Stop session", Power
    | Reload -> "Check status", Refresh_cw
    | Check_receipt -> "Check original receipt", Refresh_cw
  in
  button resources ~compact ~enabled ~token ~label ~on_press:(fun () ->
    Runtime.act runtime action)
;;

let connection_text = function
  | Runtime.Attached -> "Attached", Theme.Success
  | Read_only -> "Attached · read only", Secondary
  | Detached -> "Detached", Secondary
  | Disconnected -> "Disconnected", Attention
  | Unavailable -> "Unavailable", Attention
  | Checking -> "Checking…", Secondary
;;

let session_text (row : P.Session_catalog.t) =
  if row.archived
  then "Archived", Theme.Attention
  else if
    P.Session_lifecycle.Result.Admission.equal row.admission Explicit_resume_required
  then "Resume required", Attention
  else (
    match row.session.desired_state with
    | Running -> "Running", Success
    | Stopped -> "Stopped", Secondary)
;;

let activity_text (session : P.Session.t) =
  match session.observed_state with
  | Waiting_for_permission _ -> "Waiting for approval", Theme.Attention
  | Running_turn _ -> "Turn running", Success
  | Compacting _ -> "Compacting", Success
  | Queued_for_slot -> "Queued for capacity", Attention
  | Starting -> "Starting", Attention
  | Recovering -> "Recovering", Attention
  | Stopping -> "Stopping", Attention
  | Failed _ -> "Needs attention", Attention
  | Idle | Stopped ->
    if Option.is_some session.active_operation
    then "Turn running", Success
    else "Idle", Primary
;;

let fact label (value, tone) ~last =
  View.row
    ~style:
      (style
         ([ Style.Property.Padding_top (px 5.)
          ; Padding_bottom (px 5.)
          ; Gap (px 5.)
          ; Align_items Center
          ; Justify_content Space_between
          ]
          @ if last then [] else [ Border_bottom_width 1.; Border_color Theme.line ]))
    [ Theme.text ~size:11. ~tone:Secondary label
    ; View.row
        ~style:(style [ Align_items Center; Gap (px 5.) ])
        [ View.row
            ~style:
              (style
                 [ Width (px 5.)
                 ; Height (px 5.)
                 ; Radius 3.
                 ; Background (Background.solid (Theme.color tone))
                 ])
            []
        ; Theme.text ~size:12. ~weight:600 ~tone value
        ]
    ]
;;

let focus_on_mount child =
  View.focus_scope
    ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:false ())
    [ child ]
;;

let runtime_card resources runtime (state : Runtime.presentation) ~compact ~local =
  let message =
    match state.connection with
    | Disconnected -> "Reconnect to edit these details."
    | Read_only -> "Browsing only on this host."
    | _ when state.browse_only -> "Browsing only on this host."
    | _ when state.row.archived -> "Restore the session to allow resume."
    | _
      when P.Session_lifecycle.Result.Admission.equal
             state.row.admission
             Explicit_resume_required ->
      "Allow resume before attaching or starting this session."
    | _ when local ->
      "Quitting ends local work. Saved sessions remain available when you reopen the app."
    | _ -> "This session runs on its named host. Quitting disconnects this app."
  in
  let actions =
    state.actions
    |> List.filter ~f:(function
      | Runtime.Attach -> false
      | _ -> true)
    |> List.sort ~compare:(fun a b ->
      Int.compare
        (match a with
         | Runtime.Detach -> 1
         | _ -> 0)
        (match b with
         | Runtime.Detach -> 1
         | _ -> 0))
    |> List.map ~f:(fun action ->
      let button =
        runtime_action resources runtime ~compact ~enabled:(not state.busy) action
      in
      match action, state.error with
      | Runtime.Detach, Some { code = Conflict; retryable = true; message; _ }
        when String.equal message "Your attachment is still open. Retry detach." ->
        focus_on_mount button
      | _ -> button)
  in
  panel
    ([ heading resources Activity mint "Runtime"
     ; View.column
         ~style:
           (style
              [ Padding_top (px 3.)
              ; Padding_bottom (px 3.)
              ; Padding_left (px 9.)
              ; Padding_right (px 9.)
              ; Radius 8.
              ; Border_width 1.
              ; Border_color Theme.line
              ; Background (solid 0x16171f)
              ])
         [ fact "Connection" (connection_text state.connection) ~last:false
         ; fact "Session" (session_text state.row) ~last:false
         ; fact "Activity" (activity_text state.row.session) ~last:true
         ]
     ; copy message
     ]
     @ Option.to_list
         (Option.map state.error ~f:(fun error -> copy ~tone:Attention error.message))
     @ [ View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) actions ])
;;

let details
      organizer
      form
      runtime
      library
      resources
      (state : Runtime.presentation)
      ~compact
      ~name
      ~tags
  =
  let working = state.busy || Form.working form in
  let input label field text kind =
    let width : Style.Property.t =
      if compact
      then Width (pct 100.)
      else
        Grow
          (match kind with
           | `Name -> 1.3
           | `Tags -> 1.)
    in
    let caption =
      View.row
        ~style:(style [ Align_items Center; Gap (px 5.); Wrap Wrap ])
        (Theme.text ~size:12. ~weight:620 label
         ::
         (match kind with
          | `Name -> []
          | `Tags -> [ Theme.text ~size:11. ~tone:Secondary "Comma-separated" ]))
    in
    let editor =
      Input.view
        field
        ~style:
          (Style.merge
             [ Library_organizer_content.input_style
             ; style [ Font_size 13.; Height (px (if compact then 40. else 36.)) ]
             ])
        ~initial_text:text
        ~on_event:(function
          | Text_input.Event.Changed snapshot
            when Option.is_none (Text_input.Snapshot.composition snapshot) ->
            Form.edit_text organizer form kind (Text_input.Snapshot.text snapshot)
          | _ -> Bonsai.Effect.Ignore)
    in
    let editor =
      match kind with
      | `Name
        when Runtime.focus_reviewed_name runtime
             && Option.is_none (Form.return_to_retention form) -> focus_on_mount editor
      | `Name | `Tags -> editor
    in
    View.column
      ~style:(style [ width; Basis (px 0.); Min_width (px 0.); Gap (px 5.) ])
      [ caption; editor ]
  in
  let workspace =
    Option.bind (Library_browser.view library) ~f:(fun view ->
      Library_labels.workspace view state.row.session)
  in
  let attachment =
    List.find state.actions ~f:(function
      | Runtime.Attach -> true
      | _ -> false)
    |> Option.map ~f:(fun attach ->
      runtime_action resources runtime ~compact ~enabled:(not working) attach
      |> focus_on_mount)
  in
  let no_edit =
    match state.connection with
    | _ when state.browse_only -> [ copy "Browsing only on this host." ]
    | Disconnected -> [ copy "Reconnect to edit these details." ]
    | _ -> []
  in
  let submit () =
    let open Bonsai.Effect.Let_syntax in
    let%bind name = Input.read_snapshot name in
    let%bind tags = Input.read_snapshot tags in
    match name, tags with
    | Ok name, Ok tags
      when Option.is_none (Text_input.Snapshot.composition name)
           && Option.is_none (Text_input.Snapshot.composition tags) ->
      Form.save_details
        organizer
        form
        ~name:(Text_input.Snapshot.text name)
        ~tags:(Text_input.Snapshot.text tags)
    | _ -> Bonsai.Effect.Ignore
  in
  panel
    ([ View.row
         ~style:
           (style
              [ Align_items Center
              ; Justify_content Space_between
              ; Gap (px 6.)
              ; Wrap Wrap
              ])
         (heading resources Pencil plum "Session details" :: Option.to_list attachment)
     ; (if compact then View.column else View.row)
         ~style:(style [ Direction (if compact then Column else Row); Gap (px 8.) ])
         [ input "Session name" name (Form.initial_name form) `Name
         ; input "Tags" tags (Form.initial_tags form) `Tags
         ]
     ]
     @ Library_organizer_content.membership
         ~editable:state.can_organize
         organizer
         library
         form
     @ no_edit
     @ (if state.saved then [ copy ~tone:Success "Details saved." ] else [])
     @ [ View.row
           ~style:
             (style
                [ Padding_top (px 8.)
                ; Border_top_width 1.
                ; Border_color Theme.line
                ; Justify_content Space_between
                ; Align_items Center
                ; Gap (px 8.)
                ; Wrap Wrap
                ])
           [ View.row
               ~style:(style [ Gap (px 5.); Align_items Center ])
               (Option.value_map workspace ~default:[] ~f:(fun workspace ->
                  [ icon resources Workspace 13. 0xc5c8d7
                  ; Theme.text ~size:12. ~tone:Secondary workspace
                  ]))
           ; Theme.button
               ~kind:Primary_button
               ~compact
               ~enabled:(state.editable && not working)
               ~label:"Save details"
               ~on_press:submit
               ()
           ]
       ])
;;

let retention organizer form (state : Runtime.presentation) resources ~compact =
  let row = state.row in
  let icon = Resources.Icon.History in
  let resume_required =
    P.Session_lifecycle.Result.Admission.equal row.admission Explicit_resume_required
  in
  let archive_path = Library_mutations.archive_path row in
  let can_archive =
    Form.allows form Delete_sessions
    &&
    match archive_path with
    | Some Attached -> state.editable
    | Some Retained -> Form.supports form P.Session_lifecycle.Retained_delete.feature
    | None -> false
  in
  let message =
    if row.archived
    then "Restore this saved session to allow resume."
    else if resume_required
    then "Allow this restored session to run again."
    else if Option.is_none archive_path
    then "Stop the session to archive it."
    else if not state.editable
    then "Attach to archive this stopped session."
    else "Keep this stopped session and its transcript in the archive."
  in
  let action kind ~available ~label page =
    let action =
      button
        resources
        ~compact
        ~enabled:(available && not state.busy)
        ~token:icon
        ~label
        ~on_press:(fun () -> Form.advance organizer form page)
    in
    if
      available
      && Option.exists
           (Form.return_to_retention form)
           ~f:(Form.equal_retention_action kind)
    then focus_on_mount action
    else action
  in
  let archive () =
    action
      Archive
      ~available:can_archive
      ~label:"Archive session"
      (Form.Confirm_archive row)
  in
  let actions =
    if row.archived
    then
      [ action
          Restore
          ~available:(Form.allows form Delete_sessions)
          ~label:"Restore session"
          (Form.Confirm_restore row)
      ]
    else if resume_required
    then
      action
        Resume
        ~available:(Form.allows form Send_messages)
        ~label:"Resume eligibility"
        (Form.Confirm_resume row)
      :: (if can_archive then [ archive () ] else [])
    else [ archive () ]
  in
  panel
    [ heading
        resources
        icon
        peach
        (if row.archived then "Retention" else "Archive or delete")
    ; copy message
    ; View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) actions
    ]
;;

let sheet
      organizer
      form
      ~layout
      ~resources
      ~title
      ~subtitle
      ~unavailable
      ~focus_close
      ~sections
  =
  let width = Workbench.Layout.width layout in
  let compact = Float.(width <= 580.) in
  let height = Workbench.Layout.height layout in
  let width = Float.min (if unavailable then 514. else 748.) (width -. 32.) in
  let close =
    Confirmation_sheet.close_control
      ~focus:(Focusable Tab_order.default)
      resources
      ~label:"Close session settings"
      ~on_press:(fun () -> Form.dismiss organizer)
  in
  let artwork =
    Resources.manage_header_dots
      resources
      ~style:
        (style
           [ Position Absolute
           ; Right (px 0.)
           ; Top (px 0.)
           ; Width (px (if compact then 136. else 264.))
           ; Height (pct 100.)
           ; Pointer_events false
           ])
  in
  let header =
    View.row
      ~style:
        (style
           [ Align_items Center
           ; Overflow_x Hidden
           ; Overflow_y Hidden
           ; Gap (px (if compact then 9. else 14.))
           ; Padding_top (px (if compact then 16. else 21.))
           ; Padding_bottom (px (if compact then 16. else 21.))
           ; Padding_left (px (if compact then 12. else 23.))
           ; Padding_right (px (if compact then 12. else 23.))
           ; Background (Theme.gradient ~angle:107. 0x343442 0x1c1d28)
           ; Border_bottom_width 1.
           ; Border_color Theme.line
           ; Shrink 0.
           ])
      (Option.to_list artwork
       @ [ Library_style.emblem
             resources
             (if unavailable then Shield_alert else Inspector_sliders_horizontal)
             ~size:(if compact then 38. else 43.)
             ~glyph_size:22.
             ~tone:plum
         ; View.column
             ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 4.) ])
             (Library_style.heading (if compact then 19. else 22.) title :: subtitle)
         ; (if focus_close then focus_on_mount close else close)
         ])
  in
  let body =
    let scroll =
      if unavailable
      then [ Shrink 0. ]
      else
        [ Max_height (px (Float.max 84. (height -. if compact then 110. else 121.)))
        ; Min_height (px 0.)
        ; Overflow_y Scroll
        ]
    in
    View.column
      ~style:
        (style
           ([ Padding (px (if compact then 12. else 18.))
            ; Padding_top (px 14.)
            ; Gap (px 10.)
            ]
            @ scroll))
      sections
  in
  let config = Overlay.Config.create ~label:title ~width () |> Or_error.ok_exn in
  View.dialog
    ~key:(key ("manage-session-" ^ Form.Form_id.to_string (Form.id form)))
    ~style:
      (style
         [ Width (px width)
         ; Padding (px 0.)
         ; Max_height (if compact then px (Float.max 120. (height -. 28.)) else pct 92.)
         ; Radius 19.
         ; Border_width 1.
         ; Border_color (rgb 0x525463)
         ; Background (solid 0x1c1d28)
         ; Overflow_x Hidden
         ; Overflow_y Hidden
         ])
    ~backdrop:(Color.rgba ~red:12 ~green:11 ~blue:24 ~alpha:166 |> Or_error.ok_exn)
    ~config
    ~on_dismiss:(fun _ -> Form.dismiss organizer)
    (Some (View.column [ header; body ]))
;;

let view organizer form runtime ~library ~window ~layout ~resources ~name ~tags =
  let state = Runtime.presentation runtime in
  let compact = Float.(Workbench.Layout.width layout <= 580.) in
  match state.connection with
  | Unavailable ->
    let message =
      match state.error with
      | Some { code = Session_not_found; _ } ->
        "This session is no longer in the catalog."
      | Some { code = Conflict; _ } ->
        "This session changed. Open its current row in Library."
      | Some _ | None -> "Verify the saved host and account to inspect this session."
    in
    sheet
      organizer
      form
      ~layout
      ~resources
      ~title:"Session unavailable"
      ~subtitle:[]
      ~unavailable:true
      ~focus_close:true
      ~sections:[ copy message ]
  | _ ->
    let subtitle, local =
      match Library_browser.host library with
      | Some (name, local, _) ->
        let host =
          View.row
            ~style:(style [ Align_items Center; Gap (px 4.) ])
            [ icon resources (if local then Laptop else Server) 13. plum
            ; Theme.text ~size:12. ~tone:Secondary name
            ]
        in
        ( [ (if compact then View.column else View.row)
              ~style:
                (style
                   [ Direction (if compact then Column else Row); Gap (px 5.); Wrap Wrap ])
              [ Theme.text
                  ~size:12.
                  ~weight:600
                  (Library_organizer_content.session_name state.row)
              ; host
              ]
          ]
        , local )
      | None -> [], false
    in
    let details =
      details organizer form runtime library resources state ~compact ~name ~tags
    in
    let runtime = runtime_card resources runtime state ~compact ~local in
    let transcript =
      Library_transcript_card.view
        ~resources
        ~compact
        ~enabled:((not (Form.working form)) && Form.allows form View_session_transcript)
        ~permitted:(Form.allows form View_session_transcript)
        ~exported:(Form.exported form)
        ~on_export:(fun () -> Form.export organizer form ~window)
    in
    let transcript =
      match Form.error form with
      | None -> transcript
      | Some error ->
        View.column
          ~style:(style [ Gap (px 5.) ])
          [ transcript; copy ~tone:Attention error.message ]
    in
    let retention = retention organizer form state resources ~compact in
    let columns left right =
      let stretch ratio child =
        View.column
          ~style:(style [ Grow ratio; Basis (px 0.); Min_width (px 0.) ])
          [ child ]
      in
      View.row
        ~style:(style [ Gap (px 10.); Align_items Stretch ])
        [ stretch 1.4 left; stretch 1. right ]
    in
    let sections =
      if compact
      then [ details; runtime; transcript; retention ]
      else [ columns details runtime; columns transcript retention ]
    in
    sheet
      organizer
      form
      ~layout
      ~resources
      ~title:(if state.row.archived then "Archived session" else "Manage session")
      ~subtitle
      ~unavailable:false
      ~focus_close:
        ((not state.editable)
         && not
              (List.exists state.actions ~f:(function
                 | Runtime.Attach -> true
                 | _ -> false)))
      ~sections
;;
