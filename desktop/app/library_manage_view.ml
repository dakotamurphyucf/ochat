open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Theme = Desktop_theme
module Form = Library_organizer
module Runtime = Library_manage_runtime
module Status = Library_manage_status
open Library_manage_card

let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let key = Key.of_string_exn
let rgb = Color.rgb_exn
let solid value = Background.solid (rgb value)
let plum = 0xc5b0f5
let peach = 0xefbb96

let retention
      organizer
      form
      runtime
      (state : Status.presentation)
      resources
      ~appearance
      ~compact
  =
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
  let action kind ~available ~label ~token on_press =
    let action =
      button
        ~appearance
        resources
        ~compact
        ~enabled:(available && not state.busy)
        ~token
        ~label
        ~on_press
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
    action Archive ~available:can_archive ~label:"Archive session" ~token:icon (fun () ->
      Form.advance organizer form (Form.Confirm_archive row))
  in
  let actions =
    if row.archived
    then
      [ action
          Restore
          ~available:(Form.allows form Delete_sessions)
          ~label:"Restore session"
          ~token:icon
          (fun () -> Form.advance organizer form (Form.Confirm_restore row))
      ]
    else if resume_required
    then
      action
        Resume
        ~available:(Form.allows form Send_messages)
        ~label:"Resume eligibility"
        ~token:icon
        (fun () -> Form.advance organizer form (Form.Confirm_resume row))
      :: (if can_archive then [ archive () ] else [])
    else [ archive () ]
  in
  let actions =
    if Runtime.can_remove runtime
    then
      List.append
        actions
        [ action
            Remove
            ~available:true
            ~label:"Delete…"
            ~token:Resources.Icon.Trash
            (fun () -> Form.review_removal organizer form)
        ]
    else actions
  in
  panel
    [ heading
        resources
        icon
        peach
        (if row.archived then "Permanent deletion" else "Archive or delete")
    ; copy message
    ; View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) actions
    ]
;;

let sheet
      organizer
      form
      ~appearance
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
      ~library_appearance:appearance
      ~focus:(Focusable Tab_order.default)
      resources
      ~label:"Close session settings"
      ~on_press:(fun () -> Form.dismiss organizer)
  in
  let artwork =
    if Library_appearance.flat appearance
    then None
    else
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
           ; Background
               (Library_appearance.panel
                  appearance
                  (Theme.gradient ~angle:107. 0x343442 0x1c1d28))
           ; Border_bottom_width 1.
           ; Border_color
               (Library_appearance.compact_line appearance ~compact ~normal:Theme.line)
           ; Shrink 0.
           ])
      (List.map (Option.to_list artwork) ~f:(fun image ->
         View.with_key image (key "manage-header-art"))
       @ [ Library_style.emblem
             resources
             (if unavailable then Shield_alert else Inspector_sliders_horizontal)
             ~size:(if compact then 38. else 43.)
             ~glyph_size:22.
             ~tone:plum
         ; View.column
             ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 4.) ])
             (Library_style.heading (if compact then 19. else 22.) title :: subtitle)
         ; (if focus_close
            then View.with_key (focus_on_mount close) (key "manage-header-close-focus")
            else close)
         ])
  in
  let body =
    let scroll : Style.Property.t list =
      if unavailable
      then [ Shrink 0. ]
      else
        [ Max_height (px (Float.max 84. (height -. if compact then 110. else 121.)))
        ; Min_height (px 0.)
        ; Overflow_y Scroll
        ]
    in
    View.column
      ~key:(key (if unavailable then "unavailable-guidance" else "manage-settings"))
      ~style:
        (style
           ([ Style.Property.Padding (px (if compact then 12. else 18.))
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
         ; Border_color
             (Library_appearance.compact_line appearance ~compact ~normal:(rgb 0x525463))
         ; Background (solid 0x1c1d28)
         ; Overflow_x Hidden
         ; Overflow_y Hidden
         ])
    ~backdrop:
      (Library_appearance.backdrop
         appearance
         ~normal:(Color.rgba ~red:12 ~green:11 ~blue:24 ~alpha:166 |> Or_error.ok_exn))
    ~config
    ~on_dismiss:(fun _ -> Form.dismiss organizer)
    (Some (View.column [ header; body ]))
;;

let view
      organizer
      form
      runtime
      ~appearance
      ~library
      ~window
      ~layout
      ~resources
      ~name
      ~tags
  =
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
      ~appearance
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
      Library_manage_details.view
        organizer
        form
        runtime
        library
        resources
        state
        ~appearance
        ~compact
        ~name
        ~tags
    in
    let runtime_card =
      Library_manage_runtime_card.view
        resources
        runtime
        state
        ~appearance
        ~compact
        ~local
        ~view_security_state:(Form.allows form View_security_state)
    in
    let transcript =
      Library_transcript_card.view
        ~appearance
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
    let retention =
      retention organizer form runtime state resources ~appearance ~compact
    in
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
      then [ details; runtime_card; transcript; retention ]
      else [ columns details runtime_card; columns transcript retention ]
    in
    sheet
      organizer
      form
      ~appearance
      ~layout
      ~resources
      ~title:(if state.row.archived then "Archived session" else "Manage session")
      ~subtitle
      ~unavailable:false
      ~focus_close:
        ((not state.editable)
         && not
              (List.exists state.actions ~f:(function
                 | Status.Attach -> true
                 | _ -> false)))
      ~sections
;;
