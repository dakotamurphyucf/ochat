open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme
module Form = Library_organizer
module Runtime = Library_manage_runtime
module Status = Library_manage_status
module Input = Gpuio_eio.Text_input
open Library_manage_card

let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let plum = 0xc5b0f5

let view
      organizer
      form
      runtime
      library
      resources
      (state : Status.presentation)
      ~appearance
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
             [ Library_organizer_content.input_style appearance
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
      | Status.Attach -> true
      | _ -> false)
    |> Option.map ~f:(fun attach ->
      button
        ~appearance
        resources
        ~compact
        ~enabled:(not working)
        ~token:Link
        ~label:"Attach to edit"
        ~on_press:(fun () -> Runtime.act runtime attach)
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
     @ (if Form.allows form View_organization
        then
          Library_organizer_content.membership
            ~appearance
            ~editable:state.can_organize
            organizer
            library
            form
        else [ copy "This approval cannot view projects or collections." ])
     @ no_edit
     @ (if state.saved then [ copy ~tone:Success "Details saved." ] else [])
     @ [ View.row
           ~style:
             (style
                [ Padding_top (px 8.)
                ; Border_top_width 1.
                ; Border_color
                    (Library_appearance.compact_line
                       appearance
                       ~compact
                       ~normal:Theme.line)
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
           ; Library_appearance.button
               appearance
               ~kind:Primary_button
               ~compact
               ~enabled:(state.editable && not working)
               ~label:"Save details"
               ~on_press:submit
               ()
           ]
       ])
;;
