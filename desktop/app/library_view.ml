open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Browser = Library_browser
module Theme = Desktop_theme
module Pages = Library_pages

let px = Length.px_exn
let pct = Length.percent_exn
let key = Key.of_string_exn
let style = Style.create_exn
let solid color = Style.Property.Background (Background.solid color)
let rgb = Color.rgb_exn

let heading size title =
  View.with_accessibility
    (Theme.text ~size ~weight:675 title)
    (Accessibility.create ~role:(Heading 2) () |> Or_error.ok_exn)
  |> Or_error.ok_exn
;;

let paragraph message = Theme.text ~size:13. ~tone:Secondary message

let button ?disabled ?kind ~label on_press =
  Theme.button ?enabled:(Option.map disabled ~f:not) ?kind ~label ~on_press ()
;;

let panel children =
  View.column
    ~style:
      (style
         [ Padding (px 14.)
         ; Gap (px 9.)
         ; Radius 10.
         ; Border_width 1.
         ; Border_color Theme.line
         ; solid (rgb 0x201f2b)
         ])
    children
;;

let page_items = function
  | Pages.Ready page | Loading (Some page) | Failed { last_authorized = Some page; _ } ->
    page.items
  | Unloaded | Loading None | Failed { last_authorized = None; _ } -> []
;;

let error_view (error : P.Error.t) = Theme.text ~size:13. ~tone:Danger error.message

let page_feedback ~empty state =
  match state with
  | Pages.Unloaded | Loading None -> [ paragraph "Checking the runtime…" ]
  | Pages.Loading (Some _) -> [ paragraph "Refreshing…" ]
  | Pages.Failed { error; _ } -> [ error_view error ]
  | Pages.Ready { items = []; _ } -> [ paragraph empty ]
  | Pages.Ready _ -> []
;;

let filters t active =
  [ Browser.All, "All"
  ; Running, "Running"
  ; Needs_input, "Needs input"
  ; Archived, "Archived"
  ]
  |> List.map ~f:(fun (filter, label) ->
    let selected = Browser.equal_filter active filter in
    let normal =
      style
        ([ Style.Property.Min_height (px 34.)
         ; Padding (px 8.)
         ; Padding_left (px 10.)
         ; Padding_right (px 10.)
         ; Radius 5.
         ; Font_size 12.
         ; Font_weight 650
         ; Foreground (Theme.color (if selected then Primary else Secondary))
         ; solid (rgb (if selected then 0x28243a else 0x161721))
         ]
         @
         if selected then [ Border_bottom_width 2.; Border_color (rgb 0xad97f2) ] else []
        )
      |> fun style -> Style.with_state_exn style Hovered [ solid (rgb 0x2d3040) ]
    in
    View.button
      ~key:(key ("session-filter-" ^ label))
      ~style:normal
      ~on_click:(fun () -> Browser.filter t filter)
      label)
;;

let status (row : P.Session_catalog.t) =
  if row.archived
  then Theme.Secondary, "Archived"
  else if
    P.Session_lifecycle.Result.Admission.equal row.admission Explicit_resume_required
  then Theme.Attention, "Resume required"
  else (
    match row.session.observed_state with
    | Running_turn _ -> Theme.Success, "Running"
    | Waiting_for_permission _ -> Attention, "Needs input"
    | Queued_for_slot -> Secondary, "Queued"
    | Starting | Recovering -> Secondary, "Starting"
    | Idle -> Success, "Ready"
    | Compacting _ -> Secondary, "Compacting"
    | Stopping -> Secondary, "Stopping"
    | Stopped -> Secondary, "Stopped"
    | Failed _ -> Danger, "Failed")
;;

let session_name (session : P.Session.t) =
  Option.value session.spec.display_name ~default:(P.Id.Session.to_string session.id)
;;

let fixed_column ~minimum child =
  View.row ~style:(style [ Basis (pct 15.); Min_width (px minimum); Shrink 0. ]) [ child ]
;;

let table_header () =
  let header label = Theme.text ~size:12. ~weight:600 ~tone:Secondary label in
  View.row
    ~style:
      (style
         [ Min_height (px 31.)
         ; Padding_left (px 9.)
         ; Padding_right (px 9.)
         ; Gap (px 11.)
         ; Align_items Center
         ; Radius 6.
         ; solid (rgb 0x1c1e27)
         ])
    [ View.row ~style:(style [ Grow 1.; Min_width (px 0.) ]) [ header "Session" ]
    ; fixed_column ~minimum:97. (header "Host")
    ; fixed_column ~minimum:98. (header "Status")
    ; View.row ~style:(style [ Width (px 34.); Shrink 0. ]) []
    ]
;;

let session_metadata (session : P.Session.t) =
  let values =
    [ (match session.spec.prompt with
       | Catalog id -> Some (P.Id.Prompt_definition.to_string id)
       | Local_path path -> Some (Filename.basename path)
       | Generated _ -> Some "Generated agent")
    ; Option.map session.prompt_revision ~f:(fun id ->
        P.Id.Prompt_revision.to_string id |> fun text -> String.prefix text 13)
    ; (match session.spec.workspace with
       | Configured id -> Some (P.Id.Workspace_definition.to_string id)
       | Current | Local_path _ -> None)
    ]
  in
  List.filter_opt values |> String.concat ~sep:" · "
;;

let session_row ~compact ~resources ~host_name ~server ~open_session ~manage row =
  let session = row.P.Session_catalog.session in
  let name = session_name session in
  let id = P.Id.Session.to_string session.id in
  let tone, label = status row in
  let title =
    View.text
      ~style:
        (style
           (Theme.text_style ~size:15. ~weight:610 ~tone:Primary
            @ [ Min_width (px 0.); White_space Normal ]))
      name
  in
  let metadata = session_metadata session in
  let body =
    View.row
      ~style:(style [ Width (pct 100.); Align_items Center; Gap (px 10.) ])
      [ View.row
          ~style:
            (style
               [ Width (px 32.)
               ; Height (px 33.)
               ; Shrink 0.
               ; Radius 8.
               ; Border_width 1.
               ; Border_color (rgb 0x535174)
               ; solid (rgb 0x2b283c)
               ; Align_items Center
               ; Justify_content Center
               ])
          [ Resources.icon resources Messages ~size:17. ~color:(Theme.color Accent) () ]
      ; View.column
          ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 2.) ])
          (title
           ::
           (if String.is_empty metadata
            then []
            else
              [ View.text
                  ~style:
                    (style
                       (Theme.text_style ~size:12.5 ~weight:500 ~tone:Secondary
                        @ [ Min_width (px 0.)
                          ; White_space No_wrap
                          ; Text_overflow Ellipsis
                          ]))
                  metadata
              ]))
      ]
  in
  let main =
    match open_session with
    | Some open_session
      when (not row.archived)
           && P.Session_lifecycle.Result.Admission.equal row.admission Automatic ->
      let base =
        style
          [ Display Flex
          ; Grow 1.
          ; Min_width (px 0.)
          ; Min_height (px 44.)
          ; Padding (px 3.)
          ; Radius 6.
          ; solid (rgb 0x161721)
          ]
        |> fun style ->
        Style.with_state_exn style Hovered [ solid (rgb 0x1d1f29) ]
        |> fun style -> Style.with_state_exn style Focused [ solid (rgb 0x22232e) ]
      in
      View.button_with_content
        ~key:(key ("open-session-" ^ id))
        ~accessible_name:name
        ~style:base
        ~on_click:(fun () ->
          let reference = P.Session_ref.create ~server_id:server ~session_id:session.id in
          open_session reference)
        body
      |> Or_error.ok_exn
    | _ -> View.row ~style:(style [ Grow 1.; Min_width (px 0.) ]) [ body ]
  in
  let menu_style =
    Style.merge
      [ Theme.button_style ~kind:Quiet ~compact:false
      ; style [ Width (px 34.); Height (px 34.); Shrink 0.; Padding (px 0.) ]
      ]
  in
  let controls =
    match manage with
    | None -> View.row ~style:(style [ Width (px 34.); Shrink 0. ]) []
    | Some manage ->
      View.button_with_content
        ~key:(key ("manage-session-" ^ id))
        ~accessible_name:("Manage " ^ name)
        ~style:menu_style
        ~on_click:(fun () -> manage row)
        (Theme.text ~size:16. ~weight:630 "⋯")
      |> Or_error.ok_exn
  in
  let host =
    View.row
      ~style:(style [ Gap (px 6.); Align_items Center ])
      [ Resources.icon
          resources
          (if String.equal host_name "This Mac" then Laptop else Server)
          ~size:13.
          ~color:(Theme.color Secondary)
          ()
      ; Theme.text ~size:12.5 ~weight:540 ~tone:Secondary host_name
      ]
  in
  let status =
    View.row
      ~style:(style [ Gap (px 6.); Align_items Center ])
      [ View.row
          ~style:
            (style [ Width (px 6.); Height (px 6.); Radius 3.; solid (Theme.color tone) ])
          []
      ; Theme.text ~size:12.5 ~weight:540 ~tone label
      ]
  in
  let details =
    if compact
    then
      [ View.column
          ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 2.) ])
          [ main
          ; View.row
              ~style:(style [ Padding_left (px 45.); Gap (px 10.); Align_items Center ])
              [ host; status ]
          ]
      ]
    else [ main; fixed_column ~minimum:97. host; fixed_column ~minimum:98. status ]
  in
  View.row
    ~key:(key ("library-session-" ^ id))
    ~style:
      (style
         [ Gap (px 11.)
         ; Min_height (px 56.)
         ; Padding (px 5.)
         ; Padding_left (px 9.)
         ; Padding_right (px 9.)
         ; Border_top_width 1.
         ; Border_color Theme.line
         ; Align_items Center
         ])
    (details @ [ controls ])
;;

let search_text snippet =
  let text = P.Search_snippet.text snippet in
  let prefix = if P.Search_snippet.truncated_before snippet then "…" else "" in
  let suffix = if P.Search_snippet.truncated_after snippet then "…" else "" in
  prefix ^ text ^ suffix
;;

let hit_row t hit =
  let source = P.Search_hit.snippet hit in
  let snippet = search_text source in
  let start =
    P.Search_snippet.highlight_start source
    + if P.Search_snippet.truncated_before source then String.length "…" else 0
  in
  let content =
    let open Or_error.Let_syntax in
    let%bind span =
      Result.map_error
        (Text_content.Span.create
           ~start_byte:start
           ~end_byte:(start + P.Search_snippet.highlight_length source)
           ~foreground:(Theme.color Accent))
        ~f:Fn.id
    in
    Text_content.create ~spans:[ span ] snippet
  in
  let text =
    match content with
    | Error _ -> paragraph snippet
    | Ok content ->
      View.styled_text
        ~style:
          (style
             (Theme.text_style ~size:13. ~weight:500 ~tone:Secondary
              @ [ Width (pct 100.); Min_width (px 0.); White_space Normal ]))
        content
  in
  View.button_with_content
    ~accessible_name:("Preview match: " ^ snippet)
    ~style:
      (style
         [ Display Flex
         ; Width (pct 100.)
         ; Padding (px 8.)
         ; Border_top_width 1.
         ; Border_color Theme.line
         ])
    ~on_click:(fun () -> Browser.preview t hit)
    text
  |> Or_error.ok_exn
;;

let context_view t (data : Browser.hit) ~open_at =
  let target = P.Search_hit.history_id data.hit in
  let entries =
    List.map data.context ~f:(fun entry ->
      let selected =
        P.History.Id.equal target (P.Search_navigation.Entry.history_id entry)
      in
      let text = P.Search_navigation.Entry.text entry in
      let text = if P.Search_navigation.Entry.truncated entry then text ^ "…" else text in
      Theme.text
        ~size:13.
        ~tone:(if selected then Accent else Secondary)
        ~weight:(if selected then 640 else 500)
        text)
  in
  panel
    ([ heading 17. "Conversation context" ]
     @ entries
     @ [ View.row
           ~style:(style [ Gap (px 8.); Wrap Wrap ])
           ([ button ~label:"Close context" (fun () -> Browser.close_context t) ]
            @ List.map (Option.to_list open_at) ~f:(fun open_session ->
              button ~label:"Open in conversation" ~kind:Primary_button (fun () ->
                Browser.open_hit t data.hit ~open_session)))
       ])
;;

let paging t (state : Browser.presentation) =
  View.row
    ~style:(style [ Align_items Center; Justify_content Space_between; Gap (px 7.) ])
    [ button
        ~disabled:(not (state.restart || state.previous))
        ~label:(if state.restart then "First" else "Previous")
        (fun () -> Browser.move t (if state.restart then First else Previous))
    ; paragraph ("Page " ^ Int.to_string state.page_number)
    ; button ~disabled:(not state.next) ~label:"Next" (fun () -> Browser.move t Next)
    ]
;;

let permission_request
      t
      ~resources
      ~server
      ~host_name
      ~open_session
      (state : Browser.presentation)
  =
  match state.filter, state.results, open_session, state.sessions with
  | Browser.All, Sessions_page, Some open_session, Pages.Ready page ->
    let waiting =
      List.filter page.items ~f:(fun row -> String.equal (snd (status row)) "Needs input")
    in
    (match waiting with
     | [] -> None
     | row :: rest ->
       let name = session_name row.session in
       let reference =
         P.Session_ref.create ~server_id:server ~session_id:row.session.id
       in
       let other =
         match rest with
         | [] -> []
         | _ ->
           [ button ~kind:Quiet ~label:"See requests on this runtime" (fun () ->
               Browser.filter t Needs_input)
           ]
       in
       Some
         (View.column
            ~style:
              (style
                 [ Min_height (px 147.)
                 ; Padding (px 16.)
                 ; Gap (px 6.)
                 ; Radius 12.
                 ; Border_width 1.
                 ; Border_color (rgb 0x5e485b)
                 ; Background (Theme.gradient ~angle:110. 0x34273a 0x292539)
                 ])
            [ View.row
                ~style:
                  (style
                     [ Gap (px 7.)
                     ; Align_items Center
                     ; Justify_content Space_between
                     ; Wrap Wrap
                     ])
                [ Resources.icon
                    resources
                    Circle_alert
                    ~size:14.
                    ~color:(Theme.color Attention)
                    ()
                ; Theme.text ~size:12. ~weight:700 ~tone:Attention "Needs your input"
                ; Theme.text ~size:12. ~tone:Secondary host_name
                ]
            ; heading 23. name
            ; paragraph "A permission request is waiting in this conversation."
            ; View.row
                ~style:(style [ Gap (px 8.); Wrap Wrap ])
                (button ~label:"Review request" (fun () -> open_session reference)
                 :: other)
            ]))
  | _ -> None
;;

let group_tone = function
  | Browser.Project _ | Sessions -> 0xc5b0f5
  | Collection value ->
    let hash =
      String.fold (P.Id.Collection.to_string value) ~init:0 ~f:(fun acc ch ->
        ((31 * acc) + Char.to_int ch) land 3)
    in
    [| 0x9ad8cb; 0xefbb96; 0xc5b0f5; 0xacc5f7 |].(hash)
;;

let blend from toward alpha =
  List.fold [ 16; 8; 0 ] ~init:0 ~f:(fun combined shift ->
    let channel color = (color lsr shift) land 255 in
    let interpolated =
      ((channel from * (100 - alpha)) + (channel toward * alpha)) / 100
    in
    combined lor (interpolated lsl shift))
;;

let collection_cover ~resources ~layout ~name ~host_name ~tone ~manage =
  let width = Workbench.Layout.width layout in
  let compact = Workbench.Layout.compact layout in
  let emblem_size = if compact then 43. else 62. in
  let image =
    View.row
      ~style:
        (style
           [ Width (px emblem_size)
           ; Height (px emblem_size)
           ; Shrink 0.
           ; Border_width 1.
           ; Border_color (rgb (blend 0x363849 tone 38))
           ; Background
               (Theme.gradient
                  ~angle:145.
                  (blend 0x1d1f2b tone 20)
                  (blend 0x1d1f2b tone 6))
           ; Radius (if compact then 10. else 15.)
           ; Justify_content Center
           ; Align_items Center
           ])
      [ Resources.icon
          resources
          Inspector_layers
          ~size:(if compact then 22. else 28.)
          ~color:(rgb tone)
          ()
      ]
  in
  let text =
    View.column
      ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 3.) ])
      [ heading (Float.clamp_exn (width *. 0.0285) ~min:28. ~max:37.) name
      ; View.text
          ~style:
            (style
               (Theme.text_style ~size:13. ~weight:500 ~tone:Secondary
                @ [ Foreground (rgb (blend 0xbbc0d1 tone 60)); White_space Normal ]))
          ("Collection · " ^ host_name)
      ]
  in
  let button =
    Option.map manage ~f:(fun on_click ->
      let button_style =
        Style.merge
          [ Theme.button_style ~kind:Default ~compact
          ; style
              [ Min_height (px 34.)
              ; Padding_left (px 10.)
              ; Padding_right (px 10.)
              ; Border_color (rgb (blend 0x363849 tone 31))
              ; solid (rgb (blend 0x1d1f2b tone 11))
              ]
          ]
      in
      View.button_with_content
        ~key:(key "manage-library-collection")
        ~style:button_style
        ~accessible_name:"Manage collection"
        ~on_click
        (View.row
           ~style:(style [ Gap (px 7.); Align_items Center ])
           [ Resources.icon
               resources
               Inspector_sliders_horizontal
               ~size:14.
               ~color:(rgb tone)
               ()
           ; View.text
               ~style:
                 (style
                    (Theme.text_style ~size:12. ~weight:610 ~tone:Primary
                     @ [ Foreground (rgb (blend 0xf5f3fb tone 57)) ]))
               "Manage collection"
           ])
      |> Or_error.ok_exn)
  in
  let body =
    View.row
      ~style:
        (style
           [ Grow 1.
           ; Min_width (px 0.)
           ; Align_items Center
           ; Gap (px (if compact then 12. else 19.))
           ])
      [ image; text ]
  in
  let size = if compact then 14. else 26. in
  let layout = if compact then View.column else View.row in
  layout
    ~style:
      (style
         [ Min_height (px (if compact then 106. else 138.))
         ; Gap (px (if compact then 12. else 19.))
         ; Padding (px size)
         ; Radius 14.
         ; Border_width 1.
         ; Border_color (rgb (blend 0x343645 tone 26))
         ; Background (Theme.gradient ~angle:108. (blend 0x24242e tone 15) 0x1b1b24)
         ; Align_items (if compact then Start else Center)
         ])
    (body :: Option.to_list button)
;;

let render
      t
      ~resources
      ~layout
      ~host_name
      ~host_picker
      ~search
      ~new_session
      ~open_session
      ~open_at
      ~manage
      ~organize
  =
  Option.map2 (Browser.authority t) (Browser.view t) ~f:(fun authority state ->
    let server = Library_service.Scope.server_id authority in
    let compact = Workbench.Layout.compact layout in
    let toolbar =
      let status =
        View.row
          ~style:(style [ Grow 1.; Gap (px 4.); Wrap Wrap ])
          (filters t state.filter)
      in
      let scope =
        View.row
          ~style:(style [ Gap (px 10.); Align_items Center; Wrap Wrap ])
          (Option.to_list host_picker @ [ search ])
      in
      let stacked = Float.(Workbench.Layout.content_width layout <= 645.) in
      let layout = if stacked then View.column else View.row in
      layout
        ~style:(style [ Gap (px 8.); Align_items (if stacked then Stretch else Center) ])
        [ status; scope ]
    in
    let results =
      let session_rows =
        List.map
          (page_items state.sessions)
          ~f:(session_row ~compact ~resources ~host_name ~server ~open_session ~manage)
      in
      match state.results with
      | Browser.Sessions_page ->
        page_feedback
          ~empty:
            (if state.next
             then "No matching sessions on this page."
             else "No matching sessions.")
          state.sessions
        @ (if compact || List.is_empty session_rows then [] else [ table_header () ])
        @ session_rows
      | Browser.Search_page ->
        [ heading 15. "Session name and tags" ]
        @ page_feedback
            ~empty:"No matching session names or tags on this page."
            state.sessions
        @ session_rows
        @ (if state.name_restart || state.name_previous || state.name_next
           then
             [ View.row
                 ~style:(style [ Gap (px 7.); Wrap Wrap ])
                 [ button
                     ~disabled:(not (state.name_restart || state.name_previous))
                     ~label:
                       (if state.name_restart
                        then "First session names"
                        else "Previous session names")
                     (fun () ->
                        Browser.move_names
                          t
                          (if state.name_restart then First else Previous))
                 ; button
                     ~disabled:(not state.name_next)
                     ~label:"More session names"
                     (fun () -> Browser.move_names t Next)
                 ]
             ]
           else [])
        @ [ heading 15. "Conversation matches" ]
        @ page_feedback
            ~empty:
              (if state.next
               then "No matches on this page. Continue searching."
               else "No matches on this page.")
            state.hits
        @ List.map (page_items state.hits) ~f:(hit_row t)
    in
    let workspace =
      match state.workspace with
      | None -> Some (host_name ^ " · Runtime catalog")
      | Some (_, name) -> Some (name ^ " · " ^ host_name)
    in
    let group_title, cover =
      match state.group with
      | Browser.Sessions -> "Session library", None
      | Project _ ->
        ( "Session library"
        , Some (state.group_title, "Project · " ^ host_name, "New session") )
      | Collection _ -> "Collection sessions", None
    in
    let featured =
      permission_request t ~resources ~server ~host_name ~open_session state
    in
    let empty_workspace =
      match state.group, state.filter, state.results, state.sessions, new_session with
      | ( Browser.Sessions
        , All
        , Sessions_page
        , Pages.Ready { items = []; next_cursor = None }
        , Some start )
        when state.page_number = 1 ->
        [ View.column
            ~style:
              (style
                 [ Min_height (px 170.)
                 ; Padding (px 24.)
                 ; Justify_content Center
                 ; Align_items Center
                 ; Gap (px 8.)
                 ; Radius 12.
                 ; Border_width 1.
                 ; Border_style Dashed
                 ; Border_color (rgb 0x454356)
                 ; solid (rgb 0x1d1c25)
                 ])
            [ Resources.icon resources Messages ~size:21. ~color:(Theme.color Accent) ()
            ; heading 20. "Start your first session"
            ; paragraph "Choose an agent definition and the host that will run it."
            ; button ~kind:Primary_button ~label:"Choose an agent" start
            ]
        ]
      | _ -> []
    in
    let original_request =
      Option.value_map organize ~default:[] ~f:(fun organizer ->
        if Library_organizer.hidden_request organizer
        then
          if Library_organizer.can_show_request organizer
          then
            [ button ~kind:Quiet ~label:"Check original Organizer request" (fun () ->
                Library_organizer.show_request organizer)
            ]
          else
            [ paragraph
                "Return to the original approved runtime to check an Organizer request."
            ]
        else [])
    in
    let section =
      let group_actions =
        match state.group, organize with
        | Browser.Collection _, _ | _, None -> []
        | (Sessions | Project _), Some organizer ->
          [ button ~kind:Quiet ~label:"Organize" (fun () ->
              Library_organizer.activate organizer ~authority (Organize (Project, None)))
          ]
      in
      View.column
        ~style:(style [ Gap (px 8.); Margin_top (px 6.) ])
        ([ View.row
             ~style:(style [ Gap (px 7.); Align_items Center; Wrap Wrap ])
             (heading 19. group_title :: group_actions)
         ; toolbar
         ]
         @ List.map (Option.to_list state.notice) ~f:error_view
         @ original_request
         @ results
         @ (if
              match state.results, state.sessions, state.hits with
              | Sessions_page, Pages.Failed _, _ | Search_page, _, Pages.Failed _ -> true
              | _ -> false
            then
              [ button ~kind:Quiet ~label:"Start this query again" (fun () ->
                  Browser.move t First)
              ]
            else [])
         @
         if state.page_number > 1 || state.next || state.restart
         then [ paging t state ]
         else [])
    in
    let open_at = if Browser.equal_filter state.filter Archived then None else open_at in
    let context = List.map (Option.to_list state.context) ~f:(context_view t ~open_at) in
    let collection =
      match state.group with
      | Browser.Collection id ->
        let manage =
          Option.bind organize ~f:(fun organizer ->
            List.find (page_items state.collections) ~f:(fun row ->
              P.Id.Collection.equal id row.P.Organization_group.Collection.id)
            |> Option.map ~f:(fun row () ->
              Library_organizer.activate
                organizer
                ~authority
                (Organize (Collection, Some (Library_mutations.Collection_row row)))))
        in
        Some
          (collection_cover
             ~resources
             ~layout
             ~name:state.group_title
             ~host_name
             ~tone:(group_tone state.group)
             ~manage)
      | _ -> None
    in
    Session_library.render_body
      ~resources
      ~layout
      ~workspace
      ?heading:cover
      ?cover:collection
      ~new_session
      (Option.to_list featured @ empty_workspace @ [ section ] @ context))
;;

let sidebar t ~organize =
  Option.map2 (Browser.authority t) (Browser.view t) ~f:(fun authority state ->
    let show group label =
      button ~label (fun () -> Browser.group t ~authority group ~title:label)
    in
    let projects =
      List.map (page_items state.projects) ~f:(fun row ->
        show
          (Project row.P.Organization_group.Project.id)
          (P.Organization_group.Name.to_string row.name))
    in
    let collections =
      List.map (page_items state.collections) ~f:(fun row ->
        show
          (Collection row.P.Organization_group.Collection.id)
          (P.Organization_group.Name.to_string row.name))
    in
    let workspaces =
      List.filter_map (page_items state.workspaces) ~f:(fun offered ->
        Option.map (Library_service.Offered.row offered) ~f:(fun row ->
          button ~kind:Quiet ~label:row.P.Workspace.name (fun () ->
            Browser.workspace t ~authority (Some (row.id, row.name)))))
    in
    let group kind label rows move =
      let restart, before, after = Browser.group_paging t kind in
      let create =
        let action =
          match kind with
          | Browser.Projects -> Some (Library_mutations.Project, "New project")
          | Browser.Collections -> Some (Library_mutations.Collection, "New collection")
          | Browser.Workspaces -> None
        in
        Option.map2 organize action ~f:(fun organizer (action, name) ->
          button ~kind:Quiet ~label:name (fun () ->
            Library_organizer.activate organizer ~authority (Create_group action)))
      in
      let page =
        if restart || before || after
        then
          [ button
              ~kind:Quiet
              ~disabled:(not (restart || before))
              ~label:((if restart then "First " else "Previous ") ^ label)
              (fun () -> move (if restart then Library_pages.First else Previous))
          ; button ~kind:Quiet ~disabled:(not after) ~label:("More " ^ label) (fun () ->
              move Library_pages.Next)
          ]
        else []
      in
      if List.is_empty rows && Option.is_none create
      then []
      else heading 12. (String.capitalize label) :: (rows @ page @ Option.to_list create)
    in
    View.column
      ~style:(style [ Gap (px 5.) ])
      ([ show Sessions "All sessions" ]
       @ group Projects "projects" projects (Browser.move_projects t)
       @ group Collections "collections" collections (Browser.move_collections t)
       @ group
           Workspaces
           "workspaces"
           (if List.is_empty workspaces
            then []
            else
              button ~kind:Quiet ~label:"All workspaces" (fun () ->
                Browser.workspace t ~authority None)
              :: workspaces)
           (Browser.move_workspaces t)))
;;
