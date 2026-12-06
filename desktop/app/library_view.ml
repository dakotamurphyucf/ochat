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
let heading = Library_style.heading
let paragraph = Library_style.paragraph

let page_items = function
  | Pages.Ready page | Loading (Some page) | Failed { last_authorized = Some page; _ } ->
    page.items
  | Unloaded | Loading None | Failed { last_authorized = None; _ } -> []
;;

let error_view (error : P.Error.t) =
  View.text
    ~style:
      (style
         (Theme.text_style ~size:13. ~weight:500 ~tone:Danger
          @ [ Width (pct 100.); Min_width (px 0.); White_space Normal ]))
    error.message
;;

let page_feedback ~empty state =
  match state with
  | Pages.Unloaded | Loading None -> [ paragraph "Checking the runtime…" ]
  | Pages.Loading (Some _) -> [ paragraph "Refreshing…" ]
  | Pages.Failed { error; _ } -> [ error_view error ]
  | Pages.Ready { items = []; _ } -> [ paragraph empty ]
  | Pages.Ready _ -> []
;;

let filters t ~appearance active ~tone ~compact =
  let blend = Library_style.blend in
  [ Browser.All, "All"
  ; Running, "Running"
  ; Needs_input, "Needs input"
  ; Archived, "Archived"
  ]
  |> List.map ~f:(fun (filter, label) ->
    let selected = Browser.equal_filter active filter in
    let contrast = appearance.Library_appearance.increase_contrast in
    let normal =
      style
        ([ Style.Property.Min_height (px (if compact then 38. else 34.))
         ; Padding (px 8.)
         ; Padding_left (px (if compact then 7. else 10.))
         ; Padding_right (px (if compact then 7. else 10.))
         ; Radius 5.
         ; Font_size 12.
         ; Font_weight 650
         ; Foreground (Theme.color (if selected then Primary else Secondary))
         ; Border_width (if selected && contrast then 1. else 0.)
         ; solid (rgb (if selected then blend 0x161721 tone 12 else 0x161721))
         ]
         @
         if not selected
         then []
         else if contrast
         then [ Border_color (rgb tone) ]
         else [ Border_bottom_width 2.; Border_color (rgb tone) ])
      |> fun style ->
      Style.with_state_exn style Hovered [ solid (rgb 0x2d3040) ]
      |> fun style ->
      Style.with_state_exn
        style
        Focused
        [ Border_width 1.; Border_color (Library_appearance.focus appearance) ]
    in
    View.button
      ~key:(key ("session-filter-" ^ label))
      ~style:normal
      ~on_click:(fun () -> Browser.filter t filter)
      label
    |> fun control ->
    if selected
    then
      View.with_accessibility
        control
        (Accessibility.create ~current:True ~description:"Current filter" ()
         |> Or_error.ok_exn)
      |> Or_error.ok_exn
    else control)
;;

let paging t ~appearance (state : Browser.presentation) =
  View.row
    ~style:(style [ Align_items Center; Justify_content Space_between; Gap (px 7.) ])
    [ Library_style.button
        ~appearance
        ~disabled:(not (state.restart || state.previous))
        ~label:(if state.restart then "First" else "Previous")
        (fun () -> Browser.move t (if state.restart then First else Previous))
    ; paragraph ("Page " ^ Int.to_string state.page_number)
    ; Library_style.button ~appearance ~disabled:(not state.next) ~label:"Next" (fun () ->
        Browser.move t Next)
    ]
;;

let collection_cover ~appearance ~resources ~layout ~name ~host_name ~tone ~manage =
  let blend = Library_style.blend in
  let width = Workbench.Layout.width layout in
  let compact = Workbench.Layout.compact layout in
  let emblem_size = if compact then 43. else 62. in
  let image =
    Library_style.emblem
      resources
      Inspector_layers
      ~size:emblem_size
      ~glyph_size:(if compact then 22. else 28.)
      ~tone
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
          [ Library_appearance.button_style appearance ~kind:Default ~compact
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
  let copy =
    if compact
    then
      View.column
        ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 10.); Align_items Start ])
        (text :: Option.to_list button)
    else text
  in
  let body =
    View.row
      ~key:(key "collection-cover-body")
      ~style:
        (style
           [ Grow 1.
           ; Min_width (px 0.)
           ; Align_items (if compact then Start else Center)
           ; Gap (px (if compact then 12. else 19.))
           ])
      [ image; copy ]
  in
  let size = if compact then 14. else 26. in
  let layout = if compact then View.column else View.row in
  let artwork =
    if Library_appearance.flat appearance
    then None
    else (
      let height, width = if compact then 125., 200. else 200., 320. in
      Resources.collection_layers
        resources
        ~style:
          (style
             [ Position Absolute
             ; Top (px (-16.))
             ; Right (pct (if compact then -3. else 1.))
             ; Width (px width)
             ; Height (px height)
             ; Pointer_events false
             ; Foreground (rgb tone)
             ]))
  in
  layout
    ~style:
      (style
         [ Overflow_x Hidden
         ; Overflow_y Hidden
         ; Min_height (px (if compact then 146. else 138.))
         ; Gap (px (if compact then 12. else 19.))
         ; Padding (px size)
         ; Radius 14.
         ; Border_width 1.
         ; Border_color
             (Library_appearance.contrast
                appearance
                ~normal:(rgb (blend 0x343645 tone 26))
                (rgb tone))
         ; Background
             (Library_appearance.panel
                appearance
                (Theme.gradient ~angle:108. (blend 0x24242e tone 15) 0x1b1b24))
         ; Align_items (if compact then Start else Center)
         ])
    (List.map (Option.to_list artwork) ~f:(fun image ->
       View.with_key image (key "collection-cover-art"))
     @ [ body ]
     @ if compact then [] else Option.to_list button)
;;

let render
      t
      ~appearance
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
    if not (Library_service.Scope.is_current authority)
    then
      Session_library.render_body
        ~appearance
        ~resources
        ~layout
        ~workspace:None
        ~heading:(host_name, "Runtime catalog")
        ~new_session:None
        (Option.to_list host_picker @ List.map (Option.to_list state.notice) ~f:error_view)
    else (
      let compact = Workbench.Layout.compact layout in
      let toolbar =
        let status =
          View.row
            ~style:(style [ Grow 1.; Gap (px 4.); Wrap Wrap ])
            (filters
               t
               ~appearance
               state.filter
               ~tone:(Library_style.tone state.group)
               ~compact)
        in
        let scope =
          View.row
            ~style:(style [ Gap (px 10.); Align_items Center; Wrap Wrap ])
            (Option.to_list host_picker @ [ search ])
        in
        let stacked = Float.(Workbench.Layout.content_width layout <= 595.) in
        let layout = if stacked then View.column else View.row in
        layout
          ~style:
            (style [ Gap (px 8.); Align_items (if stacked then Stretch else Center) ])
          [ status; scope ]
      in
      let results =
        let focus_settings =
          Option.bind organize ~f:(fun organizer ->
            Library_organizer.focus_row organizer authority)
        in
        let session_rows =
          List.map (page_items state.sessions) ~f:(fun (row : P.Session_catalog.t) ->
            Library_session_rows.session_row
              ~appearance
              ~activity:(Library_service.Catalog_activity.for_scope authority row.session)
              ~metadata:(Library_labels.session state)
              ~compact
              ~resources
              ~host_name
              ~open_session:
                (Option.filter open_session ~f:(fun _ ->
                   Library_service.Selection.can_open_catalog_row authority row))
              ~manage
              ~focus_settings:
                (Option.exists focus_settings ~f:(P.Id.Session.equal row.session.id))
              row)
        in
        match state.results with
        | Browser.Sessions_page ->
          page_feedback
            ~empty:
              (if state.next
               then "No matching sessions on this page."
               else "No matching sessions.")
            state.sessions
          @ (if compact || List.is_empty session_rows
             then []
             else [ Library_session_rows.table_header ~appearance ])
          @ session_rows
        | Browser.Search_page ->
          let restart_names =
            state.name_restart
            ||
            match state.sessions with
            | Failed _ -> true
            | Unloaded | Loading _ | Ready _ -> false
          in
          [ heading 15. "Session name and tags" ]
          @ page_feedback
              ~empty:"No matching session names or tags on this page."
              state.sessions
          @ session_rows
          @ (if restart_names || state.name_previous || state.name_next
             then
               [ View.row
                   ~style:(style [ Gap (px 7.); Wrap Wrap ])
                   [ Library_style.button
                       ~appearance
                       ~disabled:(not (restart_names || state.name_previous))
                       ~label:
                         (if restart_names
                          then "First session names"
                          else "Previous session names")
                       (fun () ->
                          Browser.move_names t (if restart_names then First else Previous))
                   ; Library_style.button
                       ~appearance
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
          @ List.map
              (page_items state.hits)
              ~f:(Library_search_results.hit_row t ~appearance)
      in
      let workspace =
        match state.workspace with
        | None -> Some (host_name ^ " · Runtime catalog")
        | Some (_, name) -> Some (name ^ " · " ^ host_name)
      in
      let group_title, page_heading =
        match state.group with
        | Browser.Sessions ->
          ( "Session library"
          , Option.some_if (Option.is_none state.workspace) (host_name, "Runtime catalog")
          )
        | Project _ ->
          "Session library", Some (state.group_title, "Project · " ^ host_name)
        | Collection _ -> "Collection sessions", None
      in
      let featured =
        Library_session_rows.permission_request
          t
          ~appearance
          ~authority
          ~resources
          ~host_name
          ~open_session
          state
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
              ; Library_style.button
                  ~appearance
                  ~kind:Primary_button
                  ~label:"Choose an agent"
                  start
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
              [ Library_style.button
                  ~appearance
                  ~kind:Quiet
                  ~label:"Check original Organizer request"
                  (fun () -> Library_organizer.show_request organizer)
              ]
            else
              [ paragraph
                  "Return to the original approved runtime to check an Organizer request."
              ]
          else [])
      in
      let count =
        if
          String.is_empty state.term
          && state.page_number = 1
          && (Browser.equal_filter state.filter All
              || Browser.equal_filter state.filter Archived)
        then (
          match state.sessions with
          | Ready { items; next_cursor = None } ->
            let label = Int.to_string (List.length items) in
            Some
              (View.text
                 ~style:
                   (style
                      [ Font_size 12.
                      ; Font_weight 640
                      ; Foreground (rgb (Library_style.tone state.group))
                      ; Padding_left (px 4.)
                      ; Padding_right (px 4.)
                      ; Radius 5.
                      ; solid (rgb 0x242633)
                      ])
                 label)
          | _ -> None)
        else None
      in
      let section =
        let group_actions =
          match state.group, organize with
          | Browser.Collection _, _ | _, None -> []
          | (Sessions | Project _), Some organizer ->
            [ Library_style.button ~appearance ~kind:Quiet ~label:"Organize" (fun () ->
                Library_organizer.activate organizer ~authority (Organize (Project, None)))
            ]
        in
        View.column
          ~style:(style [ Gap (px 8.); Margin_top (px 6.) ])
          ([ View.row
               ~style:(style [ Gap (px 7.); Align_items Center; Wrap Wrap ])
               ((heading 19. group_title :: Option.to_list count)
                @ [ View.row ~style:(style [ Grow 1. ]) [] ]
                @ group_actions)
           ; toolbar
           ]
           @ List.map (Option.to_list state.notice) ~f:error_view
           @ original_request
           @ results
           @ (if
                match state.results, state.sessions, state.hits with
                | Sessions_page, Pages.Failed _, _ | Search_page, _, Pages.Failed _ ->
                  true
                | _ -> false
              then
                [ Library_style.button
                    ~appearance
                    ~kind:Quiet
                    ~label:"Start this query again"
                    (fun () -> Browser.move t First)
                ]
              else [])
           @
           if state.page_number > 1 || state.next || state.restart
           then [ paging t ~appearance state ]
           else [])
      in
      let open_at =
        if Browser.equal_filter state.filter Archived then None else open_at
      in
      let context =
        List.map
          (Option.to_list state.context)
          ~f:(Library_search_results.context_view t ~appearance ~open_at)
      in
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
               ~appearance
               ~resources
               ~layout
               ~name:state.group_title
               ~host_name
               ~tone:(Library_style.tone state.group)
               ~manage)
        | _ -> None
      in
      Session_library.render_body
        ~appearance
        ~resources
        ~layout
        ~workspace
        ?heading:page_heading
        ?cover:collection
        ~new_session
        (Option.to_list featured @ empty_workspace @ [ section ] @ context)))
;;

let sidebar t ~appearance ~resources ~organize =
  Option.map2
    (Option.filter (Browser.authority t) ~f:Library_service.Scope.is_current)
    (Browser.view t)
    ~f:(fun authority state ~dismiss_drawer ->
      let leave_drawer action = Bonsai.Effect.Many [ dismiss_drawer (); action ] in
      let show group label =
        let selected = Browser.equal_group group state.group in
        let tone = Library_style.tone group in
        let name =
          match group with
          | Browser.Sessions -> Resources.Icon.Sessions
          | Project _ -> Workspace
          | Collection _ -> Inspector_layers
        in
        let control =
          View.button_with_content
            ~accessible_name:label
            ~style:(Library_style.selection_style ~appearance ~selected ~tone)
            ~on_click:(fun () ->
              leave_drawer (Browser.group t ~authority group ~title:label))
            (View.row
               ~style:(style [ Gap (px 7.); Align_items Center; Min_width (px 0.) ])
               [ Resources.icon resources name ~size:15. ~color:(rgb tone) ()
               ; Theme.text ~size:13. ~weight:(if selected then 670 else 560) label
               ])
          |> Or_error.ok_exn
        in
        if selected
        then
          View.with_accessibility
            control
            (Accessibility.create ~current:Page ~description:"Current library group" ()
             |> Or_error.ok_exn)
          |> Or_error.ok_exn
        else control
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
            let label = Library_labels.workspace_name ~legacy:state.legacy_labels row in
            Library_style.button ~appearance ~kind:Quiet ~label (fun () ->
              leave_drawer (Browser.workspace t ~authority (Some (row.id, label))))))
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
            Library_style.button ~appearance ~kind:Quiet ~label:name (fun () ->
              leave_drawer
                (Library_organizer.activate organizer ~authority (Create_group action))))
        in
        let page =
          if restart || before || after
          then
            [ Library_style.button
                ~appearance
                ~kind:Quiet
                ~disabled:(not (restart || before))
                ~label:((if restart then "First " else "Previous ") ^ label)
                (fun () -> move (if restart then Library_pages.First else Previous))
            ; Library_style.button
                ~appearance
                ~kind:Quiet
                ~disabled:(not after)
                ~label:("More " ^ label)
                (fun () -> move Library_pages.Next)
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
         @ List.map (Option.to_list organize) ~f:(fun organizer ->
           Library_style.button ~appearance ~kind:Quiet ~label:"Manage groups…" (fun () ->
             leave_drawer
               (Library_organizer.activate
                  organizer
                  ~authority
                  (Organize (Project, None)))))
         @ group
             Workspaces
             "workspaces"
             (if List.is_empty workspaces
              then []
              else
                Library_style.button
                  ~appearance
                  ~kind:Quiet
                  ~label:"All workspaces"
                  (fun () -> leave_drawer (Browser.workspace t ~authority None))
                :: workspaces)
             (Browser.move_workspaces t)))
;;
