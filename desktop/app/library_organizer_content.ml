open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Form = Library_organizer
module Browser = Library_browser
module M = Library_mutations
module Theme = Desktop_theme

let key = Key.of_string_exn
let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let id value = Choice.Id.of_string value |> Or_error.ok_exn

let input_style appearance =
  style
    [ Width (pct 100.)
    ; Height (px 39.)
    ; Padding_left (px 9.)
    ; Padding_right (px 9.)
    ; Radius 8.
    ; Background (Background.solid Theme.canvas)
    ; Border_width 1.
    ; Border_color (Library_appearance.line appearance ~normal:Theme.line)
    ; Foreground (Theme.color Primary)
    ]
  |> fun style ->
  Style.with_state_exn
    style
    Focused
    [ Border_color (Library_appearance.focus appearance) ]
;;

let label title field =
  View.column
    ~style:(style [ Gap (px 5.); Min_width (px 0.) ])
    [ Theme.text ~size:13. ~weight:600 title; field ]
;;

let note ~tone message =
  View.text
    ~style:
      (style
         (Theme.text_style ~size:13. ~weight:500 ~tone
          @ [ Width (pct 100.); Min_width (px 0.); White_space Normal ]))
    message
;;

let button appearance ?(enabled = true) title on_press =
  Library_appearance.button appearance ~enabled ~label:title ~on_press ()
;;

let group_kind = function
  | M.Project -> "project"
  | Collection -> "collection"
;;

let group = function
  | M.Project_row row -> "project", P.Organization_group.Name.to_string row.name
  | Collection_row row -> "collection", P.Organization_group.Name.to_string row.name
;;

let session_name (row : P.Session_catalog.t) =
  Option.value
    row.session.spec.display_name
    ~default:(P.Id.Session.to_string row.session.id)
;;

let page_items = function
  | Library_pages.Ready page
  | Loading (Some page)
  | Failed { last_authorized = Some page; _ } -> page.P.Page.items
  | Unloaded | Loading None | Failed { last_authorized = None; _ } -> []
;;

let pager ~appearance ~kind ~restart ~previous ~next move =
  if restart || previous || next
  then
    [ View.row
        ~style:(style [ Gap (px 8.); Wrap Wrap ])
        [ button
            appearance
            ~enabled:(restart || previous)
            ((if restart then "First " else "Previous ") ^ kind)
            (fun () -> move (if restart then Library_pages.First else Previous))
        ; button appearance ~enabled:next ("More " ^ kind) (fun () ->
            move Library_pages.Next)
        ]
    ]
  else []
;;

let membership ~appearance ?(editable = true) organizer library form =
  let (project_page, collection_page), projects, collections =
    match Browser.view library with
    | Some s ->
      (s.projects, s.collections), page_items s.projects, page_items s.collections
    | None -> (Library_pages.Unloaded, Library_pages.Unloaded), [], []
  in
  let selected = Form.project form in
  let rows =
    List.map projects ~f:(fun row ->
      let value = row.P.Organization_group.Project.id in
      ( id (P.Id.Project.to_string value)
      , (P.Organization_group.Name.to_string row.name, Some value) ))
  in
  let retained =
    Option.bind selected ~f:(fun value ->
      if
        List.exists projects ~f:(fun row ->
          P.Id.Project.equal value row.P.Organization_group.Project.id)
      then None
      else Some (id (P.Id.Project.to_string value), ("Current project", Some value)))
  in
  let rows =
    ((id "no-project", ("No project", None)) :: Option.to_list retained) @ rows
  in
  let project_options =
    List.map rows ~f:(fun (id, (label, _)) ->
      Choice.create ~id ~label () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let selected =
    Option.value_map selected ~default:(id "no-project") ~f:(fun value ->
      id (P.Id.Project.to_string value))
  in
  let project =
    View.select
      ~key:(key "organization-project")
      ~style:(input_style appearance)
      ~config:
        (Choice.Config.create
           ~label:"Project"
           ~options:project_options
           ~selected:(Some selected)
           ~disabled:((not editable) || Form.working form || Form.pending form)
           ()
         |> Or_error.ok_exn)
      ~on_select:(fun selection ->
        match List.Assoc.find rows selection ~equal:Choice.Id.equal with
        | Some (_, project) -> Form.set_project organizer form project
        | None -> Bonsai.Effect.Ignore)
      ()
  in
  let controls =
    List.map collections ~f:(fun row ->
      let id = row.P.Organization_group.Collection.id in
      let checked = List.mem (Form.collections form) id ~equal:P.Id.Collection.equal in
      let tone = Library_style.tone (Collection id) in
      let tint base percent = Library_style.blend base tone percent |> Color.rgb_exn in
      let color value = Color.rgb_exn value in
      let indicator =
        Control_appearance.create
          ~size:13.
          ~gap:6.
          ~indicator_style:
            (style
               [ Radius 3.
               ; Border_width 1.
               ; Border_color
                   (Library_appearance.line appearance ~normal:(tint 0x585b6a 30))
               ; Background (Background.solid (color 0x2a2a34))
               ]
             |> fun indicator ->
             Style.with_state_exn
               indicator
               Checked
               [ Background (Background.solid (color tone)); Border_color (color tone) ])
          ~mark_style:(style [ Foreground Theme.canvas ])
          ()
        |> Or_error.ok_exn
      in
      View.checkbox
        ~key:(key ("member-" ^ P.Id.Collection.to_string id))
        ~style:
          (style
             (Theme.text_style ~size:11. ~weight:520 ~tone:Primary
              @ [ Min_height (px 29.)
                ; Max_width (pct 100.)
                ; Padding_left (px 7.)
                ; Padding_right (px 7.)
                ; Radius 7.
                ; Border_width 1.
                ; Border_color
                    (if checked
                     then
                       Library_appearance.contrast
                         appearance
                         ~normal:(tint 0x393a49 37)
                         (color tone)
                     else Library_appearance.line appearance ~normal:(tint 0x393a49 0))
                ; Background
                    (Background.solid (tint 0x252631 (if checked then 13 else 0)))
                ])
           |> fun chip ->
           Style.with_state_exn
             chip
             Focused
             [ Border_color (Library_appearance.focus appearance) ])
        ~appearance:indicator
        ~disabled:((not editable) || Form.working form || Form.pending form)
        ~state:(if checked then Checked else Unchecked)
        ~on_toggle:(fun () ->
          Form.toggle_collection organizer form id ~selected:(not checked))
        (P.Organization_group.Name.to_string row.name))
  in
  let paging kind page move =
    let restart, previous, next = Browser.group_paging library kind in
    let notice =
      match page with
      | Library_pages.Failed { error; _ } -> [ note ~tone:Attention error.message ]
      | Loading _ | Unloaded -> [ note ~tone:Secondary "Checking groups…" ]
      | Ready _ -> []
    in
    notice
    @ pager
        ~appearance
        ~kind:
          (match kind with
           | Browser.Projects -> "projects"
           | Collections -> "collections"
           | Workspaces -> "workspaces")
        ~restart
        ~previous
        ~next
        move
  in
  [ label "Project" project ]
  @ paging Projects project_page (Browser.move_projects library)
  @ [ Theme.text ~size:13. ~weight:620 "Collections" ]
  @ (match collection_page with
     | Library_pages.Ready { items = []; next_cursor = None } ->
       [ note ~tone:Secondary "No collections on this host yet." ]
     | _ -> [ View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) controls ])
  @ paging Collections collection_page (Browser.move_collections library)
;;

let organizer_body organizer library form ~appearance ~resources ~kind ~selected ~compact =
  let change page () = Form.advance organizer form page in
  let heading size title = Theme.text ~size ~weight:665 title in
  let card ?(grow = 1.) children =
    View.column
      ~style:
        (style
           [ Grow grow
           ; Basis (px (if compact then 0. else 208.))
           ; Min_width (px 0.)
           ; Gap (px 7.)
           ; Padding (px 10.)
           ; Radius 11.
           ; Border_width 1.
           ; Border_color (Library_appearance.line appearance ~normal:Theme.line)
           ; Background (Background.solid Theme.panel)
           ])
      children
  in
  let writable = Form.allows form Manage_organization in
  let kind_name = group_kind kind in
  let plural = String.capitalize kind_name ^ "s" in
  let icon kind =
    match kind with
    | M.Project -> Resources.Icon.Workspace
    | Collection -> Inspector_layers
  in
  let group_tone = function
    | M.Project_row row -> Library_style.tone (Project row.id)
    | M.Collection_row row -> Library_style.tone (Collection row.id)
  in
  let tone = Option.value_map selected ~default:0xc5b0f5 ~f:group_tone in
  let rgb = Color.rgb_exn in
  let state = Browser.view library in
  let rows, restart, previous, next, move =
    match state, kind with
    | Some state, M.Project ->
      let restart, previous, next = Browser.group_paging library Projects in
      ( List.map (page_items state.projects) ~f:(fun item -> M.Project_row item)
      , restart
      , previous
      , next
      , Browser.move_projects library )
    | Some state, Collection ->
      let restart, previous, next = Browser.group_paging library Collections in
      ( List.map (page_items state.collections) ~f:(fun item -> M.Collection_row item)
      , restart
      , previous
      , next
      , Browser.move_collections library )
    | None, _ -> [], false, false, false, fun _ -> Bonsai.Effect.Ignore
  in
  let selected_row row =
    Option.exists selected ~f:(fun selected ->
      match selected, row with
      | M.Project_row a, M.Project_row b -> P.Id.Project.equal a.id b.id
      | Collection_row a, Collection_row b -> P.Id.Collection.equal a.id b.id
      | _ -> false)
  in
  let browser =
    let open_group row =
      let _, name = group row in
      let selected = selected_row row in
      let tone = group_tone row in
      let button =
        View.button_with_content
          ~accessible_name:name
          ~style:(Library_style.selection_style ~appearance ~selected ~tone)
          ~on_click:(change (Organize (kind, Some row)))
          (View.row
             ~style:(style [ Width (pct 100.); Gap (px 9.); Align_items Center ])
             [ Library_style.emblem resources (icon kind) ~size:32. ~glyph_size:17. ~tone
             ; note ~tone:Primary name
             ; View.row ~style:(style [ Grow 1. ]) []
             ; Theme.text ~size:16. ~tone:Secondary "›"
             ])
        |> Or_error.ok_exn
      in
      if selected
      then
        View.with_accessibility
          button
          (Accessibility.create ~current:Page ~description:"Current group" ()
           |> Or_error.ok_exn)
        |> Or_error.ok_exn
      else button
    in
    let tools =
      View.row
        ~style:(style [ Gap (px 8.); Align_items Center; Wrap Wrap ])
        ([ heading 14. plural; View.row ~style:(style [ Grow 1. ]) [] ]
         @
         if writable
         then [ button appearance ("New " ^ kind_name) (change (Create_group kind)) ]
         else [])
    in
    card
      ~grow:0.9
      ([ tools ]
       @ List.map rows ~f:open_group
       @ pager ~appearance ~kind:(kind_name ^ "s") ~restart ~previous ~next move
       @
       if List.is_empty rows
       then [ note ~tone:Secondary ("No " ^ kind_name ^ "s on this host yet.") ]
       else [])
  in
  let detail =
    match selected with
    | None ->
      card [ note ~tone:Secondary ("Choose a " ^ kind_name ^ " to see its sessions.") ]
    | Some group_row ->
      let _, name = group group_row in
      let page = Form.members form in
      let rows =
        List.map (page_items page) ~f:(fun row ->
          let location =
            Option.value_map state ~default:"" ~f:(fun state ->
              [ (match kind with
                 | M.Project -> None
                 | Collection ->
                   Option.bind
                     row.P.Session_catalog.effective_organization.project_id
                     ~f:(Library_labels.project state))
              ; Library_labels.workspace state row.session
              ]
              |> List.filter_opt
              |> String.concat ~sep:" · ")
          in
          View.row
            ~style:
              (style
                 [ Align_items Center
                 ; Gap (px 8.)
                 ; Padding (px 7.)
                 ; Border_top_width 1.
                 ; Border_color (Library_appearance.line appearance ~normal:Theme.line)
                 ])
            [ Library_style.emblem resources Messages ~size:27. ~glyph_size:14. ~tone
            ; View.column
                ~style:(style [ Gap (px 2.); Min_width (px 0.); Grow 1. ])
                ([ note ~tone:Primary (session_name row) ]
                 @
                 if String.is_empty location
                 then []
                 else [ note ~tone:Secondary location ])
            ])
      in
      let feedback =
        match page with
        | Library_pages.Failed { error; _ } -> [ note ~tone:Attention error.message ]
        | Loading _ | Unloaded -> [ note ~tone:Secondary "Checking members…" ]
        | Ready { items = []; _ } ->
          [ note ~tone:Secondary ("No sessions in this " ^ kind_name ^ " yet.") ]
        | Ready _ -> []
      in
      let restart, previous, next = Form.members_paging form in
      let actions =
        if writable
        then
          [ button appearance "Rename" (change (Rename_group group_row))
          ; button appearance "Delete…" (change (Verify_delete group_row))
          ]
        else []
      in
      let count =
        match page with
        | Library_pages.Ready { items; next_cursor = None }
          when (not previous) && not restart ->
          let count = List.length items in
          Some
            (Printf.sprintf "%d %s" count (if count = 1 then "session" else "sessions"))
        | _ -> None
      in
      let cover =
        View.row
          ~style:
            (style
               [ Min_height (px 65.)
               ; Padding (px 7.)
               ; Gap (px 10.)
               ; Align_items Center
               ; Radius 7.
               ; Background
                   (Library_appearance.panel
                      appearance
                      (Theme.gradient
                         ~angle:105.
                         (Library_style.blend 0x222433 tone 18)
                         0x20212b))
               ])
          [ Library_style.emblem resources (icon kind) ~size:44. ~glyph_size:24. ~tone
          ; View.column
              ~style:(style [ Min_width (px 0.); Grow 1.; Gap (px 2.) ])
              ([ heading 19. name ]
               @ List.map (Option.to_list count) ~f:(note ~tone:Secondary))
          ]
      in
      card
        ~grow:1.4
        ([ cover ]
         @ feedback
         @ rows
         @ pager
             ~appearance
             ~kind:"members"
             ~restart
             ~previous
             ~next
             (Form.move_members organizer form)
         @ [ View.row ~style:(style [ Gap (px 7.); Wrap Wrap ]) actions ])
  in
  let kind_tab candidate =
    let label = String.capitalize (group_kind candidate) ^ "s" in
    let selected = String.equal label plural in
    View.button_with_content
      ~accessible_name:label
      ~style:(Library_style.selection_style ~appearance ~selected ~tone)
      ~on_click:(change (Organize (candidate, None)))
      (View.row
         ~style:(style [ Gap (px 6.); Align_items Center ])
         [ Resources.icon resources (icon candidate) ~size:14. ~color:(rgb tone) ()
         ; Theme.text ~size:12. ~weight:600 label
         ])
    |> Or_error.ok_exn
  in
  let host =
    Option.map (Browser.host library) ~f:(fun (name, local, _) ->
      View.row
        ~style:(style [ Gap (px 5.); Align_items Center ])
        [ Resources.icon
            resources
            (if local then Laptop else Server)
            ~size:14.
            ~color:(Theme.color Secondary)
            ()
        ; Theme.text ~size:12. ~tone:Secondary name
        ])
  in
  let columns =
    let properties = [ Style.Property.Gap (px 13.); Align_items Stretch ] in
    if compact
    then View.column ~style:(style properties) [ browser; detail ]
    else View.row ~style:(style (Wrap Wrap :: properties)) [ browser; detail ]
  in
  [ View.row
      ~style:(style [ Gap (px 7.); Wrap Wrap; Align_items Center ])
      ([ kind_tab Project; kind_tab Collection; View.row ~style:(style [ Grow 1. ]) [] ]
       @ Option.to_list host)
  ]
  @ (if writable then [] else [ note ~tone:Secondary "Browsing only on this host." ])
  @ [ columns ]
;;
