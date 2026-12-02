open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Form = Library_organizer
module Browser = Library_browser
module M = Library_mutations
module Theme = Desktop_theme
module Input = Gpuio_eio.Text_input
module Cont = Bonsai.Cont

let key = Key.of_string_exn
let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let id value = Choice.Id.of_string value |> Or_error.ok_exn

let input_style =
  style
    [ Width (pct 100.)
    ; Height (px 39.)
    ; Padding_left (px 9.)
    ; Padding_right (px 9.)
    ; Radius 8.
    ; Background (Background.solid Theme.canvas)
    ; Border_width 1.
    ; Border_color Theme.line
    ; Foreground (Theme.color Primary)
    ]
  |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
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

let button ?(enabled = true) title on_press =
  Theme.button ~enabled ~label:title ~on_press ()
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

let pager ~kind ~restart ~previous ~next move =
  if restart || previous || next
  then
    [ View.row
        ~style:(style [ Gap (px 8.); Wrap Wrap ])
        [ button
            ~enabled:(restart || previous)
            ((if restart then "First " else "Previous ") ^ kind)
            (fun () -> move (if restart then Library_pages.First else Previous))
        ; button ~enabled:next ("More " ^ kind) (fun () -> move Library_pages.Next)
        ]
    ]
  else []
;;

let membership organizer library form =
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
      ~style:input_style
      ~config:
        (Choice.Config.create
           ~label:"Project"
           ~options:project_options
           ~selected:(Some selected)
           ~disabled:(Form.working form || Form.pending form)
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
      View.checkbox
        ~key:(key ("member-" ^ P.Id.Collection.to_string id))
        ~style:(style (Theme.text_style ~size:13. ~weight:560 ~tone:Primary))
        ~disabled:(Form.working form || Form.pending form)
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
  @ controls
  @ paging Collections collection_page (Browser.move_collections library)
;;

let organizer_body organizer library form ~resources ~kind ~selected ~compact =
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
           ; Border_color Theme.line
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
          ~style:(Library_style.selection_style ~selected ~tone)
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
         then [ button ("New " ^ kind_name) (change (Create_group kind)) ]
         else [])
    in
    card
      ~grow:0.9
      ([ tools ]
       @ List.map rows ~f:open_group
       @ pager ~kind:(kind_name ^ "s") ~restart ~previous ~next move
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
                 ; Border_color Theme.line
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
          [ button "Rename" (change (Rename_group group_row))
          ; button "Delete…" (change (Verify_delete group_row))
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
                   (Theme.gradient
                      ~angle:105.
                      (Library_style.blend 0x222433 tone 18)
                      0x20212b)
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
      ~style:(Library_style.selection_style ~selected ~tone)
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

let render organizer library form ~layout ~resources ~name ~tags =
  let busy = Form.working form in
  let pending = Form.pending form in
  let compact = Workbench.Layout.compact layout in
  let from input default =
    Option.value_map (Input.snapshot input) ~default ~f:Text_input.Snapshot.text
  in
  let submit () =
    Form.submit
      organizer
      form
      ~name:(from name (Form.initial_name form))
      ~tags:(from tags (Form.initial_tags form))
  in
  let field title input text =
    label title (Input.view input ~style:input_style ~initial_text:text)
  in
  let name_field title = field title name (Form.initial_name form) in
  let title, confirm_label, destructive, content, confirm =
    match Form.page form with
    | Manage row ->
      let action title page = button title (fun () -> Form.advance organizer form page) in
      let granted scopes = List.for_all scopes ~f:(Form.allows form) in
      let writable = granted [ P.Scope.View_session_transcript; Send_messages ] in
      let membership =
        (not row.archived) && writable && granted [ Manage_organization ]
      in
      let lifecycle =
        if row.archived
        then
          if granted [ Delete_sessions ]
          then [ action "Restore session" (Confirm_restore row) ]
          else []
        else (
          let can_archive =
            granted [ Delete_sessions ]
            &&
            match M.archive_path row with
            | Some Attached ->
              writable
              && Form.supports form P.Session_lifecycle.Observed_attach.feature
              && Form.supports form P.History_budget.feature
            | Some Retained ->
              Form.supports form P.Session_lifecycle.Retained_delete.feature
            | None -> false
          in
          let can_resume =
            granted [ Send_messages ]
            && P.Session_lifecycle.Result.Admission.equal
                 row.admission
                 Explicit_resume_required
          in
          List.filter_map
            [ can_archive, ("Archive session", Form.Confirm_archive row)
            ; can_resume, ("Resume eligibility", Form.Confirm_resume row)
            ]
            ~f:(fun (available, (name, request)) ->
              Option.some_if available (action name request)))
      in
      let edit =
        if row.archived || not writable
        then []
        else [ action "Rename and tag" (Rename_and_tag row) ]
      in
      ( "Manage session"
      , (if membership then "Edit membership" else "Done")
      , false
      , [ Theme.text ~size:16. ~weight:660 (session_name row) ] @ edit @ lifecycle
      , fun () ->
          if membership
          then Form.advance organizer form (Membership row)
          else Form.dismiss organizer )
    | Rename_and_tag _ ->
      ( "Rename and tag"
      , "Save changes"
      , false
      , [ name_field "Session name"
        ; field "Tags" tags (Form.initial_tags form)
        ; note ~tone:Secondary "Separate tags with commas."
        ]
      , submit )
    | Membership _ ->
      ( "Edit membership"
      , "Save membership"
      , false
      , membership organizer library form
      , submit )
    | Organize (kind, selected) ->
      let destination =
        match selected with
        | None -> Form.dismiss organizer
        | Some (M.Project_row row) ->
          Bonsai.Effect.Many
            [ Form.view_group
                organizer
                form
                (Project row.id)
                ~title:(P.Organization_group.Name.to_string row.name)
            ; Form.dismiss organizer
            ]
        | Some (Collection_row row) ->
          Bonsai.Effect.Many
            [ Form.view_group
                organizer
                form
                (Collection row.id)
                ~title:(P.Organization_group.Name.to_string row.name)
            ; Form.dismiss organizer
            ]
      in
      ( "Organize sessions"
      , (if Option.is_some selected then "View in library" else "Done")
      , false
      , organizer_body organizer library form ~resources ~kind ~selected ~compact
      , fun () -> destination )
    | Create_group kind ->
      let description = group_kind kind in
      "New " ^ description, "Create " ^ description, false, [ name_field "Name" ], submit
    | Rename_group row ->
      let kind, _ = group row in
      "Rename " ^ kind, "Save name", false, [ name_field "Name" ], submit
    | Verify_delete row ->
      let kind, name = group row in
      ( "Delete " ^ kind
      , "Delete " ^ kind
      , true
      , [ note
            ~tone:Secondary
            (name ^ " will be removed. Its sessions remain in the library.")
        ]
      , submit )
    | Confirm_archive row ->
      ( "Archive session"
      , "Archive session"
      , true
      , [ note
            ~tone:Secondary
            (session_name row
             ^ " will leave the active library. Restore it from Archived.")
        ]
      , submit )
    | Confirm_restore row ->
      ( "Restore session"
      , "Restore session"
      , false
      , [ note
            ~tone:Secondary
            (session_name row
             ^ " will return to the library. Resume eligibility is a separate action.")
        ]
      , submit )
    | Confirm_resume row ->
      ( "Resume eligibility"
      , "Allow resume"
      , false
      , [ note
            ~tone:Secondary
            (session_name row ^ " can be selected again once you allow resume.")
        ]
      , submit )
  in
  let notice =
    List.map
      (Option.to_list (Form.error form))
      ~f:(fun error -> note ~tone:Attention error.P.Error.message)
  in
  let leading =
    match Form.page form with
    | Organize (kind, selected) ->
      let tone =
        match selected with
        | Some (M.Collection_row row) -> Library_style.tone (Collection row.id)
        | _ -> 0xc5b0f5
      in
      let icon =
        match kind with
        | M.Project -> Resources.Icon.Workspace
        | Collection -> Inspector_layers
      in
      Some (Library_style.emblem resources icon ~size:42. ~glyph_size:22. ~tone)
    | Membership _ ->
      Some
        (Library_style.emblem
           resources
           Inspector_layers
           ~size:42.
           ~glyph_size:22.
           ~tone:0xc5b0f5)
    | _ -> None
  in
  let subtitle =
    match Form.page form with
    | Organize (Project, _) -> Some "Keep related sessions together."
    | Organize (Collection, _) -> Some "Bring sessions together across projects."
    | Membership row ->
      let host = Option.map (Browser.host library) ~f:(fun (name, _, _) -> name) in
      Some (String.concat ~sep:" · " (session_name row :: Option.to_list host))
    | _ -> None
  in
  let close =
    match Form.page form with
    | Organize _ -> Some (resources, "Close Organizer")
    | Membership _ -> Some (resources, "Close membership")
    | _ -> None
  in
  let body_max_height =
    let narrow = Float.(Workbench.Layout.width layout <= 360.) in
    let fixed_actions =
      match Form.page form with
      | Organize _ | Membership _ -> true
      | Confirm_archive _ | Confirm_restore _ | Confirm_resume _ | Verify_delete _ ->
        narrow
      | _ -> false
    in
    Option.some_if
      fixed_actions
      (let height = Workbench.Layout.height layout in
       (* Reserve space for a wrapping heading and fixed, independently clickable actions. *)
       let chrome = if narrow then 220. else 166. in
       Float.max 80. ((height *. 0.84) -. chrome))
  in
  Confirmation_sheet.create_with_content
    ~key:(key ("organize-" ^ Form.Form_id.to_string (Form.id form)))
    ~title
    ?leading
    ?subtitle
    ?close
    ?body_max_height
    ~standard:(not destructive)
    ~width:
      (match Form.page form with
       | Organize _ -> 748.
       | _ -> 490.)
    ~content:
      (View.column ~style:(style [ Gap (px 10.); Min_width (px 0.) ]) (content @ notice))
    ~cancel:(fun () -> Form.dismiss organizer)
    ~confirm_label:(if pending then "Check original receipt" else confirm_label)
    ~confirm
    ~confirm_enabled:(not busy)
    ~destructive
    ~compact
    ()
;;

let field window label graph =
  let config =
    Cont.map label ~f:(fun label ->
      Text_input.Config.create ~mode:Single_line ~label () |> Or_error.ok_exn)
  in
  Input.create window ~config graph
;;

let component organizer ~library ~window ~changes graph =
  let open Cont.Let_syntax in
  let forms =
    let%arr _revision = changes in
    match Form.presentation organizer with
    | None -> Map.empty (module Form.Form_id)
    | Some form -> Map.singleton (module Form.Form_id) (Form.id form) form
  in
  let exact =
    Cont.assoc
      (module Form.Form_id)
      forms
      ~f:(fun _ form graph ->
        let name_label =
          Cont.map form ~f:(fun form ->
            match Form.page form with
            | Rename_and_tag _ -> "Session name"
            | _ -> "Name")
        in
        let name = field window name_label graph in
        let tags = field window (Cont.return "Tags") graph in
        let%arr name = name
        and tags = tags
        and form = form
        and _revision = changes in
        fun layout resources ->
          render organizer library form ~layout ~resources ~name ~tags)
      graph
  in
  let%arr views = exact in
  fun layout resources ->
    Map.min_elt views |> Option.map ~f:(fun (_, show) -> show layout resources)
;;
