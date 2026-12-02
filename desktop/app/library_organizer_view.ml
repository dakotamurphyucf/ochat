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

let pager ~kind ~previous ~next move =
  if previous || next
  then
    [ View.row
        ~style:(style [ Gap (px 8.); Wrap Wrap ])
        [ button ~enabled:previous ("Previous " ^ kind) (fun () ->
            move Library_pages.Previous)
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
    let previous, next = Browser.group_paging library kind in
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

let render organizer library form ~layout ~name ~tags =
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
        else if
          writable
          && P.Session_lifecycle.Result.Admission.equal
               row.admission
               Explicit_resume_required
        then [ action "Resume eligibility" (Confirm_resume row) ]
        else (
          match row.session.observed_state with
          | Stopped when writable && granted [ Delete_sessions ] ->
            [ action "Archive session" (Confirm_archive row) ]
          | _ -> [])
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
    | Membership row ->
      ( "Edit membership"
      , "Save membership"
      , false
      , Theme.text ~size:14. ~weight:650 (session_name row)
        :: membership organizer library form
      , submit )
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
  Confirmation_sheet.create_with_content
    ~key:(key ("organize-" ^ Form.Form_id.to_string (Form.id form)))
    ~title
    ~width:490.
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
  let config = Text_input.Config.create ~mode:Single_line ~label () |> Or_error.ok_exn in
  Input.create window ~config:(Cont.return config) graph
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
        let name = field window "Name" graph in
        let tags = field window "Tags" graph in
        let%arr name = name
        and tags = tags
        and form = form
        and _revision = changes in
        fun layout -> render organizer library form ~layout ~name ~tags)
      graph
  in
  let%arr views = exact in
  fun layout -> Map.min_elt views |> Option.map ~f:(fun (_, show) -> show layout)
;;
