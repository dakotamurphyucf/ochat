open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
module Studio = Desktop_studio
module Docs = Studio.Documents
module Tab = Docs.Tab
module Sources = Studio.Sources
module Theme = Desktop_theme
module View = Gpuio.View
module Native = Gpuio_eio.Editor_document
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Var = Cont.Expert.Var

let px = Length.px_exn
let pc = Length.percent_exn
let css = Style.create_exn
let key = Key.of_string_exn
let rgb = Color.rgb_exn
let fill color = Style.Property.Background (Background.solid color)
let base = rgb 0x181a24
let source_surface = rgb 0x161820
let toolbar = rgb 0x20212c
let rule = rgb 0x363849

type pane =
  | Explorer
  | Inspector
[@@deriving equal]

type panes =
  { explorer : bool
  ; inspector : bool
  ; overlay : pane option
  ; restored : (pane * int) option
  ; generation : int
  }

let heading ?(size = 13.) label =
  let accessibility = Accessibility.create ~role:(Heading 2) () |> Or_error.ok_exn in
  Theme.text ~size ~weight:650 label
  |> fun view -> View.with_accessibility view accessibility |> Or_error.ok_exn
;;

let choice_id value = Choice.Id.of_string value |> Or_error.ok_exn

let choice ~label ~values ~selected ~changed =
  let options =
    List.mapi values ~f:(fun index (name, _) ->
      Choice.create ~id:(choice_id (Int.to_string index)) ~label:name ()
      |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let selected = Option.map selected ~f:(fun index -> choice_id (Int.to_string index)) in
  let config = Choice.Config.create ~label ~options ~selected () |> Or_error.ok_exn in
  let style =
    css
      [ Min_height (px 32.)
      ; Padding_left (px 7.)
      ; Padding_right (px 7.)
      ; Radius 6.
      ; Border_width 1.
      ; Border_color rule
      ; Foreground (Theme.color Primary)
      ; fill base
      ]
  in
  View.select
    ~key:(key label)
    ~style
    ~config
    ~on_select:(fun id ->
      match Int.of_string_opt (Choice.Id.to_string id) with
      | Some index ->
        Option.value_map
          (List.nth values index)
          ~default:Effect.Ignore
          ~f:(fun (_, value) -> changed value)
      | None -> Effect.Ignore)
    ()
;;

let button ?(compact = false) ?(kind = Theme.Quiet) ?(enabled = true) label on_press =
  Theme.button ~compact ~kind ~enabled ~label ~on_press ()
;;

let icon resources glyph ~size tone =
  Resources.icon resources glyph ~size ~color:(Theme.color tone) ()
;;

let identity_key value =
  Chatml_source.Digest.of_contents value ~checkpoint:(fun () -> ())
  |> Chatml_source.Digest.to_hex
  |> key
;;

let glyph_button resources glyph ~label ~size on_click =
  let surface =
    css
      [ Width (px size)
      ; Height (px size)
      ; Justify_content Center
      ; Align_items Center
      ; Shrink 0.
      ; Border_width 1.
      ; Border_color toolbar
      ; Radius 5.
      ; fill toolbar
      ]
    |> fun style ->
    Style.with_state_exn style Hovered [ fill Theme.raised ]
    |> fun style ->
    Style.with_state_exn style Pressed [ fill (rgb 0x3a384d) ]
    |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
  in
  View.button_with_content
    ~key:(identity_key label)
    ~style:surface
    ~accessible_name:label
    ~on_click
    (icon resources glyph ~size:13. Secondary)
  |> Or_error.ok_exn
;;

let file_icon resources file =
  if String.is_suffix file ~suffix:".chatmd"
  then icon resources Sessions ~size:15. Accent
  else if String.is_suffix file ~suffix:".json"
  then icon resources Workspace ~size:15. Attention
  else icon resources Terminal ~size:15. Success
;;

let selected_index values wanted same =
  Option.bind wanted ~f:(fun wanted ->
    List.find_mapi values ~f:(fun index value -> Option.some_if (same wanted value) index))
;;

let title studio (view : Studio.view) resources ~compact ~open_explorer =
  let endpoints = view.endpoints in
  let hosts =
    if List.is_empty endpoints
    then []
    else
      [ choice
          ~label:"Studio runtime"
          ~values:
            (List.map endpoints ~f:(fun endpoint ->
               Studio.Endpoint.name endpoint, endpoint))
          ~selected:(selected_index endpoints view.endpoint Studio.Endpoint.equal)
          ~changed:(fun endpoint ->
            Studio.act studio view (fun () -> Studio.select_endpoint studio endpoint))
      ]
  in
  let name =
    match view.project, view.root with
    | Some project, _ -> Sources.Project.name project.declaration
    | None, Some root -> root.display_name
    | None, None -> "No working copy selected"
  in
  View.row
    ~style:
      (css
         [ Width (pc 100.)
         ; Min_height (px 68.)
         ; Padding_top (px 11.)
         ; Padding_bottom (px 11.)
         ; Padding_left (px (if compact then 14. else 22.))
         ; Padding_right (px (if compact then 14. else 22.))
         ; Align_items Center
         ; Justify_content Space_between
         ; Wrap Wrap
         ; Gap (px 9.)
         ; Border_bottom_width 1.
         ; Border_color rule
         ; fill toolbar
         ])
    [ View.row
        ~style:(css [ Align_items Center; Gap (px 11.); Min_width (px 0.) ])
        [ View.row
            ~style:
              (css
                 [ Width (px 34.)
                 ; Height (px 34.)
                 ; Radius 8.
                 ; Justify_content Center
                 ; Align_items Center
                 ; Border_width 1.
                 ; Border_color (rgb 0x565071)
                 ; fill (rgb 0x353149)
                 ; Shrink 0.
                 ])
            [ icon resources Terminal ~size:19. Accent ]
        ; View.column
            [ heading ~size:19. "Studio"; Theme.text ~size:12. ~tone:Muted name ]
        ]
    ; View.row
        ~style:(css [ Wrap Wrap; Gap (px 7.); Align_items Center ])
        (hosts @ [ button ~compact "Open working copy…" open_explorer ])
    ]
;;

let visible_suffix member =
  List.exists [ ".chatmd"; ".chatml"; ".chatmli"; ".json" ] ~f:(fun suffix ->
    String.is_suffix member ~suffix)
;;

let file_button
      resources
      ~label
      ?(source_namespace = "")
      member
      ~active
      ~disabled
      on_click
  =
  let style =
    css
      [ Width (pc 100.)
      ; Min_height (px 29.)
      ; Padding_left (px 7.)
      ; Padding_right (px 6.)
      ; Radius 5.
      ; Border_width 1.
      ; Border_color (if active then rgb 0x575376 else toolbar)
      ; fill (if active then rgb 0x343147 else toolbar)
      ]
    |> fun style ->
    Style.with_state_exn style Hovered [ fill Theme.raised ]
    |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
  in
  let identity =
    Chatml_source.Digest.of_contents
      (String.concat ~sep:"\000" [ label; source_namespace; member ])
      ~checkpoint:(fun () -> ())
    |> Chatml_source.Digest.to_hex
  in
  View.button_with_content
    ~key:(key identity)
    ~style
    ~accessible_name:(label ^ " " ^ member)
    ~disabled
    ~on_click
    (View.row
       ~style:(css [ Align_items Center; Min_width (px 0.); Gap (px 7.) ])
       [ file_icon resources member
       ; View.text
           ~style:
             (css
                (Text_overflow Ellipsis
                 :: Theme.text_style ~size:11.5 ~weight:500 ~tone:Primary))
           (Filename.basename member)
       ])
  |> Or_error.ok_exn
;;

let explorer studio (view : Studio.view) resources ~notice ~on_selected =
  let root_id (root : Sources.Read.Root.t) = root.id in
  let root_items =
    List.map view.roots ~f:(fun root -> root.Sources.Read.Root.display_name, root)
  in
  let root =
    if List.is_empty root_items
    then
      [ Theme.text
          ~tone:Muted
          ~size:12.
          (if view.busy then "Checking access…" else "No authorized source roots")
      ]
    else
      [ choice
          ~label:"Source root"
          ~values:root_items
          ~selected:
            (selected_index view.roots view.root (fun a b ->
               Agent_protocol.Id.Authoring_root.equal (root_id a) (root_id b)))
          ~changed:(fun root ->
            Studio.act studio view (fun () -> Studio.open_root studio root))
      ]
  in
  let parent =
    Option.to_list
      (Option.map view.directory ~f:(fun member ->
         button "Up to parent folder" (fun () ->
           let parent = Filename.dirname member in
           Studio.act studio view (fun () ->
             Studio.browse studio (Option.some_if (not (String.equal parent ".")) parent)))))
  in
  let docs = Studio.documents studio in
  let active = Option.map (Docs.current docs) ~f:Tab.label in
  let disabled = view.busy || Docs.busy docs in
  let members =
    List.map view.members ~f:(fun member ->
      if String.is_suffix member ~suffix:".project.json"
      then
        file_button
          resources
          ~label:"Select Project"
          member
          ~active:false
          ~disabled
          (fun () -> Studio.act studio view (fun () -> Studio.read_project studio member))
      else if visible_suffix member
      then
        file_button
          resources
          ~label:"Open"
          member
          ~disabled
          ~active:(Option.exists active ~f:(String.equal member))
          (fun () ->
             Studio.act studio view (fun () ->
               Studio.open_member studio member ~on_selected))
      else
        file_button
          resources
          ~label:"Browse folder"
          member
          ~active:false
          ~disabled
          (fun () ->
             Studio.act studio view (fun () -> Studio.browse studio (Some member))))
  in
  let captured =
    Option.bind view.project ~f:(fun project -> project.capture)
    |> Option.value_map ~default:[] ~f:(fun capture ->
      heading "Captured sources"
      :: List.filter_map (Sources.Capture.sources capture) ~f:(fun source ->
        let id = Sources.A.Source.id source in
        let member = Chatml_source.Id.relative_path id in
        Option.some_if
          (visible_suffix member)
          (file_button
             resources
             ~label:"Open captured"
             ~source_namespace:(Chatml_source.Id.package_namespace id)
             member
             ~disabled
             ~active:(Option.exists active ~f:(String.equal member))
             (fun () ->
                Studio.act studio view (fun () ->
                  Studio.open_captured studio id ~on_selected)))))
  in
  let notice =
    Option.map notice ~f:(Theme.text ~size:11. ~tone:Attention) |> Option.to_list
  in
  root @ notice @ parent @ members @ captured
;;

let inspected studio (view : Studio.view) resources =
  let optional names default =
    (default, None) :: List.map names ~f:(fun name -> name, Some name)
  in
  let tab =
    Option.bind view.endpoint ~f:(fun _ ->
      let documents = Studio.documents studio in
      let definition tab = String.is_suffix (Tab.label tab) ~suffix:".chatmd" in
      Option.first_some
        (Option.filter (Docs.current documents) ~f:definition)
        (List.find (List.rev (Docs.tabs documents)) ~f:definition))
  in
  let tab_rows =
    match tab with
    | None -> [ Theme.text ~size:12. ~tone:Muted "No agent definition selected" ]
    | Some tab ->
      let status =
        match Tab.status tab with
        | Clean -> "Matches opened source"
        | Dirty -> "Unsaved draft"
        | Composing -> "Composing text"
      in
      let source = Tab.source tab in
      let base_revision =
        Sources.A.Source.digest source
        |> Chatml_source.Digest.to_hex
        |> Fn.flip String.prefix 12
      in
      [ View.column
          ~style:
            (css
               [ Padding (px 8.)
               ; Gap (px 7.)
               ; Border_color rule
               ; Border_width 1.
               ; Radius 6.
               ; fill (rgb 0x292b39)
               ])
          [ View.row
              ~style:(css [ Align_items Center; Gap (px 8.) ])
              [ icon resources Bot ~size:19. Accent
              ; heading (Filename.basename (Tab.label tab))
              ]
          ; Theme.text ~size:12. ~tone:Muted ("Draft · " ^ status)
          ; Theme.mono ~size:10. ~tone:Muted ("Opened " ^ base_revision)
          ]
      ]
  in
  Option.value_map view.project ~default:tab_rows ~f:(fun project ->
    let entries = optional (Sources.Project.entries project.declaration) "Library" in
    let environments =
      optional (Sources.Project.environments project.declaration) "Project default"
    in
    let index choices value =
      List.find_mapi choices ~f:(fun index (_, other) ->
        Option.some_if (Option.equal String.equal value other) index)
    in
    tab_rows
    @ [ heading "Target"
      ; choice
          ~label:"Project entry"
          ~values:entries
          ~selected:(index entries project.entry)
          ~changed:(fun entry ->
            Studio.act studio view (fun () -> Studio.select_entry studio entry))
      ; choice
          ~label:"Project environment"
          ~values:environments
          ~selected:(index environments project.environment)
          ~changed:(fun environment ->
            Studio.act studio view (fun () ->
              Studio.select_environment studio environment))
      ; button ~kind:Primary_button ~enabled:(not view.busy) "Open Project" (fun () ->
          Studio.act studio view (fun () -> Studio.open_project studio))
      ]
    @ Option.to_list
        (Option.bind project.entry ~f:(fun entry ->
           Sources.Project.entry_source project.declaration ~entry)
         |> Option.map ~f:(Theme.mono ~tone:Muted ~size:10.)))
;;

let editor_status docs active ~diagnostic =
  let content =
    match diagnostic with
    | Some message -> [ Theme.text ~size:11. ~tone:Attention message ]
    | None when Docs.busy docs ->
      [ Theme.text ~size:11. ~tone:Muted "Updating source tabs…" ]
    | None ->
      Option.to_list
        (Option.map active ~f:(fun tab ->
           let status =
             match Tab.origin tab, Tab.status tab with
             | Captured _, _ -> "Read-only capture"
             | Working_copy, Clean -> "Opened source"
             | Working_copy, Dirty -> "Unsaved draft"
             | Working_copy, Composing -> "Composing text"
           in
           let name = Tab.label tab in
           let format =
             if String.is_suffix name ~suffix:".chatmd"
             then "ChatMD"
             else if String.is_suffix name ~suffix:".json"
             then "JSON"
             else "ChatML"
           in
           View.row
             ~style:
               (css
                  [ Width (pc 100.); Align_items Center; Justify_content Space_between ])
             [ Theme.text ~size:11. ~tone:Muted status
             ; Theme.text ~size:11. ~tone:Muted ("UTF-8 · " ^ format)
             ]))
  in
  View.column
    ~key:(key "studio-editor-status")
    ~style:
      (css
         [ Min_height (px 26.)
         ; Padding_left (px 11.)
         ; Padding_right (px 11.)
         ; Justify_content Center
         ; Border_top_width 1.
         ; Border_color rule
         ; fill toolbar
         ])
    content
;;

let hide panes pane ~overlaid =
  Effect.of_thunk (fun () ->
    let old = Var.get panes in
    let generation = old.generation + 1 in
    let next =
      match pane, overlaid with
      | _, true -> { old with overlay = None }
      | Explorer, false -> { old with explorer = false }
      | Inspector, false -> { old with inspector = false }
    in
    Var.set panes { next with restored = Some (pane, generation); generation })
;;

let open_pane panes pane ~overlaid =
  Effect.of_thunk (fun () ->
    let old = Var.get panes in
    let next =
      match pane, overlaid with
      | _, true -> { old with overlay = Some pane }
      | Explorer, false -> { old with explorer = true }
      | Inspector, false -> { old with inspector = true }
    in
    Var.set panes { next with restored = None; generation = old.generation + 1 })
;;

let close_command on_invoke =
  let id = Command.Id.of_string "ochat.studio.hide-pane" |> Or_error.ok_exn in
  let shortcut =
    Shortcut.create ~key:"escape" ~priority:Override ~text_input:Never ()
    |> Or_error.ok_exn
  in
  let command =
    Command.create ~id ~label:"Hide Studio pane" ~shortcuts:[ shortcut ] ~on_invoke ()
    |> Or_error.ok_exn
  in
  Command.Registry.create [ command ] |> Or_error.ok_exn
;;

let side resources pane controls ~footer ~width ~overlaid ~close =
  let title =
    match pane with
    | Explorer -> "Explorer"
    | Inspector -> "Agent definition"
  in
  let position : Style.Property.t list =
    if overlaid
    then (
      let offset_x = if equal_pane pane Explorer then 8. else -8. in
      let shadow =
        Shadow.create
          ~color:(Color.rgba ~red:0 ~green:0 ~blue:0 ~alpha:84 |> Or_error.ok_exn)
          ~offset_x
          ~offset_y:0.
          ~blur:16.
          ~spread:0.
          ()
        |> Or_error.ok_exn
      in
      [ Position Absolute
      ; (match pane with
         | Explorer -> Style.Property.Left (px 0.)
         | Inspector -> Right (px 0.))
      ; Top (px 40.)
      ; Bottom (px 0.)
      ; Shadows [ shadow ]
      ])
    else [ Height (pc 100.) ]
  in
  let surface =
    css
      ([ Width (px width)
       ; Min_height (px 0.)
       ; Shrink 0.
       ; Direction Column
       ; fill toolbar
       ; Border_color rule
       ; (match pane with
          | Explorer -> Style.Property.Border_right_width 1.
          | Inspector -> Border_left_width 1.)
       ]
       @ position)
  in
  let header =
    View.row
      ~style:
        (css
           [ Min_height (px 40.)
           ; Align_items Center
           ; Justify_content Space_between
           ; Padding_left (px 12.)
           ; Padding_right (px 9.)
           ; Border_bottom_width 1.
           ; Border_color rule
           ])
      [ heading ~size:12. title
      ; glyph_button
          resources
          (if overlaid
           then Close
           else if equal_pane pane Explorer
           then Sidebar
           else Inspector_panel_right)
          ~label:("Hide " ^ title)
          ~size:(if overlaid then 32. else 27.)
          close
      ]
  in
  let panel =
    View.column
      ~style:
        (css
           [ Grow 1.
           ; Width (pc 100.)
           ; Min_height (px 0.)
           ; Overflow_y Scroll
           ; Padding (px 7.)
           ; Gap (px 6.)
           ])
      controls
  in
  let content = header :: panel :: Option.to_list footer in
  if overlaid
  then
    View.focus_scope
      ~key:(key ("studio-pane-" ^ title))
      ~style:surface
      ~config:(Focus_scope.create ~trap:true ~auto_focus:true ())
      [ View.command_scope
          ~style:(css [ Direction Column; Grow 1.; Min_height (px 0.) ])
          ~commands:(close_command close)
          content
      ]
  else View.column ~key:(key ("studio-pane-" ^ title)) ~style:surface content
;;

let working_copy_footer resources (view : Studio.view) =
  Option.map
    (Option.both view.root view.endpoint)
    ~f:(fun (_, endpoint) ->
      let label =
        if Studio.Endpoint.is_borrowed endpoint
        then "Copy · " ^ Studio.Endpoint.name endpoint
        else "Local working copy"
      in
      View.row
        ~style:
          (css
             [ Min_height (px 39.)
             ; Padding_left (px 12.)
             ; Padding_right (px 12.)
             ; Align_items Center
             ; Gap (px 7.)
             ; Border_top_width 1.
             ; Border_color rule
             ])
        [ icon resources Workspace ~size:14. Muted
        ; View.text
            ~style:
              (css
                 (Min_width (px 0.)
                  :: Shrink 1.
                  :: Text_overflow Ellipsis
                  :: Theme.text_style ~size:10.5 ~weight:500 ~tone:Muted))
            label
        ])
;;

let opener resources panes shown pane ~overlaid =
  let label =
    match pane with
    | Explorer -> "Toggle Explorer"
    | Inspector -> "Toggle agent definition"
  in
  let glyph =
    match pane with
    | Explorer -> Resources.Icon.Sidebar
    | Inspector -> Inspector_panel_right
  in
  let button =
    glyph_button resources glyph ~label ~size:32. (fun () ->
      open_pane panes pane ~overlaid)
  in
  match shown.restored with
  | Some (restored, generation) when equal_pane restored pane ->
    View.focus_scope
      ~key:(key (sprintf "studio-return-%s-%d" label generation))
      ~config:(Focus_scope.create ~auto_focus:true ())
      [ button ]
  | _ -> button
;;

let editor_config ~read_only =
  Text_input.Config.create
    ~mode:Source_code
    ~label:"Source editor"
    ~searchable:true
    ~read_only
    ()
  |> Or_error.ok_exn
;;

let working_editor_config = editor_config ~read_only:false
let capture_editor_config = editor_config ~read_only:true

let editors studio window graph =
  let docs = Studio.documents studio in
  let tabs =
    let open Cont.Let_syntax in
    let%arr _documents = Docs.changes docs
    and _authority = Studio.changes studio in
    Docs.mountable_tabs docs
    |> List.map ~f:(fun tab -> Tab.id tab, tab)
    |> Map.of_alist_exn (module Int)
  in
  Cont.assoc
    (module Int)
    tabs
    ~f:(fun _ tab graph ->
      let document = Cont.map tab ~f:Tab.document in
      let config =
        Cont.map tab ~f:(fun tab ->
          match Tab.origin tab with
          | Working_copy -> working_editor_config
          | Captured _ -> capture_editor_config)
      in
      Native.View.create window ~document ~config graph)
    graph
;;

let tab_name tab =
  match Tab.origin tab with
  | Working_copy -> Tab.label tab
  | Captured _ -> "Captured " ^ Tab.label tab
;;

let source_tabs docs resources ~compact tabs active =
  let id tab = choice_id (Tab.id tab |> Int.to_string) in
  let selected = Option.map active ~f:id in
  let options =
    List.map tabs ~f:(fun tab ->
      Choice.create ~id:(id tab) ~label:(tab_name tab) () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let config =
    Choice.Config.create ~label:"Source files" ~options ~selected () |> Or_error.ok_exn
  in
  let tab_style =
    css
      [ Border_top_width 2.
      ; Border_left_width 0.
      ; Border_bottom_width 0.
      ; Border_right_width 1.
      ; Border_color rule
      ; Radius 0.
      ; fill toolbar
      ]
    |> fun style ->
    Style.with_state_exn style Selected [ Border_color (Theme.color Accent); fill base ]
    |> fun style ->
    Style.with_state_exn style Hovered [ fill Theme.raised ]
    |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
  in
  let appearance =
    Tab_bar.Appearance.create
      ~variant:Underline
      ~height:40.
      ~gap:0.
      ~padding:7.
      ~tab_style
      ()
    |> Or_error.ok_exn
  in
  let content =
    List.map tabs ~f:(fun tab ->
      let label = Tab.label tab in
      let caption =
        View.row
          ~style:(css [ Align_items Center; Gap (px 7.); Min_width (px 0.) ])
          [ file_icon resources label
          ; Theme.text ~size:12. ~weight:550 (Filename.basename label)
          ]
      in
      let close =
        glyph_button
          resources
          Close
          ~size:(if compact then 30. else 26.)
          ~label:("Close " ^ tab_name tab)
          (fun () -> Docs.close docs tab)
      in
      ( id tab
      , View.Tab_content.create ~label:(Custom caption) ~suffix:close ()
        |> Or_error.ok_exn ))
  in
  let reveal =
    Option.map selected ~f:(fun id ->
      Tab_bar.Reveal_request.create
        id
        ~serial:(Int64.of_int (Docs.selection_revision docs))
      |> Or_error.ok_exn)
  in
  View.tab_bar_with_content
    ~key:(key "studio-source-tabs")
    ~style:(css [ Grow 1.; Width (px 0.); Min_width (px 0.) ])
    ~appearance
    ~max_width:236.
    ~viewport:(Tab_bar.Viewport.create ?reveal ())
    ~config
    ~content
    ~on_select:(fun selected ->
      List.find tabs ~f:(fun tab -> Choice.Id.equal (id tab) selected)
      |> Option.value_map ~default:Effect.Ignore ~f:(Docs.select docs))
    ()
  |> Or_error.ok_exn
;;

let editor_area
      docs
      view
      resources
      editors
      ~compact
      ~leading_tool
      ~trailing_tools
      ~diagnostic
      open_copy
  =
  let tabs = if Option.is_some view.Studio.endpoint then Docs.tabs docs else [] in
  let active = Option.bind view.endpoint ~f:(fun _ -> Docs.current docs) in
  let is_active tab =
    Option.exists active ~f:(fun active -> Tab.id active = Tab.id tab)
  in
  let strip = source_tabs docs resources ~compact tabs active in
  let empty =
    Option.some_if
      (List.is_empty tabs)
      (View.column
         ~key:(key "studio-empty-editor")
         ~style:
           (css
              [ Grow 1.
              ; Min_height (px 105.)
              ; Align_items Center
              ; Justify_content Center
              ; Gap (px 9.)
              ; Padding (px 15.)
              ])
         [ heading ~size:17. "No source file open"
         ; Theme.text ~tone:Muted ~size:12. "Choose an admitted source in Explorer."
         ; button ~compact ~kind:Primary_button "Browse source roots" open_copy
         ])
  in
  let editor =
    (* Keep the retained placements under the same parent when a source's
       breadcrumb or a side pane disappears. *)
    View.column
      ~key:(key "studio-editor-stack")
      ~style:(css [ Grow 1.; Min_height (px 105.); Width (pc 100.); fill base ])
      (Option.to_list empty
       @ List.filter_map (Docs.mountable_tabs docs) ~f:(fun tab ->
         match Map.find editors (Tab.id tab) with
         | Some (Ok editor) ->
           Some
             (View.tab_panel
                ~key:(Key.of_int (Tab.id tab))
                ~label:(tab_name tab)
                ~active:(is_active tab)
                ~style:(css [ Grow 1.; Min_height (px 0.); Direction Column ])
                [ Native.View.view
                    ~style:
                      (css
                         (Width (pc 100.)
                          :: Grow 1.
                          :: Min_height (px 105.)
                          :: fill source_surface
                          :: List.map
                               (Theme.mono_style ~size:13.5 ~weight:400 ~tone:Primary)
                               ~f:(function
                               | Foreground _ -> Foreground (rgb 0xe2e4ed)
                               | property -> property)))
                    editor
                ])
         | Some (Error _) | None -> None))
  in
  View.column
    ~key:(key "studio-editor-area")
    ~style:(css [ Grow 1.; Min_width (px 0.); Min_height (px 0.); fill base ])
    ([ View.row
         ~key:(key "studio-tab-strip")
         ~style:
           (css
              [ Min_height (px 40.)
              ; Align_items Center
              ; fill toolbar
              ; Border_bottom_width 1.
              ; Border_color rule
              ])
         (Option.to_list leading_tool @ (strip :: trailing_tools))
     ]
     @ Option.to_list
         (Option.map active ~f:(fun tab ->
            View.row
              ~key:(key "studio-source-breadcrumb")
              ~style:
                (css
                   [ Min_height (px 35.)
                   ; Padding_left (px 14.)
                   ; Gap (px 7.)
                   ; Align_items Center
                   ; Border_bottom_width 1.
                   ; Border_color rule
                   ])
              [ file_icon resources (Tab.label tab)
              ; Theme.text ~size:11. (Tab.label tab)
              ]))
     @ [ editor; editor_status docs active ~diagnostic ])
;;

let render studio panes shown editors ~origin (context : Workbench.context) resources =
  let view = Studio.view studio in
  let docs = Studio.documents studio in
  let width = Workbench.Layout.content_width context.layout in
  let compact = Float.(width <= 510.) in
  let inspector_overlay = Float.(width <= 730.) in
  let explorer_overlay =
    compact && Option.equal equal_pane shown.overlay (Some Explorer)
  in
  let diagnostic =
    Option.first_some
      (Option.bind view.endpoint ~f:(fun _ -> Docs.error docs))
      view.message
  in
  let open_copy () = open_pane panes Explorer ~overlaid:compact in
  let on_selected () =
    Effect.of_thunk (fun () ->
      let current = Var.get panes in
      if compact
         && Int.equal shown.generation current.generation
         && Option.equal equal_pane current.overlay (Some Explorer)
      then
        Var.set
          panes
          { current with overlay = None; restored = None; generation = current.generation + 1 })
  in
  let pane which ~overlaid =
    let controls, footer =
      match which with
      | Explorer ->
        ( explorer
            studio
            view
            resources
            ~notice:(if explorer_overlay then diagnostic else None)
            ~on_selected
        , working_copy_footer resources view )
      | Inspector -> inspected studio view resources, None
    in
    let width =
      match which, overlaid with
      | Explorer, true -> Float.min width 150.
      | Inspector, true -> Float.min width 182.
      | Explorer, false -> if Float.(width <= 940.) then 150. else 178.
      | Inspector, false -> if Float.(width <= 940.) then 182. else 218.
    in
    side resources which controls ~footer ~width ~overlaid ~close:(fun () ->
      hide panes which ~overlaid)
  in
  let explorer_tool = opener resources panes shown Explorer ~overlaid:compact in
  let leading_tool = Option.some_if compact explorer_tool in
  let trailing_tools =
    [ Option.some_if
        ((not compact) && not shown.explorer)
        explorer_tool
    ; Option.some_if
        (inspector_overlay || not shown.inspector)
        (opener resources panes shown Inspector ~overlaid:inspector_overlay)
    ]
    |> List.filter_opt
  in
  let inline =
    (if (not compact) && shown.explorer then [ pane Explorer ~overlaid:false ] else [])
    @ [ editor_area
          docs
          view
          resources
          editors
          ~compact
          ~leading_tool
          ~trailing_tools
          ~diagnostic:(if explorer_overlay then None else diagnostic)
          open_copy
      ]
    @
    if (not inspector_overlay) && shown.inspector
    then [ pane Inspector ~overlaid:false ]
    else []
  in
  let overlays =
    match shown.overlay with
    | Some Explorer when compact -> [ pane Explorer ~overlaid:true ]
    | Some Inspector when inspector_overlay -> [ pane Inspector ~overlaid:true ]
    | Some _ | None -> []
  in
  let origin_notice =
    Option.to_list
      (Option.map origin ~f:(fun _ ->
         View.row
           ~style:
             (css
                [ Padding_left (px 14.)
                ; Padding_right (px 14.)
                ; Min_height (px 27.)
                ; Width (pc 100.)
                ; Align_items Center
                ; fill toolbar
                ; Border_bottom_width 1.
                ; Border_color rule
                ])
           [ Theme.text
               ~size:11.
               ~tone:Muted
               "Pinned source unavailable. The conversation keeps its original source."
           ]))
  in
  { Workbench.title = "Agent Studio"
  ; body =
      View.column
        ~key:(key "studio-workspace")
        ~style:(css [ Width (pc 100.); Grow 1.; Min_height (px 0.); fill base ])
        ([ title studio view resources ~compact ~open_explorer:open_copy ]
         @ origin_notice
         @ [ View.row
               ~key:(key "studio-workspace-split")
               ~style:
                 (css [ Width (pc 100.); Grow 1.; Min_height (px 0.); Position Relative ])
               (inline @ overlays)
           ])
  ; inspector = None
  ; developer_dock = None
  }
;;

let component studio ~window graph =
  let open Cont.Let_syntax in
  let panes =
    Var.create
      { explorer = true
      ; inspector = true
      ; overlay = None
      ; restored = None
      ; generation = 0
      }
  in
  let docs = Studio.documents studio in
  let editors = editors studio window graph in
  let focus =
    let%arr _documents = Docs.changes docs
    and editors = editors in
    Option.filter (Docs.focus_request docs) ~f:(fun (id, _) ->
      Option.exists (Map.find editors id) ~f:Result.is_ok)
  in
  let on_focus =
    let%arr editors = editors in
    function
    | Some (id, request) ->
      (match Map.find editors id with
       | Some (Ok editor) -> Docs.focus_view docs window editor ~id ~request
       | _ -> Effect.Ignore)
    | None -> Effect.Ignore
  in
  Cont.Edge.on_change focus ~equal:[%equal: (int * int) option] ~callback:on_focus graph;
  let%arr shown = Var.value panes
  and editors = editors
  and _sources = Studio.changes studio
  and _documents = Docs.changes docs in
  fun ~origin context resources ->
    render studio panes shown editors ~origin context resources
;;

let close_sheet studio ~compact =
  let docs = Studio.documents studio in
  Option.bind (Studio.view studio).endpoint ~f:(fun _ ->
    Option.map (Docs.pending_close docs) ~f:(fun request ->
      let tab = Docs.closing_tab request in
      Confirmation_sheet.create_with_content
        ~key:(Key.of_int (Tab.id tab))
        ~title:"Close source tab?"
        ~width:410.
        ~content:
          (Theme.text
             ~tone:Secondary
             (sprintf
                "%s has unsaved changes. You can reopen the draft from its source in \
                 Explorer."
                (Tab.label tab)))
        ~cancel_label:"Cancel"
        ~promote_cancel:true
        ~cancel:(fun () -> Docs.cancel_close docs request)
        ~confirm_label:"Keep draft and close"
        ~confirm:(fun () -> Docs.keep_draft docs request)
        ~confirm_enabled:true
        ~destructive:false
        ~compact
        ()))
;;
