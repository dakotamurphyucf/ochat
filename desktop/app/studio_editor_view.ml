open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
open Studio_widgets
module Studio = Desktop_studio
module Docs = Studio.Documents
module Tab = Docs.Tab
module Native = Gpuio_eio.Editor_document
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Theme = Desktop_theme
module View = Gpuio.View
module Assistance = Studio_editor_assistance
module A = Agent_protocol.Authoring
module Dock = Studio_testing_native.Developer_dock
module Repl = Studio_repl_native.Repl_workspace
module Repl_placement = Studio_repl_native.Repl_placement

let px = Length.px_exn
let pc = Length.percent_exn
let css = Style.create_exn
let key = Key.of_string_exn
let rgb = Color.rgb_exn
let fill color = Style.Property.Background (Background.solid color)
let source_surface = rgb 0x161820

type t = Native.View.t Or_error.t Int.Map.t

let editor editors tab = Map.find editors (Tab.id tab) |> Option.bind ~f:Result.ok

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
             | Script_capture script, _ ->
               "Read-only script · " ^ script.script_id ^ " · " ^ script.environment
             | Working_copy, Clean -> "Opened source"
             | Working_copy, Dirty -> "Unsaved draft"
             | Working_copy, Composing -> "Composing text"
           in
           let format = Studio_source_kind.label (Tab.kind tab) in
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
          | Captured _ | Script_capture _ -> capture_editor_config)
      in
      Native.View.create window ~document ~config graph)
    graph
;;

let tab_name tab =
  match Tab.origin tab with
  | Working_copy -> Tab.label tab
  | Captured _ -> "Captured " ^ Tab.label tab
  | Script_capture _ -> "External script " ^ Tab.label tab
;;

let source_tabs docs resources ~compact ~repl ~repl_active tabs active =
  let repl_id = choice_id "chatml-repl" in
  let repl_option =
    Choice.create ~id:repl_id ~label:"ChatML REPL" () |> Or_error.ok_exn
  in
  let id tab = choice_id (Tab.id tab |> Int.to_string) in
  let selected = if repl_active then Some repl_id else Option.map active ~f:id in
  let options =
    List.map tabs ~f:(fun tab ->
      Choice.create ~id:(id tab) ~label:(tab_name tab) () |> Or_error.ok_exn)
    @ List.filter [ repl_option ] ~f:(fun _ -> Repl.has_tab repl)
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
      ~item_styles:
        [ ( repl_id
          , Style.with_state_exn
              tab_style
              Selected
              [ Border_color (Theme.color Success); fill base ] )
        ]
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
  let content =
    if not (Repl.has_tab repl)
    then content
    else (
      let label =
        View.row
          ~style:(css [ Align_items Center; Gap (px 7.) ])
          [ icon resources Terminal ~size:14. Success
          ; Theme.text ~size:12. "ChatML REPL"
          ]
      in
      let close =
        glyph_button
          resources
          Close
          ~size:(if compact then 30. else 26.)
          ~label:"Close REPL tab"
          (fun () -> Repl.close_tab repl)
      in
      content
      @ [ ( repl_id
          , View.Tab_content.create ~label:(Custom label) ~suffix:close ()
            |> Or_error.ok_exn )
        ])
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
      if Choice.Id.equal selected repl_id
      then Repl.place repl Editor_tab
      else
        List.find tabs ~f:(fun tab -> Choice.Id.equal (id tab) selected)
        |> Option.value_map ~default:Effect.Ignore ~f:(fun tab ->
          match Repl.current_placement repl with
          | Docked | Hidden -> Docs.select docs tab
          | Editor_tab | Expanded _ ->
            Effect.bind (Repl.place repl Hidden) ~f:(fun () ->
              if Repl_placement.equal (Repl.current_placement repl) Hidden
              then Docs.select docs tab
              else Effect.Ignore)))
    ()
  |> Or_error.ok_exn
;;

let assistance_menu_style ~compact =
  let transparent = Color.with_opacity toolbar 0. |> Or_error.ok_exn in
  css
    [ Display Flex
    ; Align_items Center
    ; Justify_content Center
    ; Min_height (px (if compact then 44. else 32.))
    ; Margin_right (px 4.)
    ; Radius 6.
    ; Border_color transparent
    ; fill transparent
    ; Foreground (Theme.color Secondary)
    ]
  |> fun style ->
  Style.with_state_exn
    style
    Hovered
    [ fill Theme.raised; Foreground (Theme.color Primary) ]
  |> fun style ->
  Style.with_state_exn style Focused [ Border_width 2.; Border_color Theme.focus ]
;;

let assistance_controls editors assistance active ~compact ~resources =
  let source =
    Option.bind active ~f:(fun tab ->
      match Tab.origin tab with
      | Working_copy | Script_capture _ ->
        Option.map (editor editors tab) ~f:(fun view -> tab, view)
      | Captured _ -> None)
  in
  let command ?(admitted = source) name label shortcuts on_invoke =
    let id =
      Command.Id.of_string ("ochat.studio.assistance." ^ name) |> Or_error.ok_exn
    in
    let on_invoke () =
      Option.value_map admitted ~default:Effect.Ignore ~f:(fun (tab, view) ->
        on_invoke tab view)
    in
    Command.create ~id ~label ~enabled:(Option.is_some admitted) ~shortcuts ~on_invoke ()
    |> Or_error.ok_exn
  in
  let complete =
    Shortcut.create ~key:"space" ~modifiers:[ Control ] ~priority:Override ()
    |> Or_error.ok_exn
  in
  let function_key modifiers =
    Shortcut.create ~key:"f12" ~modifiers ~text_input:Always () |> Or_error.ok_exn
  in
  let run request tab view = Assistance.command assistance ~view tab request in
  let offer kind tab view =
    run (Completions (kind, Studio_completion_appearance.create resources)) tab view
  in
  let working =
    Option.filter source ~f:(fun (tab, _) ->
      match Tab.origin tab with
      | Working_copy -> true
      | Captured _ | Script_capture _ -> false)
  in
  let chatmd =
    Option.filter working ~f:(fun (tab, _) ->
      Studio_source_kind.equal (Studio_source_kind.of_member (Tab.label tab)) Chatmd)
  in
  let commands =
    [ command
        ~admitted:working
        "complete"
        "Show completions"
        [ complete ]
        (offer Suggestions)
    ; command
        ~admitted:working
        "checked-template"
        "Show checked script example"
        []
        (offer Checked_template)
    ; command
        ~admitted:working
        "information"
        "Show symbol info"
        []
        (run Symbol_information)
    ; command "definition" "Go to definition" [ function_key [] ] (run Go_to_definition)
    ; command
        "references"
        "Find references"
        [ function_key [ Shift ] ]
        (run Find_references)
    ]
    @ Option.value_map chatmd ~default:[] ~f:(fun _ ->
      [ command "script" "Select ChatMD script" [] (run (Select_script None))
      ; command "external" "Open external script" [] (run (Open_external_script None))
      ])
  in
  let menu =
    Option.map source ~f:(fun _ ->
      let items =
        List.map commands ~f:(fun command -> Menu.Item.Command (Command.id command))
      in
      let menu = Menu.create ~label:"Assistance" items |> Or_error.ok_exn in
      View.menu_button
        ~key:(key "studio-source-assistance")
        ~style:(assistance_menu_style ~compact)
        ~menu
        ())
  in
  Command.Registry.create commands |> Or_error.ok_exn, menu
;;

let pointer_input =
  let subscribe kind = Input_region.Subscription.create kind () |> Or_error.ok_exn in
  Input_region.Config.create
    ~label:"Source hover"
    [ subscribe Mouse_move
    ; subscribe Mouse_leave
    ; subscribe Mouse_down
    ; subscribe Key_down
    ; subscribe Scroll
    ]
  |> Or_error.ok_exn
;;

let reference_label (value : Assistance.reference) =
  let source offset =
    let source = A.Analysis.Byte_range.source offset in
    A.Source.id source |> Chatml_source.Id.relative_path
  in
  let format range =
    sprintf "%s · byte %d" (source range) (A.Analysis.Byte_range.start_byte range)
  in
  match value.destination.reveal with
  | Some { member; location } ->
    let span = Chatml_source.Location.span location.bytes in
    sprintf "%s:%d:%d" member span.left.line (location.grapheme_column + 1), None
  | None ->
    (match A.Analysis.Site.projection value.destination.site with
     | Some (Approximate_declaration range) -> format range, Some "Approximate"
     | Some (External_origin { member; _ }) -> member, Some "External attachment"
     | Some (Authored_exact range) -> format range, Some "Source unavailable"
     | None ->
       format (A.Analysis.Site.native value.destination.site), Some "Source unavailable")
;;

let references_panel assistance tab view (references : Assistance.references) ~compact =
  let close () = Assistance.close_popover assistance ~view tab in
  let row index (value : Assistance.reference) =
    let name, accuracy = reference_label value in
    let role =
      match value.kind with
      | Definition -> "Declaration"
      | Reference -> "Reference"
    in
    let text =
      View.row
        ~style:(css [ Gap (px 6.); Align_items Center; Justify_content Space_between ])
        [ Theme.text ~size:11. ~tone:Primary name
        ; Theme.text
            ~size:10.
            ~tone:Muted
            (String.concat ~sep:" · " (role :: Option.to_list accuracy))
        ]
    in
    match value.destination.reveal with
    | Some _ ->
      View.button_with_content
        ~key:(Key.of_int index)
        ~accessible_name:(role ^ " " ^ name)
        ~style:(css [ Min_height (px (if compact then 44. else 29.)); Width (pc 100.) ])
        ~on_click:(fun () ->
          Assistance.reveal_reference assistance ~view tab references value)
        text
      |> Or_error.ok_exn
    | None -> text
  in
  let count =
    List.count references.rows ~f:(fun row ->
      Gpuio.Editor_navigation.Kind.equal row.kind Reference)
  in
  let title =
    match count, references.partial with
    | 0, _ -> "No recorded references"
    | _, true -> sprintf "%d references shown" count
    | 1, false -> "1 reference"
    | _, false -> sprintf "%d references" count
  in
  [ Theme.text ~size:11. ~weight:650 ~tone:Accent title
  ; View.column
      ~style:(css [ Overflow_y Scroll; Min_height (px 0.); Gap (px 5.) ])
      (List.mapi references.rows ~f:row)
  ; button ~compact "Close references" close
  ]
;;

let symbol_panel assistance tab view (symbol : Assistance.symbol) ~compact =
  let module Display = A.Analysis.Query.Display in
  let label =
    match Display.kind symbol.display with
    | Type -> "Symbol info"
    | Signature -> "Signature"
  in
  let provenance =
    match Display.completeness symbol.display with
    | Complete -> "Checked"
    | Truncated _ -> "Checked · Display shortened"
  in
  let run command () = Assistance.command assistance ~view tab command in
  [ Theme.text ~size:11. ~weight:650 ~tone:Accent label
  ; View.column
      ~style:(css [ Min_height (px 0.); Overflow_y Scroll; Padding (px 5.); fill base ])
      [ Theme.mono ~size:11. (Display.text symbol.display) ]
  ; Theme.text
      ~tone:Muted
      ~size:10.
      (String.concat
         ~sep:" · "
         (provenance :: (Option.to_list symbol.script_id @ [ symbol.environment ])))
  ; View.row
      ~style:(css [ Gap (px 5.) ])
      [ button ~compact "Definition" (run Go_to_definition)
      ; button ~compact "References" (run Find_references)
      ]
  ]
;;

let assistance_popover
      editors
      assistance
      active
      data
      ~compact
      ~editor_left
      ~editor_width
      ~window_height
      anchor
  =
  let owner =
    Option.bind active ~f:(fun tab ->
      Option.map (editor editors tab) ~f:(fun view -> tab, view))
  in
  let close = function
    | Overlay.Dismissal.Escape ->
      Option.value_map owner ~default:Effect.Ignore ~f:(fun (tab, view) ->
        Assistance.close_popover assistance ~view tab)
    | Outside_pointer -> Assistance.dismiss_popover assistance
  in
  let width = Float.max 1. (Float.min 330. (editor_width -. 24.)) in
  let max_height = 180. in
  let placement =
    Option.bind data ~f:(fun (data : Assistance.popover) -> data.anchor)
    |> Option.map ~f:(fun geometry ->
      let x = Editor_geometry.x geometry in
      let top = Editor_geometry.y geometry in
      let bottom = top +. Editor_geometry.height geometry in
      let left = editor_left +. 12. in
      let right = editor_left +. editor_width -. 12. -. width in
      let x = Float.max left (Float.min x right) in
      let corner, y =
        if
          Float.(
            bottom +. 5. +. max_height <= window_height -. 5. || top < max_height +. 5.)
        then Placement.Corner.Top_left, bottom +. 5.
        else Bottom_left, top -. 5.
      in
      Placement.at_point ~corner ~viewport_margin:5. ~x ~y () |> Or_error.ok_exn)
    |> Option.value_or_thunk ~default:(fun () ->
      Placement.create ~side:Bottom ~align:End ~offset:5. () |> Or_error.ok_exn)
  in
  let content =
    Option.map2 owner data ~f:(fun (tab, view) data ->
      let rows =
        match data.Assistance.content with
        | Symbol symbol -> symbol_panel assistance tab view symbol ~compact
        | Reference_list references ->
          references_panel assistance tab view references ~compact
        | Script_choices { ids; external_only } ->
          let label =
            if external_only then "Open external script" else "Select ChatMD script"
          in
          Theme.text ~size:11. ~weight:650 ~tone:Accent label
          :: List.map ids ~f:(fun id ->
            button ~compact id (fun () ->
              let command : Assistance.command =
                if external_only
                then Open_external_script (Some id)
                else Select_script (Some id)
              in
              Assistance.command assistance ~view tab command))
      in
      View.column
        ~style:(css [ Max_height (px max_height); Min_height (px 0.); Gap (px 5.) ])
        rows)
  in
  let config =
    Overlay.Config.create
      ~label:"Source assistance"
      ~width
      ~placement
      ~dismiss_on_outside_pointer:true
      ()
    |> Or_error.ok_exn
  in
  View.popover
    ~key:(key "studio-source-assistance-popover")
    ~style:
      (css
         [ Padding (px 7.); Border_width 1.; Border_color rule; Radius 7.; fill toolbar ])
    ~config
    ~anchor
    ~on_dismiss:close
    content
;;

let render
      (editors : t)
      docs
      resources
      ~source_host_visible
      ~compact
      ~leading_tool
      ~trailing_tools
      ~developer_dock
      ~developer_body_open
      ~repl
      ~console
      ~diagnostic
      ~assistance
      ~assistance_message
      ~assistance_popover:popover
      ~editor_left
      ~editor_width
      ~window_height
      ~open_copy
  =
  let tabs = if source_host_visible then Docs.tabs docs else [] in
  let active = if source_host_visible then Docs.current docs else None in
  let is_active tab =
    Option.exists active ~f:(fun active -> Tab.id active = Tab.id tab)
  in
  let placement = Repl.placement repl in
  let compact_width = Float.(editor_width <= 570.) in
  let compact_repl =
    Repl_placement.equal placement Docked
    && (compact_width || Dock.short_window ~window_height)
  in
  let compact_dock = compact_repl || (compact_width && developer_body_open) in
  (* A compact dock and the editor share the space below the actual Studio
     header and optional publication banner. Keep two source lines available
     before allocating the rest to the dock. *)
  let source_minimum = Min_height (px (if compact_dock then 48. else 105.)) in
  let repl_active =
    match placement with
    | Editor_tab | Expanded _ -> true
    | Hidden | Docked -> false
  in
  let visible_document = if repl_active then None else active in
  let strip = source_tabs docs resources ~compact ~repl ~repl_active tabs active in
  let commands, assistance_menu =
    assistance_controls editors assistance visible_document ~compact ~resources
  in
  let assistance_menu =
    Option.map
      assistance_menu
      ~f:
        (assistance_popover
           editors
           assistance
           visible_document
           popover
           ~compact
           ~editor_left
           ~editor_width
           ~window_height)
  in
  let empty =
    Option.some_if
      (List.is_empty tabs)
      (View.column
         ~key:(key "studio-empty-editor")
         ~style:
           (css
              [ Grow 1.
              ; source_minimum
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
      ~style:
        (css
           ((if repl_active then [ Display Hidden ] else [])
            @ [ Grow 1.; source_minimum; Width (pc 100.); fill base ]))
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
                [ View.input_region
                    ~key:(key "studio-source-input")
                    ~config:pointer_input
                    ~style:
                      (css [ Grow 1.; source_minimum; Width (pc 100.); Direction Column ])
                    ~on_event:(function
                      | Mouse_move { pressed_button = None; _ } ->
                        Assistance.pointer assistance tab
                      | Mouse_leave | Mouse_down _ | Key_down _ ->
                        Assistance.cancel_pointer_start assistance tab
                      | Scroll _ -> Assistance.dismiss_popover assistance
                      | _ -> Effect.Ignore)
                    [ Native.View.view
                        ~style:
                          (css
                             (Width (pc 100.)
                              :: Grow 1.
                              :: source_minimum
                              :: fill source_surface
                              :: List.map
                                   (Theme.mono_style ~size:13.5 ~weight:400 ~tone:Primary)
                                   ~f:(function
                                   | Foreground _ -> Foreground (rgb 0xe2e4ed)
                                   | property -> property)))
                        editor
                    ]
                ])
         | Some (Error _) | None -> None))
  in
  let console_style =
    match placement with
    | Hidden -> [ Display Hidden ]
    | Docked ->
      let height = Dock.height ~selected:Repl ~width:editor_width ~window_height in
      [ Height (px (height -. Dock.tab_strip_height)); Shrink 1. ]
    | Editor_tab | Expanded _ -> [ Grow 1. ]
  in
  (* A placement changes the same console slot's layout. Its input and
     transcript never become children of a different dock or source tab. *)
  let console =
    View.column
      ~key:(key "studio-repl-console-slot")
      ~style:(css (Width (pc 100.) :: Min_height (px 0.) :: console_style))
      [ console ]
  in
  let dock = Option.to_list developer_dock in
  let tools =
    match placement with
    | Docked -> dock @ [ console ]
    | Hidden | Editor_tab | Expanded _ -> console :: dock
  in
  View.command_scope
    ~commands
    ~key:(key "studio-editor-area")
    ~style:
      (css
         [ Direction Column; Grow 1.; Min_width (px 0.); Min_height (px 0.); fill base ])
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
         (Option.to_list leading_tool
          @ (strip :: Option.to_list assistance_menu)
          @ trailing_tools)
     ]
     @ Option.to_list
         (Option.map visible_document ~f:(fun tab ->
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
     @ [ editor ]
     @ (if repl_active
        then []
        else
          [ editor_status
              docs
              visible_document
              ~diagnostic:(Option.first_some diagnostic assistance_message)
          ])
     @ tools)
;;

let component studio ~window graph =
  let open Cont.Let_syntax in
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
  let lexical_placement =
    let%arr _documents = Docs.changes docs
    and _studio = Studio.changes studio
    and editors = editors in
    if Studio.visible studio
    then
      let open Option.Let_syntax in
      let%bind tab = Docs.current docs in
      let id = Tab.id tab in
      let selected_paint =
        match Tab.kind tab with
        | Common _ -> true
        | _ -> Option.is_none (Tab.attachment tab)
      in
      let%bind () =
        Option.some_if
          (selected_paint && Option.exists (Map.find editors id) ~f:Result.is_ok)
          ()
      in
      let%map revision = Tab.pending_lexical tab in
      id, revision
    else None
  in
  let refresh placement =
    let selected =
      Option.bind placement ~f:(fun (id, _) ->
        Option.filter (Docs.current docs) ~f:(fun tab -> Int.equal id (Tab.id tab)))
    in
    Docs.refresh_lexical docs window selected ~current:(fun () -> Studio.visible studio)
  in
  Cont.Edge.on_change
    lexical_placement
    ~equal:[%equal: (int * Gpuio.Text_input.Revision.t) option]
    ~callback:(Cont.return refresh)
    graph;
  Cont.Edge.lifecycle ~on_deactivate:(Cont.return (refresh None)) graph;
  editors
;;

let close_sheet studio ~resources ~compact =
  let docs = Studio.documents studio in
  let projection = Studio.view studio in
  if Option.is_none projection.endpoint && Option.is_none projection.local
  then None
  else
    Option.map (Docs.pending_close docs) ~f:(fun request ->
      let tab = Docs.closing_tab request in
      let discard = Docs.is_discard request in
      let description =
        if Docs.closing_clean_retained_draft request
        then
          "Your editor matches the file on disk. Discard the draft previously kept on \
           this Mac and close its tab?"
        else if discard
        then sprintf "Discard the unsaved edits in %s and close its tab?" (Tab.label tab)
        else
          "Keep this draft available from Explorer until you quit OChat. Use Save to \
           write it to disk."
      in
      Confirmation_sheet.create_with_content
        ~key:(key (sprintf "studio-close-%d-%b" (Tab.id tab) discard))
        ~title:
          (if discard then "Discard source draft?" else "Close " ^ Tab.label tab ^ "?")
        ~appearance:Compact_decision
        ~leading:(sheet_glyph resources File_text)
        ~subtitle:description
        ~width:416.
        ~content:
          (View.column
             (if discard
              then []
              else
                [ button "Discard draft…" (fun () -> Docs.review_discard docs request) ]))
        ~cancel_label:"Keep editing"
        ~focus_cancel:true
        ~cancel:(fun () -> Docs.cancel_close docs request)
        ~confirm_label:(if discard then "Discard draft" else "Keep draft and close")
        ~confirm:(fun () ->
          if discard then Docs.discard docs request else Docs.keep_draft docs request)
        ~confirm_enabled:true
        ~destructive:discard
        ~compact
        ())
;;
