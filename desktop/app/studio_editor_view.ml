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

let assistance_controls editors assistance active =
  let editable =
    Option.bind active ~f:(fun tab ->
      match Tab.origin tab with
      | Working_copy -> Option.map (editor editors tab) ~f:(fun view -> tab, view)
      | Captured _ -> None)
  in
  let command name label shortcuts request =
    let id =
      Command.Id.of_string ("ochat.studio.assistance." ^ name) |> Or_error.ok_exn
    in
    let on_invoke () =
      Option.value_map editable ~default:Effect.Ignore ~f:(fun (tab, view) ->
        Assistance.command assistance ~view tab request)
    in
    Command.create ~id ~label ~enabled:(Option.is_some editable) ~shortcuts ~on_invoke ()
    |> Or_error.ok_exn
  in
  let complete =
    Shortcut.create ~key:"space" ~modifiers:[ Control ] ~priority:Override ()
    |> Or_error.ok_exn
  in
  let commands =
    [ command "complete" "Show completions" [ complete ] Completions
    ; command "information" "Show symbol info" [] Symbol_information
    ]
  in
  let menu =
    Option.map editable ~f:(fun _ ->
      let items =
        List.map commands ~f:(fun command -> Menu.Item.Command (Command.id command))
      in
      let menu = Menu.create ~label:"Assistance" items |> Or_error.ok_exn in
      View.menu_button
        ~key:(key "studio-source-assistance")
        ~style:(css [ Min_height (px 32.); Margin_right (px 4.) ])
        ~menu
        ())
  in
  Command.Registry.create commands |> Or_error.ok_exn, menu
;;

let pointer_input =
  let subscription = Input_region.Subscription.create Mouse_move () |> Or_error.ok_exn in
  Input_region.Config.create ~label:"Source hover" [ subscription ] |> Or_error.ok_exn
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
      ~diagnostic
      ~assistance
      ~assistance_message
      ~open_copy
  =
  let tabs = if source_host_visible then Docs.tabs docs else [] in
  let active = if source_host_visible then Docs.current docs else None in
  let is_active tab =
    Option.exists active ~f:(fun active -> Tab.id active = Tab.id tab)
  in
  let strip = source_tabs docs resources ~compact tabs active in
  let commands, assistance_menu = assistance_controls editors assistance active in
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
                [ View.input_region
                    ~key:(key "studio-source-input")
                    ~config:pointer_input
                    ~style:
                      (css
                         [ Grow 1.
                         ; Min_height (px 105.)
                         ; Width (pc 100.)
                         ; Direction Column
                         ])
                    ~on_event:(function
                      | Mouse_move { pressed_button = None; _ } ->
                        Assistance.pointer assistance tab
                      | _ -> Effect.Ignore)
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
                    ]
                ])
         | Some (Error _) | None -> None))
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
     @ [ editor
       ; editor_status
           docs
           active
           ~diagnostic:(Option.first_some diagnostic assistance_message)
       ]
     @ Option.to_list developer_dock)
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
        if discard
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
