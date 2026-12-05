open! Core
open Gpuio
open Style.Property
module Resources = Ochat_desktop_ui.Resources
module Theme = Ochat_desktop_ui.Desktop_theme
module Effect = Bonsai.Effect
module State = Conversation_inspector_state
module Section = State.Section
module Details = Conversation_details

type placement =
  | Docked
  | Overlay
  | Full_track
[@@deriving equal, sexp_of]

let placement ~width =
  if Float.(width <= 540.)
  then Full_track
  else if Float.(width <= 760.)
  then Overlay
  else Docked
;;

let dock_width = 302.

type t =
  { state : State.t
  ; details : Details.t
  ; current : unit -> bool
  ; changed : unit -> unit
  }

let create ~state ~details ~current ~changed = { state; details; current; changed }
let is_open t ~width = State.is_open t.state ~width
let key = Key.of_string_exn
let px = Length.px_exn
let pc = Length.percent_exn
let rgb = Color.rgb_exn
let style = Style.create_exn
let fill color = Style.Property.Background (Background.solid color)
let pane_fill = rgb 0x202231

let update t f =
  Effect.of_thunk (fun () ->
    if t.current ()
    then (
      f t.state;
      t.changed ()))
;;

let icon_button
      ~key:button_key
      ~resources
      ~label
      ~icon
      ~fallback
      ~outlined
      ~active
      ~on_click
  =
  let background, border =
    if active then rgb 0x35364c, rgb 0x625f85 else pane_fill, Theme.line
  in
  let button_style =
    style
      [ Width (px 28.)
      ; Height (px 28.)
      ; Padding (px 0.)
      ; Align_items Center
      ; Justify_content Center
      ; Border_width 1.
      ; Border_color (if outlined then border else pane_fill)
      ; Radius 6.
      ; fill background
      ]
    |> fun style ->
    Style.with_state_exn style Hovered [ fill Theme.raised ]
    |> fun style ->
    Style.with_state_exn style Pressed [ fill (rgb 0x3b3952) ]
    |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
  in
  View.button_with_content
    ~key:(key button_key)
    ~style:button_style
    ~accessible_name:label
    ~on_click
    (Resources.toolbar_glyph resources icon ~fallback)
  |> Or_error.ok_exn
;;

let trigger ?(model_available = false) t ~width ~resources =
  let position =
    if Float.(width <= 540.) then 10. else if Float.(width <= 760.) then 15. else 23.
  in
  let focus = State.opener_focus t.state ~model_available in
  let id =
    Option.value_map
      focus
      ~default:"inspector-trigger"
      ~f:(sprintf "inspector-trigger-%d")
  in
  View.focus_scope
    ~key:(key id)
    ~style:
      (style
         [ Position Absolute
         ; Right (px position)
         ; Top (px (if Float.(width <= 440.) then 39. else 22.))
         ; Width (px 28.)
         ; Height (px 28.)
         ])
    ~config:(Focus_scope.create ~auto_focus:(Option.is_some focus) ())
    [ icon_button
        ~key:"session-inspector"
        ~resources
        ~label:"Session inspector"
        ~icon:Inspector_panel_right
        ~fallback:"◫"
        ~outlined:true
        ~active:(is_open t ~width)
        ~on_click:(fun () -> update t (fun state -> State.toggle state ~width))
    ]
;;

let choice_id section = Choice.Id.of_string (Section.label section) |> Or_error.ok_exn

let section_style : Section.t -> Resources.Icon.t * int * int * int = function
  | Details -> Inspector_sliders_horizontal, 0xbbadff, 0x625f85, 0x35364c
  | Runs -> Activity, 0x86ddc8, 0x506e73, 0x2f3b46
  | Goals -> Inspector_target, 0xf3bd88, 0x74645e, 0x3b383f
  | Schedules -> Inspector_calendar_clock, 0x9fc6e2, 0x59677b, 0x323849
  | Skills -> Inspector_layers, 0xd8a3ce, 0x6b5b75, 0x383547
  | Recovery -> Inspector_history, 0xd4b4c9, 0x6a6173, 0x373746
;;

let alpha color alpha =
  Color.rgba
    ~red:((color lsr 16) land 255)
    ~green:((color lsr 8) land 255)
    ~blue:(color land 255)
    ~alpha
  |> Or_error.ok_exn
;;

let shadow ~color ~x ~y ~blur ~inset =
  Shadow.create ~color ~offset_x:x ~offset_y:y ~blur ~spread:0. ~inset ()
  |> Or_error.ok_exn
;;

let command ~name ~label ~keys on_invoke =
  let shortcuts =
    List.map keys ~f:(fun key ->
      Shortcut.create ~key ~priority:Override ~text_input:Never () |> Or_error.ok_exn)
  in
  let id = Command.Id.of_string name |> Or_error.ok_exn in
  Command.create ~id ~label ~shortcuts ~on_invoke () |> Or_error.ok_exn
;;

let tabs t ~width ~resources =
  let selected = State.selected t.state in
  let tab_width = Float.round_down ((width -. 30.) /. 3.) in
  let choices =
    List.map Section.all ~f:(fun section ->
      Choice.create ~id:(choice_id section) ~label:(Section.label section) ()
      |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let config =
    Choice.Config.create
      ~options:choices
      ~label:"Inspector sections"
      ~selected:(Some (choice_id selected))
      ()
    |> Or_error.ok_exn
  in
  let label_and_style section =
    let icon, tone, border, background = section_style section in
    let active = Section.equal section selected in
    let label =
      View.row
        ~style:(style [ Align_items Center; Gap (px 5.) ])
        [ Resources.icon resources icon ~size:14. ~color:(rgb tone) ()
        ; View.text
            ~style:
              (style
                 [ Font_size 12.
                 ; Font_weight 610
                 ; Foreground (if active then rgb tone else Theme.color Secondary)
                 ; White_space No_wrap
                 ])
            (Section.label section)
        ]
    in
    let underline = shadow ~color:(alpha tone 82) ~x:0. ~y:(-1.) ~blur:0. ~inset:true in
    let item =
      style
        ([ Width (px tab_width)
         ; Radius 6.
         ; Border_width 1.
         ; Border_color (if active then rgb border else alpha 0 0)
         ; fill (if active then rgb background else pane_fill)
         ]
         @ if active then [ Shadows [ underline ] ] else [])
      |> fun style ->
      Style.with_state_exn style Hovered [ fill (rgb 0x2d3041) ]
      |> fun style ->
      Style.with_state_exn style Pressed [ fill (rgb 0x3d3e54) ]
      |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
    in
    (choice_id section, label), (choice_id section, item)
  in
  let labels, item_styles = List.map Section.all ~f:label_and_style |> List.unzip in
  let appearance =
    Tab_bar.Appearance.create
      ~variant:Outline
      ~height:31.
      ~gap:4.
      ~padding:6.
      ~item_styles
      ()
    |> Or_error.ok_exn
  in
  let tab_list =
    View.tab_bar_with_labels
      ~key:(key "sections")
      ~style:
        (style
           [ Direction Row
           ; Wrap Wrap
           ; Column_gap (px 4.)
           ; Row_gap (px 4.)
           ; Padding_left (px 11.)
           ; Padding_right (px 11.)
           ; Padding_bottom (px 10.)
           ; Border_bottom_width 1.
           ; Border_color Theme.line
           ])
      ~appearance
      ~config
      ~labels
      ~on_select:(fun id ->
        match
          List.find Section.all ~f:(fun section -> Choice.Id.equal (choice_id section) id)
        with
        | None -> Effect.Ignore
        | Some section -> update t (fun state -> State.select state section))
      ()
    |> Or_error.ok_exn
  in
  let move =
    command
      ~name:"conversation.inspector.move-row"
      ~label:"Switch inspector tab row"
      ~keys:[ "up"; "down" ]
      (fun () -> update t State.move_row)
    |> List.return
    |> Command.Registry.create
    |> Or_error.ok_exn
  in
  let focus = State.tab_focus t.state in
  View.focus_scope
    ~key:(key (sprintf "inspector-tabs-%d" focus))
    ~config:(Focus_scope.create ~auto_focus:(focus <> 0) ())
    [ View.command_scope
        ~style:(style [ Direction Column; Width (pc 100.) ])
        ~commands:move
        [ tab_list ]
    ]
;;

type section_rows =
  Section.t -> (Key.t * Ochat_desktop_ui.Workbench.action View.t) list option

let model_shortcut t ~resources ~model =
  let focus = State.model_opener_focus t.state in
  let name =
    Option.value_map
      focus
      ~default:"configuration-shortcut"
      ~f:(sprintf "configuration-shortcut-%d")
  in
  Conversation_configuration.shortcut
    ~resources
    ~key:(key name)
    ~model
    ~focus:(Option.is_some focus)
    ~open_details:(fun () ->
      update t (fun state ->
        State.open_model state ~row:Conversation_configuration.row_key))
;;

let panel t ~resources ~activity ~section_rows ~controls ~configuration ~prompt_upgrade =
  let selected = State.selected t.state in
  let label = Section.label selected in
  let rows =
    match selected, t.details with
    | Details, Current _ ->
      Conversation_inspector_cards.detail_rows
        ~resources
        ~activity
        ~controls
        ~configuration
        ~prompt_upgrade
        t.details
      @ Option.value (section_rows selected) ~default:[]
    | Details, details ->
      Conversation_inspector_cards.detail_rows
        ~resources
        ~activity
        ~controls:[]
        ~configuration:None
        ~prompt_upgrade:None
        details
    | _, Current _ ->
      Option.value_or_thunk (section_rows selected) ~default:(fun () ->
        [ ( key "unavailable"
          , Conversation_inspector_cards.unavailable
              label
              "This section is unavailable for this session." )
        ])
    | _, (Reconnecting _ | Disconnected _ | Unavailable) ->
      [ ( key "unavailable"
        , Conversation_inspector_cards.unavailable
            label
            "Verify access to this session to open this section." )
      ]
  in
  let version = State.pane_version t.state in
  let config =
    Virtual_list.Config.create ~height:(Estimated 64.) ~max_active:32 ~scrollbar:true ()
    |> Or_error.ok_exn
  in
  let scroll =
    State.scroll t.state ~contains:(fun row ->
      List.exists rows ~f:(fun (id, _) -> Key.equal row id))
  in
  let content =
    View.virtual_list
      ~key:(key (sprintf "inspector-content-%d" version))
      ~style:(style [ Grow 1.; Min_height (px 0.); Width (pc 100.) ])
      ~on_viewport:(fun viewport ->
        Effect.of_thunk (fun () ->
          if t.current () && version = State.pane_version t.state
          then State.remember t.state selected viewport))
      ?scroll
      ~config
      (List.map rows ~f:(fun (id, body) ->
         ( id
         , View.column
             ~style:
               (style
                  [ Padding_left (px 15.)
                  ; Padding_right (px 15.)
                  ; Padding_bottom (px 9.)
                  ])
             [ body ] )))
    |> Or_error.ok_exn
  in
  let focus =
    let subscription = Input_region.Subscription.create Focus () |> Or_error.ok_exn in
    Input_region.Config.create ~label:(label ^ " panel") ~focus:Tab [ subscription ]
    |> Or_error.ok_exn
  in
  View.tab_panel
    ~key:(key ("inspector-panel-" ^ label))
    ~label
    ~active:true
    ~style:(style [ Direction Column; Grow 1.; Min_height (px 0.); Padding_top (px 15.) ])
    [ View.input_region
        ~key:(key "panel-focus")
        ~style:(style [ Grow 1.; Min_height (px 0.) ])
        ~config:focus
        ~on_event:(fun _ -> Effect.Ignore)
        [ content ]
    ]
;;

let pane
      t
      ~width
      ~resources
      ~activity
      ?(section_rows = fun _ -> None)
      ?(controls = [])
      ?configuration
      ?prompt_upgrade
      ()
  =
  let configuration =
    Option.map configuration ~f:(fun value ->
      let row = Conversation_configuration.row_key in
      let body = Conversation_configuration.card ~resources value in
      match value.selection, State.model_target t.state with
      | Available _, Some target when Key.equal row target ->
        (* An empty native focus scope would consume the request while the
           selected host is still reading its options. Mount it with the picker. *)
        ( row
        , View.focus_scope
            ~key:(key (sprintf "configuration-target-%d" (State.pane_version t.state)))
            ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:false ())
            [ body ] )
      | _ -> row, body)
  in
  let placement = placement ~width in
  let width = if equal_placement placement Full_track then width else dock_width in
  let box =
    match placement with
    | Docked -> [ Border_left_width 1.; Border_color Theme.line ]
    | Overlay ->
      [ Position Absolute
      ; Right (px 0.)
      ; Top (px 0.)
      ; Bottom (px 0.)
      ; Border_left_width 1.
      ; Border_color Theme.line
      ; Shadows [ shadow ~color:(alpha 0 102) ~x:(-8.) ~y:0. ~blur:24. ~inset:false ]
      ]
    | Full_track -> [ Position Absolute; Right (px 0.); Top (px 0.); Bottom (px 0.) ]
  in
  let close () = update t State.close in
  let close_commands =
    command
      ~name:"conversation.inspector.close"
      ~label:"Close inspector"
      ~keys:[ "escape" ]
      close
    |> List.return
    |> Command.Registry.create
    |> Or_error.ok_exn
  in
  let header =
    View.row
      ~key:(key "inspector-heading")
      ~style:
        (style
           [ Position Absolute
           ; Left (px 0.)
           ; Right (px 0.)
           ; Top (px 0.)
           ; Padding_top (px 12.)
           ; Padding_right (px 12.)
           ; Padding_left (px 16.)
           ; Align_items Center
           ; Justify_content Space_between
           ])
      [ Theme.text ~size:15. ~weight:690 "Session inspector"
      ; icon_button
          ~key:"close-inspector"
          ~resources
          ~label:"Close inspector"
          ~icon:Close
          ~fallback:"×"
          ~outlined:false
          ~active:false
          ~on_click:close
      ]
  in
  View.focus_scope
    ~key:(key "conversation-inspector")
    ~style:
      (style
         ([ Direction Column
          ; Align_self Stretch
          ; Width (px width)
          ; Shrink 0.
          ; Min_height (px 0.)
          ; fill pane_fill
          ; Pointer_occlusion Pointer_and_scroll
          ]
          @ box))
    ~config:(Focus_scope.create ~auto_focus:(State.focus_pane t.state) ())
    [ View.command_scope
        ~commands:close_commands
        ~style:
          (style [ Direction Column; Grow 1.; Min_height (px 0.); Padding_top (px 46.) ])
        [ tabs t ~width ~resources
        ; panel
            t
            ~resources
            ~activity
            ~section_rows
            ~controls
            ~configuration
            ~prompt_upgrade
        ; header
        ]
    ]
;;
