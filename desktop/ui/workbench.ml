open! Core
open Gpuio
module App = Gpuio_eio.App
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Theme = Desktop_theme
module Palette = Command_palette
module Picker = Gpuio_eio.Palette_controller

type action = unit Effect.t

module Layout = struct
  type t =
    { width : float
    ; height : float
    ; fullscreen : bool
    ; rail_docked : bool
    }

  let width t = t.width
  let height t = t.height
  let compact t = Float.(t.width <= 660.)

  let toolbar_history t =
    (not (compact t)) || Float.(t.width >= if t.fullscreen then 312. else 380.)
  ;;

  let rail_width t =
    if Float.(t.width <= 800.)
    then 178.
    else if Float.(t.width <= 1080.)
    then 204.
    else 232.
  ;;

  let content_width t = if t.rail_docked then t.width -. rail_width t else t.width
  let for_route t ~rail_docked = { t with rail_docked }

  let of_snapshot (snapshot : Window.Snapshot.t) =
    { width = snapshot.content_width
    ; height = snapshot.content_height
    ; fullscreen = snapshot.fullscreen
    ; rail_docked = false
    }
  ;;
end

module Route = struct
  module Approval_id = Unique_id.Int ()

  type selection =
    { reference : Agent_protocol.Session_ref.t
    ; generation : int
    ; approval : Approval_id.t option
    }
  [@@deriving equal]

  type t =
    | Library
    | Conversation of Agent_protocol.Session_ref.t
    | Selected_conversation of selection
    | Studio of { origin : selection option }
    | Runtime_hosts
  [@@deriving equal]

  let reference = function
    | Conversation reference | Selected_conversation { reference; _ } -> Some reference
    | Library | Studio _ | Runtime_hosts -> None
  ;;

  let section = function
    | Library | Conversation _ | Selected_conversation _ -> "Sessions"
    | Studio _ -> "Agent Studio"
    | Runtime_hosts -> "Runtime hosts"
  ;;

  let id route =
    match route with
    | Library | Conversation _ | Selected_conversation _ -> "ochat.view.sessions"
    | Studio _ -> "ochat.view.studio"
    | Runtime_hosts -> "ochat.view.runtime-hosts"
  ;;

  let mount_key route =
    let reference session =
      let open Agent_protocol in
      Id.Server.to_string (Session_ref.server_id session)
      ^ "/"
      ^ Id.Session.to_string (Session_ref.session_id session)
    in
    match route with
    | Library | Runtime_hosts | Studio { origin = None } -> id route
    | Conversation session -> id route ^ "/" ^ reference session
    | Selected_conversation selected | Studio { origin = Some selected } ->
      let approval =
        Option.value_map selected.approval ~default:"embedded" ~f:Approval_id.to_string
      in
      String.concat
        ~sep:"/"
        [ id route
        ; reference selected.reference
        ; approval
        ; Int.to_string selected.generation
        ]
  ;;
end

module Visit = struct
  module Id = Unique_id.Int ()

  type kind =
    | Opened
    | Library_scope
    | Revisited

  type t =
    { id : Id.t
    ; route : Route.t
    ; kind : kind
    ; retained : Id.t list
    }
end

type content =
  { title : string
  ; body : action View.t
  ; inspector : action View.t option
  ; developer_dock : action View.t option
  }

type context =
  { layout : Layout.t
  ; route : Route.t
  ; visit_id : Visit.Id.t
  ; navigate : Route.t -> action
  ; return_to_origin : (unit -> action) option
  }

type launcher_action =
  { id : Command.Id.t
  ; label : string
  ; keywords : string list
  ; content : action Gpuio.View.t
  ; enabled : bool
  ; invoke : unit -> action
  }

(** Search belongs to the application and is scoped to one window and route.
    [observe] retires the previous query on edits, dismissal, and composition.
    [rows] returns only commands bound to the supplied native query identity.
    Command callbacks must reauthorize their original target. *)
type launcher_search =
  { observe : Route.t -> Gpuio.Command_palette.Snapshot.t option -> action
  ; rows :
      resources:Resources.registered
      -> context
      -> Gpuio.Command_palette.Snapshot.t
      -> launcher_action list
  }

type workspace_controls =
  { trigger : action View.t
  ; dialog : action View.t option
  }

type sidebar_content =
  { sections : action View.t list
  ; runtime : action View.t option
  }

type slots =
  { library : context -> content
  ; conversation : (Agent_protocol.Session_ref.t -> context -> content) option
  ; studio : (origin:Route.selection option -> context -> content) option
  ; runtime_hosts : (context -> content) option
  ; sidebar : (context -> dismiss_drawer:(unit -> action) -> sidebar_content) option
  ; status : string
  }

module Model = struct
  type overlay =
    | None_open
    | Drawer
    | Launcher
  [@@deriving equal]

  type entry =
    { id : Visit.Id.t
    ; route : Route.t
    }

  type t =
    { destination : entry
    ; kind : Visit.kind
    ; back : entry list
    ; ahead : entry list
    ; sidebar_visible : bool
    ; overlay : overlay
    }

  type intent =
    | Navigate of Route.t
    | Open_library_scope of Visit.Id.t
    | Return_to_origin of Route.selection
    | Back
    | Forward
    | Toggle_sidebar of { compact : bool }
    | Open_launcher
    | Close_overlay
    | Layout_changed of Layout.t

  let entry route = { id = Visit.Id.create (); route }

  let initial route =
    { destination = entry route
    ; kind = Visit.Opened
    ; back = []
    ; ahead = []
    ; sidebar_visible = true
    ; overlay = None_open
    }
  ;;

  let open_route t route kind =
    { t with
      destination = entry route
    ; kind
    ; back = List.take (t.destination :: t.back) 30
    ; ahead = []
    ; overlay = None_open
    }
  ;;

  let visit t : Visit.t =
    { id = t.destination.id
    ; route = t.destination.route
    ; kind = t.kind
    ; retained = List.map (t.destination :: (t.back @ t.ahead)) ~f:(fun entry -> entry.id)
    }
  ;;

  let rec apply t intent =
    match intent, t.back, t.ahead with
    | Return_to_origin selected, back, _ ->
      (match t.destination.route with
       | Studio { origin = Some origin } when Route.equal_selection selected origin ->
         let destination = Route.Selected_conversation selected in
         (match back with
          | previous :: _ when Route.equal previous.route destination -> apply t Back
          | _ -> apply t (Navigate destination))
       | _ -> t)
    | Navigate destination, _, _ ->
      if Route.equal destination t.destination.route
      then { t with overlay = None_open }
      else open_route t destination Opened
    | Open_library_scope from, _, _ ->
      if Visit.Id.equal from t.destination.id && Route.equal t.destination.route Library
      then open_route t Library Library_scope
      else t
    | Back, destination :: back, _ ->
      { t with
        destination
      ; kind = Revisited
      ; back
      ; ahead = t.destination :: t.ahead
      ; overlay = None_open
      }
    | Forward, _, destination :: ahead ->
      { t with
        destination
      ; kind = Revisited
      ; ahead
      ; back = t.destination :: t.back
      ; overlay = None_open
      }
    | (Back | Forward), _, _ -> t
    | Toggle_sidebar { compact = true }, _, _ ->
      { t with overlay = (if equal_overlay t.overlay Drawer then None_open else Drawer) }
    | Toggle_sidebar { compact = false }, _, _ ->
      { t with sidebar_visible = not t.sidebar_visible }
    | Open_launcher, _, _ -> { t with overlay = Launcher }
    | Close_overlay, _, _ -> { t with overlay = None_open }
    | Layout_changed layout, _, _ ->
      if (not (Layout.compact layout)) && equal_overlay t.overlay Drawer
      then { t with overlay = None_open }
      else t
  ;;
end

let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let rgb = Color.rgb_exn
let key = Key.of_string_exn
let solid color = Style.Property.Background (Background.solid color)
let current id = Command.Id.of_string id |> Or_error.ok_exn
let sidebar_id = current "ochat.view.sidebar"
let launcher_id = current "ochat.view.launcher"
let back_id = current "ochat.view.back"
let forward_id = current "ochat.view.forward"
let close_id = current "ochat.window.close"
let quit_id = current "ochat.application.quit"

let command
      ?(enabled = true)
      ?checked
      ?(shortcuts = [])
      ?(in_editor = false)
      id
      ~label
      on_invoke
  =
  let shortcuts =
    List.map shortcuts ~f:(fun shortcut ->
      let priority, text_input =
        if in_editor
        then Shortcut.Priority.Override, Shortcut.Text_input.Modified_only
        else Native_first, Never
      in
      Shortcut.create ~key:shortcut ~modifiers:[ Primary ] ~priority ~text_input ()
      |> Or_error.ok_exn)
  in
  Command.create ~id ~label ~enabled ?checked ~shortcuts ~on_invoke () |> Or_error.ok_exn
;;

let ax view ?label ?current ?description role =
  let metadata =
    Accessibility.create ~role ?label ?current ?description () |> Or_error.ok_exn
  in
  View.with_accessibility view metadata |> Or_error.ok_exn
;;

let destinations slots =
  [ Route.Library ]
  @ (if Option.is_some slots.studio then [ Route.Studio { origin = None } ] else [])
  @ if Option.is_some slots.runtime_hosts then [ Route.Runtime_hosts ] else []
;;

let content_for slots = function
  | Route.Library -> Some slots.library
  | Conversation session | Selected_conversation { reference = session; _ } ->
    Option.map slots.conversation ~f:(fun render -> render session)
  | Studio { origin } -> Option.map slots.studio ~f:(fun render -> render ~origin)
  | Runtime_hosts -> slots.runtime_hosts
;;

let history_buttons history ~style ~label =
  List.map history ~f:(fun (id, glyph, name, (enabled, on_click)) ->
    View.button
      ~key:(key (Command.Id.to_string id))
      ~style
      ~accessible_name:name
      ~disabled:(not enabled)
      ~on_click
      (label ~glyph ~name))
;;

let title_controls
      resources
      layout
      breadcrumb
      ~sidebar_available
      ~toggle
      ~launch
      ~history
      ~attention
  =
  let compact = Layout.compact layout in
  let icon_size = if compact then 44. else 32. in
  let square kind width =
    Style.merge
      [ Theme.button_style ~kind ~compact
      ; style
          [ Width (px width)
          ; Padding (px 0.)
          ; Shrink 0.
          ; Display Flex
          ; Direction Row
          ; Align_items Center
          ; Justify_content Center
          ; Text_align Center
          ]
      ]
  in
  let toolbar_icon ~kind ~label ~fallback name on_click =
    let icon = Resources.toolbar_glyph resources name ~fallback in
    View.button_with_content
      ~style:(square kind icon_size)
      ~accessible_name:label
      ~on_click
      icon
    |> Or_error.ok_exn
  in
  let brand_name = Float.(Layout.width layout > 280.) in
  let brand_width =
    if compact
    then Style.Property.Width (px (if brand_name then 70. else 24.))
    else Min_width (px (Layout.rail_width layout -. 72.))
  in
  let brand =
    View.row
      ~style:
        (style
           [ Align_items Center
           ; Gap (px (if compact then 5. else 8.))
           ; Shrink 0.
           ; brand_width
           ])
      ([ Resources.icon
           resources
           Brand
           ~size:(if compact then 21. else 26.)
           ~color:(Theme.color Accent)
           ~on_change:(function
             | Ready _ ->
               Effect.of_thunk (fun () -> Eio.traceln "OChat Desktop brand: decoded")
             | Loading | Failed _ -> Effect.Ignore)
           ()
       ]
       @ (if brand_name
          then [ Theme.text ~size:(if compact then 15. else 19.) ~weight:730 "OChat" ]
          else [])
       @
       if Float.(Layout.width layout > 800.)
       then [ Theme.text ~size:12. ~weight:550 ~tone:Secondary "Desktop" ]
       else [])
  in
  let nav_buttons =
    if Layout.toolbar_history layout
    then
      history_buttons history ~style:(square Quiet 32.) ~label:(fun ~glyph ~name:_ ->
        glyph)
    else []
  in
  let location =
    View.text
      ~style:
        (style
           (Theme.text_style
              ~size:(if compact then 12. else 13.)
              ~weight:600
              ~tone:Primary
            @ [ Min_width (px 0.); Grow 1.; White_space No_wrap; Text_overflow Ellipsis ]
           ))
      (if compact then breadcrumb else "OChat / " ^ breadcrumb)
  in
  let search =
    if compact
    then
      toolbar_icon
        ~kind:Default
        ~label:"Search or run a command"
        ~fallback:"⌕"
        Search
        launch
    else (
      let control =
        View.row
          ~style:(style [ Align_items Center; Gap (px 7.) ])
          [ Resources.icon resources Search ~size:14. ~color:(Theme.color Secondary) ()
          ; Theme.text ~size:12. ~tone:Secondary "Search or run a command"
          ; Theme.text ~size:11. ~tone:Muted "⌘K"
          ]
      in
      View.button_with_content
        ~style:(Theme.button_style ~kind:Default ~compact:false)
        ~accessible_name:"Search or run a command"
        ~on_click:launch
        control
      |> Or_error.ok_exn)
  in
  View.title_bar
    ~key:(key "titlebar")
    ~backend:Macos
    ~fullscreen:layout.Layout.fullscreen
    ~style:
      (style
         [ Height (px 54.)
         ; Min_height (px 54.)
         ; Shrink 0.
         ; Align_items Center
         ; Gap (px 4.)
         ; Padding_right (px (if compact then 8. else 12.))
         ; Border_bottom_width 1.
         ; Border_color Theme.line
         ; Background (Theme.gradient ~angle:100. 0x20212d 0x1c1e29)
         ])
    ([ brand ]
     @ (if sidebar_available
        then
          [ toolbar_icon ~kind:Quiet ~label:"Toggle sidebar" ~fallback:"◫" Sidebar toggle
          ]
        else [])
     @ nav_buttons
     @ [ location ]
     @ Option.to_list attention
     @ [ search ])
;;

let workspace_plate resources ~compact ~name ~label ~on_press =
  let on_click = Option.value on_press ~default:(fun () -> Effect.Ignore) in
  let style =
    Style.merge
      [ Theme.button_style ~kind:Quiet ~compact
      ; style
          [ Padding (px 8.)
          ; Radius 9.
          ; Border_width 1.
          ; Border_color (rgb 0x444251)
          ; Width (pct 100.)
          ; Background (Theme.gradient ~angle:115. 0x302d40 0x252633)
          ]
      ]
  in
  let tile =
    View.row
      ~style:
        (Style.create_exn
           [ Width (px 29.)
           ; Height (px 29.)
           ; Shrink 0.
           ; Align_items Center
           ; Justify_content Center
           ; Radius 7.
           ; Background (Theme.gradient ~angle:146. 0x584569 0x3e3450)
           ])
      [ Resources.icon resources Workspace ~size:16. ~color:(rgb 0xdecbff) () ]
  in
  let content =
    View.row
      ~style:
        (Style.create_exn [ Grow 1.; Min_width (px 0.); Align_items Center; Gap (px 8.) ])
      [ tile
      ; View.column
          ~style:(Style.create_exn [ Grow 1.; Min_width (px 0.); Overflow_x Hidden ])
          [ View.text
              ~style:
                (Style.create_exn
                   (Theme.text_style ~size:13. ~weight:700 ~tone:Primary
                    @ [ White_space No_wrap; Text_overflow Ellipsis ]))
              name
          ; Theme.text ~size:11. ~tone:Secondary "Workspace"
          ]
      ; Theme.text ~size:10. ~tone:Secondary "⌃⌄"
      ]
  in
  View.button_with_content
    ~key:(key "workspace-selector")
    ~style
    ~accessible_name:label
    ~disabled:(Option.is_none on_press)
    ~on_click
    content
  |> Or_error.ok_exn
;;

let sidebar
      resources
      slots
      destinations
      destination
      layout
      ~drawer
      ~workspace
      ~visit_id
      ~nav
      ~close
      ~history
  =
  let compact = Layout.compact layout in
  let workspace =
    if drawer
    then
      View.row
        ~style:(style [ Align_items Center; Gap (px 5.) ])
        [ View.column ~style:(style [ Grow 1.; Min_width (px 0.) ]) [ workspace ]
        ; View.button
            ~key:(key "close-sidebar")
            ~style:
              (Style.merge
                 [ Theme.button_style ~kind:Quiet ~compact
                 ; style [ Shrink 0.; White_space No_wrap ]
                 ])
            ~on_click:close
            "Close"
        ]
    else workspace
  in
  let navigation =
    List.map destinations ~f:(fun entry ->
      let selected =
        Option.is_none (Route.reference destination)
        && String.equal (Route.id destination) (Route.id entry)
      in
      let name = Route.section entry in
      let icon =
        match entry with
        | Library | Conversation _ | Selected_conversation _ -> Resources.Icon.Sessions
        | Studio _ -> Workspace
        | Runtime_hosts -> Runtime
      in
      let selected_style : Style.Property.t list =
        if selected
        then
          [ Border_width 0.
          ; Border_left_width 2.
          ; Border_color (rgb 0xc6abff)
          ; Background (Theme.gradient ~angle:100. 0x403951 0x353045)
          ]
        else []
      in
      let style =
        Style.merge [ Theme.button_style ~kind:Quiet ~compact; style selected_style ]
      in
      let content =
        View.row
          ~style:(Style.create_exn [ Align_items Center; Gap (px 8.); Width (pct 100.) ])
          [ Resources.icon resources icon ~size:15. ~color:(Theme.color Accent) ()
          ; Theme.text ~size:13.5 ~weight:(if selected then 680 else 520) name
          ]
      in
      let button =
        View.button_with_content
          ~key:(key (Route.id entry))
          ~style
          ~accessible_name:name
          ~on_click:(fun () -> nav entry)
          content
        |> Or_error.ok_exn
      in
      if selected
      then (
        let metadata =
          Accessibility.create ~current:Page ~description:"Current page" ()
          |> Or_error.ok_exn
        in
        View.with_accessibility button metadata |> Or_error.ok_exn)
      else button)
  in
  let history =
    if drawer && not (Layout.toolbar_history layout)
    then
      [ View.row
          ~style:(style [ Gap (px 6.); Align_items Center ])
          (history_buttons
             history
             ~style:(Theme.button_style ~kind:Default ~compact:true)
             ~label:(fun ~glyph:_ ~name -> name))
      ]
    else []
  in
  let extra =
    let dismiss_drawer = if drawer then close else fun () -> Effect.Ignore in
    match slots.sidebar, destination with
    | Some show, (Route.Library | Conversation _ | Selected_conversation _) ->
      show
        { layout; route = destination; visit_id; navigate = nav; return_to_origin = None }
        ~dismiss_drawer
    | _ -> { sections = []; runtime = None }
  in
  View.column
    ~key:(key "sidebar")
    ~style:
      (style
         [ Width (if drawer then pct 100. else px (Layout.rail_width layout))
         ; Min_height (px 0.)
         ; Grow (if drawer then 1. else 0.)
         ; Shrink 0.
         ; Padding_top (px 14.)
         ; Padding_left (px 11.)
         ; Padding_right (px 11.)
         ; Gap (px 12.)
         ; Border_right_width (if drawer then 0. else 1.)
         ; Border_color (rgb 0x343645)
         ; Padding_bottom (px 10.)
         ; Background (Theme.gradient ~angle:160. 0x22232f 0x191b25)
         ])
    ([ View.column
         ~style:(style [ Grow 1.; Min_height (px 0.); Gap (px 12.); Overflow_y Scroll ])
         ([ workspace ]
          @ history
          @ [ ax
                (View.column
                   ~style:(style [ Gap (px 3.) ])
                   (Theme.text ~size:12. ~weight:650 ~tone:Secondary "Workbench"
                    :: navigation))
                ~label:"Workbench"
                Navigation
            ]
          @ extra.sections)
     ]
     @ Option.to_list extra.runtime)
;;

let launcher_close resources ~compact ~dismiss =
  let close_size = if compact then 44. else 36. in
  let close_style =
    Style.merge
      [ Theme.button_style ~kind:Quiet ~compact
      ; style
          [ Width (px close_size)
          ; Padding (px 0.)
          ; Shrink 0.
          ; Display Flex
          ; Direction Row
          ; Align_items Center
          ; Justify_content Center
          ]
      ]
  in
  View.button_with_content
    ~style:close_style
    ~accessible_name:"Close command launcher"
    ~on_click:dismiss
    (Resources.toolbar_glyph resources Close ~fallback:"×")
  |> Or_error.ok_exn
;;

let launcher resources layout commands ~actions ~dismiss ~controller =
  let compact = Layout.compact layout in
  let config =
    Command_palette.Config.create
      ~label:"Search or run a command"
      ~placeholder:
        (if Option.is_some controller
         then "Search commands and sessions…"
         else "Search commands…")
      ~dismiss_on_outside_pointer:true
      ~commands
      ~search:(if Option.is_some controller then External else Substring)
      ~keywords:(List.map actions ~f:(fun action -> action.id, action.keywords))
      ()
    |> Or_error.ok_exn
  in
  let options =
    style (Theme.text_style ~size:14. ~weight:630 ~tone:Primary)
    |> fun style ->
    Style.with_state_exn
      style
      Focused
      [ Background (Background.solid (rgb 0x363345)); Border_color Theme.focus ]
  in
  let appearance =
    Command_palette.Appearance.create
      ~popup_width:(Float.clamp_exn (Layout.width layout -. 28.) ~min:1. ~max:490.)
      ~row_height:(if compact then 44. else 42.)
      ~max_visible_rows:8
      ~popup_style:(style [ solid Theme.panel; Border_color (rgb 0x515064); Radius 16. ])
      ~option_style:options
      ~empty_label:
        (if Option.is_some controller
         then "No matching commands or sessions."
         else "No matching commands.")
      ()
    |> Or_error.ok_exn
  in
  let field_style =
    style
      [ Min_height (px 44.)
      ; Padding_left (px 12.)
      ; Padding_right (px 12.)
      ; solid Theme.canvas
      ; Border_width 2.
      ; Border_color (rgb 0x515064)
      ; Radius 10.
      ; Font_size 16.
      ; Font_weight 520
      ]
    |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
  in
  let query_chrome =
    View.palette_query_chrome
      ~leading:(Resources.icon resources Search ~size:15. ~color:(Theme.color Accent) ())
      ~trailing:(launcher_close resources ~compact ~dismiss)
      ~row_style:
        (style
           [ Gap (px 8.)
           ; Padding_left (px 8.)
           ; Padding_top (px 5.)
           ; Padding_bottom (px 5.)
           ])
      ~field_style
      ()
    |> Or_error.ok_exn
  in
  let view =
    View.command_palette
      ~key:(Option.value_map controller ~default:(key "command-palette") ~f:Picker.key)
      ?on_change:(Option.map controller ~f:Picker.observe)
      ~style:(style [ Border_width 1.; Border_color (rgb 0x515064) ])
      ~config
      ~appearance
      ~on_dismiss:(fun _ -> dismiss ())
      ()
  in
  View.with_palette_content
    view
    ~query_chrome
    ~items:(List.map actions ~f:(fun action -> action.id, action.content))
    ()
  |> Or_error.ok_exn
;;

let render
      ~app
      ~window
      ~extra_overlay
      ~studio_expanded
      ~open_sessions
      ~workspace_picker
      ~launcher_actions
      ~launcher_search
      ~attention
      ~controller
      resources
      layout
      model
      slots
      dispatch
  =
  let compact = Layout.compact layout in
  let destinations = destinations slots in
  let destination, render_route =
    match content_for slots model.Model.destination.route with
    | Some render -> model.destination.route, render
    | None -> Route.Library, slots.library
  in
  let navigate route =
    if Option.is_some (content_for slots route)
    then dispatch (Model.Navigate route)
    else Effect.Ignore
  in
  let sidebar_available =
    match destination with
    | Route.Studio _ -> not studio_expanded
    | Library | Conversation _ | Selected_conversation _ | Runtime_hosts -> true
  in
  let rail_docked = sidebar_available && (not compact) && model.sidebar_visible in
  let return_to_origin =
    match destination with
    | Route.Studio { origin = Some selected } when Option.is_some slots.conversation ->
      Some (fun () -> dispatch (Model.Return_to_origin selected))
    | _ -> None
  in
  let context =
    { layout = Layout.for_route layout ~rail_docked
    ; route = destination
    ; visit_id = model.destination.id
    ; navigate
    ; return_to_origin
    }
  in
  let navigate_destination = function
    | Route.Library -> open_sessions context
    | route -> navigate route
  in
  let content = render_route context in
  let launcher_actions = launcher_actions ~resources context in
  let toggle () = dispatch (Model.Toggle_sidebar { compact }) in
  let close_overlay () = dispatch Model.Close_overlay in
  let workspace =
    let dismiss_drawer () =
      if Model.equal_overlay model.overlay Drawer then close_overlay () else Effect.Ignore
    in
    Option.value_map
      workspace_picker
      ~default:(fun () ->
        { trigger =
            workspace_plate
              resources
              ~compact
              ~name:"OChat"
              ~label:"Workspace"
              ~on_press:None
        ; dialog = None
        })
      ~f:(fun picker () -> picker ~resources context ~dismiss_drawer)
      ()
  in
  let open_launcher () = dispatch Model.Open_launcher in
  let go_back () = dispatch Model.Back in
  let go_forward () = dispatch Model.Forward in
  let back = not (List.is_empty model.back) in
  let forward = not (List.is_empty model.ahead) in
  let history =
    [ back_id, "‹", "Go back", (back, go_back)
    ; forward_id, "›", "Go forward", (forward, go_forward)
    ]
  in
  let route_commands =
    List.map destinations ~f:(fun route ->
      let shortcuts =
        match route with
        | Library -> [ "1" ]
        | Conversation _ | Selected_conversation _ | Studio _ | Runtime_hosts -> []
      in
      ( current (Route.id route)
      , Route.section route
      , shortcuts
      , fun () -> navigate_destination route ))
  in
  let controller = Option.map launcher_search ~f:(fun _ -> controller) in
  let observed =
    if Model.equal_overlay model.overlay Launcher
    then Option.bind controller ~f:Picker.snapshot
    else None
  in
  let search_rows =
    match launcher_search, observed with
    | Some search, Some snapshot when not (Palette.Snapshot.composing snapshot) ->
      search.rows ~resources context snapshot
    | _ -> []
  in
  let publication =
    Option.bind observed ~f:(fun snapshot ->
      if Palette.Snapshot.composing snapshot
      then None
      else (
        let actions =
          List.map route_commands ~f:(fun (id, label, _, _) -> id, [ label ])
          @ List.map launcher_actions ~f:(fun row -> row.id, row.label :: row.keywords)
        in
        let ids =
          Launcher_matches.commands actions ~query:(Palette.Snapshot.query snapshot)
          @ List.map search_rows ~f:(fun row -> row.id)
        in
        let configured =
          List.map actions ~f:fst @ List.map search_rows ~f:(fun row -> row.id)
        in
        Some
          ( snapshot
          , configured
          , Palette.Results.create ~commands:ids () |> Or_error.ok_exn )))
  in
  let launcher_actions = launcher_actions @ search_rows in
  let commands =
    Command.Registry.create
      (List.map route_commands ~f:(fun (id, label, shortcuts, run) ->
         command ~shortcuts id ~label run)
       @ List.map
           launcher_actions
           ~f:(fun { id; label; enabled; invoke; keywords = _; content = _ } ->
             command id ~label ~enabled (fun () ->
               Effect.bind (close_overlay ()) ~f:(fun () -> invoke ())))
       @ [ command
             ~checked:
               (if compact
                then Model.equal_overlay model.overlay Drawer
                else model.sidebar_visible)
             sidebar_id
             ~enabled:sidebar_available
             ~label:"Toggle sidebar"
             toggle
         ; command
             ~shortcuts:[ "k" ]
             ~in_editor:true
             launcher_id
             ~label:"Search or run a command"
             open_launcher
         ; command ~shortcuts:[ "[" ] ~enabled:back back_id ~label:"Go back" go_back
         ; command
             ~shortcuts:[ "]" ]
             ~enabled:forward
             forward_id
             ~label:"Go forward"
             go_forward
         ; command
             ~shortcuts:[ "w" ]
             ~in_editor:true
             close_id
             ~label:"Close Window"
             (fun () -> Effect.of_thunk (fun () -> App.Window.request_close window))
         ; command
             ~shortcuts:[ "q" ]
             ~in_editor:true
             quit_id
             ~label:"Quit OChat"
             (fun () -> Effect.of_thunk (fun () -> App.request_quit app))
         ])
    |> Or_error.ok_exn
  in
  let tile =
    Menu.create
      ~label:"View"
      (List.map route_commands ~f:(fun (id, _, _, _) -> Menu.Item.Command id)
       @ [ Separator
         ; Command launcher_id
         ; Command sidebar_id
         ; Separator
         ; Command back_id
         ; Command forward_id
         ])
    |> Or_error.ok_exn
  in
  let menus =
    View.menu_bar
      ~key:(key "native-menu")
      [ Menu.create ~label:"OChat" [ Command quit_id ] |> Or_error.ok_exn
      ; tile
      ; Menu.create ~label:"Window" [ Command close_id ] |> Or_error.ok_exn
      ]
    |> Or_error.ok_exn
  in
  let rail ~drawer =
    sidebar
      resources
      slots
      destinations
      destination
      layout
      ~drawer
      ~workspace:workspace.trigger
      ~visit_id:model.destination.id
      ~nav:navigate_destination
      ~close:close_overlay
      ~history
  in
  let bars = if rail_docked then [ rail ~drawer:false ] else [] in
  let main =
    View.column
      ~key:(key "main-content")
      ~style:(style [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ])
      [ View.focus_scope
          ~key:(key (Route.mount_key destination))
          ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:true ())
          ~style:
            (style [ Direction Column; Grow 1.; Min_width (px 0.); Min_height (px 0.) ])
          [ View.row
              ~style:(style [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ])
              (View.column
                 ~style:(style [ Grow 1.; Min_width (px 0.); Min_height (px 0.) ])
                 [ content.body ]
               :: Option.to_list content.inspector)
          ; View.column (Option.to_list content.developer_dock)
          ]
      ]
  in
  let status =
    View.row
      ~key:(key "status-bar")
      ~style:
        (style
           [ Height (px (if compact then 26. else 28.))
           ; Shrink 0.
           ; Align_items Center
           ; Gap (px 7.)
           ; Padding_left (px 14.)
           ; Border_top_width 1.
           ; Border_color Theme.line
           ; solid (rgb 0x1b1d29)
           ])
      [ View.row
          ~style:
            (style
               [ Width (px 6.); Height (px 6.); Radius 3.; solid (Theme.color Muted) ])
          []
      ; Theme.text ~size:11. ~tone:Secondary slots.status
      ]
  in
  let overlay =
    match model.overlay with
    | None_open -> []
    | Launcher ->
      let ids =
        List.map destinations ~f:(fun route -> current (Route.id route))
        @ List.map launcher_actions ~f:(fun action -> action.id)
      in
      [ launcher
          resources
          layout
          ids
          ~actions:launcher_actions
          ~dismiss:close_overlay
          ~controller
      ]
    | Drawer when compact && sidebar_available ->
      let extent = Float.min 260. (Layout.width layout *. 0.84) in
      let insets = Sheet.Insets.create ~top:54. ~bottom:26. () |> Or_error.ok_exn in
      let config =
        Sheet.Config.create ~edge:Left ~extent ~insets ~label:"Sidebar" ()
        |> Or_error.ok_exn
      in
      let backdrop = Color.rgba ~red:11 ~green:12 ~blue:22 ~alpha:54 |> Or_error.ok_exn in
      [ View.sheet
          ~key:(key "sidebar-drawer")
          ~config
          ~backdrop
          ~style:
            (style
               [ Direction Column
               ; Padding (px 0.)
               ; Border_width 0.
               ; Border_right_width 1.
               ; Border_color (rgb 0x343645)
               ; Radius 0.
               ; Background (Theme.gradient ~angle:160. 0x22232f 0x191b25)
               ])
          ~on_dismiss:(fun _ -> close_overlay ())
          (Some (rail ~drawer:true))
      ]
    | Drawer -> []
  in
  ( View.command_scope
      ~key:(key "workbench")
      ~commands
      ~style:
        (style
           [ Direction Column; Width (pct 100.); Height (pct 100.); solid Theme.canvas ])
      ([ menus
       ; title_controls
           resources
           layout
           content.title
           ~sidebar_available
           ~toggle
           ~launch:open_launcher
           ~history
           ~attention:(attention ~resources context)
       ; View.row
           ~key:(key "workspace")
           ~style:(style [ Grow 1.; Min_height (px 0.) ])
           (bars @ [ main ])
       ; ax status ~label:slots.status Status
       ]
       @ overlay
       @
       match extra_overlay with
       | Some overlay -> [ overlay ]
       | None -> Option.to_list workspace.dialog)
  , publication )
;;

let component
      ?(initial_route = Route.Library)
      ?(on_visit = fun _ ~open_library_scope:_ -> Effect.Ignore)
      ?(open_sessions = fun context -> context.navigate Library)
      ?(workspace_picker = Cont.return None)
      ?(overlay = Cont.return (fun ~layout:_ ~resources:_ -> None))
      ?(studio_expanded = Cont.return false)
      ?launcher_search
      ?(attention = Cont.return (fun ~resources:_ _ -> None))
      ?(launcher_actions = Cont.return (fun ~resources:_ _ -> []))
      ~app
      ~resources
      ~window
      ~initial_width
      ~initial_height
      ~slots
      graph
  =
  let open Cont.Let_syntax in
  let layout =
    Cont.Expert.Var.create
      Layout.
        { width = initial_width
        ; height = initial_height
        ; fullscreen = false
        ; rail_docked = false
        }
  in
  let model, dispatch =
    Cont.state_machine0
      ~default_model:(Model.initial initial_route)
      ~apply_action:(fun _ model action -> Model.apply model action)
      graph
  in
  let visit = Cont.map model ~f:Model.visit in
  Cont.Edge.on_change
    visit
    ~equal:(fun a b -> Visit.Id.equal a.Visit.id b.Visit.id)
    ~callback:
      (let%arr dispatch = dispatch in
       fun visit ->
         on_visit visit ~open_library_scope:(fun () ->
           dispatch (Model.Open_library_scope visit.Visit.id)))
    graph;
  let registered, publish = Cont.state Resources.empty graph in
  let on_activate =
    let%arr publish = publish
    and dispatch = dispatch in
    let on_snapshot snapshot =
      let observed = Layout.of_snapshot snapshot in
      let open Effect.Let_syntax in
      let%bind () = Effect.of_thunk (fun () -> Cont.Expert.Var.set layout observed) in
      dispatch (Model.Layout_changed observed)
    in
    let open Effect.Let_syntax in
    let%bind initial =
      Effect.of_thunk (fun () ->
        App.Window.on_change window on_snapshot;
        App.Window.snapshot window)
    in
    let%bind () = Option.value_map initial ~default:Effect.Ignore ~f:on_snapshot in
    let%bind assets =
      Resources.register resources ~app ~scope:(App.Window.scope window)
    in
    publish assets
  in
  Cont.Edge.lifecycle ~on_activate graph;
  let viewport = Cont.Expert.Var.value layout in
  let launcher_search =
    Option.value_map launcher_search ~default:(Cont.return None) ~f:(fun search ->
      Cont.map search ~f:Option.some)
  in
  let controller = Picker.create window graph in
  let watch =
    let%arr model = model
    and controller = controller in
    ( model.Model.destination.route
    , if Model.equal_overlay model.overlay Launcher
      then Picker.snapshot controller
      else None )
  in
  let same_query = Option.equal Palette.Snapshot.same_query in
  Cont.Edge.on_change
    watch
    ~equal:(fun (a, x) (b, y) -> Route.equal a b && same_query x y)
    ~callback:
      (let%arr search = launcher_search in
       fun (route, query) ->
         Option.value_map search ~default:Effect.Ignore ~f:(fun s ->
           s.observe route query))
    graph;
  let opened =
    Cont.map model ~f:(fun m -> Model.equal_overlay m.Model.overlay Launcher)
  in
  Cont.Edge.on_change
    opened
    ~equal:Bool.equal
    ~callback:
      (let%arr controller = controller in
       fun opened -> if opened then Effect.Ignore else Picker.reset controller)
    graph;
  let rendered =
    let%arr viewport = viewport
    and model = model
    and registered = registered
    and dispatch = dispatch
    and slots = slots
    and overlay = overlay
    and studio_expanded = studio_expanded
    and workspace_picker = workspace_picker
    and launcher_actions = launcher_actions
    and launcher_search = launcher_search
    and attention = attention
    and controller = controller in
    render
      ~app
      ~window
      ~studio_expanded
      ~open_sessions
      ~workspace_picker
      ~launcher_actions
      ~launcher_search
      ~attention
      ~controller
      ~extra_overlay:(overlay ~layout:viewport ~resources:registered)
      registered
      viewport
      model
      (slots ~layout:viewport ~resources:registered)
      dispatch
  in
  let publication = Cont.map rendered ~f:snd in
  Cont.Edge.on_change
    publication
    ~equal:
      (Option.equal (fun (a, configured, x) (b, configured_next, y) ->
         Palette.Snapshot.same_query a b
         && List.equal Command.Id.equal configured configured_next
         && Palette.Results.equal x y))
    ~callback:
      (let%arr controller = controller in
       function
       | None -> Effect.Ignore
       | Some (expected, _, results) ->
         Effect.map (Picker.publish_results controller ~expected results) ~f:(fun _ -> ()))
    graph;
  Cont.map rendered ~f:fst
;;
