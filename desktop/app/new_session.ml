open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme
module P = Agent_protocol

type intent =
  | Connect
  | Create

type runtime =
  | This_mac
  | Named of string

type fields =
  { intent : intent
  ; runtime : runtime
  ; workspace_name : string option
  ; agent_name : string option
  ; agent_detail : string option
  ; legacy : Library_browser.legacy_labels option
  ; locked : bool
  ; busy : bool
  ; checking_creation : bool
  ; selection_available : bool
  ; receipt_only : bool
  ; error : string option
  }

type actions =
  { choose_workspace : unit -> Workbench.action
  ; choose_agent : unit -> Workbench.action
  ; cancel : unit -> Workbench.action
  ; create : unit -> Workbench.action
  }

let px = Length.px_exn
let pct = Length.percent_exn
let rgb = Color.rgb_exn
let key = Key.of_string_exn
let style = Style.create_exn
let solid color = Style.Property.Background (Background.solid color)

let box ~compact =
  [ Style.Property.Height (px (if compact then 44. else 39.))
  ; Padding_left (px 10.)
  ; Padding_right (px 10.)
  ; solid (rgb 0x1b1d29)
  ; Border_width 1.
  ; Border_color (rgb 0x4a4c61)
  ; Radius 8.
  ]
;;

let input_style ~compact =
  style
    (box ~compact @ [ Width (pct 100.); Foreground (Theme.color Primary); Font_size 14. ])
  |> fun field ->
  Style.with_state_exn field Focused [ Border_width 2.; Border_color Theme.focus ]
;;

let label ?(properties = []) title field =
  View.column
    ~style:(style ([ Style.Property.Gap (px 7.); Min_width (px 0.) ] @ properties))
    [ Theme.text ~size:13. ~weight:600 title; field ]
;;

let chooser ~compact ~locked ~busy ~title ~value ~choose =
  let prompt = "Choose " ^ String.lowercase title ^ "…" in
  let text = Option.value value ~default:prompt in
  let value_style =
    style
      (Theme.text_style
         ~size:14.
         ~weight:500
         ~tone:(if Option.is_none value then Secondary else Primary)
       @ [ Min_width (px 0.); Grow 1.; Text_overflow Ellipsis; Line_clamp 1 ])
  in
  if locked
  then
    View.row
      ~style:(style (Align_items Center :: box ~compact))
      [ View.text ~style:value_style text ]
  else (
    let style =
      style (Display Flex :: box ~compact)
      |> fun style ->
      Style.with_state_exn style Focused [ Border_color Theme.focus; Border_width 2. ]
      |> fun style ->
      Style.with_state_exn style Hovered [ solid (rgb 0x242433) ]
      |> fun style -> Style.with_state_exn style Disabled [ Opacity 0.55 ]
    in
    View.button_with_content
      ~key:(key title)
      ~style
      ~accessible_name:
        (Option.value_map value ~default:prompt ~f:(fun value -> title ^ ": " ^ value))
      ~disabled:busy
      ~on_click:choose
      (View.row
         ~style:(Style.create_exn [ Width (pct 100.); Align_items Center; Gap (px 6.) ])
         [ View.text ~style:value_style text; Theme.text ~size:12. ~tone:Secondary "⌄" ])
    |> Or_error.ok_exn)
;;

let definition_name file =
  Option.value (String.chop_suffix file ~suffix:".chatmd") ~default:file
  |> String.capitalize
;;

let readiness_notice detail =
  View.column
    ~style:
      (style
         [ Width (pct 100.)
         ; Min_width (px 0.)
         ; Padding (px 9.)
         ; solid (rgb 0x3a2f31)
         ; Border_left_width 2.
         ; Border_color (rgb 0xe7aa77)
         ])
    [ View.text
        ~style:
          (style
             (Theme.text_style ~size:12. ~weight:500 ~tone:Attention
              @ [ Width (pct 100.); Min_width (px 0.); White_space Normal ]))
        detail
    ]
;;

let catalog_choice ~compact ~busy ~title ~choices ~describe ~select ~move =
  let module Offered = Library_service.Offered in
  let present = function
    | Library_pages.Ready page
    | Loading (Some page)
    | Failed { last_authorized = Some page; _ } -> page.P.Page.items
    | Unloaded | Loading None | Failed { last_authorized = None; _ } -> []
  in
  let option offered =
    Option.map (Offered.row offered) ~f:(fun row ->
      let identity, label, problem = describe row in
      let id = Choice.Id.of_string identity |> Or_error.ok_exn in
      let label =
        Option.value_map problem ~default:label ~f:(fun reason -> label ^ " · " ^ reason)
      in
      let choice =
        Choice.create ~id ~label ~disabled:(Option.is_some problem) () |> Or_error.ok_exn
      in
      id, (choice, offered))
  in
  let entries =
    List.filter_map
      (Option.to_list choices.Library_chooser.selected @ present choices.page)
      ~f:option
    |> List.stable_dedup ~compare:(fun (left, _) (right, _) ->
      Choice.Id.compare left right)
  in
  let selected =
    Option.bind choices.selected ~f:(fun offered -> Option.map (option offered) ~f:fst)
  in
  let options =
    List.map entries ~f:(fun (_, (choice, _)) -> choice)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let menu =
    View.select
      ~key:(key ("catalog-" ^ title))
      ~style:
        (style
           (box ~compact
            @ [ Width (pct 100.)
              ; Min_width (px 0.)
              ; White_space No_wrap
              ; Text_overflow Ellipsis
              ]))
      ~config:
        (Choice.Config.create ~label:title ~options ~selected ~disabled:busy ()
         |> Or_error.ok_exn)
      ~on_select:(fun selected ->
        match List.Assoc.find entries selected ~equal:Choice.Id.equal with
        | Some (_, offered) -> select offered
        | None -> Bonsai.Effect.Ignore)
      ()
  in
  let controls =
    List.filter_opt
      [ (if choices.restart || choices.previous
         then
           Some
             (Theme.button
                ~key:(key (title ^ "-previous-page"))
                ~kind:Quiet
                ~enabled:(not busy)
                ~label:
                  ((if choices.restart then "First " else "Previous ")
                   ^ String.lowercase title
                   ^ " choices")
                ~on_press:(fun () ->
                  move (if choices.restart then Library_pages.First else Previous))
                ())
         else None)
      ; (if choices.next
         then
           Some
             (Theme.button
                ~key:(key (title ^ "-next-page"))
                ~kind:Quiet
                ~enabled:(not busy)
                ~label:("More " ^ String.lowercase title ^ " choices")
                ~on_press:(fun () -> move Library_pages.Next)
                ())
         else None)
      ]
  in
  let pager =
    if List.is_empty controls
    then []
    else [ View.row ~style:(style [ Gap (px 5.); Wrap Wrap ]) controls ]
  in
  let notice =
    match choices.page with
    | Unloaded | Loading _ -> [ Theme.text ~size:12. ~tone:Secondary "Checking catalog…" ]
    | Failed { error; _ } ->
      [ Theme.text ~size:12. ~tone:Attention error.message
      ; Theme.button
          ~kind:Quiet
          ~enabled:(not busy)
          ~label:"Retry catalog lookup"
          ~on_press:(fun () -> move Library_pages.Refresh)
          ()
      ]
    | Ready _ -> []
  in
  menu, pager @ notice
;;

let render ~layout ~resources ~fields ?catalog ?runtime_picker ~name ~actions () =
  let compact = Workbench.Layout.compact layout in
  let title, confirmation =
    match fields.intent with
    | Connect -> "Connect local runtime", "Connect"
    | Create ->
      ( "New session"
      , if fields.checking_creation then "Check creation receipt" else "Create session" )
  in
  let inset = px (if compact then 17. else 25.) in
  let padding = [ Style.Property.Padding_left inset; Padding_right inset ] in
  let section extra = style (padding @ extra) in
  let messages =
    View.row
      ~style:
        (style
           [ Width (px 42.)
           ; Height (px 42.)
           ; Shrink 0.
           ; Radius 13.
           ; Border_width 1.
           ; Border_color (rgb 0x776088)
           ; Background (Theme.gradient ~angle:145. 0x53425f 0x42384f)
           ; Align_items Center
           ; Justify_content Center
           ])
      [ Resources.icon resources Messages ~size:24. ~color:(rgb 0xe1c9ff) () ]
  in
  let header =
    View.row
      ~style:
        (section
           [ Padding_top (px (if compact then 19. else 23.))
           ; Padding_bottom (px (if compact then 15. else 19.))
           ; Gap (px 13.)
           ; Align_items Center
           ; Border_bottom_width 1.
           ; Border_color Theme.line
           ])
      [ messages
      ; View.text
          ~style:
            (style
               (Theme.text_style
                  ~size:(if compact then 21. else 25.)
                  ~weight:680
                  ~tone:Primary
                @ [ Grow 1.; Min_width (px 0.); White_space Normal ]))
          title
      ; Confirmation_sheet.close_control
          resources
          ~label:("Close " ^ String.lowercase title)
          ~on_press:actions.cancel
      ]
  in
  let select ~title ~value ~choose =
    chooser
      ~compact
      ~locked:fields.locked
      ~busy:(fields.busy || not fields.selection_available)
      ~title
      ~value
      ~choose
  in
  let workspace_control, workspace_extras =
    match catalog with
    | None ->
      ( select
          ~title:"Workspace"
          ~value:fields.workspace_name
          ~choose:actions.choose_workspace
      , [] )
    | Some catalog ->
      catalog_choice
        ~compact
        ~busy:fields.busy
        ~title:"Workspace"
        ~choices:(Library_chooser.workspaces catalog)
        ~describe:(fun row ->
          let problem =
            match row.P.Workspace.availability with
            | Available -> None
            | Unavailable { reason } -> Some reason
          in
          ( P.Id.Workspace_definition.to_string row.id
          , Library_labels.workspace_name ~legacy:fields.legacy row
          , problem ))
        ~select:(Library_chooser.select_workspace catalog)
        ~move:(Library_chooser.move_workspaces catalog)
  in
  let agent_control, agent_extras =
    match catalog with
    | None ->
      ( select
          ~title:"Agent definition"
          ~value:(Option.map fields.agent_name ~f:definition_name)
          ~choose:actions.choose_agent
      , [] )
    | Some catalog ->
      catalog_choice
        ~compact
        ~busy:fields.busy
        ~title:"Agent definition"
        ~choices:(Library_chooser.agents catalog)
        ~describe:(fun row ->
          ( P.Id.Prompt_definition.to_string row.P.Prompt.id
          , Library_labels.agent_name ~legacy:fields.legacy row
          , Library_chooser.agent_problem catalog row ))
        ~select:(Library_chooser.select_agent catalog)
        ~move:(Library_chooser.move_agents catalog)
  in
  let workspace =
    let narrow = Float.(Workbench.Layout.width layout <= 360.) in
    let container = if narrow then View.column else View.row in
    let properties = if narrow then [] else [ Style.Property.Basis (px 0.); Grow 1. ] in
    let control =
      match runtime_picker with
      | Some (config, on_select) ->
        View.select
          ~key:(key "creation-runtime-host")
          ~style:(style (box ~compact @ [ Width (pct 100.); Min_width (px 0.) ]))
          ~config
          ~on_select
          ()
      | None ->
        let runtime_name =
          match fields.runtime with
          | This_mac -> "This Mac"
          | Named name -> name
        in
        View.row
          ~style:(style (Align_items Center :: box ~compact))
          [ View.text
              ~style:
                (style
                   (Theme.text_style ~size:13. ~weight:500 ~tone:Primary
                    @ [ Min_width (px 0.); Text_overflow Ellipsis; Line_clamp 1 ]))
              runtime_name
          ]
    in
    container
      ~style:(style [ Gap (px 13.); Align_items Stretch ])
      [ label ~properties "Runtime host" control
      ; label ~properties "Workspace" workspace_control
      ]
  in
  let workspace =
    View.column ~style:(style [ Gap (px 4.) ]) (workspace :: workspace_extras)
  in
  let agent =
    View.row
      ~style:
        (style
           [ Gap (px 12.)
           ; Padding_top (px 17.)
           ; Border_top_width 1.
           ; Border_color (rgb 0x393845)
           ; Align_items Center
           ])
      [ View.row
          ~style:
            (style
               [ Width (px 43.)
               ; Height (px 43.)
               ; Shrink 0.
               ; Radius 10.
               ; Border_width 1.
               ; Border_color (rgb 0x41615f)
               ; solid (rgb 0x273c3c)
               ; Align_items Center
               ; Justify_content Center
               ])
          [ Resources.icon resources Bot ~size:22. ~color:(rgb 0xace5d4) () ]
      ; View.column
          ~style:(style [ Gap (px 5.); Grow 1.; Min_width (px 0.) ])
          ([ label "Agent definition" agent_control ]
           @ agent_extras
           @ Option.to_list
               (Option.map fields.agent_detail ~f:(fun source ->
                  Theme.mono ~size:12. ~tone:Secondary source)))
      ]
  in
  let readiness =
    match fields.error with
    | Some error -> readiness_notice error
    | None ->
      let detail =
        if fields.checking_creation
        then (
          match fields.runtime with
          | This_mac -> "Check the original receipt before creating another session."
          | Named name -> "Check the original creation receipt on " ^ name ^ ".")
        else if fields.busy
        then (
          match fields.runtime with
          | This_mac -> "Opening the local runtime…"
          | Named name -> "Checking the selection on " ^ name ^ "…")
        else (
          match fields.runtime, fields.workspace_name, fields.agent_name with
          | This_mac, None, _ -> "Choose the local workspace for this session."
          | This_mac, Some _, None ->
            "Choose a ChatMD agent definition for this workspace."
          | Named _, None, _ -> "Choose a workspace from this runtime."
          | Named _, Some _, None -> "Choose an agent definition for this workspace."
          | _, Some _, Some _ ->
            (match fields.intent with
             | Connect -> "This Mac will open its local session catalog."
             | Create -> "The first message starts the turn."))
      in
      if
        (not fields.busy)
        && (Option.is_none fields.workspace_name || Option.is_none fields.agent_name)
      then readiness_notice detail
      else Theme.text ~size:12. ~tone:Secondary detail
  in
  let body =
    View.column
      ~style:
        (section
           [ Padding_top (px (if compact then 16. else 19.))
           ; Padding_bottom (px 16.)
           ; Gap (px (if compact then 14. else 17.))
           ])
      (if fields.receipt_only
       then [ readiness ]
       else
         List.map (Option.to_list name) ~f:(label "Session name")
         @ [ workspace; agent; readiness ])
  in
  let footer =
    View.row
      ~style:
        (section
           [ Justify_content End
           ; Gap (px 9.)
           ; Padding_top (px 13.)
           ; Padding_bottom (px 17.)
           ; Border_top_width 1.
           ; Border_color Theme.line
           ])
      [ Theme.button
          ~key:(key "cancel-new-session")
          ~label:"Cancel"
          ~compact
          ~on_press:actions.cancel
          ()
      ; Theme.button
          ~key:(key "create-session")
          ~kind:Primary_button
          ~compact
          ~enabled:
            (fields.selection_available
             && (not fields.busy)
             && (fields.checking_creation
                 || (Option.is_some fields.workspace_name
                     && Option.is_some fields.agent_name)))
          ~label:confirmation
          ~on_press:actions.create
          ()
      ]
  in
  let config =
    Overlay.Config.create
      ~label:title
      ~width:(Float.clamp_exn (Workbench.Layout.width layout -. 28.) ~min:1. ~max:468.)
      ()
    |> Or_error.ok_exn
  in
  let backdrop = Color.rgba ~red:11 ~green:12 ~blue:22 ~alpha:150 |> Or_error.ok_exn in
  View.dialog
    ~key:(key "new-session-sheet")
    ~config
    ~style:
      (style
         [ Padding (px 0.)
         ; Background (Theme.gradient ~angle:145. 0x292a3a 0x20212e)
         ; Radius 18.
         ; Border_width 1.
         ; Border_color (rgb 0x515064)
         ; Max_width (pct (if compact then 94. else 100.))
         ; Max_height
             (pct (if Float.(Workbench.Layout.height layout <= 560.) then 95. else 85.))
         ; Overflow_y Scroll
         ])
    ~backdrop
    ~on_dismiss:(fun _ -> actions.cancel ())
    (Some (View.column [ header; body; footer ]))
;;
