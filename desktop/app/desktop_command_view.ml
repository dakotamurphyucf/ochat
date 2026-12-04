open! Core
open Gpuio
open Ochat_desktop_ui
module Commands = Agent_client.Session_commands
module Inline = Desktop_inline_commands
module Mounted = Desktop_conversation
module Theme = Desktop_theme
module Input = Gpuio_eio.Text_input
module Text = Gpuio.Text_input
module Effect = Bonsai.Effect
module Find = Desktop_conversation_find_view

type composer =
  { editor : style:Style.t -> Workbench.action View.t
  ; button : Workbench.action View.t
  ; menu : Workbench.action View.t option
  ; submit : (unit -> Workbench.action) option
  }

let key = Key.of_string_exn
let px = Length.px_exn
let pct = Length.percent_exn
let rgb = Color.rgb_exn
let style = Style.create_exn
let fill color = Style.Property.Background (Background.solid color)

let icon : Commands.Id.t -> Resources.Icon.t = function
  | Find -> Search
  | Details -> Inspector_sliders_horizontal
  | Runs -> Activity
  | Goals -> Inspector_target
  | Schedules -> Inspector_calendar_clock
  | Skills -> Inspector_layers
  | Recovery -> Inspector_history
  | Source -> File_text
  | Testing -> Flask_conical
  | Continue -> Arrow_right
  | Cancel -> Circle_minus
  | _ -> Terminal
;;

let reason (row : Commands.Row.t) =
  match row.availability with
  | Available -> None
  | Unavailable reason -> Some (Commands.Unavailable.message reason)
;;

let row_content ~resources ~alias row =
  let unavailable = reason row in
  let description, description_tone =
    match alias, unavailable with
    | true, message -> message, Theme.Muted
    | false, None -> Some row.metadata.help, Theme.Muted
    | false, (Some _ as message) ->
      (* The native launcher already dims disabled rows. *)
      message, Theme.Primary
  in
  let title = row.metadata.title in
  let tone = if Option.is_some unavailable then Theme.Muted else Theme.Primary in
  let hint =
    match alias, unavailable with
    | true, _ ->
      Some (Theme.mono ~size:11. ~tone:Secondary ("/" ^ Commands.Id.name row.metadata.id))
    | false, None -> Some (Theme.text ~size:11. ~tone:Secondary "↵")
    | false, Some _ -> None
  in
  View.row
    ~style:
      (style
         [ Align_items Center
         ; Gap (px (if alias then 8. else 13.))
         ; Width (pct 100.)
         ; Min_width (px 0.)
         ])
    ([ Resources.icon
         resources
         (icon row.metadata.id)
         ~size:15.
         ~color:(Theme.color Accent)
         ()
     ; View.column
         ~style:(style [ Grow 1.; Gap (px 2.); Min_width (px 0.) ])
         (Theme.text
            ~size:(if alias then 13. else 14.)
            ~weight:(if alias then 550 else 630)
            ~tone
            title
          :: List.map
               (Option.to_list description)
               ~f:(Theme.text ~size:11.5 ~tone:description_tone))
     ]
     @ List.map (Option.to_list hint) ~f:(fun hint ->
       View.row ~style:(style [ Shrink 0. ]) [ hint ]))
;;

let section
  :  Commands.Section.t
  -> Ochat_desktop_conversation.Conversation_inspector_state.Section.t
  = function
  | Details -> Details
  | Runs -> Runs
  | Goals -> Goals
  | Schedules -> Schedules
  | Skills -> Skills
  | Recovery -> Recovery
;;

let activate mounted invocation ~find_editor ~close_inspector ~from_draft ~accept ~reject =
  Mounted.run_session_command mounted invocation ~apply:(function
    | Error message -> reject message
    | Ok (Navigation (Find (_, query))) ->
      Effect.bind (accept ()) ~f:(fun () ->
        Find.open_command mounted ~editor:find_editor ~close_inspector ~from_draft query)
    | Ok (Navigation (Inspect (_, tab))) ->
      Effect.bind (accept ()) ~f:(fun () ->
        Mounted.open_command_section mounted (section tab) ~from_draft)
    | Ok (Navigation _) ->
      reject "This command is unavailable from the selected conversation."
    | Ok (Control (Rejected error)) -> reject error.message
    | Ok (Control (Uncertain _)) ->
      reject "The result is unknown. Check the original command receipt."
    | Ok (Control (Accepted (Continued { continuation = Not_started _; _ }))) ->
      reject "The host did not start a continuation."
    | Ok (Control (Accepted _)) -> accept ())
;;

let is_selected : Commands.Id.t -> bool = function
  | Find
  | Details
  | Runs
  | Goals
  | Schedules
  | Skills
  | Recovery
  | Source
  | Continue
  | Cancel -> true
  | Sessions
  | Attention
  | New_session
  | Runtime_hosts
  | Organize
  | Studio
  | Testing
  | Repl
  | Compact
  | Work -> false
;;

let launcher_row ~resources ~namespace (row : Commands.Row.t) ~invoke =
  let name = Commands.Id.name row.metadata.id in
  let id = Command.Id.of_string (namespace ^ name) |> Or_error.ok_exn in
  let description = Option.value (reason row) ~default:row.metadata.help in
  { Workbench.id
  ; label = row.metadata.title ^ ". " ^ description
  ; keywords = row.metadata.help :: name :: row.metadata.aliases
  ; content = row_content ~resources ~alias:false row
  ; enabled = Option.is_none (reason row)
  ; invoke
  }
;;

let unselected_context =
  Commands.Context.create
    ~epoch:(Commands.Epoch.create ())
    ~initialized_as:None
    ~selection:None
;;

let launcher mounted ~open_testing ~open_repl ~find_editor ~resources ~close_inspector =
  let context =
    Option.value_map mounted ~default:unselected_context ~f:Mounted.command_context
  in
  Commands.help context ~surface:Launcher
  |> List.filter_map ~f:(fun row ->
    match row.metadata.id, mounted with
    | (Testing | Repl), _ ->
      let invoke =
        match row.metadata.id with
        | Testing -> open_testing
        | _ -> open_repl
      in
      Some (launcher_row ~resources ~namespace:"ochat.studio." row ~invoke)
    | command, Some mounted when is_selected command ->
      let invocation = Commands.select context ~surface:Launcher command () in
      let reject = Mounted.command_notice mounted in
      Some
        (launcher_row ~resources ~namespace:"ochat.conversation." row ~invoke:(fun () ->
           match invocation with
           | Error error -> reject (Commands.Error.message error)
           | Ok invocation ->
             activate
               mounted
               invocation
               ~find_editor
               ~close_inspector
               ~from_draft:false
               ~accept:(fun () -> Effect.Ignore)
               ~reject))
    | _ -> None)
;;

let row_key id = key ("slash-command-" ^ Commands.Id.name id)
let row_height row = if Option.is_some (reason row) then 55. else 35.

let popup ~resources ~max_height menu ~activate =
  let shadow =
    Shadow.create
      ~color:(Color.rgba ~red:0 ~green:0 ~blue:0 ~alpha:136 |> Or_error.ok_exn)
      ~offset_x:0.
      ~offset_y:12.
      ~blur:35.
      ~spread:0.
      ~inset:false
      ()
    |> Or_error.ok_exn
  in
  let rows =
    List.map menu.Inline.rows ~f:(fun row ->
      let id = row.metadata.id in
      let selected = Option.exists menu.selected ~f:(Commands.Id.equal id) in
      let base =
        style
          [ Min_height (px (row_height row))
          ; Padding_top (px 7.)
          ; Padding_bottom (px 7.)
          ; Padding_left (px 8.)
          ; Padding_right (px 8.)
          ; Width (pct 100.)
          ; Justify_content Start
          ; Radius 6.
          ; Border_width 1.
          ; Border_color (if selected then Theme.line else rgb 0x1c1e2a)
          ; fill (if selected then rgb 0x36384d else rgb 0x1c1e2a)
          ]
      in
      let ink =
        base
        |> fun style ->
        Style.with_state_exn
          style
          Hovered
          [ fill (rgb 0x2d3040); Border_color Theme.line ]
        |> fun style ->
        Style.with_state_exn
          style
          Pressed
          [ fill (rgb 0x3e3d56); Border_color Theme.line ]
        |> fun style ->
        Style.with_state_exn style Focused [ Border_color Theme.focus ]
        |> fun style -> Style.with_state_exn style Disabled [ Opacity 0.64 ]
      in
      let accessible_name =
        match reason row with
        | Some message -> row.metadata.title ^ ". " ^ message
        | None -> row.metadata.title
      in
      let accessible_name =
        if selected
        then (
          let separator =
            if String.is_suffix accessible_name ~suffix:"." then " " else ". "
          in
          accessible_name ^ separator ^ "Highlighted command")
        else accessible_name
      in
      let button =
        View.button_with_content
          ~style:ink
          ~accessible_name
          ~disabled:(Option.is_some (reason row))
          ~on_click:(fun () -> activate id)
          (row_content ~resources ~alias:true row)
        |> Or_error.ok_exn
      in
      let button =
        if selected
        then (
          let highlighted =
            Accessibility.create ~current:True ~description:"Keyboard selection" ()
            |> Or_error.ok_exn
          in
          View.with_accessibility button highlighted |> Or_error.ok_exn)
        else button
      in
      row_key id, button)
  in
  let message =
    Option.first_some
      menu.error
      (Option.some_if
         (List.is_empty rows)
         "No matching command. Press Escape to keep editing.")
  in
  let list =
    if List.is_empty rows
    then []
    else (
      let viewport = max_height -. if Option.is_some message then 52. else 28. in
      let rows_height =
        List.fold menu.rows ~init:0. ~f:(fun sum row -> sum +. row_height row)
      in
      let height = Float.max 1. (Float.min viewport rows_height) in
      let config =
        Virtual_list.Config.create ~height:(Estimated 42.) ~overscan:48. ~max_active:16 ()
        |> Or_error.ok_exn
      in
      let scroll =
        Option.bind menu.selected ~f:(fun id ->
          if Int64.(menu.scroll_serial > 0L)
          then
            Some
              (Virtual_list.Scroll_request.reveal ~serial:menu.scroll_serial (row_key id)
               |> Or_error.ok_exn)
          else None)
      in
      [ View.virtual_list
          ~key:(key "session-command-rows")
          ~style:(style [ Height (px height); Width (pct 100.) ])
          ~config
          ?scroll
          rows
        |> Or_error.ok_exn
      ])
  in
  View.column
    ~key:(key "session-commands-popup")
    ~style:
      (style
         [ Position Absolute
         ; Left (px 0.)
         ; Bottom (pct 100.)
         ; Margin_bottom (px 8.)
         ; Width (pct 100.)
         ; Max_width (px 410.)
         ; Max_height (px max_height)
         ; Gap (px 1.)
         ; Padding (px 5.)
         ; Radius 10.
         ; Border_width 1.
         ; Border_color Theme.line
         ; fill (rgb 0x1c1e2a)
         ; Shadows [ shadow ]
         ; Pointer_occlusion Pointer_and_scroll
         ])
    ((Theme.text ~size:12. ~weight:620 ~tone:Secondary "Session commands"
      :: List.map (Option.to_list message) ~f:(Theme.text ~size:12. ~tone:Attention))
     @ list)
;;

let composer mounted ~window ~editor ~find_editor ~layout ~resources ~close_inspector =
  let commands = Mounted.commands mounted in
  let context = Mounted.command_context mounted in
  let draft = Mounted.draft mounted in
  let menu = Inline.menu commands context ~text:draft in
  let with_draft f =
    let open Effect.Let_syntax in
    let%bind snapshot = Input.read_snapshot editor in
    match snapshot with
    | Ok snapshot
      when Mounted.current mounted && Option.is_none (Text.Snapshot.composition snapshot)
      -> f snapshot
    | Ok _ | Error _ -> Effect.Ignore
  in
  let keep_focus () = Effect.map (Input.focus editor) ~f:ignore in
  let dismiss () =
    with_draft (fun snapshot ->
      Inline.dismiss commands ~text:(Text.Snapshot.text snapshot);
      keep_focus ())
  in
  let toggle () =
    match menu with
    | Some _ -> dismiss ()
    | None ->
      with_draft (fun _ ->
        Inline.show commands;
        Mounted.observe_configuration mounted;
        keep_focus ())
  in
  let run snapshot selected =
    let text = Text.Snapshot.text snapshot in
    let typed = Inline.is_command_line text in
    let prepared =
      match selected with
      | Some id when typed ->
        Commands.select_completion context ~surface:Composer ~query:text id
      | Some id -> Commands.select context ~surface:Composer id ()
      | None ->
        (match Commands.prepare context ~surface:Composer (Command text) with
         | Ok (Invocation invocation) -> Ok invocation
         | Ok (Literal _) -> Error Commands.Error.Unknown_command
         | Error _ as error -> error)
    in
    let reject message = Effect.of_thunk (fun () -> Inline.reject commands message) in
    let accept () =
      if typed
      then Mounted.clear_command_text mounted editor snapshot
      else Effect.of_thunk (fun () -> Inline.dismiss commands ~text)
    in
    match prepared with
    | Error error -> reject (Commands.Error.message error)
    | Ok invocation ->
      activate
        mounted
        invocation
        ~find_editor
        ~close_inspector
        ~from_draft:true
        ~accept
        ~reject
  in
  let activate id = with_draft (fun snapshot -> run snapshot (Some id)) in
  let invoke_menu () =
    with_draft (fun snapshot ->
      let text = Text.Snapshot.text snapshot in
      match Inline.menu commands context ~text with
      | Some menu -> run snapshot menu.selected
      | None -> Effect.Ignore)
  in
  let submit () =
    with_draft (fun snapshot ->
      let text = Text.Snapshot.text snapshot in
      if Inline.is_command_line text
      then (
        match Inline.menu commands context ~text with
        | Some menu -> run snapshot menu.selected
        | None ->
          Inline.show commands;
          run snapshot None)
      else if Mounted.can_send mounted
      then Effect.map (Input.submit editor) ~f:ignore
      else Effect.Ignore)
  in
  let move direction () =
    with_draft (fun snapshot ->
      let text = Text.Snapshot.text snapshot in
      let context = Mounted.command_context mounted in
      Effect.of_thunk (fun () ->
        Option.iter (Inline.menu commands context ~text) ~f:(fun menu ->
          Inline.move commands menu direction)))
  in
  let native_command name label ~key:chord modifiers run =
    let on_invoke () =
      let open Effect.Let_syntax in
      let%bind focused = Gpuio_eio.App.Window.focused_input window in
      match focused, Input.snapshot editor with
      | Ok (Some focused), Some snapshot
        when Window.Input.same_text_input focused snapshot -> run ()
      | _ -> Effect.Ignore
    in
    let shortcut =
      Shortcut.create ~key:chord ~modifiers ~priority:Override ~text_input:Always ()
      |> Or_error.ok_exn
    in
    Command.create
      ~id:(Command.Id.of_string ("ochat.conversation." ^ name) |> Or_error.ok_exn)
      ~label
      ~shortcuts:[ shortcut ]
      ~on_invoke
      ()
    |> Or_error.ok_exn
  in
  let active = Mounted.can_send mounted || Inline.is_command_line draft in
  let editor_view ~style:field_style =
    let hotkeys =
      (if active
       then [ native_command "submit" "Submit composer" ~key:"enter" [ Primary ] submit ]
       else [])
      @ Option.value_map menu ~default:[] ~f:(fun _ ->
        [ native_command
            "pick-slash"
            "Run highlighted command"
            ~key:"enter"
            []
            invoke_menu
        ; native_command "close-slash" "Dismiss session commands" ~key:"escape" [] dismiss
        ; native_command
            "previous-slash"
            "Previous session command"
            ~key:"up"
            []
            (move Previous)
        ; native_command "next-slash" "Next session command" ~key:"down" [] (move Next)
        ])
    in
    View.command_scope
      ~key:(key "conversation-composer-command-scope")
      ~style:(style [ Width (pct 100.); Min_width (px 0.) ])
      ~commands:(Command.Registry.create hotkeys |> Or_error.ok_exn)
      [ Input.view
          editor
          ~style:field_style
          ~initial_text:draft
          ~on_event:(Mounted.observe_draft mounted ~window ~editor)
      ]
  in
  let compact = Workbench.Layout.compact layout in
  let expanded = Option.is_some menu in
  let button_style =
    Style.merge
      [ Theme.button_style ~kind:Quiet ~compact:true
      ; style
          [ Padding (px 0.)
          ; Min_width (px (if compact then 36. else 29.))
          ; Width (px (if compact then 36. else 29.))
          ; Min_height (px 30.)
          ; Height (px 30.)
          ; Justify_content Center
          ]
      ; (if expanded
         then style [ fill (rgb 0x36384d); Border_color Theme.line ]
         else Style.empty)
      ]
  in
  let announce =
    Accessibility.create ~description:(if expanded then "Expanded" else "Collapsed") ()
    |> Or_error.ok_exn
  in
  let button =
    View.button_with_content
      ~key:(key "composer-session-commands")
      ~style:button_style
      ~accessible_name:"Session commands"
      ~on_click:toggle
      (Theme.text ~size:15. ~weight:630 ~tone:Accent "⌘")
    |> Or_error.ok_exn
    |> fun view -> View.with_accessibility view announce |> Or_error.ok_exn
  in
  let max_height = Float.min 400. (0.55 *. Workbench.Layout.height layout) in
  { editor = editor_view
  ; button
  ; menu = Option.map menu ~f:(popup ~resources ~max_height ~activate)
  ; submit = Option.some_if active submit
  }
;;
