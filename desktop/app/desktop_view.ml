open! Core
open Ochat_desktop_ui
module State = Desktop_state
module Mounted = Desktop_conversation
module Input = Gpuio_eio.Text_input
module Text = Gpuio.Text_input
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

let px = Gpuio.Length.px_exn
let pct = Gpuio.Length.percent_exn
let key = Gpuio.Key.of_string_exn
let style = Gpuio.Style.create_exn
let ignore_result operation = Effect.map operation ~f:ignore

let name_field state window graph =
  let config =
    Text.Config.create
      ~mode:Single_line
      ~label:"Session name"
      ~placeholder:"e.g. Review the editor changes"
      ~auto_focus:true
      ~submit_on_enter:true
      ()
    |> Or_error.ok_exn
  in
  let on_submit =
    Cont.return (fun submission ->
      State.submit_form state (Text.Submission.text submission))
  in
  Input.create window ~config:(Cont.return config) ~on_submit graph
;;

let context_button state ~window ~layout reference =
  let unavailable = State.notice state in
  let title, explanation =
    Option.value_map
      unavailable
      ~default:("Opening session", "Checking the selected session.")
      ~f:(fun message -> message.title, message.detail)
  in
  let children =
    [ Desktop_theme.text ~size:21. ~weight:680 title
    ; Desktop_theme.text ~tone:Secondary explanation
    ]
    @ List.map (Option.to_list unavailable) ~f:(fun _ ->
      Desktop_theme.button
        ~compact:(Workbench.Layout.compact layout)
        ~label:"Try again"
        ~on_press:(fun () -> State.select_retained state ~window reference)
        ())
  in
  { Workbench.title = "Conversation"
  ; body =
      Gpuio.View.column
        ~style:(style [ Padding (px 24.); Gap (px 10.); Grow 1. ])
        children
  ; inspector = None
  ; developer_dock = None
  }
;;

let composer_config =
  Text.Config.create
    ~mode:Multiline
    ~label:"Message"
    ~placeholder:"Message the agent…"
    ~auto_focus:true
    ~submit_on_enter:false
    ~min_rows:2
    ~max_rows:8
    ()
  |> Or_error.ok_exn
;;

let submit_shortcut mounted window editor ~style =
  let open Gpuio in
  let shortcut =
    Shortcut.create ~key:"enter" ~modifiers:[ Primary ] ~priority:Override ()
    |> Or_error.ok_exn
  in
  let on_invoke () =
    let open Effect.Let_syntax in
    let%bind focused = Gpuio_eio.App.Window.focused_input window in
    match focused, Input.snapshot editor with
    | Ok (Some focused), Some snapshot
      when Window.Input.same_text_input focused snapshot && Mounted.can_send mounted ->
      ignore_result (Input.submit editor)
    | _ -> Effect.Ignore
  in
  let command =
    Command.create
      ~id:(Command.Id.of_string "ochat.conversation.send" |> Or_error.ok_exn)
      ~label:"Send message"
      ~enabled:(Mounted.can_send mounted)
      ~shortcuts:[ shortcut ]
      ~on_invoke
      ()
    |> Or_error.ok_exn
  in
  let commands = Command.Registry.create [ command ] |> Or_error.ok_exn in
  View.command_scope
    ~key:(key "conversation-composer-command-scope")
    ~style:(Style.create_exn [ Width (pct 100.); Min_width (px 0.) ])
    ~commands
    [ Input.view
        editor
        ~style
        ~initial_text:(Mounted.draft mounted)
        ~on_event:(Mounted.observe_draft mounted ~window ~editor)
    ]
;;

let exact_editors state window changes graph =
  let open Cont.Let_syntax in
  let mounted =
    let%arr _revision = changes in
    match State.mounted state with
    | None -> Map.empty (module Mounted.Mount_id)
    | Some mounted -> Map.singleton (module Mounted.Mount_id) (Mounted.id mounted) mounted
  in
  Cont.assoc
    (module Mounted.Mount_id)
    mounted
    ~f:(fun _reference mounted graph ->
      let on_submit =
        let%arr mounted = mounted in
        fun submission -> Mounted.submit mounted submission ~window
      in
      let editor =
        Input.create window ~config:(Cont.return composer_config) ~on_submit graph
      in
      let%arr editor = editor
      and mounted = mounted in
      Mounted.set_editor mounted editor;
      editor)
    graph
;;

let conversation t window reference context resources editors =
  let module Conversation = Ochat_desktop_conversation.Conversation_view in
  match State.active t reference with
  | Some mounted ->
    let editor =
      Option.filter
        (Map.find editors (Mounted.id mounted))
        ~f:(fun _ -> Mounted.can_show_draft mounted)
    in
    let action allowed run =
      if allowed mounted then Some (fun () -> run mounted) else None
    in
    let composer =
      { Conversation.editor =
          (fun ~style ->
            match editor with
            | Some editor -> submit_shortcut mounted window editor ~style
            | None -> Gpuio.View.column [])
      ; has_text = Mounted.has_draft mounted
      ; submitting = Mounted.is_submitting mounted
      ; cancelling = Mounted.is_cancelling mounted
      }
    in
    let actions =
      { Conversation.overview = (fun () -> context.Workbench.navigate Library)
      ; submit =
          (if Mounted.can_send mounted
           then
             Option.map editor ~f:(fun editor () -> ignore_result (Input.submit editor))
           else None)
      ; cancel = action Mounted.can_cancel Mounted.cancel
      ; start = action Mounted.can_start Mounted.start
      ; reconnect =
          action
            (fun mounted ->
               Mounted.can_reattach mounted
               || Mounted.needs_reopen (Mounted.owner mounted))
            (State.reconnect t)
      ; reconcile = action Mounted.can_reconcile Mounted.reconcile
      ; load_older = action Mounted.can_read_older Mounted.read_older
      ; jump_to_latest =
          (if Option.is_some (Mounted.history_page mounted)
           then Some (fun () -> Mounted.latest mounted)
           else None)
      }
    in
    let identity =
      { Conversation.agent = Mounted.agent mounted
      ; workspace = Mounted.workspace mounted
      ; host = Mounted.host_name mounted
      }
    in
    let notice =
      Option.map
        (Option.first_some (Mounted.notice mounted) (State.notice t))
        ~f:(fun notice ->
          { Conversation.title = notice.title
          ; detail = notice.detail
          ; tone = notice.tone
          })
    in
    let state = Mounted.state mounted in
    Conversation.render
      ~layout:context.layout
      ~resources
      ~identity
      ~state
      ~inspector:(Mounted.inspector mounted state)
      ~composer
      ~actions
      ~notice
      ~reading:(Mounted.reading_presentation mounted)
      ?history_page:(Mounted.history_page mounted)
      ()
  | None -> context_button t ~window ~layout:context.layout reference
;;

let component t ~env ~app ~resources ~window ~width ~height graph =
  let open Cont.Let_syntax in
  let changes = State.changes t in
  let hosts =
    Desktop_hosts.create ~env ~app ~window ~approval_changed:(fun () ->
      State.borrowed_profile_changed t)
  in
  let host_changes = Desktop_hosts.changes hosts in
  let host_overlay = Runtime_host_sheet.overlay hosts ~window graph in
  let editors = exact_editors t window changes graph in
  let name = name_field t window graph in
  let slots =
    let%arr _revision = changes
    and _hosts_revision = host_changes
    and editors = editors in
    fun ~layout ~resources ->
      let library context =
        let catalog =
          State.catalog t ~open_session:(fun reference ->
            context.Workbench.navigate (Conversation reference))
        in
        Session_library.render
          ~layout
          ~resources
          ~workspace:(State.workspace t)
          ~catalog
          ~configure:(Some (fun () -> State.configure t ~navigate:context.navigate))
          ~new_session:(Some (fun () -> State.new_session t ~navigate:context.navigate))
      in
      { Workbench.library
      ; conversation =
          Some
            (fun reference context ->
              conversation t window reference context resources editors)
      ; studio = None
      ; runtime_hosts =
          Some
            (fun context ->
              Runtime_hosts_view.render
                hosts
                ~local:(State.local_host t)
                ~layout:context.Workbench.layout
                ~resources
                ~browse_local:(fun () -> context.Workbench.navigate Library)
                ~setup_local:(fun () -> State.configure t ~navigate:context.navigate))
      ; sidebar = None
      ; status = State.status t
      }
  in
  let overlay =
    let%arr _revision = changes
    and name = name
    and host_overlay = host_overlay in
    fun ~layout ~resources ->
      let compact = Workbench.Layout.compact layout in
      match State.quit_confirmation t, State.form t with
      | Some (title, description), _ ->
        Some
          (Confirmation_sheet.create_with_content
             ~key:(key "quit-owned-runtime")
             ~title
             ~width:490.
             ~content:(Desktop_theme.text ~tone:Secondary description)
             ~cancel_label:"Keep OChat open"
             ~promote_cancel:true
             ~cancel:(fun () -> State.keep_open t)
             ~confirm_label:"Quit OChat"
             ~confirm:(fun () -> State.confirm_quit t)
             ~confirm_enabled:true
             ~destructive:true
             ~compact
             ())
      | None, Some form ->
        let fields = State.form_fields t form in
        let actions =
          { New_session.choose_workspace = (fun () -> State.pick_workspace t form window)
          ; choose_agent = (fun () -> State.pick_definition t form window)
          ; cancel = (fun () -> State.dismiss_form t form)
          ; create =
              (fun () ->
                match fields.intent, fields.checking_creation with
                | New_session.Create, false -> ignore_result (Input.submit name)
                | (Connect | Create), _ -> State.submit_form t "")
          }
        in
        Some
          (New_session.render
             ~layout
             ~resources
             ~fields
             ~name:
               (match fields.intent with
                | New_session.Create ->
                  Some (Input.view name ~style:(New_session.input_style ~compact))
                | Connect -> None)
             ~actions)
      | None, None -> host_overlay ~layout ~resources
  in
  Workbench.component
    ~app
    ~window
    ~resources
    ~initial_route:(State.last_route t)
    ~on_route:(fun route ->
      let open Effect.Let_syntax in
      let%bind () = Desktop_hosts.visit hosts route in
      State.visit t ~window route)
    ~initial_width:width
    ~initial_height:height
    ~slots
    ~overlay
    graph
;;
