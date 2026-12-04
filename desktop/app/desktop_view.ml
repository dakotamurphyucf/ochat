open! Core
open Ochat_desktop_ui
module State = Desktop_state
module Mounted = Desktop_conversation
module Input = Gpuio_eio.Text_input
module Text = Gpuio.Text_input
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Find_view = Desktop_conversation_find_view

let px = Gpuio.Length.px_exn
let pct = Gpuio.Length.percent_exn
let key = Gpuio.Key.of_string_exn
let style = Gpuio.Style.create_exn
let ignore_result operation = Effect.map operation ~f:ignore

let rollup_creation_sheet t creation ~compact =
  let open Gpuio in
  let label = function
    | Library_hosts.This_mac -> "This Mac"
    | Named profile -> Library_hosts.Profile.name profile
  in
  let id = function
    | Library_hosts.This_mac -> Choice.Id.of_string "embedded" |> Or_error.ok_exn
    | Named profile ->
      Choice.Id.of_string ("named:" ^ Library_hosts.Profile.name profile)
      |> Or_error.ok_exn
  in
  let hosts, selected = State.rollup_creation_choices t creation in
  let items = List.map hosts ~f:(fun (host, choose) -> id host, (label host, choose)) in
  let options =
    List.map items ~f:(fun (id, (label, _)) ->
      Choice.create ~id ~label () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let cancel () = State.dismiss_rollup_creation t creation in
  let selector =
    View.select
      ~key:(key "new-session-runtime")
      ~style:(Desktop_theme.button_style ~kind:Default ~compact)
      ~config:
        (Choice.Config.create
           ~label:"Runtime host for new session"
           ~options
           ~selected:(Option.map selected ~f:id)
           ()
         |> Or_error.ok_exn)
      ~on_select:(fun selected ->
        match List.Assoc.find items selected ~equal:Choice.Id.equal with
        | Some (_, choose) -> choose ()
        | None -> Effect.Ignore)
      ()
  in
  Confirmation_sheet.create_with_content
    ~key:(key "new-session-runtime-choice")
    ~title:"Choose a runtime host"
    ~standard:true
    ~width:360.
    ~content:
      (if List.is_empty hosts
       then
         Desktop_theme.text ~tone:Secondary "No connected runtime can create a session."
       else selector)
    ~cancel
    ~confirm_label:"Continue"
    ~confirm:(fun () -> State.confirm_rollup_creation t creation)
    ~confirm_enabled:(Option.is_some selected)
    ~destructive:false
    ~compact
    ()
;;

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
      State.submit_form state ~window (Text.Submission.text submission))
  in
  Input.create window ~config:(Cont.return config) ~on_submit graph
;;

let library_searches t window changes graph =
  let module Browser = Library_browser in
  let module Id = Browser.View_id in
  let library = State.library t in
  let scope =
    Cont.map changes ~f:(fun _ ->
      Option.value_map
        (Browser.id library)
        ~default:(Map.empty (module Id))
        ~f:(fun id -> Map.singleton (module Id) id ()))
  in
  Cont.assoc
    (module Id)
    scope
    ~f:(fun id _ graph ->
      let config =
        let open Cont.Let_syntax in
        let%arr id = id
        and _revision = changes in
        let restore_focus =
          Option.exists (Browser.id library) ~f:(Id.equal id)
          && Option.exists (Browser.view library) ~f:(fun view ->
            not (String.is_empty view.term))
        in
        Text.Config.create
          ~mode:Single_line
          ~label:"Search this runtime"
          ~placeholder:"Find a session…"
          ~submit_on_enter:true
          ~auto_focus:restore_focus
          ()
        |> Or_error.ok_exn
      in
      let on_submit =
        Cont.map id ~f:(fun id submission ->
          Browser.search library ~id (Text.Submission.text submission))
      in
      Input.create window ~config ~on_submit graph)
    graph
;;

let rollup_searches t window changes graph =
  let module Id = Workbench.Visit.Id in
  let module Rollup = Desktop_library_rollup in
  let scope =
    Cont.map changes ~f:(fun _ ->
      match State.last_route t, State.library_visit t, State.rollup_view t with
      | Library, Some id, Some view -> Map.singleton (module Id) id view
      | _ -> Map.empty (module Id))
  in
  Cont.assoc
    (module Id)
    scope
    ~f:(fun visit view graph ->
      let open Cont.Let_syntax in
      let config =
        let%arr view = view in
        Text.Config.create
          ~mode:Single_line
          ~label:
            (if Rollup.equal_view view Attention
             then "Search pending requests"
             else "Search all hosts")
          ~placeholder:"Find a session…"
          ~submit_on_enter:true
          ()
        |> Or_error.ok_exn
      in
      let on_submit =
        let%arr visit = visit
        and view = view in
        fun submission ->
          State.search_rollup t ~window ~visit view (Text.Submission.text submission)
      in
      Input.create window ~config ~on_submit graph)
    graph
;;

let search_field editor ~text ~layout ~resources =
  let compact = Float.(Workbench.Layout.content_width layout <= 595.) in
  let height = if compact then 44. else 34. in
  let properties =
    if compact
    then [ Gpuio.Style.Property.Grow 1.; Basis (px 112.); Min_width (px 112.) ]
    else [ Width (px 205.); Min_width (px 146.) ]
  in
  let shell_style = style (properties @ [ Position Relative; Height (px height) ]) in
  let field_style =
    style
      [ Width (pct 100.)
      ; Height (px height)
      ; Padding_left (px 29.)
      ; Padding_right (px 9.)
      ; Background (Gpuio.Background.solid Desktop_theme.canvas)
      ; Border_width 1.
      ; Border_color Desktop_theme.line
      ; Radius 7.
      ; Foreground (Desktop_theme.color Primary)
      ; Font_size 12.
      ]
    |> fun base ->
    Gpuio.Style.with_state_exn base Focused [ Border_color Desktop_theme.focus ]
  in
  Option.value_map editor ~default:(Gpuio.View.row []) ~f:(fun search ->
    Gpuio.View.row
      ~style:shell_style
      [ Input.view search ~initial_text:text ~style:field_style
      ; Gpuio.View.row
          ~style:
            (style
               [ Position Absolute
               ; Left (px 9.)
               ; Top (px ((height -. 13.) /. 2.))
               ; Pointer_events false
               ])
          [ Resources.icon
              resources
              Search
              ~size:13.
              ~color:(Desktop_theme.color Muted)
              ()
          ]
      ])
;;

let library_search_view t searches ~layout ~resources =
  let editor =
    Option.bind (Library_browser.id (State.library t)) ~f:(Map.find searches)
  in
  let text =
    Option.value_map
      (Library_browser.view (State.library t))
      ~default:""
      ~f:(fun state -> state.term)
  in
  search_field editor ~text ~layout ~resources
;;

let context_button state ~window (context : Workbench.context) =
  let layout = context.layout in
  let unavailable =
    if Workbench.Route.equal context.route (State.last_route state)
    then State.session_unavailable state
    else None
  in
  let title, explanation =
    Option.value_map
      unavailable
      ~default:("Opening session", "Checking the selected session.")
      ~f:(fun (message, _) -> message.title, message.detail)
  in
  let children =
    [ Desktop_theme.text ~size:21. ~weight:680 title
    ; Desktop_theme.text ~tone:Secondary explanation
    ]
    @ List.map (Option.to_list unavailable) ~f:(fun (_, recovery) ->
      let label, on_press =
        match recovery with
        | State.Retry_selection ->
          "Try again", fun () -> State.select_current state ~window
        | State.Reselect_in_library ->
          "Select in Library", fun () -> context.navigate Library
      in
      Desktop_theme.button ~compact:(Workbench.Layout.compact layout) ~label ~on_press ())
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

let mounted_values state changes =
  let open Cont.Let_syntax in
  let%arr _revision = changes in
  match State.mounted state with
  | None -> Map.empty (module Mounted.Mount_id)
  | Some mounted -> Map.singleton (module Mounted.Mount_id) (Mounted.id mounted) mounted
;;

let exact_editors mounted window changes graph =
  let open Cont.Let_syntax in
  Cont.assoc
    (module Mounted.Mount_id)
    mounted
    ~f:(fun _reference mounted graph ->
      let on_submit =
        let%arr mounted = mounted in
        fun submission ->
          (* Recheck the exact native submission so a newly typed command
             cannot cross the ordinary message dispatch lane. *)
          if Desktop_inline_commands.is_command_line (Text.Submission.text submission)
          then Effect.Ignore
          else Mounted.submit mounted submission ~window
      in
      let editor =
        Input.create window ~config:(Cont.return composer_config) ~on_submit graph
      in
      let focus =
        let%arr _revision = changes
        and editor = editor
        and mounted = mounted in
        Mounted.focus_draft_after_display mounted editor
      in
      Cont.Edge.after_display focus graph;
      let%arr editor = editor
      and mounted = mounted in
      Mounted.set_editor mounted editor;
      editor)
    graph
;;

let recovery_overlays width =
  let module Inspector = Ochat_desktop_conversation.Conversation_inspector in
  not (Inspector.equal_placement (Inspector.placement ~width) Docked)
;;

let conversation
      t
      hosts
      window
      reference
      (context : Workbench.context)
      resources
      editors
      find_editors
  =
  let module Conversation = Ochat_desktop_conversation.Conversation_view in
  let active =
    if Workbench.Route.equal context.route (State.last_route t)
    then State.active t reference
    else None
  in
  match active with
  | Some mounted ->
    let editor =
      Option.filter
        (Map.find editors (Mounted.id mounted))
        ~f:(fun _ -> Mounted.can_show_draft mounted)
    in
    let action allowed run =
      if allowed mounted then Some (fun () -> run mounted) else None
    in
    let close_inspector =
      recovery_overlays (Workbench.Layout.content_width context.layout)
    in
    let command_view =
      Option.map editor ~f:(fun editor ->
        Desktop_command_view.composer
          mounted
          ~window
          ~editor
          ~find_editor:(Map.find find_editors (Mounted.id mounted))
          ~layout:context.layout
          ~resources
          ~close_inspector)
    in
    let composer =
      { Conversation.editor =
          (fun ~style ->
            match command_view with
            | Some command -> command.editor ~style
            | None -> Gpuio.View.column [])
      ; has_text = Mounted.has_draft mounted
      ; command_line = Desktop_inline_commands.is_command_line (Mounted.draft mounted)
      ; command_button = Option.map command_view ~f:(fun command -> command.button)
      ; command_menu = Option.bind command_view ~f:(fun command -> command.menu)
      ; submitting = Mounted.is_submitting mounted
      ; cancelling = Mounted.is_cancelling mounted
      }
    in
    let actions =
      { Conversation.overview = (fun () -> context.Workbench.navigate Library)
      ; submit = Option.bind command_view ~f:(fun command -> command.submit)
      ; cancel = Mounted.cancel_action mounted
      ; start = action Mounted.can_start Mounted.start
      ; reconnect =
          action
            (fun mounted ->
               Mounted.can_reattach mounted
               || Mounted.needs_reopen (Mounted.owner mounted))
            (State.reconnect t)
      ; manage_connection =
          action
            (fun mounted -> Option.is_some (State.named_profile t mounted))
            (fun mounted ->
               Effect.bind
                 (Effect.of_thunk (fun () -> State.named_profile t mounted))
                 ~f:(function
                   | None -> Effect.Ignore
                   | Some profile ->
                     Desktop_hosts.review_saved hosts profile ~navigate:context.navigate))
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
    let width = Workbench.Layout.content_width context.layout in
    let new_session =
      State.recovery_new_session t ~window mounted ~navigate:context.navigate
    in
    let windows, recovery_access = Mounted.context_windows mounted in
    let close_recovery_overlay = recovery_overlays width in
    let find =
      Find_view.render
        mounted
        ~editor:(Map.find find_editors (Mounted.id mounted))
        ~close_inspector:close_recovery_overlay
    in
    let checkpoint_history =
      Option.map
        (Desktop_context_windows.historical windows recovery_access)
        ~f:(fun historical ->
          let selected =
            match historical with
            | Desktop_context_windows.Current selected -> Some selected
            | Stale -> None
          in
          Desktop_checkpoint_history.render selected ~return:(fun () ->
            Desktop_context_windows.return_to_history windows recovery_access))
    in
    let inspector_rows = function
      | Ochat_desktop_conversation.Conversation_inspector_state.Section.Details ->
        Option.map (State.studio_origin t mounted) ~f:(fun origin ->
          [ ( key "studio-source"
            , Gpuio.View.column
                ~style:(style [ Gap (px 8.) ])
                [ Desktop_theme.text
                    ~size:12.
                    ~tone:Muted
                    "Pinned source is unavailable. Choose an authorized working copy in \
                     Studio."
                ; Desktop_theme.button
                    ~kind:Quiet
                    ~label:"Open Agent Studio"
                    ~on_press:(fun () ->
                      Effect.bind
                        (Effect.of_thunk (fun () -> State.studio_origin t mounted))
                        ~f:(function
                          | Some current
                            when Workbench.Route.equal_selection origin current ->
                            context.navigate (Studio { origin = Some origin })
                          | Some _ | None -> Effect.Ignore))
                    ()
                ] )
          ])
      | Recovery ->
        Some
          (Option.value
             (Mounted.send_receipt_rows mounted ~width ~new_session)
             ~default:[]
           @ Desktop_context_windows_view.rows
               windows
               recovery_access
               ~close_inspector:close_recovery_overlay
               ?find:(Option.map find ~f:(fun find -> find.open_))
               ()
           @ Desktop_recovery_notes_view.rows mounted)
      | Skills -> Some (Desktop_instructions_view.rows mounted ~resources)
      | Runs ->
        Some
          (Desktop_runs_view.rows
             mounted
             ~compact:(Workbench.Layout.compact context.layout)
             ~open_fresh:(fun receipt ->
               State.open_fresh_run t ~window mounted receipt ~navigate:context.navigate))
      | Goals ->
        Some
          (Desktop_goals_view.rows
             mounted
             ~compact:(Workbench.Layout.compact context.layout))
      | Schedules ->
        Some
          (Desktop_schedules_view.rows
             mounted
             ~compact:(Workbench.Layout.compact context.layout)
             ~named:(Option.is_some (State.named_profile t mounted)))
    in
    Conversation.render
      ~delivery_actions:(Mounted.send_shelf_actions mounted ~width ~new_session)
      ~layout:context.layout
      ~resources
      ~identity
      ~state
      ~inspector:(Mounted.inspector mounted state)
      ~inspector_rows
      ~configuration:(Mounted.configuration mounted)
      ?prompt_upgrade:(Desktop_prompt_upgrade_view.row mounted)
      ~composer
      ~input:(Mounted.input_presentation mounted)
      ~actions
      ?stop_session:(Mounted.stop_action mounted)
      ~notice
      ~reading:(Mounted.reading_presentation mounted)
      ?copy_history:
        (Option.map editor ~f:(fun editor -> Mounted.copy_history_action mounted ~editor))
      ~edit_history:(Mounted.history_edit_action mounted)
      ?continue_history:(Mounted.continue_history mounted)
      ?history_page:(Mounted.history_page mounted)
      ?checkpoint_history
      ?find
      ()
  | None ->
    (match State.saved_view t reference with
     | Some saved when Workbench.Route.equal context.route (State.last_route t) ->
       Desktop_route_recovery_view.saved
         saved
         ~layout:context.layout
         ~resources
         ~overview:(fun () -> context.navigate Library)
         ~connect:(fun () -> State.configure t ~navigate:context.navigate)
     | Some _ | None -> context_button t ~window context)
;;

let component t ~env ~app ~resources ~window ~width ~height graph =
  let open Cont.Let_syntax in
  let changes = State.changes t in
  let hosts =
    Desktop_hosts.create
      ~env
      ~app
      ~window
      ~catalog_peers:(State.library_read_peers t)
      ~approval_changed:(fun () -> State.borrowed_profile_changed t)
  in
  let catalog_changes =
    let%arr model = changes
    and peers = Library_read_peers.changes (State.library_read_peers t) in
    model, peers
  in
  Cont.Edge.on_change
    catalog_changes
    ~equal:[%equal: int * int]
    ~callback:
      (Cont.return (fun _ -> Effect.of_thunk (fun () -> State.catalog_sources_changed t)))
    graph;
  let selected_local =
    let%arr _revision = changes in
    State.local_host t
  in
  let run_recovery =
    Desktop_host_run_recovery.component
      ~hosts
      ~window
      ~model_changes:changes
      ~access:(State.host_run_access t)
      graph
  in
  let runtimes =
    Desktop_runtime_hosts.create
      ~run_recovery
      ~env
      ~hosts
      ~window
      ~receipts:(State.provider_receipts t)
      ~selected_local
      ~local:(fun () -> State.local_host t)
      graph
  in
  let mounted = mounted_values t changes in
  let editors = exact_editors mounted window changes graph in
  let find_editors =
    Cont.assoc
      (module Mounted.Mount_id)
      mounted
      ~f:(fun _ _ graph -> Find_view.editor window graph)
      graph
  in
  let history_sheet = Desktop_history_sheet.component t ~window ~changes graph in
  let pending_sheet = Desktop_pending_sheet.component t ~window ~changes graph in
  let run_sheet = Desktop_run_sheet.component t ~window ~changes graph in
  let goal_sheet = Desktop_goal_sheet.component t ~window ~changes graph in
  let schedule_sheet = Desktop_schedule_sheet.component t ~window ~changes graph in
  let name = name_field t window graph in
  let search = library_searches t window changes graph in
  let rollup_search = rollup_searches t window changes graph in
  let studio = State.studio t in
  let studio_changes = Desktop_studio.changes studio in
  let studio_files = Studio_file_view.component studio ~window graph in
  let studio =
    Desktop_studio_view.component
      studio
      ~window
      ~clock:env#mono_clock
      ~files:studio_files
      graph
  in
  let organizer = State.organizer t in
  let organize =
    Library_organizer_view.component
      organizer
      ~library:(State.library t)
      ~window
      ~changes
      graph
  in
  let slots =
    let%arr _revision = changes
    and _studio_revision = studio_changes
    and runtime_content = runtimes.content
    and editors = editors
    and find_editors = find_editors
    and studio = studio
    and search = search
    and rollup_search = rollup_search in
    fun ~layout ~resources ->
      let mounted_library (context : Workbench.context) =
        let browser = State.library t in
        let workspace = State.workspace t in
        let profiles = State.library_hosts t in
        let allow permission =
          Option.exists (Library_browser.authority browser) ~f:(fun authority ->
            Library_service.Scope.has_scope authority permission)
        in
        let host_picker =
          Library_hosts.selector
            profiles
            ~all_hosts:
              (Option.some_if (State.has_named_catalog t) (fun () ->
                 State.select_rollup t ~window context Catalog))
            ~showing_all:(Option.is_some (State.rollup_view t))
            ~select:(State.select_library_host t)
        in
        let new_session =
          let authority = Library_browser.authority browser in
          Some (fun () -> State.new_session t ~authority ~navigate:context.navigate)
        in
        let activate selection anchor =
          State.open_library_selection
            t
            ~window
            selection
            anchor
            ~navigate:context.navigate
        in
        let open_session =
          Option.map (Library_browser.authority browser) ~f:(fun authority reference ->
            Library_browser.open_session browser ~authority reference ~activate)
        in
        let with_recovery content =
          match State.previous_session t ~window ~navigate:context.navigate with
          | None -> content
          | Some (detail, primary, dismiss) ->
            Desktop_route_recovery_view.banner content ~layout ~detail ~primary ~dismiss
        in
        match State.rollup_view t, Library_browser.host browser with
        | Some Catalog, _
          when Option.is_none (State.local_host t)
               && List.is_empty (Library_hosts.profiles profiles)
               && List.is_empty (Library_read_peers.profiles (State.library_read_peers t))
          ->
          Session_library.render
            ~layout
            ~resources
            ~workspace
            ~catalog:(State.catalog t)
            ~configure:(Some (fun () -> State.configure t ~navigate:context.navigate))
            ~new_session
            ~controls:[]
          |> with_recovery
        | Some view, _ ->
          let editor = Map.find rollup_search context.visit_id in
          let text = (Desktop_library_rollup.presentation (State.rollup t) view).term in
          let clear_search =
            Option.map editor ~f:(fun input () ->
              let open Effect.Let_syntax in
              let current () =
                State.library_visit_current t context.visit_id
                && Option.exists
                     (State.rollup_view t)
                     ~f:(Desktop_library_rollup.equal_view view)
              in
              let%bind snapshot =
                Effect.of_thunk (fun () ->
                  if current () then Input.snapshot input else None)
              in
              match snapshot with
              | None -> Effect.Ignore
              | Some snapshot ->
                let%bind result =
                  Input.replace_if_unchanged input snapshot ~selection:End ~undo:Record ""
                in
                (match result with
                 | Ok _ when current () ->
                   let%bind () =
                     State.search_rollup t ~window ~visit:context.visit_id view ""
                   in
                   Effect.map (Input.focus input) ~f:ignore
                 | Ok _ | Error _ -> Effect.Ignore))
          in
          Library_rollup_view.render
            (State.rollup t)
            view
            ~layout
            ~resources
            ~workspace_name:
              (match Desktop_library_rollup.workspace (State.rollup t) with
               | Configured id ->
                 Some (Agent_protocol.Id.Workspace_definition.to_string id)
               | Embedded_workspace -> workspace
               | Authorized_catalog -> None)
            ~host_picker
            ~search:(search_field editor ~text ~layout ~resources)
            ~clear_search
            ~new_session:(State.new_rollup_session t ~window context view)
            ~open_row:(State.open_rollup_selection t ~window context view)
            ~open_match:(State.open_rollup_match t ~window context view)
            ~view_host:(fun profile ->
              Effect.bind
                (Effect.of_thunk (fun () ->
                   State.library_visit_current t context.visit_id
                   && Workbench.Route.equal (State.last_route t) Library))
                ~f:(fun current ->
                  if current
                  then Desktop_hosts.review_saved hosts profile ~navigate:context.navigate
                  else Effect.Ignore))
            ~show_all:(fun () -> State.select_rollup t ~window context Catalog)
          |> with_recovery
        | None, Some (host_name, local, _) ->
          let can_open = local || allow View_session_transcript in
          let can_create =
            local
            || (can_open
                && allow List_prompts
                && allow List_workspaces
                && allow Create_sessions)
            ||
            match Library_hosts.selection profiles with
            | This_mac -> false
            | Named profile -> State.named_creation_pending t ~profile
          in
          Library_view.render
            browser
            ~resources
            ~layout
            ~host_name
            ~explicit_host:(Library_hosts.has_explicit_selection profiles)
            ~host_picker:(Some host_picker)
            ~search:(library_search_view t search ~layout ~resources)
            ~new_session:(if can_create then new_session else None)
            ~open_session:(if can_open then open_session else None)
            ~open_at:(Option.some_if can_open activate)
            ~manage:
              (if
                 allow View_session_transcript
                 || allow Send_messages
                 || allow Delete_sessions
               then
                 Option.map (Library_browser.authority browser) ~f:(fun authority row ->
                   Library_organizer.activate organizer ~authority (Manage row))
               else None)
            ~organize:(Some organizer)
          |> Option.value_exn
          |> with_recovery
        | None, None ->
          Session_library.render
            ~layout
            ~resources
            ~workspace
            ~catalog:(State.catalog t)
            ~configure:(Some (fun () -> State.configure t ~navigate:context.navigate))
            ~new_session
            ~controls:
              (if List.is_empty (Library_hosts.profiles profiles)
               then []
               else [ host_picker ])
          |> with_recovery
      in
      let library (context : Workbench.context) =
        if not (State.library_visit_current t context.visit_id)
        then
          Session_library.render
            ~layout
            ~resources
            ~workspace:None
            ~catalog:Loading
            ~configure:None
            ~new_session:None
            ~controls:[]
        else mounted_library context
      in
      { Workbench.library
      ; conversation =
          Some
            (fun reference context ->
              conversation t hosts window reference context resources editors find_editors)
      ; studio =
          Some
            (fun ~origin context ->
              let origin =
                Option.map2
                  origin
                  context.return_to_origin
                  ~f:(fun origin return_to_session ->
                    { Studio_header.session_name = State.studio_origin_name t origin
                    ; return_to_session
                    })
              in
              let origin =
                Option.first_some
                  origin
                  (Option.map
                     (State.cold_studio_origin t ~navigate:context.navigate)
                     ~f:(fun return_to_session ->
                       { Studio_header.session_name = None; return_to_session }))
              in
              studio.render ~origin context resources)
      ; runtime_hosts =
          Some
            (fun context ->
              runtime_content
                ~layout:context.Workbench.layout
                ~resources
                ~browse:
                  (State.browse_catalog_from_hosts t ~window ~navigate:context.navigate)
                ~setup_local:(fun () -> State.configure t ~navigate:context.navigate))
      ; sidebar =
          Some
            (fun context ~dismiss_drawer ->
              if
                Workbench.Route.equal context.route Library
                && not (State.library_visit_current t context.visit_id)
              then { Workbench.sections = []; runtime = None }
              else
                Desktop_sidebar_view.render
                  t
                  ~hosts
                  ~window
                  ~resources
                  context
                  ~dismiss_drawer)
      ; status = State.status t
      }
  in
  let overlay =
    let%arr _revision = changes
    and _catalog_revision = catalog_changes
    and _studio_documents =
      Desktop_studio.Documents.changes (Desktop_studio.documents (State.studio t))
    and name = name
    and runtime_overlay = runtimes.overlay
    and history_sheet = history_sheet
    and pending_sheet = pending_sheet
    and run_sheet = run_sheet
    and goal_sheet = goal_sheet
    and schedule_sheet = schedule_sheet
    and studio_files = studio_files
    and studio = studio
    and organize = organize in
    fun ~layout ~resources ->
      let compact = Workbench.Layout.compact layout in
      match State.quit_confirmation t, State.form t, State.rollup_creation t with
      | Some (title, description), _, _ ->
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
      | None, Some form, _ ->
        let fields = State.form_fields t form in
        let actions =
          { New_session.choose_workspace = (fun () -> State.pick_workspace t form window)
          ; choose_agent = (fun () -> State.pick_definition t form window)
          ; cancel = (fun () -> State.dismiss_form t form)
          ; create =
              (fun () ->
                match fields.intent, fields.checking_creation with
                | New_session.Create, false -> ignore_result (Input.submit name)
                | (Connect | Create), _ -> State.submit_form t ~window "")
          }
        in
        Some
          (New_session.render
             ~layout
             ~resources
             ~fields
             ?catalog:(Desktop_setup.catalog form)
             ~name:
               (match fields.intent with
                | New_session.Create ->
                  Some (Input.view name ~style:(New_session.input_style ~compact))
                | Connect -> None)
             ~actions
             ())
      | None, None, Some creation -> Some (rollup_creation_sheet t creation ~compact)
      | None, None, None ->
        let route_sheet =
          match State.last_route t with
          | Studio _ ->
            List.find_map
              [ (fun () -> studio_files.sheet ~resources ~compact)
              ; (fun () ->
                  Studio_editor_view.close_sheet (State.studio t) ~resources ~compact)
              ; (fun () ->
                  studio.tool_overlay
                    ~width:(Workbench.Layout.content_width layout)
                    ~resources)
              ]
              ~f:(fun sheet -> sheet ())
          | Conversation _ | Selected_conversation _ ->
            let stop =
              Option.bind (State.mounted t) ~f:(fun mounted ->
                Option.first_some
                  (Mounted.send_review mounted ~compact)
                  (Mounted.stop_review mounted ~compact))
            in
            let upgrade =
              Option.bind
                (State.mounted t)
                ~f:(Desktop_prompt_upgrade_view.sheet ~compact)
            in
            let notes =
              Option.bind (State.mounted t) ~f:(fun mounted ->
                Desktop_recovery_note_sheet.render mounted ~resources ~compact)
            in
            let rollover =
              Option.bind (State.mounted t) ~f:(fun mounted ->
                let windows, access = Mounted.context_windows mounted in
                Desktop_context_windows_view.sheet windows access ~compact)
            in
            List.find_map
              [ stop
              ; history_sheet ~compact
              ; pending_sheet ~compact
              ; run_sheet ~compact
              ; goal_sheet ~compact ~resources
              ; schedule_sheet ~layout ~resources
              ; upgrade
              ; notes
              ; rollover
              ]
              ~f:Fn.id
          | Library | Runtime_hosts -> None
        in
        (match route_sheet with
         | Some _ as overlay -> overlay
         | None ->
           (match organize layout resources with
            | Some _ as overlay -> overlay
            | None -> runtime_overlay ~layout ~resources))
  in
  let launcher_actions =
    let%arr find_editors = find_editors
    and _revision = changes in
    fun ~resources (context : Workbench.context) ->
      if not (Workbench.Route.equal context.route (State.last_route t))
      then []
      else (
        let mounted () =
          Option.bind (Workbench.Route.reference context.route) ~f:(State.active t)
        in
        let close_inspector =
          recovery_overlays (Workbench.Layout.content_width context.layout)
        in
        let studio_destination () =
          match context.route with
          | Studio _ as route -> route
          | Conversation _ | Selected_conversation _ ->
            let origin = Option.bind (mounted ()) ~f:(State.studio_origin t) in
            Workbench.Route.Studio { origin }
          | Library | Runtime_hosts -> Studio { origin = None }
        in
        let destination = studio_destination () in
        let open_studio request () =
          if
            Workbench.Route.equal context.route (State.last_route t)
            && Workbench.Route.equal destination (studio_destination ())
          then
            Effect.bind
              (request (State.studio t))
              ~f:(fun () -> context.navigate destination)
          else Effect.Ignore
        in
        let selected = mounted () in
        Desktop_command_view.launcher
          selected
          ~open_testing:(open_studio Desktop_studio.open_testing)
          ~open_repl:(open_studio Desktop_studio.open_repl)
          ~find_editor:
            (Option.bind selected ~f:(fun mount ->
               Map.find find_editors (Mounted.id mount)))
          ~resources
          ~close_inspector)
  in
  let launcher_changes =
    let%arr model = changes
    and host = Desktop_hosts.changes hosts
    and studio = Desktop_studio.changes (State.studio t) in
    model, host, studio
  in
  let launcher_search =
    Desktop_launcher_search.component
      ~window
      ~clock:(Eio.Stdenv.clock env)
      ~changes:launcher_changes
      ~capture:(State.launcher_catalog t ~window ~hosts)
      ~open_admitted:(State.open_admitted_selection t ~window)
      graph
  in
  let attention =
    let%arr _revision = changes
    and _catalog = catalog_changes in
    fun ~resources (context : Workbench.context) ->
      Option.map (State.attention_badge t context.route) ~f:(fun value ->
        Library_rollup_view.attention_control
          ~compact:(Workbench.Layout.compact context.layout)
          ~resources
          value
          (fun () -> State.select_rollup t ~window context Attention))
  in
  Workbench.component
    ~launcher_search
    ~launcher_actions
    ~attention
    ~open_sessions:(fun (context : Workbench.context) ->
      match context.route, State.rollup_view t with
      | Library, Some Attention -> State.select_rollup t ~window context Catalog
      | _ -> context.navigate Library)
    ~studio_expanded:(Cont.map studio ~f:(fun studio -> studio.repl_expanded))
    ~app
    ~window
    ~resources
    ~initial_route:(State.last_route t)
    ~on_visit:(fun (arrival : Workbench.Visit.t) ~open_library_scope ->
      let open Effect.Let_syntax in
      let%bind () = runtimes.visit arrival.route in
      State.visit t ~window arrival ~open_library_scope)
    ~initial_width:width
    ~initial_height:height
    ~slots
    ~overlay
    graph
;;
