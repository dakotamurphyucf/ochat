open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
open Studio_widgets
module Studio = Desktop_studio
module Docs = Studio.Documents
module Sources = Studio.Sources
module Pane = Studio_pane_view
module View = Gpuio.View
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Var = Cont.Expert.Var
module Dock = Studio_testing_native.Developer_dock
module Repl = Studio_repl_native.Repl_workspace
module Placement = Studio_repl_native.Repl_placement

let px = Length.px_exn
let pc = Length.percent_exn
let css = Style.create_exn
let key = Key.of_string_exn
let fill color = Background (Background.solid color)

type panes =
  { explorer : bool
  ; inspector : bool
  ; overlay : Pane.t option
  ; restored : (Pane.t * int) option
  ; generation : int
  }

type t =
  { render :
      origin:Studio_header.origin option
      -> Workbench.context
      -> Resources.registered
      -> Workbench.content
  ; repl_expanded : bool
  ; tool_overlay :
      width:float -> resources:Resources.registered -> Workbench.action View.t option
  }

type dock =
  { panel : Dock.Panel.t
  ; expanded : bool
  ; focus_request : int option
  }

let runtime_selector studio (view : Studio.view) ~compact =
  Option.some_if (not (List.is_empty view.endpoints)) view.endpoints
  |> Option.map ~f:(fun endpoints ->
    runtime_choice
      ~compact
      ~values:
        (List.map endpoints ~f:(fun endpoint -> Studio.Endpoint.name endpoint, endpoint))
      ~selected:(selected_index endpoints view.endpoint Studio.Endpoint.equal)
      ~changed:(fun endpoint ->
        Studio.act studio view (fun () -> Studio.select_endpoint studio endpoint)))
;;

let hide panes (pane : Pane.t) ~overlaid =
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

let open_pane panes (pane : Pane.t) ~overlaid =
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

let render
      studio
      panes
      shown
      editors
      ~files
      ~choose_folder
      ~origin
      ~force_dock
      ~developer_body_open
      ~developer_panel
      ~repl
      ~console
      ~assistance
      ~assistance_message
      ~assistance_popover
      (context : Workbench.context)
      resources
  =
  let view = Studio.view studio in
  let docs = Studio.documents studio in
  let expanded = Repl.expanded repl in
  let width = Workbench.Layout.content_width context.layout in
  let compact = Float.(width <= 510.) in
  let inspector_overlay = Float.(width <= 730.) in
  let explorer_overlay =
    compact && Option.equal Pane.equal shown.overlay (Some Pane.Explorer)
  in
  let source_visible = Option.is_some view.endpoint || Option.is_some view.local in
  let diagnostic =
    Option.first_some (if source_visible then Docs.error docs else None) view.message
  in
  let compact_local = compact && Option.is_some view.local in
  let working_copy =
    match view.local with
    | Some (name, _) -> Some { Studio_header.name; runtime_name = "Local folder" }
    | None ->
      Option.map2 view.root view.endpoint ~f:(fun root endpoint ->
        { Studio_header.name = root.display_name
        ; runtime_name = Studio.Endpoint.name endpoint
        })
  in
  let origin_note =
    Option.map origin ~f:(fun _ -> Studio_header.origin_note working_copy)
  in
  let open_copy = files.Studio_file_view.open_copy in
  let on_selected () =
    let open Effect.Let_syntax in
    let%bind () =
      match Repl.current_placement repl with
      | Editor_tab | Expanded _ -> Repl.place repl Hidden
      | Hidden | Docked -> Effect.Ignore
    in
    Effect.of_thunk (fun () ->
      let current = Var.get panes in
      if
        compact
        && Int.equal shown.generation current.generation
        && Option.equal Pane.equal current.overlay (Some Pane.Explorer)
      then
        Var.set
          panes
          { current with
            overlay = None
          ; restored = None
          ; generation = current.generation + 1
          })
  in
  let pane which ~overlaid =
    Pane.render
      which
      studio
      view
      resources
      ~width
      ~overlaid
      ~notice:(if explorer_overlay then diagnostic else None)
      ~origin_note:(if compact_local then origin_note else None)
      ~on_selected
      ~choose_folder
      ~close:(fun () -> hide panes which ~overlaid)
  in
  let opener pane ~overlaid =
    let restored =
      Option.bind shown.restored ~f:(fun (restored, generation) ->
        Option.some_if (Pane.equal restored pane) generation)
    in
    Pane.toggle resources pane ~restored ~on_open:(fun () ->
      open_pane panes pane ~overlaid)
  in
  let explorer_tool = opener Pane.Explorer ~overlaid:compact in
  let leading_tool = Option.some_if (compact && not expanded) explorer_tool in
  let trailing_tools =
    [ Option.some_if ((not compact) && not shown.explorer) explorer_tool
    ; Option.some_if
        (inspector_overlay || not shown.inspector)
        (opener Pane.Inspector ~overlaid:inspector_overlay)
    ]
    |> List.filter_opt
    |> fun tools -> if expanded then [] else tools
  in
  let explorer_inline = (not expanded) && (not compact) && shown.explorer in
  let inspector_inline = (not expanded) && (not inspector_overlay) && shown.inspector in
  let side_width which visible =
    if visible then Pane.width which ~available:width ~overlaid:false else 0.
  in
  let explorer_width = side_width Pane.Explorer explorer_inline in
  let inspector_width = side_width Pane.Inspector inspector_inline in
  let editor_left = Workbench.Layout.width context.layout -. width +. explorer_width in
  let editor_width = width -. explorer_width -. inspector_width in
  let window_height = Workbench.Layout.height context.layout in
  let compact_header =
    compact
    || (Placement.equal (Repl.placement repl) Docked
        && Dock.short_window ~window_height
        && Float.(width <= 940.))
  in
  let developer_dock =
    Option.some_if
      ((not expanded)
       && (force_dock || (source_visible && Option.is_some (Docs.current docs))))
      ()
    |> Option.map ~f:(fun () ->
      developer_panel ~width:editor_width ~window_height resources)
  in
  let inline =
    (if explorer_inline then [ pane Pane.Explorer ~overlaid:false ] else [])
    @ [ Studio_editor_view.render
          editors
          docs
          resources
          ~source_host_visible:source_visible
          ~compact
          ~leading_tool
          ~trailing_tools
          ~developer_dock
          ~developer_body_open:(developer_body_open && Option.is_some developer_dock)
          ~repl
          ~console:(console ~width:editor_width ~window_height ~resources)
          ~diagnostic:(if explorer_overlay then None else diagnostic)
          ~assistance
          ~assistance_message
          ~assistance_popover
          ~editor_left
          ~editor_width
          ~window_height
          ~open_copy
      ]
    @ if inspector_inline then [ pane Pane.Inspector ~overlaid:false ] else []
  in
  let overlays =
    match shown.overlay with
    | _ when expanded -> []
    | Some Explorer when compact -> [ pane Pane.Explorer ~overlaid:true ]
    | Some Inspector when inspector_overlay -> [ pane Pane.Inspector ~overlaid:true ]
    | Some _ | None -> []
  in
  let title_detail =
    match view.local_project, view.project, view.root, view.local with
    | _, _, _, Some (name, _) when compact_local -> name
    | Some project, _, _, _ -> Studio.Saved.project_name project.declaration
    | None, Some project, _, _ -> Sources.Project.name project.declaration
    | None, None, Some root, _ -> root.display_name
    | None, None, None, Some (name, _) -> name
    | None, None, None, None -> "No working copy selected"
  in
  let file_actions, file_commands =
    files.Studio_file_view.controls ~compact:compact_header
  in
  let testing =
    header_action
      ~compact:compact_header
      ~width:88.
      ~kind:Primary_button
      ~label:"Run & test"
      ~on_press:(fun () -> Studio.open_testing studio)
      ()
  in
  let header =
    Studio_header.render
      resources
      ~width
      ~title_detail
      ~runtime_selector:(runtime_selector studio view ~compact:compact_header)
      ~file_actions:(file_actions @ [ testing ])
      ~open_working_copy:(Option.some_if (not compact_header) open_copy)
      ~origin
      ~origin_note:(if compact_local then None else origin_note)
  in
  { Workbench.title = "Agent Studio"
  ; body =
      View.command_scope
        ~commands:file_commands
        ~key:(key "studio-workspace")
        ~style:
          (css
             [ Direction Column; Width (pc 100.); Grow 1.; Min_height (px 0.); fill base ])
        ([ header ]
         @ Option.to_list (files.publication_banner ~compact)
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

let component studio ~window ~clock ~files graph =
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
  let editors = Studio_editor_view.component studio ~window graph in
  let analysis = Studio.analysis studio in
  let paint = Studio_problem_paint.create ~window analysis in
  let assistance = Studio_editor_assistance.create studio ~window ~clock analysis in
  Cont.Edge.on_change
    (Var.value panes)
    ~equal:phys_equal
    ~callback:(Cont.return (fun _ -> Studio_editor_assistance.dismiss_popover assistance))
    graph;
  let dock =
    Var.create { panel = Dock.Panel.Problems; expanded = false; focus_request = None }
  in
  let testing = Studio_testing_view.component studio ~window graph in
  let repl = Studio_repl_view.component studio ~window graph in
  let trace = Studio_trace_view.component studio ~window ~clock graph in
  let studio_visible =
    let%arr _revision = Studio.changes studio in
    Studio.visible studio
  in
  let sync_trace_visibility =
    let%arr trace = trace
    and repl = repl in
    fun visible ->
      if Bool.equal visible (Studio.visible studio)
      then (
        let current = Var.get dock in
        if
          visible
          && current.expanded
          && Dock.Panel.equal current.panel Traces
          && not
               (Placement.expanded
                  (Repl.current_placement (Studio_repl_view.workspace repl)))
        then Studio_trace_view.activate trace
        else Studio_trace_view.deactivate trace)
      else Effect.Ignore
  in
  Cont.Edge.on_change
    studio_visible
    ~equal:Bool.equal
    ~callback:sync_trace_visibility
    graph;
  let select_panel ?focus_request ?show_trace testing repl trace (panel : Dock.Panel.t) =
    let workspace = Studio_repl_view.workspace repl in
    let old = Repl.current_placement workspace in
    let destination =
      match panel, old with
      | Repl, _ -> Placement.Docked
      | (Problems | Testing | Traces), (Docked | Expanded _) | Traces, Editor_tab ->
        Hidden
      | (Problems | Testing | Traces), Hidden | (Problems | Testing), Editor_tab -> old
    in
    let open Effect.Let_syntax in
    let%bind () = Repl.place workspace destination in
    if not (Placement.equal (Repl.current_placement workspace) destination)
    then Effect.Ignore
    else (
      let%bind switched =
        Effect.of_thunk (fun () ->
          let previous = Var.get dock in
          let expanded =
            (not (Dock.Panel.equal panel Repl)) || Placement.equal destination Docked
          in
          Var.set dock { panel; expanded; focus_request };
          not (Dock.Panel.equal previous.panel panel))
      in
      Effect.Many
        [ Studio_editor_assistance.dismiss_popover assistance
        ; (if switched then Studio_testing_view.close_review testing else Effect.Ignore)
        ; (if switched then Studio_repl_view.dismiss repl else Effect.Ignore)
        ; (if Dock.Panel.equal panel Traces
           then
             Option.value_map
               show_trace
               ~default:(Studio_trace_view.activate trace)
               ~f:(fun show -> show trace)
           else Studio_trace_view.deactivate trace)
        ; (if
             Dock.Panel.equal panel Repl
             && Option.is_some focus_request
             && Placement.equal old destination
           then Repl.request_focus workspace
           else Effect.Ignore)
        ])
  in
  let on_open_testing =
    let%arr testing = testing
    and repl = repl
    and trace = trace in
    fun request ->
      Effect.bind
        (Effect.of_thunk (fun () -> Studio.take_testing_request studio request))
        ~f:(function
          | true -> select_panel ~focus_request:request testing repl trace Testing
          | false -> Effect.Ignore)
  in
  Cont.Edge.on_change
    (Studio.testing_requests studio)
    ~equal:Int.equal
    ~callback:on_open_testing
    graph;
  let on_open_repl =
    let%arr testing = testing
    and repl = repl
    and trace = trace in
    fun request ->
      Effect.bind
        (Effect.of_thunk (fun () -> Studio.take_repl_request studio request))
        ~f:(function
          | false -> Effect.Ignore
          | true ->
            Effect.bind
              (Effect.of_thunk (fun () ->
                 let current = Var.get panes in
                 if Option.is_some current.overlay
                 then Var.set panes { current with overlay = None }))
              ~f:(fun () -> select_panel ~focus_request:request testing repl trace Repl))
  in
  Cont.Edge.on_change
    (Studio.repl_requests studio)
    ~equal:Int.equal
    ~callback:on_open_repl
    graph;
  let placement =
    Cont.map repl ~f:(fun repl -> Repl.placement (Studio_repl_view.workspace repl))
  in
  let sync_dock =
    let%arr testing = testing
    and repl = repl
    and trace = trace in
    fun placement ->
      if
        not
          (Placement.equal
             placement
             (Repl.current_placement (Studio_repl_view.workspace repl)))
      then Effect.Ignore
      else (
        match placement with
        | Placement.Docked ->
          let current = Var.get dock in
          if Dock.Panel.equal current.panel Repl && current.expanded
          then Effect.Ignore
          else select_panel testing repl trace Repl
        | Hidden | Editor_tab | Expanded _ ->
          Effect.Many
            [ (if Placement.expanded placement
               then
                 Effect.Many
                   [ Studio_trace_view.deactivate trace
                   ; Effect.of_thunk (fun () ->
                       let current = Var.get panes in
                       (* Expansion removes the pane toggles. A previous close
                          must not autofocus its toggle when it remounts. *)
                       if Option.is_some current.restored
                       then Var.set panes { current with restored = None })
                   ]
               else Effect.Ignore)
            ; Studio_repl_view.dismiss repl
            ; Effect.of_thunk (fun () ->
                let current = Var.get dock in
                if Dock.Panel.equal current.panel Repl && current.expanded
                then Var.set dock { current with expanded = false; focus_request = None })
            ])
  in
  Cont.Edge.on_change placement ~equal:Placement.equal ~callback:sync_dock graph;
  let input =
    let%arr _sources = Studio.changes studio
    and _documents = Docs.changes docs in
    Studio.analysis_request studio
  in
  Cont.Edge.on_change
    input
    ~equal:(Option.equal Studio_analysis.equal_request)
    ~callback:
      (Cont.return (fun input ->
         Effect.Many
           [ Studio_analysis.submit analysis input
           ; Studio_editor_assistance.activate assistance
           ]))
    graph;
  let state =
    let%arr input = input
    and _analysis = Studio_analysis.changes analysis in
    Studio_analysis.state analysis input
  in
  let receipt =
    Cont.map state ~f:(function
      | Studio_analysis.Ready receipt -> Some receipt
      | _ -> None)
  in
  Cont.Edge.on_change
    receipt
    ~equal:(Option.equal phys_equal)
    ~callback:
      (Cont.return (fun receipt ->
         Effect.Many
           [ Studio_problem_paint.update paint receipt
           ; Studio_editor_assistance.diagnostics assistance receipt
           ]))
    graph;
  let%arr shown = Var.value panes
  and editors = editors
  and files = files
  and state = state
  and assistance_message = Studio_editor_assistance.message assistance
  and assistance_popover = Studio_editor_assistance.popover assistance
  and testing = testing
  and repl = repl
  and trace = trace
  and shown_dock = Var.value dock
  and _sources = Studio.changes studio
  and _documents = Docs.changes docs in
  let workspace = Studio_repl_view.workspace repl in
  let show_trace show = select_panel ~show_trace:show testing repl trace Traces in
  let render ~origin context resources =
    render
      studio
      panes
      shown
      editors
      ~files
      ~choose_folder:(fun () -> Studio.pick_local studio window)
      ~origin
      ~assistance
      ~assistance_message
      ~assistance_popover
      ~force_dock:(not (Dock.Panel.equal shown_dock.panel Problems))
      ~developer_body_open:shown_dock.expanded
      ~repl:workspace
      ~console:
        (Studio_repl_view.render repl ~on_trace:(fun receipt ->
           show_trace (fun trace -> Studio_trace_view.show trace receipt)))
      ~developer_panel:(fun ~width ~window_height resources ->
        let actions =
          Studio_problem_actions.create analysis ~documents:docs ~window ~clock ~editors
        in
        let problems_count, problems =
          Studio_problems_status.body state ~actions ~width resources
        in
        let content =
          match shown_dock.panel with
          | Testing ->
            let visible () =
              let current = Var.get dock in
              current.expanded && Dock.Panel.equal current.panel Testing
            in
            View.focus_scope
              ~key:(key "studio-testing-dock-focus")
              ~style:(css [ Display Flex; Direction Column; Grow 1.; Min_height (px 0.) ])
              ~config:(Focus_scope.create ~restore_focus:true ())
              [ Studio_testing_view.render
                  testing
                  ?focus_request:shown_dock.focus_request
                  ~width
                  ~visible
                  ~on_trace:(fun link ->
                    show_trace (fun trace -> Studio_trace_view.show_testing trace link))
                  resources
              ]
          | Traces ->
            Studio_trace_view.render trace ~width ~resources ~on_testing:(fun () ->
              select_panel testing repl trace Testing)
          | Problems | Repl -> problems
        in
        let available _ = true in
        let on_select = select_panel testing repl trace in
        let on_toggle () =
          let current = Var.get dock in
          if not current.expanded
          then on_select current.panel
          else
            let open Effect.Let_syntax in
            let%bind () =
              if Dock.Panel.equal current.panel Repl
              then Repl.place workspace Hidden
              else Effect.Ignore
            in
            if Placement.equal (Repl.current_placement workspace) Docked
            then Effect.Ignore
            else
              Effect.Many
                [ Studio_editor_assistance.dismiss_popover assistance
                ; Studio_testing_view.close_review testing
                ; Studio_repl_view.dismiss repl
                ; Studio_trace_view.deactivate trace
                ; Effect.of_thunk (fun () ->
                    if phys_equal current (Var.get dock)
                    then
                      Var.set dock { current with expanded = false; focus_request = None })
                ]
        in
        if Dock.Panel.equal shown_dock.panel Repl
        then
          Dock.header_with_count
            ~problems_count
            ~selected:Repl
            ~expanded:(Placement.equal (Repl.placement workspace) Docked)
            ~width
            ~available
            ~resources
            ~on_select
            ~on_toggle
        else
          Dock.render_with_count
            ~problems_count
            ~selected:shown_dock.panel
            ~expanded:shown_dock.expanded
            ~width
            ~window_height
            ~available
            ~content
            ~resources
            ~on_select
            ~on_toggle)
      context
      resources
  in
  let tool_overlay ~width ~resources =
    if
      shown_dock.expanded
      && Dock.Panel.equal shown_dock.panel Traces
      && not (Repl.expanded workspace)
    then Studio_trace_view.overlay trace ~width ~resources
    else if Placement.visible (Repl.placement workspace)
    then Studio_repl_view.overlay repl ~width ~resources
    else None
  in
  { render; repl_expanded = Repl.expanded workspace; tool_overlay }
;;
