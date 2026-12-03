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

let runtime_selector studio (view : Studio.view) =
  Option.some_if (not (List.is_empty view.endpoints)) view.endpoints
  |> Option.map ~f:(fun endpoints ->
    choice
      ~label:"Studio runtime"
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

let render studio panes shown editors ~origin (context : Workbench.context) resources =
  let view = Studio.view studio in
  let docs = Studio.documents studio in
  let width = Workbench.Layout.content_width context.layout in
  let compact = Float.(width <= 510.) in
  let inspector_overlay = Float.(width <= 730.) in
  let explorer_overlay =
    compact && Option.equal Pane.equal shown.overlay (Some Pane.Explorer)
  in
  let diagnostic =
    Option.first_some
      (Option.bind view.endpoint ~f:(fun _ -> Docs.error docs))
      view.message
  in
  let open_copy () = open_pane panes Pane.Explorer ~overlaid:compact in
  let on_selected () =
    Effect.of_thunk (fun () ->
      let current = Var.get panes in
      if compact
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
      ~on_selected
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
  let leading_tool = Option.some_if compact explorer_tool in
  let trailing_tools =
    [ Option.some_if
        ((not compact) && not shown.explorer)
        explorer_tool
    ; Option.some_if
        (inspector_overlay || not shown.inspector)
        (opener Pane.Inspector ~overlaid:inspector_overlay)
    ]
    |> List.filter_opt
  in
  let inline =
    (if (not compact) && shown.explorer then [ pane Pane.Explorer ~overlaid:false ] else [])
    @ [ Studio_editor_view.render
          editors
          docs
          resources
          ~source_host_visible:(Option.is_some view.endpoint)
          ~compact
          ~leading_tool
          ~trailing_tools
          ~diagnostic:(if explorer_overlay then None else diagnostic)
          ~open_copy
      ]
    @
    if (not inspector_overlay) && shown.inspector
    then [ pane Pane.Inspector ~overlaid:false ]
    else []
  in
  let overlays =
    match shown.overlay with
    | Some Explorer when compact -> [ pane Pane.Explorer ~overlaid:true ]
    | Some Inspector when inspector_overlay -> [ pane Pane.Inspector ~overlaid:true ]
    | Some _ | None -> []
  in
  let title_detail =
    match view.project, view.root with
    | Some project, _ -> Sources.Project.name project.declaration
    | None, Some root -> root.display_name
    | None, None -> "No working copy selected"
  in
  let working_copy =
    Option.map2 view.root view.endpoint ~f:(fun root endpoint ->
      { Studio_header.name = root.display_name
      ; runtime_name = Studio.Endpoint.name endpoint
      })
  in
  let header =
    Studio_header.render
      resources
      ~width
      ~title_detail
      ~runtime_selector:(runtime_selector studio view)
      ~open_working_copy:open_copy
      ~origin
      ~working_copy
  in
  { Workbench.title = "Agent Studio"
  ; body =
      View.column
        ~key:(key "studio-workspace")
        ~style:(css [ Width (pc 100.); Grow 1.; Min_height (px 0.); fill base ])
        [ header
        ; View.row
            ~key:(key "studio-workspace-split")
            ~style:
              (css [ Width (pc 100.); Grow 1.; Min_height (px 0.); Position Relative ])
            (inline @ overlays)
        ]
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
  let editors = Studio_editor_view.component studio ~window graph in
  let%arr shown = Var.value panes
  and editors = editors
  and _sources = Studio.changes studio
  and _documents = Docs.changes docs in
  fun ~origin context resources ->
    render studio panes shown editors ~origin context resources
;;
