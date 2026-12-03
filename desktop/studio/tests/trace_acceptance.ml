open! Core
open Gpuio
module F = Trace_fixture
module Trace = Studio_trace.Trace_service
module Receipt = Studio_trace.Trace_receipt
module Capture = Studio_testing.Run_capture
module Testing = Studio_testing.Testing_model
module Testing_view = Studio_testing_native.Testing_view
module Dock = Studio_testing_native.Developer_dock
module Panel = Studio_trace_native.Trace_panel
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Document = Gpuio_eio.Editor_document
module UI = Ochat_desktop_ui
module Workbench = UI.Workbench
module Theme = UI.Desktop_theme
module Effect = Bonsai.Effect
module Bonsai = Bonsai.Cont

let key = Gpuio.Key.of_string_exn
let style = Gpuio.Style.create_exn
let px = Gpuio.Length.px_exn
let ok = Or_error.ok_exn

let reveal_document fixture document mounted location ~still_selected =
  let open Effect.Let_syntax in
  if
    not (Chatml_source.Id.equal fixture.F.source_id (Trace.Wire.Location.source location))
  then Effect.return Trace.Source.Historical
  else (
    let%bind result = Document.read document in
    match result with
    | Error _ -> Effect.return Trace.Source.Historical
    | Ok observed ->
      let snapshot = Document.Snapshot.value observed in
      let digest =
        Editor_document.Snapshot.contents snapshot
        |> Editor_document.Contents.text
        |> Chatml_source.Digest.of_contents ~checkpoint:Fn.id
      in
      if
        not
          (still_selected ()
           && Chatml_source.Digest.equal digest (Trace.Wire.Location.digest location)
           && Option.is_none (Editor_document.Snapshot.composition snapshot))
      then Effect.return Trace.Source.Historical
      else (
        let anchor = Trace.Wire.Location.start_byte location in
        let head = Trace.Wire.Location.end_byte location in
        let selection = Text_input.Selection.create ~anchor ~head |> ok in
        let%bind result =
          Document.navigate document ~if_current:observed Reveal ~selection
        in
        match result with
        | Error _ -> Effect.return Trace.Source.Historical
        | Ok current when still_selected () ->
          let%bind _ = Document.View.command mounted ~if_attached:current Focus in
          Effect.of_thunk (fun () ->
            printf "TRACE_EXACT_REVEAL %d %d\n%!" anchor head;
            Trace.Source.Revealed)
        | Ok _ -> Effect.return Trace.Source.Historical))
;;

let empty_route _ =
  { Workbench.title = "Agent Studio"
  ; body = View.text "Open Agent Studio"
  ; inspector = None
  ; developer_dock = None
  }
;;

let mount ~app ~resources ~width ~height ~fixture ~document ~window graph =
  let selected, select = Bonsai.state Dock.Panel.Testing graph in
  let expanded, set_expanded = Bonsai.state true graph in
  let config =
    Text_input.Config.create ~mode:Source_code ~label:"Studio source draft" () |> ok
  in
  let mounted =
    Document.View.create
      window
      ~document:(Bonsai.return document)
      ~config:(Bonsai.return config)
      graph
  in
  let mounted_value =
    let open Bonsai.Let_syntax in
    let%arr mounted = mounted in
    ok mounted
  in
  let mounted_handle = ref None in
  Bonsai.Edge.on_change
    mounted_value
    ~equal:phys_equal
    ~callback:
      (Bonsai.return (fun mounted ->
         Effect.of_thunk (fun () -> mounted_handle := Some mounted)))
    graph;
  let reveal _receipt location ~still_selected =
    match !mounted_handle with
    | None -> Effect.return Trace.Source.Historical
    | Some mounted -> reveal_document fixture document mounted location ~still_selected
  in
  let panel = Panel.create window ~service:fixture.trace ~reveal graph in
  let overlay =
    let open Bonsai.Let_syntax in
    let%arr panel = panel in
    fun ~layout ~resources ->
      Panel.overlay panel ~width:(Workbench.Layout.width layout) ~resources
  in
  let slots =
    let open Bonsai.Let_syntax in
    let%arr mounted = mounted_value
    and panel = panel
    and selected = selected
    and select = select
    and expanded = expanded
    and set_expanded = set_expanded in
    fun ~layout ~resources ->
      let workspace_width = Workbench.Layout.content_width layout in
      let source =
        Document.View.view
          mounted
          ~style:
            (style
               (Theme.mono_style ~size:13. ~weight:500 ~tone:Primary
                @ [ Grow 1.; Min_height (px 0.) ]))
      in
      let shell =
        View.column
          ~style:(style [ Grow 1.; Min_height (px 0.) ])
          [ View.row
              ~style:
                (style
                   [ Padding (px 12.)
                   ; Border_bottom_width 1.
                   ; Border_color Theme.line
                   ; Align_items Center
                   ; Justify_content Space_between
                   ])
              [ Theme.mono ~size:12. "src/main.chatml"
              ; Theme.button
                  ~kind:Quiet
                  ~label:"Release fixture source"
                  ~on_press:(fun () ->
                    Effect.of_thunk (fun () ->
                      Scope.start
                        (App.Window.scope window)
                        ~f:(fun () -> Capture.close fixture.capture |> Testing_fixture.ok)
                        ~on_result:(fun result ->
                          Effect.of_thunk (fun () ->
                            ok result;
                            printf "TRACE_FIXTURE_SOURCE_RELEASED\n%!"))
                      |> ok
                      |> ignore))
                  ()
              ]
          ; source
          ]
      in
      let body =
        match selected with
        | Testing ->
          let model =
            Studio_testing.Testing_service.snapshot fixture.testing |> Testing.create
          in
          Testing_view.render
            model
            ~resources
            ~compact:(Workbench.Layout.compact layout)
            ~host_name:(fun _ -> Some "This Mac")
            ~receipt_action:(fun _ -> Trace)
            ~on_action:(function
              | Open_receipt link ->
                Effect.Many
                  [ select Traces; Panel.show panel (Receipt.command_locator link) ]
              | _ -> Effect.Ignore)
        | Traces ->
          Panel.render panel ~width:workspace_width ~resources ~on_testing:(fun () ->
            select Testing)
        | Problems | Repl -> View.column []
      in
      let dock =
        Dock.render
          ~selected
          ~expanded
          ~width:workspace_width
          ~window_height:(Workbench.Layout.height layout)
          ~available:(function
            | Testing | Traces -> true
            | Problems | Repl -> false)
          ~content:body
          ~resources
          ~on_select:select
          ~on_toggle:(fun () -> set_expanded (not expanded))
      in
      { Workbench.library = empty_route
      ; conversation = None
      ; studio =
          Some
            (fun ~origin:_ _context ->
              { Workbench.title = "Studio"
              ; body = shell
              ; inspector = None
              ; developer_dock = Some dock
              })
      ; runtime_hosts = None
      ; sidebar = None
      ; status = "This Mac · Local runtime"
      }
  in
  Workbench.component
    ~initial_route:(Studio { origin = None })
    ~overlay
    ~app
    ~resources
    ~window
    ~initial_width:width
    ~initial_height:height
    ~slots
    graph
;;

let native ~root ~width ~height ~resources =
  ignore (Theme.configure_mono ~resource_directory:resources : Theme.mono_face);
  App.run (fun env app ->
    let clock = Eio.Stdenv.clock env in
    let resources = UI.Resources.load Eio.Path.(Eio.Stdenv.fs env / resources) in
    let window_promise, publish = Eio.Promise.create () in
    let fixture_promise, ready = Eio.Promise.create () in
    let scope = App.scope app in
    let start f on_result =
      ignore (Scope.start scope ~f ~on_result |> ok : Scope.Task.t)
    in
    start
      (fun () ->
         F.with_services ~env ~root (fun ~clock:_ _host fixture ->
           Eio.Promise.resolve ready fixture;
           let window = Eio.Promise.await window_promise in
           while not (App.Window.is_closed window) do
             Eio.Time.sleep clock 0.03
           done))
      (fun result -> Effect.of_thunk (fun () -> ok result));
    start
      (fun () -> Eio.Promise.await fixture_promise)
      (fun result ->
         let fixture = ok result in
         let id = Editor_document.Id.of_string "trace-fixture-main" |> ok in
         let contents = Editor_document.Contents.of_string F.source |> ok in
         let open Effect.Let_syntax in
         let%bind document = Document.open_document app ~id ~contents ~backing:Unbacked in
         let document =
           Result.ok_or_failwith
             (Result.map_error document ~f:(fun error ->
                Sexp.to_string ([%sexp_of: Document.Error.t] error)))
         in
         Effect.of_thunk (fun () ->
           let window =
             App.open_window
               app
               ~chrome:Custom
               ~title:"OChat Studio Traces"
               ~width
               ~height
               (fun window graph ->
                  mount ~app ~resources ~width ~height ~fixture ~document ~window graph)
             |> ok
           in
           Eio.Promise.resolve publish window)));
  printf "OCH-810 native closed\n%!"
;;

let () =
  match Array.to_list (Sys.get_argv ()) with
  | [ _; "--verify"; root ] -> F.verify ~root
  | [ _; "--native"; root; width; height; resources ] ->
    native
      ~root
      ~width:(Float.of_string width)
      ~height:(Float.of_string height)
      ~resources
  | _ ->
    failwith "trace_acceptance.exe --verify ROOT | --native ROOT WIDTH HEIGHT RESOURCES"
;;
