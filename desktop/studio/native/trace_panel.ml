open! Core
open Gpuio
open Studio_testing_native.Dock_style
module Service = Studio_trace.Trace_service
module Receipt = Studio_trace.Trace_receipt
module Source = Studio_trace.Trace_source
module Effect = Bonsai.Effect
module Bonsai = Bonsai.Cont
module Scope = Gpuio_eio.Scope
module Input = Gpuio_eio.Text_input
module Theme = Ochat_desktop_ui.Desktop_theme

type action = unit Effect.t

type owner =
  { service : Service.t
  ; window : Gpuio_eio.App.Window.t
  ; scope : Scope.t
  ; state : Service.Snapshot.t Bonsai.Expert.Var.t
  ; reveal :
      Receipt.t
      -> Service.Wire.Location.t
      -> still_selected:(unit -> bool)
      -> Service.Source.reveal Effect.t
  ; mutable watch : Scope.Task.t option
  ; mutable command : Scope.Task.t option
  ; mutable selected_excerpt : Source.t option
  }

type t =
  { owner : owner
  ; snapshot : Service.Snapshot.t
  ; input : Input.t
  }

let refresh owner = Bonsai.Expert.Var.set owner.state (Service.snapshot owner.service)
let start owner ~f ~on_result = Scope.start owner.scope ~f ~on_result |> Result.ok

let create window ~service ~reveal graph =
  let owner =
    { service
    ; window
    ; scope = Gpuio_eio.App.Window.scope window
    ; state = Bonsai.Expert.Var.create (Service.snapshot service)
    ; reveal
    ; watch = None
    ; command = None
    ; selected_excerpt = None
    }
  in
  let rec watch previous =
    owner.watch
    <- start
         owner
         ~f:(fun () -> Service.await_after service previous)
         ~on_result:(fun result ->
           Effect.of_thunk (fun () ->
             match result with
             | Error _ -> owner.watch <- None
             | Ok () ->
               refresh owner;
               watch (Service.snapshot service)))
  in
  let config =
    Text_input.Config.create
      ~label:"Captured source excerpt"
      ~mode:Multiline
      ~read_only:true
      ~min_rows:2
      ~max_rows:7
      ()
    |> Or_error.ok_exn
  in
  let input = Input.create window ~config:(Bonsai.return config) graph in
  let on_activate =
    Bonsai.return
      (Effect.of_thunk (fun () ->
         refresh owner;
         watch (Service.snapshot service)))
  in
  let on_deactivate =
    Bonsai.return
      (Effect.of_thunk (fun () ->
         Option.iter owner.command ~f:Scope.Task.cancel;
         Option.iter owner.watch ~f:Scope.Task.cancel;
         owner.command <- None;
         owner.watch <- None;
         owner.selected_excerpt <- None;
         Service.dismiss_source service))
  in
  Bonsai.Edge.lifecycle ~on_activate ~on_deactivate graph;
  let open Bonsai.Let_syntax in
  let%arr input = input
  and snapshot = Bonsai.Expert.Var.value owner.state in
  { owner; snapshot; input }
;;

let launch owner ~f ~finish =
  Effect.of_thunk (fun () ->
    Option.iter owner.command ~f:Scope.Task.cancel;
    owner.command
    <- start owner ~f ~on_result:(fun result ->
         let open Effect.Let_syntax in
         let%bind () =
           Effect.of_thunk (fun () ->
             owner.command <- None;
             refresh owner)
         in
         match result with
         | Ok value -> finish value
         | Error _ -> Effect.Ignore))
;;

let run t f =
  launch t.owner ~f:(fun () -> f t.owner.service) ~finish:(fun () -> Effect.Ignore)
;;

let show t locator = run t (fun service -> Service.select service locator)

let open_source t sequence =
  let owner = t.owner in
  launch
    owner
    ~f:(fun () -> Service.open_source owner.service ~sequence)
    ~finish:(function
      | None -> Effect.Ignore
      | Some (receipt, excerpt) ->
        let still_selected () = Service.can_reveal owner.service excerpt in
        if not (still_selected ())
        then Effect.Ignore
        else
          let open Effect.Let_syntax in
          let%bind revealed =
            owner.reveal receipt (Source.location excerpt) ~still_selected
          in
          Effect.of_thunk (fun () ->
            Service.finish_source owner.service excerpt revealed;
            refresh owner))
;;

let render t ~width ~resources ~on_testing =
  Trace_view.render
    t.snapshot
    ~width
    ~resources
    ~on_select:(show t)
    ~on_previous:(fun () -> run t Service.previous)
    ~on_next:(fun () -> run t Service.next)
    ~on_resume:(fun () -> run t Service.resume)
    ~on_site:(open_source t)
    ~on_testing
;;

let overlay t ~width ~resources =
  match Service.Snapshot.source t.snapshot, Service.Snapshot.selected t.snapshot with
  | Historical_excerpt evidence, Some receipt ->
    let select (event : Text_input.Event.t) =
      match event with
      | Changed observed
        when String.equal (Text_input.Snapshot.text observed) (Source.excerpt evidence)
             && not (Option.exists t.owner.selected_excerpt ~f:(phys_equal evidence)) ->
        t.owner.selected_excerpt <- Some evidence;
        let selection =
          Text_input.Selection.create
            ~anchor:(Source.start_in_excerpt evidence)
            ~head:(Source.end_in_excerpt evidence)
          |> Or_error.ok_exn
        in
        let execute = Gpuio_eio.App.Window.Expert.editor_command t.owner.window in
        let open Effect.Let_syntax in
        let%map result = execute observed (Select selection) in
        if
          Result.is_error result
          && Option.exists t.owner.selected_excerpt ~f:(phys_equal evidence)
        then t.owner.selected_excerpt <- None
      | _ -> Effect.Ignore
    in
    let content =
      Input.view
        t.input
        ~initial_text:(Source.excerpt evidence)
        ~style:
          (style
             (Theme.mono_style ~size:11. ~weight:500 ~tone:Primary
              @ [ fill body
                ; Border_width 1.
                ; Border_color line
                ; Radius 5.
                ; Padding (px 10.)
                ; Selection_color (opacity traces 0.23)
                ]))
        ~on_event:select
    in
    Some
      (Trace_view.excerpt evidence ~receipt ~width ~content ~resources ~dismiss:(fun () ->
         Effect.of_thunk (fun () ->
           t.owner.selected_excerpt <- None;
           Service.dismiss_source t.owner.service;
           refresh t.owner)))
  | _ -> None
;;
