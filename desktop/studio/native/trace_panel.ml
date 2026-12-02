open! Core
module Service = Studio_trace.Trace_service
module Receipt = Studio_trace.Trace_receipt
module Source = Studio_trace.Trace_source
module Effect = Bonsai.Effect
module Bonsai = Bonsai.Cont
module Scope = Gpuio_eio.Scope

type action = unit Effect.t

type owner =
  { service : Service.t
  ; scope : Scope.t
  ; state : Service.Snapshot.t Bonsai.Expert.Var.t
  ; reveal :
      Receipt.t
      -> Service.Wire.Location.t
      -> still_selected:(unit -> bool)
      -> Service.Source.reveal Effect.t
  ; mutable watch : Scope.Task.t option
  ; mutable command : Scope.Task.t option
  }

type t =
  { owner : owner
  ; snapshot : Service.Snapshot.t
  }

let refresh owner = Bonsai.Expert.Var.set owner.state (Service.snapshot owner.service)
let start owner ~f ~on_result = Scope.start owner.scope ~f ~on_result |> Result.ok

let create window ~service ~reveal graph =
  let owner =
    { service
    ; scope = Gpuio_eio.App.Window.scope window
    ; state = Bonsai.Expert.Var.create (Service.snapshot service)
    ; reveal
    ; watch = None
    ; command = None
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
         Service.dismiss_source service))
  in
  Bonsai.Edge.lifecycle ~on_activate ~on_deactivate graph;
  let open Bonsai.Let_syntax in
  let%arr snapshot = Bonsai.Expert.Var.value owner.state in
  { owner; snapshot }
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
    Some
      (Trace_view.excerpt evidence ~receipt ~width ~resources ~dismiss:(fun () ->
         Effect.of_thunk (fun () ->
           Service.dismiss_source t.owner.service;
           refresh t.owner)))
  | _ -> None
;;
