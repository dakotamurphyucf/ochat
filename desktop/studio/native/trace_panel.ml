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
  ; mutable receipt_update : Scope.Task.t option
  ; mutable command_token : unit ref
  }

type t =
  { owner : owner
  ; snapshot : Service.Snapshot.t
  }

let refresh owner = Bonsai.Expert.Var.set owner.state (Service.snapshot owner.service)
let start owner ~f ~on_result = Scope.start owner.scope ~f ~on_result |> Result.ok

let deactivate_owner owner =
  owner.command_token <- ref ();
  Option.iter owner.command ~f:Scope.Task.cancel;
  Option.iter owner.receipt_update ~f:Scope.Task.cancel;
  owner.command <- None;
  owner.receipt_update <- None;
  Service.deactivate owner.service
;;

let create window ~service ~reveal graph =
  let owner =
    { service
    ; scope = Gpuio_eio.App.Window.scope window
    ; state = Bonsai.Expert.Var.create (Service.snapshot service)
    ; reveal
    ; watch = None
    ; command = None
    ; receipt_update = None
    ; command_token = ref ()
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
         deactivate_owner owner;
         Option.iter owner.watch ~f:Scope.Task.cancel;
         owner.watch <- None))
  in
  Bonsai.Edge.lifecycle ~on_activate ~on_deactivate graph;
  let open Bonsai.Let_syntax in
  let%arr snapshot = Bonsai.Expert.Var.value owner.state in
  { owner; snapshot }
;;

let launch owner ~f ~finish =
  Effect.of_thunk (fun () ->
    Option.iter owner.command ~f:Scope.Task.cancel;
    let token = ref () in
    owner.command_token <- token;
    owner.command
    <- start owner ~f ~on_result:(fun result ->
         let open Effect.Let_syntax in
         let%bind current =
           Effect.of_thunk (fun () ->
             if phys_equal owner.command_token token
             then (
               owner.command <- None;
               refresh owner;
               true)
             else false)
         in
         match result, current with
         | Ok value, true -> finish value
         | _ -> Effect.Ignore))
;;

let run t f =
  launch t.owner ~f:(fun () -> f t.owner.service) ~finish:(fun () -> Effect.Ignore)
;;

let show_receipt t receipt = run t (fun service -> Service.select_receipt service receipt)

let show t locator =
  List.find (Service.Snapshot.receipts t.snapshot) ~f:(fun receipt ->
    Service.Wire.Locator.equal locator (Receipt.locator receipt))
  |> Option.value_map ~default:Effect.Ignore ~f:(show_receipt t)
;;

let set_receipts t ?select receipts =
  match select with
  | Some _ -> run t (fun service -> Service.set_receipts service ?select receipts)
  | None ->
    Effect.of_thunk (fun () ->
      let owner = t.owner in
      Option.iter owner.receipt_update ~f:Scope.Task.cancel;
      if Service.active owner.service
      then
        owner.receipt_update
        <- start
             owner
             ~f:(fun () -> Service.set_receipts owner.service receipts)
             ~on_result:(fun _ -> Effect.of_thunk (fun () -> refresh owner))
      else (
        owner.receipt_update <- None;
        Service.set_receipts owner.service receipts;
        refresh owner))
;;

let activate t receipts =
  run t (fun service ->
    Service.set_receipts service receipts;
    Service.activate service)
;;

let deactivate t =
  Effect.of_thunk (fun () ->
    deactivate_owner t.owner;
    refresh t.owner)
;;

let same_page t service =
  let current = Service.snapshot service in
  match Service.Snapshot.status t.snapshot, Service.Snapshot.status current with
  | Page shown, Page actual -> phys_equal shown actual
  | _ -> false
;;

let open_source t sequence =
  let owner = t.owner in
  launch
    owner
    ~f:(fun () ->
      if same_page t owner.service
      then Service.open_source owner.service ~sequence
      else None)
    ~finish:(function
      | None -> Effect.Ignore
      | Some (receipt, excerpt) ->
        (match Service.navigation_guard owner.service excerpt with
         | None -> Effect.Ignore
         | Some current ->
           let generation = owner.command_token in
           let still_selected () =
             phys_equal generation owner.command_token && current ()
           in
           let open Effect.Let_syntax in
           let%bind revealed =
             owner.reveal receipt (Source.location excerpt) ~still_selected
           in
           Effect.of_thunk (fun () ->
             if still_selected ()
             then Service.finish_source owner.service excerpt revealed;
             refresh owner)))
;;

let render t ~width ~resources ~on_testing =
  let t = { t with snapshot = Service.snapshot t.owner.service } in
  Trace_view.render
    t.snapshot
    ~width
    ~resources
    ~on_select:(show t)
    ~on_previous:(fun () ->
      run t (fun service -> if same_page t service then Service.previous service))
    ~on_next:(fun () ->
      run t (fun service -> if same_page t service then Service.next service))
    ~on_resume:(fun () -> run t Service.resume)
    ~on_site:(open_source t)
    ~on_testing
;;

let overlay t ~width ~resources =
  let snapshot = Service.snapshot t.owner.service in
  match Service.Snapshot.source snapshot, Service.Snapshot.selected snapshot with
  | Historical_excerpt evidence, Some receipt ->
    Some
      (Trace_view.excerpt evidence ~receipt ~width ~resources ~dismiss:(fun () ->
         Effect.of_thunk (fun () ->
           Service.dismiss_source t.owner.service;
           refresh t.owner)))
  | _ -> None
;;
