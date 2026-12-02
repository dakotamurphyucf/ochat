open! Core
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Controller = Desktop_session.Controller
module Effect = Bonsai.Effect

type pending_quit =
  { complete : Gpuio.Window.Close_decision.t -> unit
  ; changed : unit -> unit
  }

type t =
  { mutable window : App.Window.t option
  ; mutable observer : Controller.Binding.t option
  ; mutable quit : pending_quit option
  }

let create () = { window = None; observer = None; quit = None }
let current t = t.window
let is_current t window = Option.exists t.window ~f:(phys_equal window)

let retire_observer t =
  Option.iter t.observer ~f:Controller.Binding.close;
  t.observer <- None
;;

let settle_quit t decision =
  Option.iter t.quit ~f:(fun pending ->
    t.quit <- None;
    pending.changed ();
    pending.complete decision)
;;

let bind t window ~on_close =
  retire_observer t;
  t.window <- Some window;
  let (_unregister : unit -> unit) =
    Scope.on_cancel (App.Window.scope window) (fun () ->
      if is_current t window
      then (
        settle_quit t Keep_open;
        t.window <- None;
        retire_observer t;
        on_close ()))
    |> Or_error.ok_exn
  in
  ()
;;

let observe t ~window ~session ~is_current:mounted ~changed ~failed =
  retire_observer t;
  match Controller.bind (Desktop_session.controller session) with
  | Error error -> failed error
  | Ok binding ->
    t.observer <- Some binding;
    let scope = App.Window.scope window in
    let queued = ref false in
    let wake () =
      if not !queued
      then (
        queued := true;
        Scope.Expert.enqueue scope (fun () ->
          queued := false;
          if
            is_current t window
            && mounted ()
            && Option.exists t.observer ~f:(phys_equal binding)
            && Option.is_some (Controller.Binding.read binding)
          then changed ()))
    in
    let rec watch current =
      let next =
        Controller.Binding.await_after binding (Controller.State.revision current)
      in
      Option.iter next ~f:(fun current ->
        wake ();
        watch current)
    in
    Scope.start
      scope
      ~f:(fun () -> Option.iter (Controller.Binding.read binding) ~f:watch)
      ~on_result:(fun _ -> Effect.Ignore)
    |> ignore
;;

let confirming_quit t = Option.is_some t.quit
let keep_open t = Effect.of_thunk (fun () -> settle_quit t Keep_open)
let confirm_quit t = Effect.of_thunk (fun () -> settle_quit t Allow)

let request_quit t ~needs_confirmation ~reveal ~changed =
  Effect.Expert.of_fun ~f:(fun ~callback ->
    if needs_confirmation
    then (
      let pending = { complete = callback; changed } in
      t.quit <- Some pending;
      Effect.Expert.handle
        (Effect.map (reveal ()) ~f:(fun revealed ->
           if Option.exists t.quit ~f:(phys_equal pending)
           then if revealed then changed () else settle_quit t Keep_open)))
    else callback Allow)
;;

let close_window t reason =
  Effect.of_thunk (fun () ->
    (match reason with
     | Gpuio.Window.Close_reason.Application_quit -> ()
     | _ -> settle_quit t Keep_open);
    Gpuio.Window.Close_decision.Allow)
;;
