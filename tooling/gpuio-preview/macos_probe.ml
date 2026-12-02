open! Core
module App = Gpuio_eio.App
module Asset = Gpuio_eio.Asset
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Bonsai = Bonsai.Cont

let storage_ok = function
  | Ok result -> result
  | Error error -> raise_s (Private_storage.Error.sexp_of_t error)
;;

let load_fixture env =
  let released = ref false in
  let outcome =
    Eio.Switch.run_reported (fun sw ->
      Eio.Switch.on_release sw (fun () -> released := true);
      let open Private_storage in
      let name name = Name.create name |> storage_ok in
      let directory =
        Directory.open_or_create
          ~sw
          ~anchor:(Eio.Stdenv.cwd env)
          ~components:[ name "probe" ]
        |> storage_ok
      in
      let fixture = name "image.pnm" in
      let bytes = Bytes.of_string "P6\n1 1\n255\n\020\100\240" in
      Directory.create_immutable directory fixture bytes |> storage_ok;
      Directory.read_bounded directory fixture ~max_bytes:64
      |> storage_ok
      |> Bytes.to_string)
  in
  let report = Eio.Switch.Outcome.release outcome in
  (match Eio.Switch.Release_report.status report with
   | Complete -> ()
   | Incomplete | Not_entered -> failwith "Eio release report did not complete");
  assert !released;
  assert (List.is_empty (Eio.Switch.Release_report.failures report));
  match Eio.Switch.Outcome.result outcome with
  | Ok bytes -> bytes
  | Error (error, backtrace) -> Stdlib.Printexc.raise_with_backtrace error backtrace
;;

let () =
  let finished = ref false in
  App.run ~exit_on_last_window:false (fun env app ->
    let component window graph =
      let on_activate =
        Bonsai.return
          (Effect.of_thunk (fun () ->
             let scope = App.Window.scope window in
             let scope_cancelled = ref false in
             let (_ : unit -> unit) =
               Scope.on_cancel scope (fun () -> scope_cancelled := true)
               |> Or_error.ok_exn
             in
             let (_ : Scope.Task.t) =
               Scope.start
                 scope
                 ~f:(fun () -> load_fixture env)
                 ~on_result:(fun result ->
                   let bytes = Or_error.ok_exn result in
                   let source =
                     Asset.Source.of_bytes ~format:Pnm bytes |> Or_error.ok_exn
                   in
                   let open Effect.Let_syntax in
                   let%bind registration = Asset.register app ~scope source in
                   Effect.of_thunk (fun () ->
                     let registration =
                       match registration with
                       | Ok registration -> registration
                       | Error error -> raise_s (Asset.Error.sexp_of_t error)
                     in
                     assert (App.Window.is_open window);
                     assert (not (Asset.is_released registration));
                     App.Window.close window;
                     assert !scope_cancelled;
                     assert (not (Scope.is_active scope));
                     assert (Asset.is_released registration);
                     assert (Scope.is_active (App.scope app));
                     finished := true;
                     App.shutdown app))
               |> Or_error.ok_exn
             in
             ()))
      in
      Bonsai.Edge.lifecycle ~on_activate graph;
      Bonsai.return (Gpuio_bonsai.View.text "GPUIO compatibility probe")
    in
    let (_ : App.Window.t) =
      App.open_window
        app
        ~title:"GPUIO compatibility probe"
        ~width:360.
        ~height:160.
        component
      |> Or_error.ok_exn
    in
    ());
  assert !finished;
  Eio.traceln
    "OCHAT_GPUIO_PASS storage=true release_report=true publication=true \
     scope_retirement=true shutdown=true"
;;
