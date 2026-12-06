open! Core
open Ochat_desktop_ui
module Scope = Gpuio_eio.Scope
module Var = Bonsai.Cont.Expert.Var

external initial_flags : unit -> int = "ochat_library_display_preferences_initial"
external start : Caml_unix.file_descr -> int = "ochat_library_display_preferences_start"
external read : int -> int = "ochat_library_display_preferences_read"
external stop : int -> unit = "ochat_library_display_preferences_stop"

let appearance flags =
  { Library_appearance.increase_contrast = flags land 1 <> 0
  ; reduce_transparency = flags land 2 <> 0
  }
;;

let initial () = appearance (initial_flags ())

let observe env scope ~initial =
  let values = Var.create initial in
  let rec publish value =
    if
      Scope.is_active scope
      && not (Scope.Expert.try_enqueue scope (fun () -> Var.set values value))
    then (
      Eio.Time.sleep env#clock 0.01;
      publish value)
  in
  let observe () =
    Eio.Switch.run (fun sw ->
      let input, output = Eio_unix.pipe sw in
      let token =
        Eio_unix.Fd.use_exn
          "Library display preferences"
          (Eio_unix.Resource.fd output)
          start
      in
      if token = 0 then failwith "could not start the AppKit observer";
      if token > 0
      then
        Exn.protect
          ~finally:(fun () -> stop token)
          ~f:(fun () ->
            Eio.Flow.close output;
            let buffer = Cstruct.create 64 in
            let rec loop previous =
              let (_ : int) = Eio.Flow.single_read input buffer in
              let flags = read token in
              if flags = -2 then failwith "could not register the AppKit observer";
              let next = if flags < 0 then previous else appearance flags in
              if not (Library_appearance.equal next previous) then publish next;
              loop next
            in
            loop initial))
  in
  let report_unavailable () =
    Eio.traceln "Library display preferences live updates are unavailable."
  in
  (match
     Scope.start scope ~f:observe ~on_result:(function
       | Ok () -> Bonsai.Effect.Ignore
       | Error _ -> Bonsai.Effect.of_thunk report_unavailable)
   with
   | Ok _ -> ()
   | Error _ -> report_unavailable ());
  Var.value values
;;
