open! Core
module App = Gpuio_eio.App
module Effect = Bonsai.Effect
open Ochat_desktop_ui

let dimension value =
  match Float.of_string value with
  | number when Float.is_finite number && Float.(number >= 1. && number <= 16_384.) ->
    number
  | _ | (exception Failure _) ->
    raise (Stdlib.Arg.Bad ("Invalid logical dimension " ^ value))
;;

let () =
  let executable_dir = Filename.dirname Stdlib.Sys.executable_name in
  let resources = ref (Filename.concat (Filename.dirname executable_dir) "Resources") in
  let width = ref 1360.
  and height = ref 900. in
  let usage = "OChat Desktop [--content-width POINTS --content-height POINTS]" in
  Stdlib.Arg.parse
    [ ( "--content-width"
      , Stdlib.Arg.String (fun raw -> width := dimension raw)
      , "Set the initial content width" )
    ; ( "--content-height"
      , Stdlib.Arg.String (fun raw -> height := dimension raw)
      , "Set the initial content height" )
    ; ( "--resources"
      , Stdlib.Arg.Set_string resources
      , "Use a development resource directory" )
    ]
    (fun value -> raise (Stdlib.Arg.Bad ("Unexpected argument " ^ value)))
    usage;
  let font = Desktop_theme.configure_mono ~resource_directory:!resources in
  let identity =
    Gpuio.Desktop.Identity.create ~identifier:"com.ochatlabs.ochat" ~name:"OChat" ()
    |> Or_error.ok_exn
  in
  App.run ~exit_on_last_window:false ~motion:System ~desktop:identity (fun env app ->
    (match font with
     | IBM_plex_mono ->
       Eio.traceln "OChat Desktop fonts: IBM Plex Mono Regular and Medium"
     | System_mono -> Eio.traceln "OChat Desktop fonts: system monospace");
    let resource_dir = Eio.Path.(Eio.Stdenv.fs env / !resources) in
    let resources = Resources.load resource_dir in
    let slots =
      Bonsai.Cont.return (fun ~layout:_ ~resources ->
        { Workbench.library =
            (fun context -> Session_library.unavailable ~resources ~layout:context.layout)
        ; conversation = None
        ; studio = None
        ; runtime_hosts = None
        ; sidebar = None
        ; status = "No runtime connected"
        })
    in
    let current_window = ref None in
    let open_window () =
      let window =
        App.open_window
          app
          ~chrome:Custom
          ~title:"OChat Desktop"
          ~width:!width
          ~height:!height
          (fun window ->
             Workbench.component
               ~app
               ~resources
               ~window
               ~initial_width:!width
               ~initial_height:!height
               ~slots)
        |> Or_error.ok_exn
      in
      current_window := Some window
    in
    App.on_reopen app (fun () ->
      match !current_window with
      | Some window when not (App.Window.is_closed window) ->
        Effect.map (App.Window.command window Activate) ~f:ignore
      | None | Some _ -> Effect.of_thunk open_window);
    open_window ())
;;
