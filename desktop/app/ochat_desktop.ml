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
  let local_catalog_path = ref None in
  let developer_policy_path = ref None in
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
    ; ( "--local-catalog"
      , Stdlib.Arg.String (fun path -> local_catalog_path := Some path)
      , "Use an explicitly trusted absolute catalog file when connecting This Mac" )
    ; ( "--developer-policy"
      , Stdlib.Arg.String (fun path -> developer_policy_path := Some path)
      , "Use an explicitly trusted absolute Developer policy file for This Mac" )
    ; ( "--resources"
      , Stdlib.Arg.Set_string resources
      , "Use a development resource directory" )
    ]
    (fun value -> raise (Stdlib.Arg.Bad ("Unexpected argument " ^ value)))
    usage;
  Mirage_crypto_rng_unix.use_default ();
  let font = Desktop_theme.configure_mono ~resource_directory:!resources in
  let identity =
    Gpuio.Desktop.Identity.create ~identifier:"com.ochatlabs.ochat" ~name:"OChat" ()
    |> Or_error.ok_exn
  in
  let initial_display_preferences = Library_display_preferences.initial () in
  App.run ~exit_on_last_window:false ~motion:System ~desktop:identity (fun env app ->
    (match font with
     | IBM_plex_mono ->
       Eio.traceln "OChat Desktop fonts: IBM Plex Mono Regular and Medium"
     | System_mono -> Eio.traceln "OChat Desktop fonts: system monospace");
    let resource_dir = Eio.Path.(Eio.Stdenv.fs env / !resources) in
    let resources = Resources.load resource_dir in
    let local_startup =
      Local_host.
        { catalog_path = !local_catalog_path
        ; developer_policy_path = !developer_policy_path
        }
    in
    let state = Desktop_state.create ~env ~app ~local_startup in
    let current_window = ref None in
    let library_appearance =
      Library_display_preferences.observe
        env
        (App.scope app)
        ~initial:initial_display_preferences
    in
    let open_window () =
      App.open_window
        app
        ~focus:true
        ~chrome:Custom
        ~retained_tree_profile:Editor_workspace
        ~title:"OChat Desktop"
        ~width:!width
        ~height:!height
        (fun window ->
           Desktop_view.component
             state
             ~env
             ~app
             ~resources
             ~window
             ~library_appearance
             ~width:!width
             ~height:!height)
      |> Or_error.map ~f:(fun window ->
        current_window := Some window;
        Desktop_state.bind_window state window;
        App.Window.set_close_handler window (Desktop_state.close_window state))
    in
    let reveal () =
      match !current_window with
      | Some window when not (App.Window.is_closed window) ->
        Effect.map (App.Window.command window Activate) ~f:Result.is_ok
      | None | Some _ -> Effect.of_thunk (fun () -> Result.is_ok (open_window ()))
    in
    App.on_reopen app (fun () -> Effect.map (reveal ()) ~f:ignore);
    App.set_quit_handler app (fun () -> Desktop_state.request_quit state ~reveal);
    open_window () |> Or_error.ok_exn)
;;
