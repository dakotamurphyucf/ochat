open! Core
open Gpuio
module Theme = Ochat_desktop_ui.Desktop_theme

let rows projection ~stop ~start ~cancel =
  let controls =
    List.filter_map
      [ "Stop session", stop
      ; "Start stopped session", start
      ; "Cancel current operation", cancel
      ]
      ~f:(fun (label, action) ->
        Option.map action ~f:(fun on_press ->
          Theme.button ~compact:true ~label ~on_press ()))
  in
  let status =
    Option.bind
      (Agent_client.Projection.terminal_operation projection)
      ~f:Operation_outcome.of_operation
    |> Option.map ~f:(fun outcome ->
      Theme.text ~size:12. ~tone:outcome.tone (outcome.title ^ ". " ^ outcome.detail))
  in
  let buttons =
    Option.some_if
      (not (List.is_empty controls))
      (View.row ~style:(Style.create_exn [ Wrap Wrap; Gap (Length.px_exn 5.) ]) controls)
  in
  match List.filter_opt [ status; buttons ] with
  | [] -> []
  | entries ->
    [ ( Key.of_string_exn "session-lifecycle-actions"
      , View.column ~style:(Style.create_exn [ Gap (Length.px_exn 6.) ]) entries )
    ]
;;
