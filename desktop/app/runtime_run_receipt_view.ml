open! Core
open Gpuio
open Ochat_desktop_ui
module Model = Desktop_host_run_recovery
module Theme = Desktop_theme
module P = Agent_protocol

let execution = function
  | None -> "Current run state unavailable."
  | Some P.Run.Lifecycle.Admitted -> "Run admitted."
  | Some Active -> "Run active."
  | Some (Waiting _) -> "Run waiting."
  | Some (Terminal state) ->
    (match state with
     | Completed _ -> "Run completed."
     | Failed _ -> "Run failed."
     | Cancelled -> "Run cancelled."
     | Limited -> "Run reached its limit."
     | Interrupted -> "Run interrupted.")
;;

let render ~compact (row : Model.row) =
  let title, detail, tone =
    match row.status with
    | Unknown ->
      "Result unknown", "Check the original request with this host.", Theme.Attention
    | Checking -> "Checking receipt", "Reading the original request.", Secondary
    | Observed Pending ->
      "Pending on host", "The host is still processing this request.", Attention
    | Observed Missing ->
      ( "Receipt missing"
      , "The host has no receipt for this request. Its outcome remains unknown."
      , Attention )
    | Observed Unavailable ->
      "Unavailable", "The original request outcome is still unknown.", Attention
    | Observed (Failed error) ->
      "Failed on host", P.Error.code_to_string error.code, Danger
    | Observed (Committed (receipt, lifecycle)) ->
      ( "Committed on host"
      , P.Id.Run.to_string receipt.run_id ^ " · " ^ execution lifecycle
      , Success )
  in
  let key = P.Idempotency_key.to_string row.key in
  let px = Length.px_exn in
  View.column
    ~key:(Key.of_string_exn ("managed-run-receipt:" ^ key))
    ~style:
      (Style.create_exn
         [ Padding (px 9.)
         ; Gap (px 7.)
         ; Radius 8.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Min_width (px 0.)
         ; Background (Background.solid Theme.raised)
         ])
    ([ View.row
         ~style:(Style.create_exn [ Gap (px 7.); Wrap Wrap; Align_items Center ])
         [ Theme.text ~size:12. ~weight:600 "Start managed run"
         ; Theme.text ~size:11. ~weight:600 ~tone title
         ]
     ; Theme.text ~size:12. ~tone:Secondary detail
     ; Theme.mono ~size:10. ~tone:Muted key
     ]
     @ Option.to_list
         (Option.map row.check ~f:(fun on_press ->
            Theme.button ~compact ~label:"Check receipt" ~on_press ())))
;;
