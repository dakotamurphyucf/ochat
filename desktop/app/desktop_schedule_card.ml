open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Effect = Bonsai.Effect
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn
let gap n = style [ Gap (px n); Min_width (px 0.) ]
let muted text = Theme.text ~size:12. ~tone:Muted text
let heading text = Theme.text ~size:13. ~weight:650 text

let row_style =
  style [ Align_items Center; Gap (px 6.); Wrap Wrap; Justify_content Space_between ]
;;

let card children =
  View.column
    ~style:
      (style
         [ Gap (px 7.)
         ; Padding (px 10.)
         ; Min_width (px 0.)
         ; Radius 7.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (Background.solid Theme.canvas)
         ])
    children
;;

let fact caption value =
  View.row ~style:row_style [ muted caption; Theme.text ~size:12. ~tone:Secondary value ]
;;

let badge tone caption =
  View.column
    ~style:
      (style
         [ Padding_left (px 5.)
         ; Padding_right (px 5.)
         ; Padding_top (px 2.)
         ; Padding_bottom (px 2.)
         ; Radius 4.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (Background.solid Theme.raised)
         ])
    [ Theme.text ~size:11. ~tone caption ]
;;

let btn ~compact ?(kind = Theme.Default) ?(enabled = true) label run =
  Theme.button ~kind ~compact ~enabled ~label ~on_press:(fun () -> Effect.of_thunk run) ()
;;
