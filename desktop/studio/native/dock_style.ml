open! Core
open Gpuio

let body = Color.rgb_exn 0x161820
let strip = Color.rgb_exn 0x1d202a
let raised = Color.rgb_exn 0x1c202a
let line = Color.rgb_exn 0x343946
let testing = Color.rgb_exn 0xa9c7ff
let problems = Color.rgb_exn 0xffabaf
let traces = Color.rgb_exn 0xc8b8ff
let repl = Color.rgb_exn 0x86dfc9
let px = Length.px_exn
let key = Key.of_string_exn
let style = Style.create_exn
let fill color = Style.Property.Background (Background.solid color)
let opacity color factor = Color.with_opacity color factor |> Or_error.ok_exn

let wrapped_row ?key ?(properties = []) children =
  View.row
    ?key
    ~style:
      (style
         ([ Style.Property.Wrap Wrap
          ; Align_items Center
          ; Row_gap (px 4.)
          ; Column_gap (px 8.)
          ]
          @ properties))
    children
;;
