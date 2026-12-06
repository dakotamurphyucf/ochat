open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme

let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let key = Key.of_string_exn
let rgb = Color.rgb_exn
let solid value = Background.solid (rgb value)

let panel children =
  View.column
    ~style:
      (style
         [ Grow 1.
         ; Padding (px 13.)
         ; Gap (px 10.)
         ; Radius 11.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (solid 0x201f2b)
         ])
    children
;;

let icon resources token size color =
  Resources.icon resources token ~size ~color:(rgb color) ()
;;

let copy ?(tone = Theme.Secondary) message =
  View.text
    ~style:
      (style
         (Theme.text_style ~size:12. ~weight:500 ~tone
          @ [ Width (pct 100.); Min_width (px 0.); White_space Normal ]))
    message
;;

let heading resources token tone title =
  View.row
    ~style:(style [ Align_items Center; Gap (px 7.) ])
    [ icon resources token 16. tone; Theme.text ~size:14. ~weight:650 title ]
;;

let button ~appearance resources ~compact ~enabled ~token ~label ~on_press =
  View.button_with_content
    ~key:(key label)
    ~accessible_name:label
    ~disabled:(not enabled)
    ~style:(Library_appearance.button_style appearance ~kind:Default ~compact)
    ~on_click:on_press
    (View.row
       ~style:(style [ Align_items Center; Gap (px 6.) ])
       [ icon resources token 14. 0xc5c8d7; Theme.text ~size:12. label ])
  |> Or_error.ok_exn
;;

let focus_on_mount child =
  View.focus_scope
    ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:false ())
    [ child ]
;;
