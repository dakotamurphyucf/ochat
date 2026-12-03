open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn

let view ~title ~host ~request ~text ~expanded ~toggle ~actions =
  let wrapped size tone text =
    View.text
      ~style:
        (style
           (Theme.text_style ~size ~weight:500 ~tone
            @ [ White_space Normal; Min_width (px 0.) ]))
      text
  in
  let buttons =
    List.map actions ~f:(fun (label, on_press) ->
      Theme.button ~compact:true ~kind:Quiet ~label ~on_press ())
  in
  View.column
    ~style:
      (style
         [ Min_width (px 0.)
         ; Gap (px 7.)
         ; Padding (px 10.)
         ; Radius 10.
         ; Background (Background.solid Theme.panel)
         ; Border_width 1.
         ; Border_color Theme.line
         ])
    ([ Theme.text ~size:13. ~weight:650 ~tone:Attention title
     ; wrapped 12. Secondary ("Host · " ^ host)
     ]
     @ Option.to_list
         (Option.map request ~f:(fun key -> wrapped 12. Muted ("Request · " ^ key)))
     @ [ View.disclosure
           ~label:"Original message"
           ~expanded
           ~hidden:Unmount
           ~on_toggle:toggle
           (if expanded then [ wrapped 13. Primary text ] else [])
       ; View.row ~style:(style [ Wrap Wrap; Gap (px 5.) ]) buttons
       ])
;;
