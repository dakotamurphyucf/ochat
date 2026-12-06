open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn

let view ~appearance ~resources ~compact ~enabled ~permitted ~exported ~on_export =
  let icon name size tone =
    Resources.icon resources name ~size ~color:(Theme.color tone) ()
  in
  let text =
    if exported
    then "Transcript exported."
    else if permitted
    then "Saved conversation messages."
    else "Your account cannot export this transcript."
  in
  let copy =
    View.column
      ~style:(style [ Grow 1.; Min_width (px 85.); Gap (px 4.) ])
      [ View.row
          ~style:(style [ Gap (px 7.); Align_items Center ])
          [ icon File_text 16. Accent; Theme.text ~size:14. ~weight:650 "Transcript" ]
      ; Theme.text ~size:12. ~tone:Secondary text
      ]
  in
  let export =
    View.button_with_content
      ~accessible_name:"Export text"
      ~disabled:(not enabled)
      ~style:(Library_appearance.button_style appearance ~kind:Default ~compact)
      ~on_click:on_export
      (View.row
         ~style:(style [ Gap (px 6.); Align_items Center ])
         [ icon Download 15. Secondary; Theme.text ~size:12. "Export text" ])
    |> Or_error.ok_exn
  in
  Library_style.panel
    [ View.row
        ~style:(style [ Gap (px 10.); Wrap Wrap; Align_items Center ])
        [ copy; export ]
    ]
;;
