open! Core
open Gpuio
module Theme = Desktop_theme

let px = Length.px_exn
let pct = Length.percent_exn
let rgb = Color.rgb_exn
let style = Style.create_exn
let solid color = Style.Property.Background (Background.solid color)

let role view role =
  View.with_accessibility view (Accessibility.create ~role () |> Or_error.ok_exn)
  |> Or_error.ok_exn
;;

let cover_lines () =
  let transparent color = Color.with_opacity color 0. |> Or_error.ok_exn in
  let wash color opacity = Color.with_opacity color opacity |> Or_error.ok_exn in
  let bars =
    List.init 3 ~f:(fun i ->
      let opacity = if Int.equal i 1 then 0.34 else 0.22 in
      let fill =
        Background.linear_gradient
          ~angle:90.
          ~from:(wash (rgb 0xa5b2ef) 0.08, 0.)
          ~to_:(transparent (rgb 0xa5b2ef), 1.)
        |> Or_error.ok_exn
      in
      let trace =
        Background.linear_gradient
          ~angle:90.
          ~from:(wash (rgb 0xaab8f0) 0.36, 0.)
          ~to_:(transparent (rgb 0xaab8f0), 1.)
        |> Or_error.ok_exn
      in
      View.row
        ~style:
          (style
             [ Width (px 196.)
             ; Height (px 14.)
             ; Margin_left (px (Float.of_int i *. 17.))
             ; Radius 4.
             ; Border_color (wash (rgb 0xa6abec) opacity)
             ; Border_width 1.
             ; Background fill
             ; Gap (px 7.)
             ; Padding_left (px 7.)
             ; Align_items Center
             ])
        [ View.row
            ~style:
              (style
                 [ Width (px 5.)
                 ; Height (px 2.)
                 ; Radius 1.
                 ; solid (wash (rgb 0xb8a6fc) 0.58)
                 ])
            []
        ; View.row
            ~style:
              (style [ Width (pct 54.); Height (px 2.); Radius 1.; Background trace ])
            []
        ])
  in
  View.column
    ~style:
      (style
         [ Position Absolute
         ; Top (px 0.)
         ; Bottom (px 0.)
         ; Right (pct 12.)
         ; Justify_content Center
         ; Gap (px 5.)
         ; Inert true
         ])
    bars
;;

let header resources ~layout =
  let width = Workbench.Layout.width layout in
  let compact = Workbench.Layout.compact layout in
  let emblem_size = if compact then 40. else 50. in
  let emblem =
    View.row
      ~style:
        (style
           [ Width (px emblem_size)
           ; Height (px emblem_size)
           ; Shrink 0.
           ; Radius (if compact then 9. else 12.)
           ; Border_width 1.
           ; Border_color (rgb 0x716783)
           ; Background (Theme.gradient ~angle:145. 0x514762 0x35374e)
           ; Align_items Center
           ; Justify_content Center
           ])
      [ Resources.icon
          resources
          Sessions
          ~size:(if compact then 22. else 25.)
          ~color:(rgb 0xd8cbff)
          ()
      ]
  in
  let title =
    View.text
      ~style:
        (style
           (Theme.text_style
              ~size:(Float.min 37. (Float.max 28. (0.0285 *. width)))
              ~weight:680
              ~tone:Primary
            @ [ Line_height (pct 112.) ]))
      "Session overview"
    |> fun title -> role title (Heading 1)
  in
  let text =
    View.column
      ~style:(style [ Min_width (px 0.); Gap (px 3.); Grow 1. ])
      [ title
      ; View.text
          ~style:(style [ Font_size 13.; Foreground (rgb 0xc8cce3) ])
          "OChat workspace"
      ]
  in
  View.row
    ~style:
      (style
         [ Position Relative
         ; Min_height (px (if compact then 96. else 88.))
         ; Radius 13.
         ; Padding_top (px 12.)
         ; Padding_bottom (px 12.)
         ; Padding_left (px (if compact then 14. else 19.))
         ; Padding_right (px 19.)
         ; Gap (px (if compact then 11. else 16.))
         ; Border_width 1.
         ; Border_color (rgb 0x46516a)
         ; Background (Theme.gradient ~angle:108. 0x2c2c44 0x202532)
         ; Align_items Center
         ; Overflow Hidden
         ])
    ((if compact then [] else [ cover_lines () ]) @ [ emblem; text ])
;;

let unavailable ~resources ~layout =
  let compact = Workbench.Layout.compact layout in
  let width = Workbench.Layout.width layout in
  let inset =
    if compact
    then 14.
    else if Float.(width <= 800.)
    then 18.
    else Float.min 52. (Float.max 22. (width *. 0.0345))
  in
  let top =
    if compact
    then 20.
    else if Float.(width <= 800.)
    then 22.
    else Float.min 37. (Float.max 25. (width *. 0.0265))
  in
  let empty =
    View.column
      ~style:
        (style
           [ Min_height (px (if compact then 170. else 182.))
           ; Padding (px 24.)
           ; Align_items Center
           ; Justify_content Center
           ; Radius 12.
           ; Border_width 1.
           ; Border_style Dashed
           ; Border_color (rgb 0x454356)
           ; solid (rgb 0x1d1c25)
           ; Gap (px 9.)
           ])
      [ Resources.icon resources Messages ~size:21. ~color:(Theme.color Accent) ()
      ; role (Theme.text ~size:20. ~weight:680 "Connect a runtime") (Heading 2)
      ; View.text
          ~style:
            (style
               (Theme.text_style ~size:14. ~weight:500 ~tone:Secondary
                @ [ Text_align Center ]))
          "Your sessions will appear here after connecting."
      ]
  in
  let library =
    View.column
      ~style:(style [ Gap (px 8.); Margin_top (px 7.) ])
      [ role (Theme.text ~size:19. ~weight:700 "Session library") (Heading 2)
      ; View.row
          ~style:
            (style
               [ Min_height (px 55.)
               ; Padding (px 10.)
               ; Align_items Center
               ; Justify_content Center
               ; Border_top_width 1.
               ; Border_color Theme.line
               ])
          [ Theme.text ~size:13. ~tone:Secondary "No catalog available." ]
      ]
  in
  let body =
    View.column
      ~key:(Key.of_string_exn "session-library")
      ~style:
        (style
           [ Grow 1.
           ; Min_height (px 0.)
           ; Padding_top (px top)
           ; Padding_bottom (px 24.)
           ; Padding_left (px inset)
           ; Padding_right (px inset)
           ; Overflow_y Scroll
           ; Align_items Center
           ; Background (Theme.gradient ~angle:155. 0x1c1b29 0x161721)
           ])
      [ View.column
          ~style:(style [ Width (pct 100.); Max_width (px 1200.); Gap (px 14.) ])
          [ header resources ~layout; empty; library ]
      ]
  in
  { Workbench.title = "Sessions"; body; inspector = None; developer_dock = None }
;;
