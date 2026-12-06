open! Core
open Gpuio
open Ochat_desktop_ui

let px = Length.px_exn
let rgb = Color.rgb_exn

let tone = function
  | Library_browser.Project _ | Sessions -> 0xc5b0f5
  | Collection value ->
    let hash =
      String.fold (Agent_protocol.Id.Collection.to_string value) ~init:0 ~f:(fun acc ch ->
        ((31 * acc) + Char.to_int ch) land 3)
    in
    [| 0x9ad8cb; 0xefbb96; 0xc5b0f5; 0xacc5f7 |].(hash)
;;

let blend from toward alpha =
  List.fold [ 16; 8; 0 ] ~init:0 ~f:(fun combined shift ->
    let channel color = (color lsr shift) land 255 in
    let interpolated =
      ((channel from * (100 - alpha)) + (channel toward * alpha)) / 100
    in
    combined lor (interpolated lsl shift))
;;

let emblem resources icon ~size ~glyph_size ~tone =
  View.row
    ~style:
      (Style.create_exn
         [ Width (px size)
         ; Height (px size)
         ; Shrink 0.
         ; Border_width 1.
         ; Border_color (rgb (blend 0x363849 tone 38))
         ; Background
             (Desktop_theme.gradient
                ~angle:145.
                (blend 0x1d1f2b tone 20)
                (blend 0x1d1f2b tone 6))
         ; Radius (size /. 4.)
         ; Justify_content Center
         ; Align_items Center
         ])
    [ Resources.icon resources icon ~size:glyph_size ~color:(rgb tone) () ]
;;

let selection_style ~appearance ~selected ~tone =
  let background alpha =
    Style.Property.Background (Background.solid (rgb (blend 0x21232e tone alpha)))
  in
  Style.create_exn
    [ Min_height (px 34.)
    ; Padding (px 6.)
    ; Radius 7.
    ; Border_width 1.
    ; Border_color
        (if selected
         then
           Library_appearance.contrast
             appearance
             ~normal:(rgb (blend 0x3a3b4b tone 34))
             (rgb tone)
         else Library_appearance.line appearance ~normal:(rgb 0x21232e))
    ; background (if selected then 12 else 0)
    ]
  |> fun base ->
  Style.with_state_exn base Hovered [ background 17 ]
  |> fun base ->
  Style.with_state_exn base Focused [ Border_color (Library_appearance.focus appearance) ]
;;

let heading size title =
  View.with_accessibility
    (Desktop_theme.text ~size ~weight:675 title)
    (Accessibility.create ~role:(Heading 2) () |> Or_error.ok_exn)
  |> Or_error.ok_exn
;;

let paragraph message = Desktop_theme.text ~size:13. ~tone:Secondary message

let button
      ?(appearance = Library_appearance.default)
      ?(disabled = false)
      ?(kind = Desktop_theme.Default)
      ~label
      on_press
  =
  Library_appearance.button appearance ~kind ~enabled:(not disabled) ~label ~on_press ()
;;

let panel children =
  View.column
    ~style:
      (Style.create_exn
         [ Padding (px 14.)
         ; Gap (px 9.)
         ; Radius 10.
         ; Border_width 1.
         ; Border_color Desktop_theme.line
         ; Background (Background.solid (rgb 0x201f2b))
         ])
    children
;;
