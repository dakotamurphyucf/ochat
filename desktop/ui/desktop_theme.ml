open! Core
open Gpuio

type tone =
  | Primary
  | Secondary
  | Muted
  | Accent
  | Success
  | Attention
  | Danger

let rgb = Color.rgb_exn

let color = function
  | Primary -> rgb 0xf5f3fb
  | Secondary -> rgb 0xbbc0d1
  | Muted -> rgb 0xa6aabb
  | Accent -> rgb 0xbbadff
  | Success -> rgb 0x86ddc8
  | Attention -> rgb 0xf3bd88
  | Danger -> rgb 0xf29ba3
;;

let canvas = rgb 0x161721
let panel = rgb 0x1d1f2b
let raised = rgb 0x242736
let line = rgb 0x363849
let focus = rgb 0xc5baff
let px = Length.px_exn

let gradient ~angle first last =
  Background.linear_gradient ~angle ~from:(rgb first, 0.) ~to_:(rgb last, 1.)
  |> Or_error.ok_exn
;;

let text_style ~size ~weight ~tone : Style.Property.t list =
  [ Font_size size
  ; Font_weight weight
  ; Foreground (color tone)
  ; Line_height (Length.percent_exn 148.)
  ]
;;

let text ?(size = 14.) ?(weight = 500) ?(tone = Primary) label =
  View.text ~style:(Style.create_exn (text_style ~size ~weight ~tone)) label
;;

type mono_face =
  | IBM_plex_mono
  | System_mono

external register_mono : string -> bool = "caml_ochat_desktop_register_mono"

let mono_face = lazy (ref System_mono)

let configure_mono ~resource_directory =
  let face = if register_mono resource_directory then IBM_plex_mono else System_mono in
  Lazy.force mono_face := face;
  face
;;

let mono_style ~size ~weight ~tone =
  let family =
    match !(Lazy.force mono_face) with
    | IBM_plex_mono -> "IBM Plex Mono"
    | System_mono -> "Menlo"
  in
  Style.Property.Font_family family :: text_style ~size ~weight ~tone
;;

let mono ?(size = 12.) ?(weight = 500) ?(tone = Secondary) label =
  View.text ~style:(Style.create_exn (mono_style ~size ~weight ~tone)) label
;;

type button_kind =
  | Default
  | Primary_button
  | Quiet
  | Danger_button

let button_style ~kind ~compact =
  let background, border, foreground, hovered =
    match kind with
    | Default -> Background.solid (rgb 0x252731), rgb 0x3b3d49, rgb 0xececf3, rgb 0x2d3040
    | Primary_button ->
      gradient ~angle:180. 0xc9b9ff 0xb5a4fb, rgb 0xc5b4ff, rgb 0x231a3c, rgb 0xd5c6ff
    | Quiet ->
      ( Background.solid (Color.with_opacity canvas 0. |> Or_error.ok_exn)
      , Color.with_opacity line 0. |> Or_error.ok_exn
      , color Secondary
      , rgb 0x2d3040 )
    | Danger_button ->
      Background.solid (rgb 0x372833), rgb 0x854f62, color Danger, rgb 0x503544
  in
  Style.create_exn
    [ Min_height (px (if compact then 44. else 36.))
    ; Min_width (px 32.)
    ; Radius 7.
    ; Padding_left (px 10.)
    ; Padding_right (px 10.)
    ; Border_width 1.
    ; Border_color border
    ; Background background
    ; Foreground foreground
    ; Font_size 13.
    ; Font_weight 650
    ]
  |> fun style ->
  Style.with_state_exn style Hovered [ Background (Background.solid hovered) ]
  |> fun style ->
  Style.with_state_exn style Focused [ Border_width 2.; Border_color focus ]
  |> fun style -> Style.with_state_exn style Disabled [ Opacity 0.55 ]
;;

let button ?key ?(kind = Default) ?(compact = false) ?(enabled = true) ~label ~on_press ()
  =
  View.button
    ?key
    ~style:(button_style ~kind ~compact)
    ~disabled:(not enabled)
    ~on_click:on_press
    label
;;
