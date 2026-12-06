open! Core
open Gpuio

type t =
  { increase_contrast : bool
  ; reduce_transparency : bool
  }
[@@deriving equal]

let default = { increase_contrast = false; reduce_transparency = false }
let flat t = t.increase_contrast || t.reduce_transparency
let rgb = Color.rgb_exn
let surface t color normal = if flat t then Background.solid color else normal
let panel t normal = surface t Desktop_theme.panel normal
let emblem t normal = surface t Desktop_theme.raised normal
let request t normal = surface t (rgb 0x251f32) normal
let contrast t ~normal high = if t.increase_contrast then high else normal
let line t ~normal = contrast t ~normal (rgb 0x777989)
let focus t = contrast t ~normal:Desktop_theme.focus (rgb 0xf4efff)
let workspace_border t ~normal = contrast t ~normal (focus t)

let button_style t ~kind ~compact =
  let base = Desktop_theme.button_style ~kind ~compact in
  if t.increase_contrast
  then
    Style.merge [ base; Style.create_exn [ Border_color (rgb 0x9294a4) ] ]
    |> fun style ->
    Style.with_state_exn style Focused [ Border_width 2.; Border_color (focus t) ]
  else base
;;

let compact_line t ~compact ~normal =
  if compact && t.increase_contrast then rgb 0x999ead else line t ~normal
;;

let button
      t
      ?key
      ?(kind = Desktop_theme.Default)
      ?(compact = false)
      ?(enabled = true)
      ~label
      ~on_press
      ()
  =
  View.button
    ?key
    ~style:(button_style t ~kind ~compact)
    ~disabled:(not enabled)
    ~on_click:on_press
    label
;;

let backdrop t ~normal =
  if t.reduce_transparency
  then rgb 0x0b0c11
  else if t.increase_contrast
  then Color.rgba ~red:12 ~green:11 ~blue:24 ~alpha:232 |> Or_error.ok_exn
  else normal
;;
