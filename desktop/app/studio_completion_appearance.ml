open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme
module Appearance = Gpuio_eio.Editor_document.Completion.Appearance

let style =
  lazy
    (let shadow =
       Shadow.create
         ~color:(Color.rgba ~red:0 ~green:0 ~blue:0 ~alpha:119 |> Or_error.ok_exn)
         ~offset_x:0.
         ~offset_y:9.
         ~blur:25.
         ~spread:0.
         ()
       |> Or_error.ok_exn
     in
     let popup_style =
       Style.create_exn
         [ Background (Background.solid Theme.raised)
         ; Border_color Theme.line
         ; Foreground (Theme.color Primary)
         ; Radius 7.
         ; Shadows [ shadow ]
         ]
     in
     let highlight =
       [ Style.Property.Background (Background.solid (Color.rgb_exn 0x2d3040)) ]
     in
     let row_text =
       Theme.mono_style ~size:11. ~weight:500 ~tone:Primary
       |> List.filter ~f:(function
         | Style.Property.Line_height _ -> false
         | _ -> true)
     in
     let option_style =
       Style.create_exn (Style.Property.Radius 4. :: row_text)
       |> fun style ->
       Style.with_state_exn style Focused highlight
       |> fun style -> Style.with_state_exn style Hovered highlight
     in
     Choice.Appearance.create
       ~popup_width:330.
       ~row_height:26.
       ~max_visible_rows:6
       ~popup_style
       ~option_style
       ()
     |> Or_error.ok_exn)
;;

let text ~size ~weight ~tone =
  Style.create_exn
    [ Font_family ".SystemUIFont"
    ; Font_size size
    ; Font_weight weight
    ; Foreground (Theme.color tone)
    ]
;;

let create resources =
  Appearance.create
    ~choice:(Lazy.force style)
    ~label:"Completions"
    ~inset:7.
    ~max_height:180.
    ~heading_style:(text ~size:11. ~weight:600 ~tone:Accent)
    ~detail_style:(text ~size:11. ~weight:500 ~tone:Secondary)
    ?heading_icon:(Resources.icon_handle resources List_plus)
    ~theme:Gpuio.Theme.default
    ()
  |> Or_error.ok_exn
;;
