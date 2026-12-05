open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
module Theme = Desktop_theme
module Effect = Bonsai.Effect

let px = Length.px_exn
let css = Style.create_exn
let rgb = Color.rgb_exn
let fill color = Style.Property.Background (Background.solid color)
let base = rgb 0x181a24
let toolbar = rgb 0x20212c
let rule = rgb 0x363849

let heading ?(size = 13.) label =
  let accessibility = Accessibility.create ~role:(Heading 2) () |> Or_error.ok_exn in
  Theme.text ~size ~weight:650 label
  |> fun view -> View.with_accessibility view accessibility |> Or_error.ok_exn
;;

let choice_id value = Choice.Id.of_string value |> Or_error.ok_exn

let choice_control ~compact ~label ~values ~selected ~changed =
  let options =
    List.mapi values ~f:(fun index (name, _) ->
      Choice.create ~id:(choice_id (Int.to_string index)) ~label:name ()
      |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let selected = Option.map selected ~f:(fun index -> choice_id (Int.to_string index)) in
  let config = Choice.Config.create ~label ~options ~selected () |> Or_error.ok_exn in
  let style =
    css
      ([ Min_height (px 32.)
       ; Padding_left (px 7.)
       ; Padding_right (px 7.)
       ; Radius 6.
       ; Border_width 1.
       ; Border_color rule
       ; Foreground (Theme.color Primary)
       ; fill base
       ]
       @
       if compact
       then
         [ Width (px 88.)
         ; Shrink 0.
         ; Font_size 12.
         ; White_space No_wrap
         ; Text_overflow Ellipsis
         ]
       else [])
  in
  View.select
    ~key:(Key.of_string_exn label)
    ~style
    ~config
    ~on_select:(fun id ->
      match Int.of_string_opt (Choice.Id.to_string id) with
      | Some index ->
        Option.value_map
          (List.nth values index)
          ~default:Effect.Ignore
          ~f:(fun (_, value) -> changed value)
      | None -> Effect.Ignore)
    ()
;;

let choice ~label ~values ~selected ~changed =
  choice_control ~compact:false ~label ~values ~selected ~changed
;;

let runtime_choice ~compact = choice_control ~compact ~label:"Studio runtime"

let header_action ?key ?(enabled = true) ~compact ~width ~kind ~label ~on_press () =
  let style = Theme.button_style ~compact ~kind in
  let style =
    if compact
    then
      Style.merge
        [ style
        ; css
            [ Width (px width)
            ; Shrink 0.
            ; Font_size 12.
            ; Padding_left (px 5.)
            ; Padding_right (px 5.)
            ]
        ]
    else style
  in
  View.button ?key ~style ~disabled:(not enabled) ~on_click:on_press label
;;

let button ?(compact = false) ?(kind = Theme.Quiet) ?(enabled = true) label on_press =
  Theme.button ~compact ~kind ~enabled ~label ~on_press ()
;;

let icon resources glyph ~size tone =
  Resources.icon resources glyph ~size ~color:(Theme.color tone) ()
;;

let sheet_glyph ?(form = false) resources glyph =
  let size, radius = if form then 42., 13. else 34., 8. in
  View.row
    ~style:
      (css
         [ Width (px size)
         ; Height (px size)
         ; Shrink 0.
         ; Radius radius
         ; Align_items Center
         ; Justify_content Center
         ; fill (rgb 0x343147)
         ; Border_width 1.
         ; Border_color (rgb 0x575376)
         ])
    [ icon resources glyph ~size:17. Accent ]
;;

let identity_key value =
  Chatml_source.Digest.of_contents value ~checkpoint:(fun () -> ())
  |> Chatml_source.Digest.to_hex
  |> Key.of_string_exn
;;

let glyph_button resources glyph ~label ~size on_click =
  let surface =
    css
      [ Width (px size)
      ; Height (px size)
      ; Justify_content Center
      ; Align_items Center
      ; Shrink 0.
      ; Border_width 1.
      ; Border_color toolbar
      ; Radius 5.
      ; fill toolbar
      ]
    |> fun style ->
    Style.with_state_exn style Hovered [ fill Theme.raised ]
    |> fun style ->
    Style.with_state_exn style Pressed [ fill (rgb 0x3a384d) ]
    |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
  in
  View.button_with_content
    ~key:(identity_key label)
    ~style:surface
    ~accessible_name:label
    ~on_click
    (icon resources glyph ~size:13. Secondary)
  |> Or_error.ok_exn
;;

let file_icon resources file =
  match Studio_source_kind.of_member file with
  | Chatmd -> icon resources Sessions ~size:15. Accent
  | Chatml | Chatmli -> icon resources Terminal ~size:15. Success
  | Project_json | Json | Json_lines | Sexp ->
    icon resources File_text ~size:15. Attention
  | Common _ -> icon resources Terminal ~size:15. Secondary
  | Markdown | Plain_text -> icon resources File_text ~size:15. Secondary
;;

let selected_index values wanted same =
  Option.bind wanted ~f:(fun wanted ->
    List.find_mapi values ~f:(fun index value -> Option.some_if (same wanted value) index))
;;
