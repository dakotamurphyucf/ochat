open! Core
open Gpuio

let px = Length.px_exn
let rgb = Color.rgb_exn

let create_with_content
      ~key
      ~title
      ?(standard = false)
      ?leading
      ~width
      ~content
      ?(cancel_label = "Cancel")
      ?(promote_cancel = false)
      ~cancel
      ~confirm_label
      ~confirm
      ~confirm_enabled
      ~destructive
      ~compact
      ()
  =
  let shadow =
    Shadow.create
      ~color:(Color.rgba ~red:6 ~green:6 ~blue:16 ~alpha:150 |> Or_error.ok_exn)
      ~offset_x:0.
      ~offset_y:26.
      ~blur:75.
      ~spread:0.
      ()
    |> Or_error.ok_exn
  in
  let style =
    Style.create_exn
      [ Background (Desktop_theme.gradient ~angle:145. 0x292a3a 0x20212e)
      ; Border_color (rgb 0x515064)
      ; Border_width 1.
      ; Radius 18.
      ; Shadows [ shadow ]
      ; Max_width
          (Length.percent_exn (if compact && not promote_cancel then 92. else 100.))
      ; Max_height (Length.percent_exn (if compact then 95. else 85.))
      ; Overflow_y Scroll
      ]
  in
  let inset = px (if promote_cancel then 22. else if compact then 17. else 25.) in
  let divider = if promote_cancel then 0. else 1. in
  let title_view =
    if promote_cancel
    then
      View.text
        ~style:
          (Style.create_exn
             (Desktop_theme.text_style ~size:19. ~weight:680 ~tone:Primary
              @ [ Min_width (px 0.); Shrink 1.; White_space Normal ]))
        title
    else Desktop_theme.text ~size:25. ~weight:680 title
  in
  let header =
    View.row
      ~style:
        (Style.create_exn
           [ Align_items Center
           ; Gap (px 13.)
           ; Padding_top (px 23.)
           ; Padding_bottom (px (if promote_cancel then 11. else 19.))
           ; Padding_left inset
           ; Padding_right inset
           ; Border_bottom_width divider
           ; Border_color Desktop_theme.line
           ])
      (Option.to_list leading @ [ title_view ])
  in
  let body =
    View.column
      ~style:
        (Style.create_exn
           [ Padding_top (px (if promote_cancel then 0. else 19.))
           ; Padding_bottom (px 16.)
           ; Padding_left inset
           ; Padding_right inset
           ])
      [ content ]
  in
  (* The safe action remains the first native focus candidate even when the
     footer presents it on the trailing edge. *)
  let footer =
    View.row
      ~style:
        (Style.create_exn
           [ Direction (if promote_cancel then Row_reverse else Row)
           ; Justify_content End
           ; Gap (px 8.)
           ; Padding_top (px (if promote_cancel then 1. else 13.))
           ; Padding_bottom (px (if promote_cancel then 21. else 17.))
           ; Padding_left inset
           ; Padding_right inset
           ; Border_top_width divider
           ; Border_color Desktop_theme.line
           ])
      [ Desktop_theme.button
          ~key:(Key.of_string_exn "cancel")
          ~kind:(if promote_cancel then Primary_button else Default)
          ~label:cancel_label
          ~compact
          ~on_press:cancel
          ()
      ; Desktop_theme.button
          ~key:(Key.of_string_exn "confirm")
          ~kind:
            (if promote_cancel
             then Quiet
             else if destructive
             then Danger_button
             else Primary_button)
          ~label:confirm_label
          ~on_press:confirm
          ~compact
          ~enabled:confirm_enabled
          ()
      ]
  in
  let backdrop = Color.rgba ~red:11 ~green:12 ~blue:22 ~alpha:150 |> Or_error.ok_exn in
  let content = Some (View.column [ header; body; footer ]) in
  let on_dismiss _ = cancel () in
  if standard
  then (
    let config = Overlay.Config.create ~label:title ~width () |> Or_error.ok_exn in
    View.dialog ~key ~style ~backdrop ~config ~on_dismiss content)
  else (
    let config = Alert_dialog.Config.create ~label:title ~width () |> Or_error.ok_exn in
    View.alert_dialog ~key ~style ~backdrop ~config ~on_dismiss content)
;;

let create
      ~key
      ~title
      ~description
      ~cancel
      ~confirm_label
      ~confirm
      ~confirm_enabled
      ~destructive
      ~compact
  =
  create_with_content
    ~key
    ~title
    ~width:468.
    ~content:(Desktop_theme.text ~tone:Secondary description)
    ~cancel
    ~confirm_label
    ~confirm
    ~confirm_enabled
    ~destructive
    ~compact
    ()
;;
