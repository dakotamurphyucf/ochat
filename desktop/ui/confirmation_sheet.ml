open! Core
open Gpuio

let px = Length.px_exn
let rgb = Color.rgb_exn

type appearance =
  | Standard
  | Host_access

let create_with_content
      ~key
      ~title
      ?(standard = false)
      ?(appearance = Standard)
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
  let host_access =
    match appearance with
    | Host_access -> true
    | Standard -> false
  in
  let measure ~ordinary ~quit ~host =
    match appearance with
    | Host_access -> host
    | Standard -> if promote_cancel then quit else ordinary
  in
  let title_view =
    if promote_cancel
    then
      View.text
        ~style:
          (Style.create_exn
             (Desktop_theme.text_style ~size:19. ~weight:680 ~tone:Primary
              @ [ Min_width (px 0.); Shrink 1.; White_space Normal ]))
        title
    else Desktop_theme.text ~size:(if host_access then 21. else 25.) ~weight:680 title
  in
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
      ([ Style.Property.Background (Desktop_theme.gradient ~angle:145. 0x292a3a 0x20212e)
       ; Border_color (rgb 0x515064)
       ; Border_width 1.
       ; Radius 18.
       ; Shadows [ shadow ]
       ; Max_width
           (Length.percent_exn
              (if compact && not (host_access || promote_cancel) then 92. else 100.))
       ; Max_height (Length.percent_exn (if compact && not host_access then 95. else 85.))
       ; Overflow_y Scroll
       ]
       @ if host_access then [ Padding (px 0.) ] else [])
  in
  let inset = px (measure ~ordinary:(if compact then 17. else 25.) ~quit:22. ~host:24.) in
  let header =
    View.row
      ~style:
        (Style.create_exn
           ([ Style.Property.Align_items Center
            ; Gap (px (if host_access then 12. else 13.))
            ; Padding_top (px (if host_access then 24. else 23.))
            ; Padding_bottom (px (measure ~ordinary:19. ~quit:11. ~host:0.))
            ; Padding_left inset
            ; Padding_right inset
            ]
            @
            if host_access || promote_cancel
            then []
            else [ Border_bottom_width 1.; Border_color Desktop_theme.line ]))
      (Option.to_list leading @ [ title_view ])
  in
  let body =
    View.column
      ~style:
        (Style.create_exn
           [ Padding_top (px (measure ~ordinary:19. ~quit:0. ~host:9.))
           ; Padding_bottom (px (if host_access then 0. else 16.))
           ; Padding_left inset
           ; Padding_right inset
           ])
      [ content ]
  in
  (* The first native focus candidate stays the safe action, including when
     it is drawn at the trailing edge. *)
  let cancel_config =
    if host_access && not standard
    then (
      let order = Tab_order.create ~index:(-1) () |> Or_error.ok_exn in
      Some (Button.Config.create ~focus:(Focusable order) ()))
    else None
  in
  let footer =
    View.row
      ~style:
        (Style.create_exn
           ([ Style.Property.Direction (if promote_cancel then Row_reverse else Row)
            ; Justify_content End
            ; Gap (px 8.)
            ; Padding_top (px (measure ~ordinary:13. ~quit:1. ~host:18.))
            ; Padding_bottom (px (measure ~ordinary:17. ~quit:21. ~host:24.))
            ; Padding_left inset
            ; Padding_right inset
            ]
            @
            if host_access
            then [ Wrap Wrap ]
            else if promote_cancel
            then []
            else [ Border_top_width 1.; Border_color Desktop_theme.line ]))
      [ View.button
          ~key:(Key.of_string_exn "cancel")
          ~style:
            (Desktop_theme.button_style
               ~kind:(if promote_cancel then Primary_button else Default)
               ~compact)
          ?config:cancel_config
          ~on_click:cancel
          cancel_label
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
