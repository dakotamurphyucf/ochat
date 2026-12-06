open! Core
open Gpuio

let px = Length.px_exn
let rgb = Color.rgb_exn

type appearance =
  | Standard
  | Host_access
  | Compact_decision
  | Permanent_removal of Resources.registered

let close_control
      ?(library_appearance = Library_appearance.default)
      ?(focus = Button.Focus.Preserve)
      resources
      ~label
      ~on_press
  =
  let transparent = Color.rgba ~red:0 ~green:0 ~blue:0 ~alpha:0 |> Or_error.ok_exn in
  View.button_with_content
    ~key:(Key.of_string_exn "close-sheet-header")
    ~config:(Button.Config.create ~focus ())
    ~accessible_name:label
    ~style:
      (Style.create_exn
         [ Display Flex
         ; Width (px 28.)
         ; Height (px 28.)
         ; Shrink 0.
         ; Align_items Center
         ; Justify_content Center
         ; Radius 6.
         ; Border_width 0.
         ; Background (Background.solid transparent)
         ]
       |> fun style ->
       Style.with_state_exn
         style
         Hovered
         [ Background (Background.solid Desktop_theme.raised) ]
       |> fun style ->
       if library_appearance.increase_contrast
       then
         Style.with_state_exn
           style
           Focused
           [ Border_width 2.; Border_color (Library_appearance.focus library_appearance) ]
       else style)
    ~on_click:on_press
    (Resources.toolbar_glyph resources Close ~fallback:"×")
  |> Or_error.ok_exn
;;

let create_with_content
      ~key
      ~title
      ?(standard = false)
      ?(appearance = Standard)
      ?(library_appearance = Library_appearance.default)
      ?leading
      ?consequence
      ?subtitle
      ?identity
      ?close
      ?body_max_height
      ~width
      ~content
      ?secondary_action
      ?(cancel_label = "Cancel")
      ?(cancel_enabled = true)
      ?(promote_cancel = false)
      ?(focus_cancel = false)
      ~cancel
      ~confirm_label
      ~confirm
      ~confirm_enabled
      ~destructive
      ~compact
      ()
  =
  let line =
    Library_appearance.compact_line library_appearance ~compact ~normal:Desktop_theme.line
  in
  let surface = Library_appearance.panel library_appearance in
  let host_access =
    match appearance with
    | Host_access -> true
    | Standard | Compact_decision | Permanent_removal _ -> false
  in
  let compact_decision =
    match appearance with
    | Compact_decision | Permanent_removal _ -> true
    | Standard | Host_access -> false
  in
  let measure ~ordinary ~quit ~host ~decision =
    match appearance with
    | Host_access -> host
    | Compact_decision | Permanent_removal _ -> decision
    | Standard -> if promote_cancel then quit else ordinary
  in
  let removal_header =
    match appearance with
    | Permanent_removal resources -> Some resources
    | Standard | Host_access | Compact_decision -> None
  in
  let title_view =
    let formatted text ~size ~weight ~tone =
      View.text
        ~style:
          (Style.create_exn
             (Desktop_theme.text_style ~size ~weight ~tone
              @ [ Min_width (px 0.); Shrink 1.; White_space Normal ]))
        text
    in
    if
      Option.is_some close
      || Option.is_some consequence
      || Option.is_some subtitle
      || Option.is_some identity
    then
      View.column
        ~style:(Style.create_exn [ Grow 1.; Min_width (px 0.); Gap (px 3.) ])
        (formatted title ~size:(if compact then 19. else 21.) ~weight:680 ~tone:Primary
         :: (List.map
               (Option.to_list consequence)
               ~f:(formatted ~size:13. ~weight:500 ~tone:Attention)
             @ List.map
                 (Option.to_list subtitle)
                 ~f:(formatted ~size:12. ~weight:500 ~tone:Secondary)
             @ Option.to_list identity))
    else if compact_decision
    then
      View.text
        ~style:
          (Style.create_exn
             [ Font_size 19.
             ; Font_weight 680
             ; Foreground (Desktop_theme.color Primary)
             ; Line_height (Length.percent_exn 125.)
             ; Min_width (px 0.)
             ; Shrink 1.
             ; White_space Normal
             ])
        title
    else if promote_cancel
    then formatted title ~size:19. ~weight:680 ~tone:Primary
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
  let fixed_actions = Option.is_some body_max_height in
  let keep_visible = if fixed_actions then [ Style.Property.Shrink 0. ] else [] in
  let style =
    Style.create_exn
      ([ Style.Property.Background
           (if Option.is_some removal_header
            then Background.solid (rgb 0x1d1e28)
            else surface (Desktop_theme.gradient ~angle:145. 0x292a3a 0x20212e))
       ; Border_color
           (Library_appearance.compact_line
              library_appearance
              ~compact
              ~normal:(rgb 0x515064))
       ; Border_width 1.
       ; Radius (if compact_decision then 14. else 18.)
       ; Shadows (if library_appearance.reduce_transparency then [] else [ shadow ])
       ; Max_width
           (Length.percent_exn
              (if
                 compact
                 && not
                      (host_access || promote_cancel || fixed_actions || compact_decision)
               then 92.
               else 100.))
       ; Max_height (Length.percent_exn (if compact && not host_access then 95. else 85.))
       ; Overflow_y (if fixed_actions then Hidden else Scroll)
       ]
       @
       if fixed_actions
       then [ Display Flex; Direction Column; Padding (px 0.) ]
       else if host_access || compact_decision
       then [ Padding (px 0.) ]
       else [])
  in
  let inset =
    px
      (measure
         ~ordinary:(if compact then 17. else 25.)
         ~quit:22.
         ~host:24.
         ~decision:(if compact then 15. else 21.))
  in
  let artwork =
    if Library_appearance.flat library_appearance
    then None
    else
      Option.bind removal_header ~f:(fun resources ->
        Resources.manage_header_dots
          resources
          ~style:
            (Style.create_exn
               [ Position Absolute
               ; Right (px 0.)
               ; Top (px 0.)
               ; Width (px (if compact then 116. else 193.))
               ; Height (Length.percent_exn 100.)
               ; Pointer_events false
               ]))
  in
  let header =
    View.row
      ~style:
        (Style.create_exn
           ([ Style.Property.Align_items Center
            ; Gap (px (if host_access then 12. else 13.))
            ; Padding_top
                (px
                   (if Option.is_some removal_header
                    then 21.
                    else if compact_decision
                    then 19.
                    else if Option.is_some close && compact
                    then 16.
                    else if host_access
                    then 24.
                    else 23.))
            ; Padding_bottom
                (px
                   (if Option.is_some removal_header
                    then 21.
                    else measure ~ordinary:19. ~quit:11. ~host:0. ~decision:0.))
            ; Padding_left inset
            ; Padding_right inset
            ]
            @ keep_visible
            @
            if Option.is_some removal_header
            then
              [ Background
                  (surface (Desktop_theme.gradient ~angle:110. 0x38303a 0x20212c))
              ; Border_bottom_width 1.
              ; Border_color line
              ; Overflow_x Hidden
              ; Overflow_y Hidden
              ]
            else if host_access || promote_cancel || compact_decision
            then []
            else [ Border_bottom_width 1.; Border_color line ]))
      (List.map (Option.to_list artwork) ~f:(fun image ->
         View.with_key image (Key.of_string_exn "confirmation-artwork"))
       @ Option.to_list leading
       @ [ title_view ]
       @ List.map (Option.to_list close) ~f:(fun (resources, label) ->
         close_control ~library_appearance resources ~label ~on_press:cancel))
  in
  let body =
    let content =
      View.column
        ~style:
          (Style.create_exn
             ([ Style.Property.Padding_top
                  (px (measure ~ordinary:19. ~quit:0. ~host:9. ~decision:8.))
              ; Padding_bottom (px (if host_access then 0. else 16.))
              ; Padding_left inset
              ; Padding_right inset
              ]
              @ keep_visible))
        [ content ]
    in
    match body_max_height with
    | None -> content
    | Some height ->
      View.column
        ~style:
          (Style.create_exn
             [ Min_height (px 0.); Max_height (px height); Shrink 1.; Overflow_y Scroll ])
        [ content ]
  in
  (* The first native focus candidate stays the safe action, including when
     it is drawn at the trailing edge. *)
  let cancel_config =
    if (host_access || promote_cancel || focus_cancel) && not standard
    then (
      let order = Tab_order.create ~index:(-1) () |> Or_error.ok_exn in
      Some (Button.Config.create ~focus:(Focusable order) ()))
    else None
  in
  let actions =
    [ View.button
        ~key:(Key.of_string_exn "cancel")
        ~style:
          (Library_appearance.button_style
             library_appearance
             ~kind:(if promote_cancel then Primary_button else Default)
             ~compact)
        ?config:cancel_config
        ~disabled:(not cancel_enabled)
        ~on_click:cancel
        cancel_label
    ; Library_appearance.button
        library_appearance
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
  let footer =
    View.row
      ~style:
        (Style.create_exn
           ([ Style.Property.Direction (if promote_cancel then Row_reverse else Row)
            ; Justify_content End
            ; Gap (px 8.)
            ; Padding_top (px (measure ~ordinary:13. ~quit:1. ~host:18. ~decision:11.))
            ; Padding_bottom
                (px (measure ~ordinary:17. ~quit:21. ~host:24. ~decision:11.))
            ; Padding_left inset
            ; Padding_right inset
            ]
            @ keep_visible
            @ (if
                 host_access
                 || fixed_actions
                 || compact_decision
                 || (promote_cancel && Option.is_some secondary_action)
               then [ Style.Property.Wrap Wrap ]
               else [])
            @
            if host_access || promote_cancel || Option.is_some removal_header
            then []
            else [ Border_top_width 1.; Border_color line ]))
      (if promote_cancel
       then actions @ Option.to_list secondary_action
       else Option.to_list secondary_action @ actions)
  in
  let normal = Color.rgba ~red:11 ~green:12 ~blue:22 ~alpha:150 |> Or_error.ok_exn in
  let backdrop = Library_appearance.backdrop library_appearance ~normal in
  let content_style =
    if fixed_actions
    then Some (Style.create_exn [ Min_height (px 0.); Shrink 1. ])
    else None
  in
  (* Propagate the dialog's height limit through the wrapper. The scroll body, rather
     than either measured action row, takes the remaining height. *)
  let content = Some (View.column ?style:content_style [ header; body; footer ]) in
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
