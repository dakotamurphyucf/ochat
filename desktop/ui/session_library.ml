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

let workspace_header appearance resources ~width ~compact ~text ~create =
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
           ; Border_color
               (Library_appearance.workspace_border appearance ~normal:(rgb 0x716783))
           ; Background
               (Library_appearance.emblem
                  appearance
                  (Theme.gradient ~angle:145. 0x514762 0x35374e))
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
  let icon_and_text =
    View.row
      ~style:
        (style [ Gap (px (if compact then 11. else 16.)); Align_items Center; Grow 1. ])
      [ emblem; text ]
  in
  let narrow = Float.(width <= 445.) in
  let create =
    if narrow
    then
      Option.map create ~f:(fun button ->
        View.row
          ~style:(style [ Width (Length.percent_exn 100.); Justify_content End ])
          [ button ])
    else create
  in
  let cover = if narrow then View.column else View.row in
  cover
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
         ; Border_color
             (Library_appearance.workspace_border appearance ~normal:(rgb 0x46516a))
         ; Background
             (Library_appearance.panel
                appearance
                (Theme.gradient ~angle:108. 0x2c2c44 0x202532))
         ; Align_items (if narrow then Start else Center)
         ; Overflow Hidden
         ])
    ((if compact || Library_appearance.flat appearance
      then []
      else [ View.with_key (cover_lines ()) (Key.of_string_exn "workspace-cover-lines") ])
     @ [ icon_and_text ]
     @ Option.to_list create)
;;

let header appearance resources ~layout ~workspace ~heading ~new_session =
  let width = Workbench.Layout.width layout in
  let compact = Workbench.Layout.compact layout in
  let headline, support =
    Option.value
      heading
      ~default:("Session overview", Option.value workspace ~default:"OChat workspace")
  in
  let action = "New session" in
  let title =
    View.text
      ~style:
        (style
           (Theme.text_style
              ~size:(Float.min 37. (Float.max 28. (0.0285 *. width)))
              ~weight:680
              ~tone:Primary
            @ [ Line_height (pct 112.); Min_width (px 0.); White_space Normal ]))
      headline
    |> fun title -> role title (Heading 1)
  in
  let create =
    Option.map new_session ~f:(fun on_click ->
      let key = Key.of_string_exn "new-session" in
      match heading with
      | None ->
        View.button
          ~key
          ~style:
            (Library_appearance.button_style appearance ~kind:Primary_button ~compact)
          ~on_click
          action
      | Some _ ->
        let text ~size label =
          View.text
            ~style:(style [ Font_size size; Font_weight 650; Foreground (rgb 0x231a3c) ])
            label
        in
        View.button_with_content
          ~key
          ~style:
            (Library_appearance.button_style appearance ~kind:Primary_button ~compact)
          ~accessible_name:action
          ~on_click
          (View.row
             ~style:(style [ Gap (px 7.); Align_items Center ])
             [ text ~size:15. "+"; text ~size:13. action ])
        |> Or_error.ok_exn)
  in
  let support_style, gap =
    match heading with
    | None ->
      ( [ Style.Property.Font_size 13.
        ; Foreground
            (Library_appearance.contrast
               appearance
               ~normal:(rgb 0xc8cce3)
               (Theme.color Primary))
        ]
      , 3. )
    | Some _ ->
      ( Theme.text_style ~size:13. ~weight:500 ~tone:Secondary
        @ [ Line_height (pct 145.); White_space Normal ]
      , if compact then 4. else 5. )
  in
  let text =
    View.column
      ~style:(style [ Min_width (px 0.); Gap (px gap); Grow 1. ])
      [ title; View.text ~style:(style support_style) support ]
  in
  match heading with
  | Some _ ->
    let create =
      Option.map create ~f:(fun button ->
        View.row ~style:(style [ Shrink 0. ]) [ button ])
    in
    View.row
      ~style:
        (style
           [ Gap (px (if compact then 10. else 16.))
           ; Align_items Center
           ; Margin_bottom (px (if compact then 1. else 6.))
           ])
      (text :: Option.to_list create)
  | None -> workspace_header appearance resources ~width ~compact ~text ~create
;;

type row =
  { key : Key.t
  ; name : string
  ; status : string
  ; open_session : unit -> Workbench.action
  }

type catalog =
  | Unavailable of string
  | Loading
  | Ready of
      { rows : row list
      ; more : bool
      }

let render_body
      ~appearance
      ~resources
      ~layout
      ~workspace
      ?heading
      ?cover
      ~new_session
      contents
  =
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
           ; Background
               (Library_appearance.panel
                  appearance
                  (Theme.gradient ~angle:155. 0x1c1b29 0x161721))
           ])
      [ View.column
          ~style:(style [ Width (pct 100.); Max_width (px 1200.); Gap (px 14.) ])
          (Option.value_or_thunk cover ~default:(fun () ->
             header appearance resources ~layout ~workspace ~heading ~new_session)
           :: contents)
      ]
  in
  { Workbench.title = "Sessions"; body; inspector = None; developer_dock = None }
;;

let render
      ~appearance
      ~resources
      ~layout
      ~workspace
      ~catalog
      ~configure
      ~new_session
      ~controls
  =
  let compact = Workbench.Layout.compact layout in
  let panel ~title ~detail ~action =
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
      ([ Resources.icon resources Messages ~size:21. ~color:(Theme.color Accent) ()
       ; role (Theme.text ~size:20. ~weight:680 title) (Heading 2)
       ; View.text
           ~style:
             (style
                (Theme.text_style ~size:14. ~weight:500 ~tone:Secondary
                 @ [ Text_align Center ]))
           detail
       ]
       @ Option.to_list action)
  in
  let invitation action label =
    Option.map action ~f:(fun on_press ->
      Library_appearance.button
        appearance
        ~kind:Primary_button
        ~compact
        ~label
        ~on_press
        ())
  in
  let panel =
    match catalog with
    | Unavailable detail ->
      Some
        (panel
           ~title:"Connect a runtime"
           ~detail
           ~action:(invitation configure "Connect This Mac"))
    | Loading ->
      Some
        (panel
           ~title:"Loading sessions"
           ~detail:"Checking the local runtime."
           ~action:None)
    | Ready { rows = []; _ } ->
      Some
        (panel
           ~title:"Start your first session"
           ~detail:"Choose an agent definition and the host that will run it."
           ~action:(invitation new_session "Choose an agent"))
    | Ready { rows = _ :: _; _ } -> None
  in
  let empty_rows text =
    View.row
      ~style:
        (style
           [ Min_height (px 55.)
           ; Padding (px 10.)
           ; Align_items Center
           ; Justify_content Center
           ; Border_top_width 1.
           ; Border_color Theme.line
           ])
      [ Theme.text ~size:13. ~tone:Secondary text ]
  in
  let rows =
    match catalog with
    | Ready { rows = _ :: _ as rows; more } ->
      List.map rows ~f:(fun row ->
        View.button_with_content
          ~key:row.key
          ~accessible_name:row.name
          ~style:
            (style
               [ Display Flex
               ; Width (pct 100.)
               ; Min_height (px 52.)
               ; Padding (px 10.)
               ; Gap (px 10.)
               ; Align_items Center
               ; Border_top_width 1.
               ; Border_color Theme.line
               ])
          ~on_click:row.open_session
          (View.row
             ~style:(style [ Gap (px 10.); Align_items Center; Width (pct 100.) ])
             [ Resources.icon resources Messages ~size:17. ~color:(Theme.color Accent) ()
             ; View.column
                 ~style:(style [ Min_width (px 0.); Grow 1.; Gap (px 3.) ])
                 [ Theme.text ~weight:650 row.name
                 ; Theme.text ~size:12. ~tone:Secondary row.status
                 ]
             ])
        |> Or_error.ok_exn)
      @ if more then [ empty_rows "More sessions are stored on This Mac." ] else []
    | Ready { rows = []; _ } -> [ empty_rows "No sessions yet." ]
    | Loading -> [ empty_rows "Refreshing the catalog…" ]
    | Unavailable _ -> [ empty_rows "No catalog available." ]
  in
  let library =
    View.column
      ~style:(style [ Gap (px 8.); Margin_top (px 7.) ])
      (role (Theme.text ~size:19. ~weight:700 "Session library") (Heading 2) :: rows)
  in
  render_body
    ~appearance
    ~resources
    ~layout
    ~workspace
    ~new_session
    (controls @ Option.to_list panel @ [ library ])
;;

let unavailable ~resources ~layout =
  render
    ~appearance:Library_appearance.default
    ~resources
    ~layout
    ~workspace:None
    ~catalog:(Unavailable "Your sessions will appear here after connecting.")
    ~configure:None
    ~new_session:None
    ~controls:[]
;;
