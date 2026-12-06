open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Theme = Desktop_theme

type action = Workbench.action

type origin =
  { session_name : string option
  ; return_to_session : unit -> action
  }

type working_copy =
  { name : string
  ; runtime_name : string
  }

let px = Length.px_exn
let pct = Length.percent_exn
let css = Style.create_exn
let key = Key.of_string_exn
let fill color = Background (Background.solid color)
let rgb = Color.rgb_exn

let title
      resources
      ~inset
      ~compact
      ~detail
      ~runtime_selector
      ~file_actions
      ~open_working_copy
  =
  let heading =
    let metadata = Accessibility.create ~role:(Heading 2) () |> Or_error.ok_exn in
    View.with_accessibility (Theme.text ~size:19. ~weight:650 "Studio") metadata
    |> Or_error.ok_exn
  in
  View.row
    ~key:(key "studio-title")
    ~style:
      (css
         [ Width (pct 100.)
         ; Min_height (px 68.)
         ; Padding_top (px (if compact then 9. else 11.))
         ; Padding_bottom (px (if compact then 9. else 11.))
         ; Padding_left (px inset)
         ; Padding_right (px inset)
         ; Align_items Center
         ; Justify_content Space_between
         ; Wrap Wrap
         ; Gap (px 9.)
         ; Border_bottom_width 1.
         ; Border_color Theme.line
         ; fill (rgb 0x20212c)
         ])
    [ View.row
        ~style:(css [ Align_items Center; Gap (px 11.); Min_width (px 0.) ])
        [ View.row
            ~style:
              (css
                 [ Width (px 34.)
                 ; Height (px 34.)
                 ; Radius 8.
                 ; Justify_content Center
                 ; Align_items Center
                 ; Border_width 1.
                 ; Border_color (rgb 0x565071)
                 ; fill (rgb 0x353149)
                 ; Shrink 0.
                 ])
            [ Resources.icon resources Terminal ~size:19. ~color:(Theme.color Accent) () ]
        ; View.column
            ~style:(css [ Min_width (px 0.) ])
            [ heading
            ; View.text
                ~style:
                  (css
                     (Theme.text_style ~size:12. ~weight:500 ~tone:Muted
                      @ [ White_space No_wrap; Text_overflow Ellipsis ]))
                detail
            ]
        ]
    ; View.row
        ~style:
          (css [ Wrap Wrap; Gap (px (if compact then 5. else 7.)); Align_items Center ])
        (Option.to_list runtime_selector
         @ file_actions
         @ (Option.map open_working_copy ~f:(fun on_press ->
              Theme.button ~compact ~kind:Quiet ~label:"Open working copy…" ~on_press ())
            |> Option.to_list))
    ]
;;

let return_link { session_name; return_to_session } =
  let label =
    Option.value_map session_name ~default:"Return to session" ~f:(fun name ->
      "Back to " ^ name)
  in
  let style =
    css
      [ Min_height (px 29.)
      ; Min_width (px 0.)
      ; Max_width (pct 100.)
      ; Justify_content Start
      ; Align_items Center
      ; Border_width 1.
      ; Border_color (rgb 0x252636)
      ; Radius 4.
      ; fill (rgb 0x252636)
      ]
    |> fun style ->
    Style.with_state_exn style Hovered [ fill Theme.raised ]
    |> fun style ->
    Style.with_state_exn style Pressed [ fill (rgb 0x3a384d) ]
    |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
  in
  View.button_with_content
    ~key:(key "studio-return-to-session")
    ~style
    ~accessible_name:label
    ~on_click:return_to_session
    (View.row
       ~style:(css [ Align_items Center; Gap (px 5.); Min_width (px 0.) ])
       [ Theme.text ~size:14. ~weight:600 ~tone:Accent "‹"
       ; View.text
           ~style:
             (css
                (Theme.text_style ~size:11.5 ~weight:600 ~tone:Accent
                 @ [ Min_width (px 0.); White_space No_wrap; Text_overflow Ellipsis ]))
           label
       ])
  |> Or_error.ok_exn
;;

let origin_note = function
  | None -> "Pinned source unavailable. Choose an authorized working copy."
  | Some { name; runtime_name } ->
    sprintf "Pinned source unavailable. Working copy “%s” on %s." name runtime_name
;;

let origin_strip ~inset origin note =
  View.row
    ~key:(key "studio-origin")
    ~style:
      (css
         [ Width (pct 100.)
         ; Padding_left (px inset)
         ; Padding_right (px inset)
         ; Padding_top (px 4.)
         ; Padding_bottom (px 4.)
         ; Min_height (px 37.)
         ; Shrink 0.
         ; Align_items Center
         ; Justify_content Space_between
         ; Wrap Wrap
         ; Column_gap (px 14.)
         ; Row_gap (px 1.)
         ; fill (rgb 0x252636)
         ; Border_bottom_width 1.
         ; Border_color Theme.line
         ])
    (return_link origin
     :: (Option.map note ~f:(fun note ->
           View.text
             ~style:
               (css
                  (Theme.text_style ~size:11. ~weight:500 ~tone:Muted
                   @ [ Min_width (px 0.); Max_width (pct 100.); White_space Normal ]))
             note)
         |> Option.to_list))
;;

let render
      resources
      ~width
      ~title_detail
      ~runtime_selector
      ~file_actions
      ~open_working_copy
      ~origin
      ~origin_note
  =
  let compact = Float.(width <= 510.) in
  let inset = if Float.(width <= 940.) then 14. else 22. in
  View.column
    ~key:(key "studio-header")
    ~style:(css [ Width (pct 100.); Shrink 0. ])
    (title
       resources
       ~inset
       ~compact
       ~detail:title_detail
       ~runtime_selector
       ~file_actions
       ~open_working_copy
     :: Option.to_list
          (Option.map origin ~f:(fun origin -> origin_strip ~inset origin origin_note)))
;;
