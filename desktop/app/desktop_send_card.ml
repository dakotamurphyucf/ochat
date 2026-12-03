open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn

type status =
  | Unknown
  | Processing
  | Missing
  | Unavailable
  | Set_aside
  | Accepted
  | Rejected of string

let presentation : status -> string * string * Theme.tone = function
  | Unknown ->
    ( "Send outcome unknown"
    , "The reply was lost. Check the original receipt before sending again."
    , Attention )
  | Processing ->
    ( "Host is processing the message"
    , "The host has the original request. Check its receipt again for the result."
    , Accent )
  | Missing ->
    "No receipt found", "The host may have processed the original message.", Attention
  | Unavailable ->
    ( "Receipt currently unavailable"
    , "The original message outcome is still unknown."
    , Attention )
  | Set_aside ->
    ( "Original message set aside"
    , "Its outcome remains unknown and the receipt stays available to check. Future \
       sends use a separate request."
    , Attention )
  | Accepted ->
    ( "Message accepted"
    , "The host recorded the original message in this conversation."
    , Success )
  | Rejected reason -> "Message rejected", reason, Danger
;;

let view ~status ~host ~request ~text ~expanded ~toggle ~actions =
  let title, consequence, tone = presentation status in
  let wrapped ?(weight = 500) size tone text =
    View.text
      ~style:
        (style
           (Theme.text_style ~size ~weight ~tone
            @ [ White_space Normal; Min_width (px 0.) ]))
      text
  in
  let field label (typography : Style.Property.t list) value =
    View.row
      ~style:(style [ Align_items Start; Gap (px 8.) ])
      [ View.text
          ~style:
            (style
               (Theme.text_style ~size:12. ~weight:500 ~tone:Secondary
                @ [ Width (px 56.); Shrink 0. ]))
          label
      ; View.text
          ~style:
            (style
               (typography
                @ [ Grow 1.
                  ; Shrink 1.
                  ; Min_width (px 0.)
                  ; White_space Normal
                  ; Text_align Right
                  ]))
          value
      ]
  in
  let buttons =
    List.map actions ~f:(fun (label, on_press) -> Theme.button ~label ~on_press ())
  in
  View.column
    ~style:
      (style
         [ Min_width (px 0.)
         ; Gap (px 7.)
         ; Padding (px 10.)
         ; Radius 8.
         ; Background (Background.solid Theme.canvas)
         ; Border_width 1.
         ; Border_color Theme.line
         ])
    ([ View.column
         ~style:(style [ Min_width (px 0.); Gap (px 2.) ])
         [ wrapped ~weight:650 13. tone title; wrapped 12. Secondary consequence ]
     ; field "Host" (Theme.text_style ~size:12. ~weight:500 ~tone:Primary) host
     ]
     @ Option.to_list
         (Option.map request ~f:(fun key ->
            field "Request" (Theme.mono_style ~size:11.5 ~weight:500 ~tone:Primary) key))
     @ [ View.disclosure
           ~trigger_style:(Theme.button_style ~kind:Quiet ~compact:false)
           ~panel_style:(style [ Min_width (px 0.); Padding (px 8.) ])
           ~label:"Original message"
           ~expanded
           ~hidden:Unmount
           ~on_toggle:toggle
           (if expanded then [ wrapped 13. Primary text ] else [])
       ; View.row ~style:(style [ Wrap Wrap; Gap (px 5.) ]) buttons
       ])
;;
