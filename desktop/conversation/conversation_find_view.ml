open! Core
open Gpuio
module Workbench = Ochat_desktop_ui.Workbench
module Resources = Ochat_desktop_ui.Resources
module Theme = Ochat_desktop_ui.Desktop_theme

type result =
  { page : Agent_client.Session_handle.history_page
  ; hit : Conversation_find.hit
  ; fragment : Conversation_find.fragment
  }

type bar =
  { input : style:Style.t -> Workbench.action View.t
  ; status : string
  ; advance : (string * (unit -> Workbench.action)) option
  ; close : unit -> Workbench.action
  ; result : result option
  }

type t =
  { open_ : unit -> Workbench.action
  ; focus_return : int
  ; bar : bar option
  }

let px = Length.px_exn
let key = Key.of_string_exn
let style = Style.create_exn

let quiet_control_style =
  Style.merge
    [ Theme.button_style ~kind:Quiet ~compact:true
    ; style
        [ Min_height (px 28.)
        ; Height (px 28.)
        ; Align_items Center
        ; Justify_content Center
        ]
    ]
;;

let icon_control label ?(disabled = false) ~on_click icon =
  View.button_with_content
    ~key:(key label)
    ~accessible_name:label
    ~disabled
    ~style:
      (Style.merge
         [ quiet_control_style
         ; style [ Width (px 28.); Min_width (px 28.); Padding (px 0.) ]
         ])
    ~on_click
    icon
  |> Or_error.ok_exn
;;

let glyph resources icon =
  Resources.icon resources icon ~size:14. ~color:(Theme.color Secondary) ()
;;

let trigger t ~width ~inspector ~resources =
  let offset =
    if Float.(width <= 540.) then 10. else if Float.(width <= 760.) then 15. else 23.
  in
  let offset = if inspector then offset +. 35. else offset in
  let action = Option.value_map t.bar ~default:t.open_ ~f:(fun bar -> bar.close) in
  View.focus_scope
    ~key:(key (sprintf "find-trigger-%d" t.focus_return))
    ~config:(Focus_scope.create ~auto_focus:(t.focus_return > 0) ~restore_focus:false ())
    ~style:
      (style
         [ Position Absolute
         ; Right (px offset)
         ; Top (px (if Float.(width <= 440.) then 39. else 22.))
         ; Width (px 28.)
         ; Height (px 28.)
         ])
    [ icon_control "Find in conversation" ~on_click:action (glyph resources Search) ]
;;

let render t ~resources =
  let contents =
    [ Resources.icon resources Search ~size:14. ~color:(Theme.color Muted) ()
    ; t.input
        ~style:
          (style
             (Theme.text_style ~size:13. ~weight:500 ~tone:Primary
              @ [ Grow 1.
                ; Min_width (px 115.)
                ; Max_width (px 360.)
                ; Height (px 28.)
                ; Padding_left (px 8.)
                ; Padding_right (px 8.)
                ; Radius 5.
                ; Background (Background.solid Theme.panel)
                ; Border_width 1.
                ; Border_color Theme.line
                ])
           |> fun style ->
           Style.with_state_exn
             style
             Focused
             [ Border_width 2.; Border_color Theme.focus ])
    ]
    @ Option.to_list
        (Option.some_if
           (not (String.is_empty t.status))
           (Theme.text ~size:11.5 ~tone:Muted t.status))
    @ [ (match t.advance with
         | Some (label, on_click) when not (String.equal label "Next match") ->
           View.button ~style:quiet_control_style ~on_click label
         | action ->
           icon_control
             "Next match"
             ~disabled:(Option.is_none action)
             ~on_click:
               (Option.value_map action ~default:(fun () -> Bonsai.Effect.Ignore) ~f:snd)
             (Theme.text ~size:15. ~tone:Secondary "↓"))
      ; icon_control "Close find" ~on_click:t.close (glyph resources Close)
      ]
  in
  View.focus_scope
    ~key:(key "conversation-find")
    ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:false ())
    ~style:
      (style
         [ Direction Row
         ; Wrap Wrap
         ; Align_items Center
         ; Gap (px 8.)
         ; Shrink 0.
         ; Min_width (px 0.)
         ; Padding_top (px 6.)
         ; Padding_bottom (px 6.)
         ; Padding_left (px 15.)
         ; Padding_right (px 15.)
         ; Border_bottom_width 1.
         ; Border_color Theme.line
         ])
    contents
;;
