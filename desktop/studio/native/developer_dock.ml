open! Core
open Gpuio
open Dock_style
module Theme = Ochat_desktop_ui.Desktop_theme
module Resources = Ochat_desktop_ui.Resources

module Panel = struct
  type t =
    | Problems
    | Testing
    | Traces
    | Repl
  [@@deriving enumerate, equal, sexp_of]

  let label = function
    | Problems -> "Problems"
    | Testing -> "Testing"
    | Traces -> "Traces"
    | Repl -> "REPL"
  ;;

  let id t = Choice.Id.of_string (label t) |> Or_error.ok_exn

  let accent = function
    | Problems -> problems
    | Testing -> testing
    | Traces -> traces
    | Repl -> repl
  ;;

  let icon : t -> Resources.Icon.t = function
    | Problems -> Circle_alert
    | Testing -> Flask_conical
    | Traces -> Activity
    | Repl -> Terminal
  ;;
end

let tab_style (panel : Panel.t) =
  let accent = Panel.accent panel in
  let fade =
    Background.linear_gradient
      ~angle:180.
      ~from:(opacity accent 0., 0.)
      ~to_:(opacity accent 0.10, 0.95)
    |> Or_error.ok_exn
  in
  style (Theme.text_style ~size:12. ~weight:550 ~tone:Muted)
  |> fun base ->
  Style.with_state_exn base Hovered [ fill (Color.rgb_exn 0x292e3a) ]
  |> fun hovered ->
  Style.with_state_exn
    hovered
    Selected
    [ Background fade
    ; Border_bottom_width 2.
    ; Border_color accent
    ; Foreground (Theme.color Primary)
    ]
;;

let tab_strip_height = 42.

let header_with_count
      ~problems_count
      ~width
      ~selected
      ~expanded
      ~available
      ~resources
      ~on_select
      ~on_toggle
  =
  let compact = Float.(width <= 570.) in
  let choice panel =
    Choice.create
      ~id:(Panel.id panel)
      ~label:(Panel.label panel)
      ~disabled:(not (available panel))
      ()
    |> Or_error.ok_exn
  in
  let options =
    List.map Panel.all ~f:choice |> Choice.Collection.create |> Or_error.ok_exn
  in
  let config =
    Choice.Config.create
      ~label:"Developer tools"
      ~options
      ~selected:(Some (Panel.id selected))
      ()
    |> Or_error.ok_exn
  in
  let appearance =
    Tab_bar.Appearance.create
      ~variant:Underline
      ~height:41.
      ~gap:(if compact then 5. else 2.)
      ~padding:(if compact then 7. else 12.)
      ~item_styles:(List.map Panel.all ~f:(fun panel -> Panel.id panel, tab_style panel))
      ()
    |> Or_error.ok_exn
  in
  let content =
    List.map Panel.all ~f:(fun panel ->
      let active = Panel.equal selected panel in
      let accent = Panel.accent panel in
      let color = if active then accent else opacity accent 0.75 in
      let tone : Theme.tone = if active then Primary else Muted in
      let count =
        match panel, problems_count with
        | Problems, Some count ->
          [ View.column
              ~style:
                (style
                   [ Min_width (px 17.)
                   ; Padding_left (px 4.)
                   ; Padding_right (px 4.)
                   ; Padding_top (px 2.)
                   ; Padding_bottom (px 2.)
                   ; Align_items Center
                   ; Radius 4.
                   ; fill (Color.rgb_exn 0x303544)
                   ])
              [ Theme.mono ~size:10. ~tone count ]
          ]
        | _ -> []
      in
      let label =
        View.row
          ~style:(style [ Align_items Center; Gap (px 7.) ])
          ((if Float.(width <= 420.)
            then []
            else [ Resources.icon resources (Panel.icon panel) ~size:15. ~color () ])
           @ (Theme.text ~size:12. ~weight:550 ~tone (Panel.label panel) :: count))
      in
      Panel.id panel, View.Tab_content.create ~label:(Custom label) () |> Or_error.ok_exn)
  in
  let tabs =
    View.tab_bar_with_content
      ~key:(key "developer-dock-tabs")
      ~appearance
      ~config
      ~content
      ~on_select:(fun id ->
        List.find Panel.all ~f:(fun panel -> Choice.Id.equal (Panel.id panel) id)
        |> Option.value ~default:selected
        |> on_select)
      ()
    |> Or_error.ok_exn
  in
  let toggle =
    View.button
      ~key:(key "developer-dock-toggle")
      ~style:(Theme.button_style ~kind:Quiet ~compact:false)
      ~accessible_name:
        (if expanded then "Hide developer panel" else "Open developer panel")
      ~on_click:on_toggle
      (if expanded then "⌄" else "⌃")
  in
  let inset = if compact then 5. else 10. in
  View.tab_bar_frame
    ~style:
      (style
         [ Height (px tab_strip_height)
         ; Shrink 0.
         ; Padding_left (px inset)
         ; Padding_right (px inset)
         ; fill strip
         ; Border_bottom_width 1.
         ; Border_color line
         ])
    ~suffix:toggle
    tabs
  |> Or_error.ok_exn
;;

let header ~width ~selected ~expanded ~available ~resources ~on_select ~on_toggle =
  header_with_count
    ~problems_count:None
    ~width
    ~selected
    ~expanded
    ~available
    ~resources
    ~on_select
    ~on_toggle
;;

let short_window ~window_height = Float.(window_height <= 700.)

let height ~selected ~width ~window_height =
  let minimum, fraction, maximum =
    if Panel.equal selected Repl
    then if Float.(width <= 570.) then 260., 0.36, 280. else 218., 0.36, 296.
    else if short_window ~window_height
    then 182., 0.32, 230.
    else 198., 0.30, 268.
  in
  Float.clamp_exn (fraction *. window_height) ~min:minimum ~max:maximum
;;

let render_with_count
      ~problems_count
      ~selected
      ~expanded
      ~width
      ~window_height
      ~available
      ~content
      ~resources
      ~on_select
      ~on_toggle
  =
  let height =
    if expanded then height ~selected ~width ~window_height else tab_strip_height
  in
  let header =
    header_with_count
      ~problems_count
      ~width
      ~selected
      ~expanded
      ~available
      ~resources
      ~on_select
      ~on_toggle
  in
  let children = if expanded then [ header; content ] else [ header ] in
  View.column
    ~key:(key "developer-dock")
    ~style:
      (style
         [ Height (px height)
         ; Shrink (if expanded then 1. else 0.)
         ; Min_height (px tab_strip_height)
         ; Min_width (px 0.)
         ])
    children
;;

let render
      ~selected
      ~expanded
      ~width
      ~window_height
      ~available
      ~content
      ~resources
      ~on_select
      ~on_toggle
  =
  render_with_count
    ~problems_count:None
    ~selected
    ~expanded
    ~width
    ~window_height
    ~available
    ~content
    ~resources
    ~on_select
    ~on_toggle
;;
