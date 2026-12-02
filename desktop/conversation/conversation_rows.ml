open! Core
open Gpuio
module Theme = Ochat_desktop_ui.Desktop_theme
module Resources = Ochat_desktop_ui.Resources
module Transcript = Transcript_view
module Markup = Transcript_markdown.Markdown_fences

let px = Length.px_exn
let rgb = Color.rgb_exn
let key = Key.of_string_exn
let style = Style.create_exn
let fill color = Style.Property.Background (Background.solid color)

let preview text ~bytes =
  if String.length text <= bytes
  then text, false
  else (
    let rec boundary index =
      if Char.to_int text.[index] land 0xc0 = 0x80 then boundary (index - 1) else index
    in
    String.prefix text (boundary bytes), true)
;;

let prose_style ~size ~weight =
  style
    (Theme.text_style ~size ~weight ~tone:Primary
     @ [ User_select true
       ; Foreground (rgb 0xf2f0f9)
       ; Line_height (Length.percent_exn 160.)
       ])
;;

let selectable ?(weight = 500) ~size value =
  let text =
    if String.Utf8.is_valid value then value else "Text unavailable in this view"
  in
  View.text ~style:(prose_style ~size ~weight) text
;;

let code ?language value =
  let value = if String.Utf8.is_valid value then value else "Non-text tool output" in
  let caption =
    Option.map language ~f:(fun language ->
      let name, _ = preview language ~bytes:48 in
      View.row
        ~style:(style [ Padding (px 6.); Padding_left (px 10.); fill Theme.panel ])
        [ Theme.mono ~size:11. name ])
  in
  let contents =
    Code_excerpt.view
      ~style:
        (style
           (Theme.mono_style ~size:12. ~weight:500 ~tone:Primary
            @ [ User_select true
              ; White_space No_wrap
              ; Padding_top (px 8.)
              ; Padding_bottom (px 8.)
              ; Padding_left (px 10.)
              ; Padding_right (px 10.)
              ]))
      ~language
      value
  in
  View.column
    ~style:
      (style
         [ Min_width (px 0.)
         ; Max_height (px 220.)
         ; Overflow_y Scroll
         ; Overflow_x Scroll
         ; fill Theme.canvas
         ; Border_color Theme.line
         ; Border_width 1.
         ; Radius 7.
         ])
    (Option.to_list caption @ [ contents ])
;;

type inline =
  | Plain of string
  | Strong of string
  | Literal of string

let strong_parts text =
  let rec find index =
    match String.substr_index text ~pos:index ~pattern:"**" with
    | Some marker when marker > 0 && Char.equal text.[marker - 1] '\\' -> find (marker + 2)
    | marker -> marker
  in
  let rec loop index count acc =
    match find index with
    | Some start when count < 12 ->
      (match find (start + 2) with
       | Some stop when stop > start + 2 ->
         let acc =
           if start > index
           then Plain (String.sub text ~pos:index ~len:(start - index)) :: acc
           else acc
         in
         let strong = String.sub text ~pos:(start + 2) ~len:(stop - start - 2) in
         loop (stop + 2) (count + 1) (Strong strong :: acc)
       | _ -> List.rev (Plain (String.drop_prefix text index) :: acc))
    | _ -> List.rev (Plain (String.drop_prefix text index) :: acc)
  in
  loop 0 0 []
;;

let inline_prose ~size value =
  let parts =
    Markup.split_inline value
    |> List.concat_map ~f:(function
      | Inline_text text -> strong_parts text
      | Inline_code code -> [ Literal code ])
  in
  match parts with
  | [ Plain text ] -> selectable ~size text
  | _ when List.length parts > 36 -> selectable ~size value
  | parts ->
    View.row
      ~style:(style [ Wrap Wrap; Align_items Center; Min_width (px 0.) ])
      (List.map parts ~f:(function
         | Plain text -> selectable ~size text
         | Strong text -> selectable ~size ~weight:670 text
         | Literal code ->
           View.text
             ~style:
               (style
                  (Theme.mono_style ~size:(size *. 0.87) ~weight:510 ~tone:Accent
                   @ [ User_select true
                     ; fill (rgb 0x36374e)
                     ; Border_width 1.
                     ; Border_color (rgb 0x52516f)
                     ; Radius 4.
                     ; Padding_left (px 4.)
                     ; Padding_right (px 4.)
                     ]))
             code))
;;

let prose_block ~size value =
  match String.split_lines value with
  | [] -> []
  | lines ->
    let flush acc body =
      if List.is_empty body
      then acc
      else inline_prose ~size (String.concat ~sep:"\n" (List.rev body)) :: acc
    in
    let acc, body =
      List.fold lines ~init:([], []) ~f:(fun (acc, body) line ->
        let heading =
          List.find
            [ "# ", 17.; "## ", 15.; "### ", 15. ]
            ~f:(fun (prefix, _) -> String.is_prefix line ~prefix)
        in
        match heading with
        | Some (prefix, size) ->
          let heading = String.drop_prefix line (String.length prefix) in
          selectable ~size ~weight:670 heading :: flush acc body, []
        | None when String.is_empty (String.strip line) -> flush acc body, []
        | None when String.is_prefix line ~prefix:"- " ->
          let list_item =
            View.row
              ~style:(style [ Gap (px 8.); Padding_left (px 16.); Min_width (px 0.) ])
              [ Theme.text ~size ~tone:Accent "•"
              ; inline_prose ~size (String.drop_prefix line 2)
              ]
          in
          list_item :: flush acc body, []
        | None -> acc, line :: body)
    in
    List.rev (flush acc body)
;;

let text_parts ~assistant ~size value =
  let value, clipped = preview value ~bytes:12_288 in
  let contents =
    if (not assistant) || clipped || String.count value ~f:(Char.equal '\n') > 120
    then [ selectable ~size value ]
    else
      List.concat_map (Markup.split value) ~f:(function
        | Text text -> prose_block ~size text
        | Code_block { lang; code = body } -> [ code ?language:lang body ])
      |> fun views -> if List.is_empty views then [ selectable ~size value ] else views
  in
  if clipped
  then contents @ [ Theme.text ~size:12. ~tone:Muted "Message preview is limited." ]
  else contents
;;

let message ~resources ~agent ~compact ~author ~parts ~edited ~incomplete =
  let user = History_entry.Payload.Role.equal author User in
  let assistant = History_entry.Payload.Role.equal author Assistant in
  let label =
    match author with
    | User -> "You"
    | Assistant -> agent
    | Developer -> "Developer"
    | System -> "System"
    | Tool -> "Tool"
  in
  let avatar_size = if compact then 26. else 32. in
  let avatar =
    View.row
      ~style:
        (style
           [ Width (px avatar_size)
           ; Height (px avatar_size)
           ; Shrink 0.
           ; Align_items Center
           ; Justify_content Center
           ; Radius (if user then avatar_size /. 2. else 9.)
           ; fill (if user then rgb 0x2a303d else rgb 0x36374e)
           ; Border_width 1.
           ; Border_color (if user then rgb 0x4d576b else rgb 0x565475)
           ])
      [ Resources.icon
          resources
          (if user then User_round else Bot)
          ~size:15.
          ~color:(if user then rgb 0x9fc6e2 else Theme.color Accent)
          ()
      ]
  in
  let identity =
    View.row
      ~style:(style [ Min_height (px 25.); Align_items Center; Gap (px 8.) ])
      ([ Theme.text ~size:13. ~weight:660 label ]
       @ Option.to_list
           (Option.some_if edited (Theme.text ~size:11.5 ~tone:Muted "Edited")))
  in
  let size = if compact then 14. else 14.5 in
  let parts =
    let visible = List.take parts 12 in
    List.concat_map visible ~f:(function
      | Transcript.Text value -> text_parts ~assistant ~size value
      | Unavailable label -> [ Theme.text ~size:12. ~tone:Muted label ])
    @ Option.to_list
        (Option.some_if
           (List.length parts > 12)
           (Theme.text ~size:12. ~tone:Muted "Additional parts are outside this preview."))
  in
  let content_style =
    [ Style.Property.Gap (px (if assistant then 10. else 5.)); Min_width (px 0.) ]
    @
    if user
    then
      [ fill (rgb 0x222432)
      ; Border_color (rgb 0x4b4b66)
      ; Border_width 1.
      ; Radius 12.
      ; Padding_top (px 10.)
      ; Padding_bottom (px 10.)
      ; Padding_left (px 13.)
      ; Padding_right (px 13.)
      ]
    else []
  in
  let parts =
    if incomplete
    then Theme.text ~size:12. ~tone:Attention "Earlier response text unavailable" :: parts
    else parts
  in
  View.row
    ~style:(style [ Gap (px (if compact then 8. else 12.)); Align_items Start ])
    [ avatar
    ; View.column
        ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 4.) ])
        [ identity; View.column ~style:(style content_style) parts ]
    ]
;;

let tool ~resources ~expanded ~toggle (tool : Transcript.tool) =
  let label, tone =
    match tool.status with
    | Awaiting_result -> "Awaiting result", Theme.Muted
    | Running -> "Running", Accent
    | Result_received -> "Result received", Secondary
    | Returned -> "Completed", Success
    | Failed -> "Failed", Danger
    | Cancelled -> "Cancelled", Attention
    | Outcome_unavailable -> "Outcome unavailable", Muted
  in
  let name, _ = preview tool.name ~bytes:128 in
  let column_label text = Theme.text ~size:12.5 ~weight:610 ~tone:Secondary text in
  let tool_payload ?language value =
    let text, clipped = preview value ~bytes:8192 in
    code ?language text
    :: Option.to_list
         (Option.some_if
            clipped
            (Theme.text ~size:12. ~tone:Muted "Tool preview is limited."))
  in
  let details =
    Option.value_map tool.arguments ~default:[] ~f:(fun arguments ->
      column_label "Arguments" :: tool_payload ~language:"Input" arguments)
    @
    match tool.results with
    | [] -> [ Theme.text ~size:12. ~tone:Muted "Tool result unavailable" ]
    | results ->
      column_label "Result"
      :: List.concat_map (List.take results 8) ~f:(function
        | Transcript.Text value -> tool_payload value
        | Unavailable text -> [ Theme.text ~size:12. ~tone:Muted text ])
  in
  let trigger =
    Theme.button
      ~kind:Quiet
      ~label:((if expanded then "⌄ " else "› ") ^ name)
      ~on_press:toggle
      ()
  in
  let disclosure =
    View.disclosure_with_header
      ~label:(name ^ " tool detail")
      ~expanded
      ~hidden:Unmount
      ~header_style:
        (style
           [ Padding_left (px 8.)
           ; Padding_right (px 10.)
           ; Align_items Center
           ; Wrap Wrap
           ; Justify_content Space_between
           ])
      ~panel_style:
        (style
           [ Padding (px 12.); Gap (px 7.); Border_top_width 1.; Border_color Theme.line ])
      ~header:[ Theme.text ~size:11.5 ~tone label ]
      ~trigger
      (if expanded then details else [])
    |> Or_error.ok_exn
  in
  View.column
    ~style:
      (style
         [ fill (rgb 0x1c1e2a); Radius 10.; Border_width 1.; Border_color Theme.line ])
    [ View.row
        ~style:
          (style
             [ fill (rgb 0x222433)
             ; Align_items Center
             ; Gap (px 7.)
             ; Padding (px 7.)
             ; Padding_left (px 11.)
             ; Border_bottom_width 1.
             ; Border_color Theme.line
             ])
        [ Resources.icon resources Terminal ~size:14. ~color:(Theme.color Accent) ()
        ; Theme.text ~size:12.5 ~weight:610 "Tool activity"
        ]
    ; disclosure
    ]
;;

let render ~resources ~agent ~compact ~expanded ~toggle (row : Transcript.row) =
  let body =
    match row.content with
    | Message { author; parts; edited; incomplete } ->
      message ~resources ~agent ~compact ~author ~parts ~edited ~incomplete
    | Tool value -> tool ~resources ~expanded ~toggle value
    | Notice text -> Theme.text ~size:12. ~tone:Muted text
  in
  View.column
    ~key:(key row.key)
    ~style:
      (style [ Min_width (px 0.); Padding_bottom (px (if compact then 19. else 25.)) ])
    [ body ]
;;
