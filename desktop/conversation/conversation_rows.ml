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
      if index > 0 && Char.to_int text.[index] land 0xc0 = 0x80
      then boundary (index - 1)
      else index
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

let compact_prose ~size parts =
  let buffer = Buffer.create 128 in
  let spans =
    List.filter_map parts ~f:(fun part ->
      let text, tone =
        match part with
        | Plain text -> text, None
        | Strong text -> text, Some Theme.Primary
        | Literal text -> text, Some Theme.Accent
      in
      let start_byte = Buffer.length buffer in
      Buffer.add_string buffer text;
      Option.bind tone ~f:(fun tone ->
        Text_content.Span.create
          ~start_byte
          ~end_byte:(Buffer.length buffer)
          ~foreground:(Theme.color tone)
        |> Result.ok))
  in
  let text = Buffer.contents buffer in
  let style = prose_style ~size ~weight:500 in
  match Text_content.create ~spans text with
  | Ok content -> View.styled_text ~style content
  | Error _ -> View.text ~style text
;;

let inline_prose ~compact ~size value =
  let parts =
    Markup.split_inline value
    |> List.concat_map ~f:(function
      | Inline_text text -> strong_parts text
      | Inline_code code -> [ Literal code ])
  in
  match parts with
  | [ Plain text ] -> selectable ~size text
  | _ when List.length parts > 36 -> selectable ~size value
  | parts when compact -> compact_prose ~size parts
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

let prose_block ~compact ~size value =
  match String.split_lines value with
  | [] -> []
  | lines ->
    let flush acc body =
      if List.is_empty body
      then acc
      else inline_prose ~compact ~size (String.concat ~sep:"\n" (List.rev body)) :: acc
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
              ; inline_prose ~compact ~size (String.drop_prefix line 2)
              ]
          in
          list_item :: flush acc body, []
        | None -> acc, line :: body)
    in
    List.rev (flush acc body)
;;

let text_parts ~assistant ~compact ~size value =
  let value, clipped = preview value ~bytes:12_288 in
  let contents =
    if
      (not (String.Utf8.is_valid value))
      || (not assistant)
      || clipped
      || String.count value ~f:(function
           | '\r' | '\n' -> true
           | _ -> false)
         > 120
    then [ selectable ~size value ]
    else
      List.concat_map (Markup.split value) ~f:(function
        | Text text -> prose_block ~compact ~size text
        | Code_block { lang; code = body } -> [ code ?language:lang body ])
      |> fun views -> if List.is_empty views then [ selectable ~size value ] else views
  in
  if clipped
  then contents @ [ Theme.text ~size:12. ~tone:Muted "Message preview is limited." ]
  else contents
;;

let matching_part ~size (fragment : Conversation_find.fragment) =
  let fragment_text text =
    if String.is_empty text then [] else [ selectable ~size text ]
  in
  let mark =
    View.text
      ~style:
        (style
           (Theme.text_style ~size ~weight:630 ~tone:Primary
            @ [ Background (Background.solid (rgb 0x67471f))
              ; Foreground (rgb 0xffd28b)
              ; Radius 3.
              ; User_select true
              ]))
      fragment.matched
  in
  let before = (if fragment.clipped_before then "…" else "") ^ fragment.before in
  let after = fragment.after ^ if fragment.clipped_after then "…" else "" in
  View.row
    ~style:(style [ Wrap Wrap; Min_width (px 0.); Align_items Center ])
    (fragment_text before @ [ mark ] @ fragment_text after)
;;

let message
      ~copy
      ~edit
      ~match_fragment
      ~resources
      ~agent
      ~compact
      ~author
      ~parts
      ~edited
      ~incomplete
  =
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
  let context_label action =
    match parts with
    | Transcript_view.Text text :: _ ->
      let excerpt, _ = preview text ~bytes:64 in
      let excerpt =
        String.map excerpt ~f:(function
          | '\n' | '\r' | '\t' -> ' '
          | char -> char)
        |> String.strip
      in
      if String.is_empty excerpt then action else action ^ ": " ^ excerpt
    | _ -> action
  in
  let action identity label icon =
    Option.map ~f:(fun on_click ->
      View.button_with_content
        ~key:(key identity)
        ~accessible_name:(context_label label)
        ~style:(Theme.button_style ~kind:Quiet ~compact)
        ~on_click
        (Resources.icon resources icon ~size:14. ~color:(Theme.color Secondary) ())
      |> Or_error.ok_exn)
  in
  let actions =
    match
      List.filter_opt
        [ action "copy-to-draft" "Copy message to draft" Copy copy
        ; action "edit-saved-message" "Edit saved message" Pencil edit
        ]
    with
    | [] -> None
    | actions ->
      View.row_action_strip
        ~key:(key "message-actions")
        ~style:(style [ Grow 1.; Align_items Center; Justify_content End ])
        actions
      |> Or_error.ok_exn
      |> Some
  in
  let identity =
    View.row
      ~style:(style [ Min_height (px 25.); Align_items Center; Gap (px 8.) ])
      ([ Theme.text ~size:13. ~weight:660 label ]
       @ Option.to_list
           (Option.some_if edited (Theme.text ~size:11.5 ~tone:Muted "Edited"))
       @ Option.to_list actions)
  in
  let size = if compact then 14. else 14.5 in
  let parts =
    let visible = List.take parts 12 in
    let displayed =
      List.concat_mapi visible ~f:(fun part body ->
        match match_fragment, body with
        | Some (index, fragment), Transcript.Text _ when Int.equal index part ->
          [ matching_part ~size fragment ]
        | _, Transcript.Text value -> text_parts ~assistant ~compact ~size value
        | _, Unavailable label -> [ Theme.text ~size:12. ~tone:Muted label ])
    in
    let beyond_preview =
      Option.bind match_fragment ~f:(fun (index, fragment) ->
        Option.some_if (index >= List.length visible) (matching_part ~size fragment))
    in
    displayed
    @ Option.to_list beyond_preview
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
  let row =
    View.row
      ~key:(key "message")
      ~style:(style [ Gap (px (if compact then 8. else 12.)); Align_items Start ])
      [ avatar
      ; View.column
          ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 4.) ])
          [ identity; View.column ~style:(style content_style) parts ]
      ]
  in
  match actions with
  | None -> row
  | Some _ -> View.with_row_actions row ~reveal:Hover_or_focus |> Or_error.ok_exn
;;

let tool_target name arguments =
  if not (List.mem [ "read_file"; "read_directory" ] name ~equal:String.equal)
  then None
  else
    Option.bind arguments ~f:(fun value ->
      if String.length value > 2048
      then None
      else (
        match Or_error.try_with (fun () -> Jsonaf.of_string value) with
        | Ok (`Object fields) ->
          (match List.Assoc.find fields "file" ~equal:String.equal with
           | Some (`String path) when String.Utf8.is_valid path -> Some path
           | _ -> None)
        | Ok _ | Error _ -> None))
;;

let tool ~resources ~compact ~expanded ~toggle (tool : Transcript.tool) =
  let status_label, tone, outcome_icon =
    match tool.status with
    | Awaiting_result -> "Awaiting result", Theme.Muted, None
    | Running -> "Running", Accent, Some Resources.Icon.Activity
    | Result_received -> "Result received", Secondary, None
    | Returned -> "Completed", Success, Some Circle_check
    | Failed -> "Failed", Danger, Some Circle_x
    | Cancelled -> "Cancelled", Attention, Some Circle_minus
    | Outcome_unavailable -> "Outcome unavailable", Muted, None
  in
  let name, _ = preview tool.name ~bytes:256 in
  let name = if String.Utf8.is_valid name then name else "Tool call" in
  let target = tool_target tool.name tool.arguments in
  let column_label text = Theme.text ~size:12.5 ~weight:610 ~tone:Secondary text in
  let tool_payload ?language value =
    let text, clipped = preview value ~bytes:8192 in
    code ?language text
    :: Option.to_list
         (Option.some_if
            clipped
            (Theme.text ~size:12. ~tone:Muted "Tool preview is limited."))
  in
  let details () =
    Option.value_map tool.arguments ~default:[] ~f:(fun arguments ->
      let language =
        if String.is_prefix (String.lstrip arguments) ~prefix:"{" then "JSON" else "Input"
      in
      column_label "Arguments" :: tool_payload ~language arguments)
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
    let size = if compact then 10.5 else 11.5 in
    let label = (if expanded then "⌄ " else "› ") ^ name in
    let details_label =
      Option.value_map target ~default:(name ^ " tool detail") ~f:(fun target ->
        let target, _ = preview target ~bytes:640 in
        name ^ " tool detail, " ^ target)
    in
    let accessible_name = details_label ^ ", " ^ status_label in
    let properties =
      Theme.mono_style ~size ~weight:500 ~tone:Accent
      @ [ Style.Property.Min_height (px 34.)
        ; Min_width (px 0.)
        ; Padding_left (px 2.)
        ; Padding_right (px 3.)
        ; White_space No_wrap
        ; Text_overflow Ellipsis
        ]
    in
    View.button
      ~style:
        (Style.merge [ Theme.button_style ~kind:Quiet ~compact:false; style properties ])
      ~accessible_name
      ~on_click:toggle
      label
  in
  let trailing =
    let status =
      View.row
        ~style:(style [ Shrink 0.; Align_items Center; Gap (px 4.) ])
        (Option.to_list
           (Option.map outcome_icon ~f:(fun icon ->
              Resources.icon resources icon ~size:13. ~color:(Theme.color tone) ()))
         @ [ Theme.text ~size:(if compact then 10.5 else 11.5) ~tone status_label ])
    in
    let target =
      let text = Option.value target ~default:"" in
      View.text
        ~style:
          (style
             (Theme.text_style ~size:11.5 ~weight:500 ~tone:Muted
              @ [ Grow 1.
                ; Min_width (px 0.)
                ; White_space No_wrap
                ; Text_overflow Ellipsis
                ]))
        text
    in
    View.row
      ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 8.); Align_items Center ])
      [ target; status ]
  in
  View.disclosure_with_header
    ~label:(name ^ " tool detail")
    ~expanded
    ~hidden:Unmount
    ~header_style:
      (style
         [ Direction Row_reverse
         ; Padding_left (px (if compact then 5. else 9.))
         ; Padding_right (px (if compact then 6. else 11.))
         ; Align_items Center
         ; Gap (px (if compact then 4. else 8.))
         ; Border_top_width 1.
         ; Border_color Theme.line
         ])
    ~panel_style:
      (style
         [ Padding (px 12.); Gap (px 7.); Border_top_width 1.; Border_color Theme.line ])
    ~header:[ trailing ]
    ~trigger
    (if expanded then details () else [])
  |> Or_error.ok_exn
;;

let container ~compact ~key:identity contents =
  View.column
    ~key:(key identity)
    ~style:
      (style [ Min_width (px 0.); Padding_bottom (px (if compact then 19. else 25.)) ])
    [ contents ]
;;

let tool_group ~resources ~compact ~expanded ~toggle first rest =
  let calls = first :: rest in
  let count = List.length calls in
  let card =
    View.column
      ~style:
        (style
           [ fill (rgb 0x1c1e2a)
           ; Radius 10.
           ; Border_width 1.
           ; Border_color Theme.line
           ; Margin_left (px (if compact then 34. else 44.))
           ; Min_width (px 0.)
           ])
      (View.row
         ~style:
           (style
              [ fill (rgb 0x222433)
              ; Align_items Center
              ; Gap (px 7.)
              ; Padding (px 7.)
              ; Padding_left (px 11.)
              ; Padding_right (px 11.)
              ])
         [ Resources.icon resources Terminal ~size:14. ~color:(Theme.color Accent) ()
         ; View.column
             ~style:(style [ Grow 1.; Min_width (px 0.) ])
             [ Theme.text ~size:12.5 ~weight:610 "Tool activity" ]
         ; Theme.text
             ~size:11.5
             ~tone:Muted
             (sprintf "%d %s" count (if count = 1 then "call" else "calls"))
         ]
       :: List.map calls ~f:(fun (identity, value) ->
         View.column
           ~key:(key ("tool-" ^ identity))
           [ tool
               ~resources
               ~compact
               ~expanded:(expanded identity)
               ~toggle:(fun () -> toggle identity)
               value
           ]))
  in
  container ~compact ~key:(fst first) card
;;

let rows ~copy ~edit ~match_fragment ~resources ~agent ~compact ~expanded ~toggle entries =
  let rec group acc = function
    | [] -> List.rev acc
    | ({ key = identity; content = Message { author; parts; edited; incomplete } } :
        Transcript.row)
      :: rest ->
      let message =
        message
          ~copy:(copy identity)
          ~edit:(edit identity)
          ~match_fragment:(match_fragment identity)
          ~resources
          ~agent
          ~compact
          ~author
          ~parts
          ~edited
          ~incomplete
      in
      group ((key identity, container ~compact ~key:identity message) :: acc) rest
    | { key = identity; content = Notice text } :: rest ->
      let notice = Theme.text ~size:12. ~tone:Muted text in
      group ((key identity, container ~compact ~key:identity notice) :: acc) rest
    | { key = identity; content = Tool value } :: rest ->
      let tools, remaining =
        List.split_while rest ~f:(fun entry ->
          match entry.content with
          | Tool _ -> true
          | Message _ | Notice _ -> false)
      in
      let tools =
        List.filter_map tools ~f:(fun entry ->
          match entry.content with
          | Tool value -> Some (entry.key, value)
          | _ -> None)
      in
      let card =
        tool_group ~resources ~compact ~expanded ~toggle (identity, value) tools
      in
      group ((key identity, card) :: acc) remaining
  in
  group [] entries
;;
