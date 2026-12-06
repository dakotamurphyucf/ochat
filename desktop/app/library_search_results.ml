open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Browser = Library_browser
module Theme = Desktop_theme

let px = Length.px_exn
let pct = Length.percent_exn
let style = Style.create_exn
let heading = Library_style.heading
let paragraph = Library_style.paragraph
let panel = Library_style.panel

let search_text snippet =
  let text = P.Search_snippet.text snippet in
  let prefix = if P.Search_snippet.truncated_before snippet then "…" else "" in
  let suffix = if P.Search_snippet.truncated_after snippet then "…" else "" in
  prefix ^ text ^ suffix
;;

let hit_row t ~appearance hit =
  let source = P.Search_hit.snippet hit in
  let snippet = search_text source in
  let start =
    P.Search_snippet.highlight_start source
    + if P.Search_snippet.truncated_before source then String.length "…" else 0
  in
  let content =
    let open Or_error.Let_syntax in
    let%bind span =
      Result.map_error
        (Text_content.Span.create
           ~start_byte:start
           ~end_byte:(start + P.Search_snippet.highlight_length source)
           ~foreground:(Theme.color Accent))
        ~f:Fn.id
    in
    Text_content.create ~spans:[ span ] snippet
  in
  let text =
    match content with
    | Error _ -> paragraph snippet
    | Ok content ->
      View.styled_text
        ~style:
          (style
             (Theme.text_style ~size:13. ~weight:500 ~tone:Secondary
              @ [ Width (pct 100.); Min_width (px 0.); White_space Normal ]))
        content
  in
  View.button_with_content
    ~accessible_name:("Preview match: " ^ snippet)
    ~style:
      (style
         [ Display Flex
         ; Width (pct 100.)
         ; Padding (px 8.)
         ; Border_top_width 1.
         ; Border_color (Library_appearance.line appearance ~normal:Theme.line)
         ]
       |> fun style ->
       if appearance.Library_appearance.increase_contrast
       then
         Style.with_state_exn
           style
           Focused
           [ Border_width 1.; Border_color (Library_appearance.focus appearance) ]
       else style)
    ~on_click:(fun () -> Browser.preview t hit)
    text
  |> Or_error.ok_exn
;;

let context_view t ~appearance (data : Browser.hit) ~open_at =
  let button = Library_style.button ~appearance in
  let target = P.Search_hit.history_id data.hit in
  let entries =
    List.map data.context ~f:(fun entry ->
      let selected =
        P.History.Id.equal target (P.Search_navigation.Entry.history_id entry)
      in
      let text = P.Search_navigation.Entry.text entry in
      let text = if P.Search_navigation.Entry.truncated entry then text ^ "…" else text in
      Theme.text
        ~size:13.
        ~tone:(if selected then Accent else Secondary)
        ~weight:(if selected then 640 else 500)
        text)
  in
  panel
    ([ heading 17. "Conversation context" ]
     @ entries
     @ [ View.row
           ~style:(style [ Gap (px 8.); Wrap Wrap ])
           ([ button ~label:"Close context" (fun () -> Browser.close_context t) ]
            @ List.map (Option.to_list open_at) ~f:(fun activate ->
              button ~label:"Open in conversation" ~kind:Primary_button (fun () ->
                Browser.open_hit t data.hit ~activate)))
       ])
;;
