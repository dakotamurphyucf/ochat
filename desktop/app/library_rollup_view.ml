open! Core
open Gpuio
open Ochat_desktop_ui
module Aggregate = Library_aggregate
module Rollup = Desktop_library_rollup
module Theme = Desktop_theme
module P = Agent_protocol
module Search = Aggregate.Search

let px = Length.px_exn
let rgb = Color.rgb_exn
let style = Style.create_exn
let key = Key.of_string_exn
let button = Library_style.button
let paragraph = Library_style.paragraph
let heading = Library_style.heading
let action f = Bonsai.Effect.of_thunk f

let count = function
  | Aggregate.Complete total -> Int.to_string total
  | At_least total -> sprintf "%d+" total
;;

let attention_control ~compact ~resources value on_click =
  let amount =
    match value with
    | Aggregate.At_least 0 -> None
    | Complete _ | At_least _ -> Some (count value)
  in
  let fill color = Style.Property.Background (Background.solid (rgb color)) in
  let base =
    Style.merge
      [ Theme.button_style ~kind:Default ~compact
      ; style
          [ Min_height (px 34.)
          ; Radius 7.
          ; Shrink 0.
          ; Border_color (rgb 0x6e5547)
          ; fill 0x302631
          ]
      ]
    |> fun base -> Style.with_state_exn base Hovered [ fill 0x453440 ]
  in
  let icon =
    Resources.icon resources Shield_alert ~size:14. ~color:(Theme.color Attention) ()
  in
  let name =
    Option.value_map amount ~default:"Needs input" ~f:(fun amount ->
      "Needs input · " ^ amount)
  in
  View.button_with_content
    ~key:(key "needs-input-toolbar")
    ~style:base
    ~accessible_name:name
    ~on_click
    (View.row
       ~style:(style [ Gap (px 5.); Align_items Center ])
       [ icon
       ; Theme.text
           ~size:12.
           ~weight:700
           ~tone:Attention
           (if compact then Option.value amount ~default:name else name)
       ])
  |> Or_error.ok_exn
;;

let filters t (model : Rollup.presentation) =
  let running, waiting =
    match model.filter, model.page with
    | Archived, _ | _, None -> "Running", "Needs input"
    | _, Some page ->
      "Running · " ^ count page.running, "Needs input · " ^ count page.needs_input
  in
  View.row
    ~style:(style [ Gap (px 4.); Wrap Wrap ])
    (List.map
       [ Library_browser.All, "All"
       ; Running, running
       ; Needs_input, waiting
       ; Archived, "Archived"
       ]
       ~f:(fun (filter, label) ->
         let selected = Library_browser.equal_filter filter model.filter in
         let control =
           View.button
             ~style:(Library_style.selection_style ~selected ~tone:0xad97f2)
             ~on_click:(fun () -> action (fun () -> Rollup.filter t filter))
             label
         in
         if selected
         then
           View.with_accessibility
             control
             (Accessibility.create ~current:True ~description:"Current filter" ()
              |> Or_error.ok_exn)
           |> Or_error.ok_exn
         else control))
;;

let workspace session =
  match Library_service.original_workspace_id session with
  | Some id -> P.Id.Workspace_definition.to_string id
  | None -> ""
;;

let callback open_row row ~review = Some (fun _ -> open_row row ~review)

let waiting_card ~resources ~open_row t rows known =
  let waiting =
    List.filter rows ~f:(fun row -> Option.is_some (Aggregate.permission row))
  in
  match waiting with
  | [] -> None
  | row :: rest ->
    let name =
      Option.value
        row.summary.session.spec.display_name
        ~default:(P.Id.Session.to_string row.summary.session.id)
    in
    let total =
      match known with
      | Aggregate.Complete n | At_least n -> n
    in
    let actions =
      [ button ~kind:Primary_button ~label:"Review request" (fun () ->
          open_row row ~review:true)
      ]
      @
      if total > 1 || not (List.is_empty rest)
      then
        [ button
            ~kind:Quiet
            ~label:("See all " ^ count known ^ " requests")
            (fun () -> action (fun () -> Rollup.filter t Needs_input))
        ]
      else []
    in
    Some
      (View.column
         ~style:
           (style
              [ Min_height (px 147.)
              ; Padding (px 16.)
              ; Gap (px 6.)
              ; Radius 12.
              ; Border_width 1.
              ; Border_color (rgb 0x5e485b)
              ; Background (Theme.gradient ~angle:110. 0x34273a 0x292539)
              ])
         [ View.row
             ~style:(style [ Gap (px 7.); Align_items Center; Wrap Wrap ])
             [ Resources.icon
                 resources
                 Shield_alert
                 ~size:14.
                 ~color:(Theme.color Attention)
                 ()
             ; Theme.text ~size:12. ~weight:700 ~tone:Attention "Needs your input"
             ; paragraph (Aggregate.label row.source)
             ]
         ; heading 23. name
         ; paragraph "A permission request is waiting in this conversation."
         ; View.row ~style:(style [ Gap (px 8.); Wrap Wrap ]) actions
         ])
;;

let matching_count (filter : Library_browser.filter) (page : Aggregate.presentation) =
  match filter with
  | All | Archived -> page.total
  | Running -> page.running
  | Needs_input -> page.needs_input
;;

let paging t view (model : Rollup.presentation) ~available =
  let next = model.has_next in
  if model.restart || model.previous || next
  then (
    let range =
      if available = 0
      then "No matching sessions on this page"
      else (
        let range = sprintf "%d–%d" model.first_row (model.first_row + available - 1) in
        match Option.map model.page ~f:(matching_count model.filter) with
        | Some (Complete total) -> sprintf "%s of %d" range total
        | Some (At_least _) | None -> range)
    in
    let move direction () = action (fun () -> Rollup.move t view direction) in
    [ View.row
        ~style:(style [ Gap (px 8.); Wrap Wrap; Align_items Center ])
        [ paragraph range
        ; button
            ~kind:Quiet
            ~disabled:(model.loading || not (model.restart || model.previous))
            ~label:(if model.restart then "First" else "Previous")
            (move (if model.restart then First else Previous))
        ; button
            ~kind:Quiet
            ~disabled:(model.loading || not next)
            ~label:"Next"
            (move Next)
        ]
    ])
  else []
;;

let render
      t
      view
      ~layout
      ~resources
      ~workspace_name
      ~host_picker
      ~search
      ~clear_search
      ~new_session
      ~open_row
      ~open_match
      ~view_host
      ~show_all
  =
  let model = Rollup.presentation t view in
  let attention = Rollup.equal_view view Attention in
  let compact = Float.(Workbench.Layout.content_width layout <= 595.) in
  let controls children =
    View.row ~style:(style [ Gap (px 8.); Wrap Wrap; Align_items Center ]) children
  in
  let toolbar =
    if attention
    then controls [ search ]
    else if compact
    then
      View.column
        ~style:(style [ Gap (px 8.) ])
        [ filters t model; controls [ host_picker; search ] ]
    else controls [ filters t model; host_picker; search ]
  in
  let failures errors =
    List.map errors ~f:(fun ((source, error) : Aggregate.source * P.Error.t) ->
      let label = Aggregate.label source in
      let message =
        Theme.text ~size:12. ~tone:Attention (label ^ " · " ^ error.message)
      in
      let action =
        match Aggregate.selection source, error.code with
        | Named profile, Interrupted ->
          [ button
              ~kind:Quiet
              ~label:("View " ^ label ^ " in Runtime hosts")
              (fun () -> view_host profile)
          ]
        | _ -> []
      in
      View.row
        ~style:(style [ Gap (px 8.); Wrap Wrap; Align_items Center ])
        (message :: action))
  in
  let retry errors =
    Option.to_list
      (Option.some_if
         (not (List.is_empty errors))
         (button ~kind:Quiet ~label:"Refresh" (fun () ->
            action (fun () -> Rollup.move t view Refresh))))
  in
  let details =
    match model.matches, model.page with
    | Some page, _ ->
      let rows =
        List.map page.items ~f:(fun item ->
          let result = Search.result item in
          let name = Launcher_search_results.title result in
          let host = Search.origin item in
          let can_open = Launcher_search_results.can_open result in
          let label =
            (if not can_open
             then "Session "
             else if Option.is_some (Launcher_search_results.excerpt result)
             then "Open message in "
             else "Open session ")
            ^ name
            ^ " · "
            ^ host
          in
          View.button_with_content
            ~key:(key ("library-match-" ^ Search.key item))
            ~accessible_name:label
            ~disabled:(not can_open)
            ~style:(Theme.button_style ~kind:Quiet ~compact)
            ~on_click:(fun () -> open_match item)
            (View.column
               ~style:(style [ Min_width (px 0.); Gap (px 4.); Align_items Start ])
               ([ Theme.text ~size:15. ~weight:610 name; paragraph host ]
                @ List.map
                    (Option.to_list (Launcher_search_results.excerpt result))
                    ~f:paragraph))
          |> Or_error.ok_exn)
      in
      failures page.unavailable
      @ retry page.unavailable
      @ List.map page.transcript_restricted ~f:(fun source ->
        paragraph
          (Aggregate.label source
           ^ " · This account can search session names and tags only."))
      @ rows
      @ (if not (List.is_empty rows && List.is_empty page.unavailable)
         then []
         else if model.has_next
         then [ paragraph "No matches on this page." ]
         else
           paragraph "No sessions match this search."
           :: List.map (Option.to_list clear_search) ~f:(fun clear ->
             button ~kind:Quiet ~label:"Clear search" clear))
      @ paging t view model ~available:(List.length rows)
    | None, None when model.loading -> [ paragraph "Checking the available runtimes…" ]
    | None, None -> []
    | None, Some page ->
      let rows =
        List.map page.rows ~f:(fun (row : Aggregate.row) ->
          let open_session =
            if
              row.summary.archived
              || not
                   (P.Session_lifecycle.Result.Admission.equal
                      row.summary.admission
                      Automatic)
            then None
            else callback open_row row ~review:attention
          in
          Library_session_rows.session_row
            ~activity:(Aggregate.activity row)
            ~metadata:workspace
            ~compact
            ~resources
            ~qualified_key:(Aggregate.row_key row)
            ~host_name:(Aggregate.label row.source)
            ~open_session
            ~manage:None
            ~focus_settings:false
            row.summary)
      in
      let empty =
        if not (List.is_empty rows)
        then []
        else if
          attention
          &&
          match page.needs_input with
          | Complete 0 -> true
          | Complete _ | At_least _ -> false
        then
          [ paragraph "You’re caught up. There are no pending requests."
          ; button ~kind:Quiet ~label:"Show all sessions" show_all
          ]
        else if attention
        then [ paragraph "No pending requests observed in this page." ]
        else if Library_browser.equal_filter model.filter Archived && not model.has_next
        then
          [ paragraph "No archived sessions in this view."
          ; button ~kind:Quiet ~label:"Show all sessions" (fun () ->
              action (fun () -> Rollup.filter t All))
          ]
        else [ paragraph "No sessions in this view." ]
      in
      failures page.unavailable
      @ retry page.unavailable
      @ (if compact || List.is_empty rows
         then []
         else [ Library_session_rows.table_header () ])
      @ rows
      @ empty
      @ paging t view model ~available:(List.length rows)
  in
  let featured =
    if
      attention
      || (not (String.is_empty model.term))
      || not (Library_browser.equal_filter model.filter All)
    then None
    else
      Option.bind model.page ~f:(fun page ->
        waiting_card ~resources ~open_row t page.rows page.needs_input)
  in
  let count_label =
    Option.map model.page ~f:(fun page ->
      paragraph (count (matching_count model.filter page)))
  in
  Session_library.render_body
    ~resources
    ~layout
    ~workspace:workspace_name
    ?heading:
      (Option.some_if
         (attention || not (String.is_empty model.term))
         (if attention
          then
            "Needs input", "Pending requests across authorized workspaces", "Needs input"
          else "Search results", "Conversation and session matches", "Search results"))
    ~new_session:
      (if attention || not (String.is_empty model.term) then None else new_session)
    (Option.to_list featured
     @ [ View.row
           ~style:(style [ Gap (px 8.); Align_items Center ])
           ([ heading 19. "Session library" ] @ Option.to_list count_label)
       ; toolbar
       ]
     @ List.map (Option.to_list model.notice) ~f:(fun error ->
       Theme.text ~size:12. ~tone:Attention error.message)
     @ details)
;;
