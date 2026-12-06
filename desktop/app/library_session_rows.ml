open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Activity = Library_service.Catalog_activity
module Browser = Library_browser
module Theme = Desktop_theme
module Pages = Library_pages

let px = Length.px_exn
let pct = Length.percent_exn
let key = Key.of_string_exn
let style = Style.create_exn
let solid color = Style.Property.Background (Background.solid color)
let rgb = Color.rgb_exn
let heading = Library_style.heading
let paragraph = Library_style.paragraph

let status (row : P.Session_catalog.t) ~activity =
  if row.archived
  then Theme.Secondary, "Archived"
  else if
    P.Session_lifecycle.Result.Admission.equal row.admission Explicit_resume_required
  then Theme.Attention, "Resume required"
  else (
    match activity with
    | Activity.Active -> Theme.Success, "Work active"
    | Observed (Running_turn _) -> Theme.Success, "Running"
    | Observed (Waiting_for_permission _) -> Attention, "Needs input"
    | Observed Queued_for_slot -> Secondary, "Queued"
    | Observed (Starting | Recovering) -> Secondary, "Starting"
    | Observed Idle -> Success, "Ready"
    | Observed (Compacting _) -> Secondary, "Compacting"
    | Observed Stopping -> Secondary, "Stopping"
    | Observed Stopped -> Secondary, "Stopped"
    | Observed (Failed _) -> Danger, "Failed")
;;

let session_name (session : P.Session.t) =
  Option.value session.spec.display_name ~default:(P.Id.Session.to_string session.id)
;;

let fixed_column ~minimum child =
  View.row ~style:(style [ Basis (pct 15.); Min_width (px minimum); Shrink 0. ]) [ child ]
;;

let table_header ~appearance =
  let header label = Theme.text ~size:12. ~weight:600 ~tone:Secondary label in
  View.row
    ~style:
      (style
         [ Min_height (px 31.)
         ; Padding_left (px 9.)
         ; Padding_right (px 9.)
         ; Gap (px 11.)
         ; Align_items Center
         ; Radius 6.
         ; Border_color (Library_appearance.line appearance ~normal:(rgb 0x1c1e27))
         ; Border_bottom_width (if appearance.increase_contrast then 1. else 0.)
         ; solid (rgb 0x1c1e27)
         ])
    [ View.row ~style:(style [ Grow 1.; Min_width (px 0.) ]) [ header "Session" ]
    ; fixed_column ~minimum:97. (header "Host")
    ; fixed_column ~minimum:98. (header "Status")
    ; View.row ~style:(style [ Width (px 34.); Shrink 0. ]) []
    ]
;;

let session_row
      ?qualified_key
      ~appearance
      ~activity
      ~metadata
      ~compact
      ~resources
      ~host_name
      ~open_session
      ~manage
      ~focus_settings
      row
  =
  let session = row.P.Session_catalog.session in
  let name = session_name session in
  let accessible_name =
    match qualified_key with
    | None -> name
    | Some _ -> name ^ " · " ^ host_name
  in
  let id = Option.value qualified_key ~default:(P.Id.Session.to_string session.id) in
  let tone, label = status row ~activity in
  let title =
    View.text
      ~style:
        (style
           (Theme.text_style ~size:15. ~weight:610 ~tone:Primary
            @ [ Min_width (px 0.); White_space Normal ]))
      name
  in
  let metadata = metadata session in
  let body =
    View.row
      ~style:(style [ Width (pct 100.); Align_items Center; Gap (px 10.) ])
      [ View.row
          ~style:
            (style
               [ Width (px 32.)
               ; Height (px 33.)
               ; Shrink 0.
               ; Radius 8.
               ; Border_width 1.
               ; Border_color (rgb 0x535174)
               ; solid (rgb 0x2b283c)
               ; Align_items Center
               ; Justify_content Center
               ])
          [ Resources.icon resources Messages ~size:17. ~color:(Theme.color Accent) () ]
      ; View.column
          ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 2.) ])
          (title
           ::
           (if String.is_empty metadata
            then []
            else
              [ View.text
                  ~style:
                    (style
                       (Theme.text_style ~size:12.5 ~weight:500 ~tone:Secondary
                        @ [ Min_width (px 0.)
                          ; White_space No_wrap
                          ; Text_overflow Ellipsis
                          ]))
                  metadata
              ]))
      ]
  in
  let primary =
    match row.archived, row.admission with
    | false, Automatic -> Option.map open_session ~f:(fun open_ -> accessible_name, open_)
    | false, Explicit_resume_required ->
      Option.map manage ~f:(fun review -> "Review resume eligibility for " ^ name, review)
    | true, _ -> None
  in
  let main =
    match primary with
    | Some (accessible_name, action) ->
      let base =
        style
          [ Display Flex
          ; Grow 1.
          ; Min_width (px 0.)
          ; Min_height (px 44.)
          ; Padding (px 3.)
          ; Radius 6.
          ; Border_width 1.
          ; Border_color (rgb 0x161721)
          ; solid (rgb 0x161721)
          ]
        |> fun style ->
        Style.with_state_exn style Hovered [ solid (rgb 0x1d1f29) ]
        |> fun style ->
        Style.with_state_exn
          style
          Focused
          [ solid (rgb 0x22232e); Border_color (Library_appearance.focus appearance) ]
      in
      View.button_with_content
        ~key:(key ("open-session-" ^ id))
        ~accessible_name
        ~style:base
        ~on_click:(fun () -> action row)
        body
      |> Or_error.ok_exn
    | _ -> View.row ~style:(style [ Grow 1.; Min_width (px 0.) ]) [ body ]
  in
  let menu_style =
    Style.merge
      [ Library_appearance.button_style appearance ~kind:Quiet ~compact:false
      ; style [ Width (px 34.); Height (px 34.); Shrink 0.; Padding (px 0.) ]
      ]
  in
  let controls =
    match manage with
    | None -> View.row ~style:(style [ Width (px 34.); Shrink 0. ]) []
    | Some manage ->
      let control =
        View.button_with_content
          ~key:(key ("manage-session-" ^ id))
          ~accessible_name:("Manage " ^ name)
          ~style:menu_style
          ~on_click:(fun () -> manage row)
          (Theme.text ~size:16. ~weight:630 "⋯")
        |> Or_error.ok_exn
      in
      if focus_settings
      then
        View.focus_scope
          ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:false ())
          [ control ]
      else control
  in
  let host =
    View.row
      ~style:(style [ Gap (px 6.); Align_items Center ])
      [ Resources.icon
          resources
          (if String.equal host_name "This Mac" then Laptop else Server)
          ~size:13.
          ~color:(Theme.color Secondary)
          ()
      ; Theme.text ~size:12.5 ~weight:540 ~tone:Secondary host_name
      ]
  in
  let status =
    View.row
      ~style:(style [ Gap (px 6.); Align_items Center ])
      [ View.row
          ~style:
            (style [ Width (px 6.); Height (px 6.); Radius 3.; solid (Theme.color tone) ])
          []
      ; Theme.text ~size:12.5 ~weight:540 ~tone label
      ]
  in
  let details =
    if compact
    then
      [ View.column
          ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 2.) ])
          [ main
          ; View.row
              ~style:(style [ Padding_left (px 45.); Gap (px 10.); Align_items Center ])
              [ host; status ]
          ]
      ]
    else [ main; fixed_column ~minimum:97. host; fixed_column ~minimum:98. status ]
  in
  View.row
    ~key:(key ("library-session-" ^ id))
    ~style:
      (style
         [ Gap (px 11.)
         ; Min_height (px 56.)
         ; Padding (px 5.)
         ; Padding_left (px 9.)
         ; Padding_right (px 9.)
         ; Border_top_width 1.
         ; Border_color (Library_appearance.line appearance ~normal:Theme.line)
         ; Align_items Center
         ])
    (details @ [ controls ])
;;

let permission_request
      t
      ~appearance
      ~authority
      ~resources
      ~host_name
      ~open_session
      (state : Browser.presentation)
  =
  let button = Library_style.button ~appearance in
  match state.filter, state.results, open_session, state.sessions with
  | Browser.All, Sessions_page, Some open_session, Pages.Ready page ->
    let waiting =
      List.filter page.items ~f:(fun row ->
        Library_service.Selection.can_open_catalog_row authority row
        && Option.is_some (Activity.pending (Activity.for_scope authority row.session)))
    in
    (match waiting with
     | [] -> None
     | row :: rest ->
       let name = session_name row.session in
       let other =
         match rest with
         | [] -> []
         | _ ->
           [ button ~kind:Quiet ~label:"See requests on this runtime" (fun () ->
               Browser.filter t Needs_input)
           ]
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
                 ; Background
                     (Library_appearance.request
                        appearance
                        (Theme.gradient ~angle:110. 0x34273a 0x292539))
                 ])
            [ View.row
                ~style:
                  (style
                     [ Gap (px 7.)
                     ; Align_items Center
                     ; Justify_content Space_between
                     ; Wrap Wrap
                     ])
                [ Resources.icon
                    resources
                    Circle_alert
                    ~size:14.
                    ~color:(Theme.color Attention)
                    ()
                ; Theme.text ~size:12. ~weight:700 ~tone:Attention "Needs your input"
                ; Theme.text ~size:12. ~tone:Secondary host_name
                ]
            ; heading 23. name
            ; paragraph "A permission request is waiting in this conversation."
            ; View.row
                ~style:(style [ Gap (px 8.); Wrap Wrap ])
                (button ~label:"Review request" (fun () -> open_session row) :: other)
            ]))
  | _ -> None
;;
