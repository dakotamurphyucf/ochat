open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Browser = Library_browser
module Authority = Library_service.Scope
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn

let items = function
  | Library_pages.Ready page -> page.Agent_protocol.Page.items
  | Loading _ | Unloaded | Failed _ -> []
;;

let section heading rows =
  if List.is_empty rows
  then []
  else
    [ View.column
        ~style:(style [ Gap (px 4.) ])
        (Library_style.heading 12. heading :: rows)
    ]
;;

let row ~resources ~compact ~key ~label ~text ~icon ~tone ~selected ~enabled on_click =
  let paint =
    Style.merge
      [ Library_style.selection_style ~selected ~tone
      ; style [ Min_height (px (if compact then 44. else 32.)); Shrink 0. ]
      ]
  in
  let control =
    View.button_with_content
      ~key:(Key.of_string_exn key)
      ~accessible_name:label
      ~disabled:(not enabled)
      ~style:paint
      ~on_click
      (View.row
         ~style:(style [ Gap (px 8.); Align_items Center; Min_width (px 0.) ])
         [ Resources.icon resources icon ~size:15. ~color:(Color.rgb_exn tone) ()
         ; View.text
             ~style:
               (style
                  (Theme.text_style
                     ~size:13.
                     ~weight:(if selected then 640 else 510)
                     ~tone:Primary
                   @ [ Min_width (px 0.); White_space Normal ]))
             text
         ])
    |> Or_error.ok_exn
  in
  if selected
  then
    View.with_accessibility
      control
      (Accessibility.create ~current:Page ~description:"Current session" ()
       |> Or_error.ok_exn)
    |> Or_error.ok_exn
  else control
;;

let render state ~hosts ~window ~resources (context : Workbench.context) ~dismiss_drawer =
  let compact = Workbench.Layout.compact context.layout in
  let sidebar = Desktop_state.sidebar state in
  let browser = Desktop_sidebar.browser sidebar in
  let leave action = Bonsai.Effect.Many [ dismiss_drawer (); action ] in
  let library_sections =
    match context.route with
    | Library ->
      let library = Desktop_state.library state in
      let manage =
        Option.exists (Browser.authority library) ~f:(fun a ->
          Authority.has_scope a Manage_organization)
      in
      Option.to_list
        (Option.map
           (Library_view.sidebar
              library
              ~resources
              ~organize:(Option.some_if manage (Desktop_state.organizer state)))
           ~f:(fun show -> show ~dismiss_drawer))
    | _ -> []
  in
  match
    Browser.authority browser, Browser.view browser, Desktop_sidebar.selection sidebar
  with
  | Some authority, Some view, Some selection when Authority.is_verified authority ->
    let recent (entry : P.Session_catalog.t) =
      let s = entry.session in
      let id = P.Id.Session.to_string s.id in
      let title = Option.value s.spec.display_name ~default:id in
      let selected =
        let matches reference =
          P.Id.Server.equal
            (P.Session_ref.server_id reference)
            (Authority.server_id authority)
          && P.Id.Session.equal (P.Session_ref.session_id reference) s.id
        in
        match context.route with
        | Conversation ref -> matches ref
        | Selected_conversation subject ->
          matches subject.reference && Int.equal subject.generation s.generation
        | _ -> false
      in
      let activate selection anchor =
        Desktop_state.open_library_selection
          state
          ~window
          selection
          anchor
          ~navigate:context.navigate
      in
      row
        ~resources
        ~compact
        ~key:("sidebar-recent-" ^ id)
        ~label:("Recent session: " ^ title)
        ~text:title
        ~icon:Messages
        ~tone:0xc5b0f5
        ~selected
        ~enabled:
          ((not entry.archived)
           && P.Session_lifecycle.Result.Admission.equal entry.admission Automatic
           && Authority.has_scope authority View_session_transcript)
        (fun () -> leave (Browser.open_session browser ~authority entry ~activate))
    in
    let collections =
      match context.route with
      | Library -> []
      | _ ->
        section
          "Collections"
          (List.map
             (items view.collections)
             ~f:(fun (c : P.Organization_group.Collection.t) ->
               let name = P.Organization_group.Name.to_string c.name in
               row
                 ~resources
                 ~compact
                 ~key:("sidebar-collection-" ^ P.Id.Collection.to_string c.id)
                 ~label:("Collection: " ^ name)
                 ~text:name
                 ~icon:Inspector_layers
                 ~tone:(Library_style.tone (Collection c.id))
                 ~selected:false
                 ~enabled:true
                 (fun () ->
                    leave
                      (Desktop_sidebar.select_collection
                         sidebar
                         ~authority
                         c.id
                         ~navigate:context.navigate))))
    in
    let label, caption, glyph, open_host =
      match selection with
      | Library_hosts.This_mac ->
        ( "This Mac"
        , "Local runtime"
        , Resources.Icon.Laptop
        , fun () -> context.navigate Runtime_hosts )
      | Named profile ->
        ( Library_hosts.Profile.name profile
        , "Connected runtime"
        , Server
        , fun () -> Desktop_hosts.review_saved hosts profile ~navigate:context.navigate )
    in
    let runtime =
      View.button_with_content
        ~key:(Key.of_string_exn "sidebar-runtime")
        ~accessible_name:("Open runtime: " ^ label)
        ~style:
          (Style.merge
             [ Theme.button_style ~kind:Quiet ~compact
             ; style
                 [ Min_height (px 44.)
                 ; Shrink 0.
                 ; Border_top_width 1.
                 ; Border_color Theme.line
                 ]
             ])
        ~on_click:(fun () ->
          if Authority.is_verified authority
          then leave (open_host ())
          else Bonsai.Effect.Ignore)
        (View.row
           ~style:
             (style [ Gap (px 8.); Align_items Center; Width (Length.percent_exn 100.) ])
           [ Library_style.emblem resources glyph ~size:29. ~glyph_size:15. ~tone:0x9ad8cb
           ; View.column
               ~style:(style [ Grow 1.; Min_width (px 0.) ])
               [ Theme.text ~size:13. ~weight:650 label
               ; Theme.text ~size:11. ~tone:Secondary caption
               ]
           ; Resources.icon resources Arrow_right ~size:13. ~color:(Theme.color Muted) ()
           ])
      |> Or_error.ok_exn
    in
    { Workbench.sections =
        library_sections
        @ collections
        @ section
            "Recent sessions"
            (List.map (List.take (items view.sessions) 5) ~f:recent)
    ; runtime = Some runtime
    }
  | _ -> { sections = library_sections; runtime = None }
;;
