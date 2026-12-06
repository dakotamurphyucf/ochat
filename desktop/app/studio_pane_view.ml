open! Core
open Gpuio
open Ochat_desktop_ui
open Gpuio.Style.Property
open Studio_widgets
module Studio = Desktop_studio
module Docs = Studio.Documents
module Tab = Docs.Tab
module Sources = Studio.Sources
module Effect = Bonsai.Effect
module Theme = Desktop_theme
module View = Gpuio.View

let px = Length.px_exn
let pc = Length.percent_exn
let css = Style.create_exn
let key = Key.of_string_exn
let rgb = Color.rgb_exn
let fill color = Style.Property.Background (Background.solid color)

type t =
  | Explorer
  | Inspector
[@@deriving equal]

let member_style ~width ~active =
  css
    (width
     @ [ Min_height (px 29.)
       ; Padding_left (px 7.)
       ; Padding_right (px 6.)
       ; Radius 5.
       ; Border_width 1.
       ; Border_color (if active then rgb 0x575376 else toolbar)
       ; fill (if active then rgb 0x343147 else toolbar)
       ])
  |> fun style ->
  Style.with_state_exn style Hovered [ fill Theme.raised ]
  |> fun style -> Style.with_state_exn style Focused [ Border_color Theme.focus ]
;;

let file_button
      resources
      ~label
      ?(adjacent = false)
      ?(directory = false)
      ?(source_namespace = "")
      member
      ~active
      ~disabled
      on_click
  =
  let width =
    if adjacent
    then [ Grow 1.; Width (px 0.); Min_width (px 0.) ]
    else [ Width (pc 100.) ]
  in
  let identity =
    Chatml_source.Digest.of_contents
      (String.concat ~sep:"\000" [ label; source_namespace; member ])
      ~checkpoint:(fun () -> ())
    |> Chatml_source.Digest.to_hex
  in
  View.button_with_content
    ~key:(key identity)
    ~style:(member_style ~width ~active)
    ~accessible_name:(label ^ " " ^ member)
    ~disabled
    ~on_click
    (View.row
       ~style:(css [ Align_items Center; Min_width (px 0.); Gap (px 7.) ])
       [ (if directory
          then icon resources Workspace ~size:15. Secondary
          else file_icon resources member)
       ; View.text
           ~style:
             (css
                (Text_overflow Ellipsis
                 :: Theme.text_style ~size:11.5 ~weight:500 ~tone:Primary))
           (Filename.basename member)
       ])
  |> Or_error.ok_exn
;;

let member_action ~label ~text member ~disabled on_click =
  View.button_with_content
    ~key:(identity_key (label ^ "\000" ^ member))
    ~style:(member_style ~width:[ Shrink 0. ] ~active:false)
    ~accessible_name:(label ^ " " ^ member)
    ~disabled
    ~on_click
    (Theme.text ~size:11. text)
  |> Or_error.ok_exn
;;

let explorer studio (view : Studio.view) resources ~notice ~on_selected ~choose_folder =
  let root_id (root : Sources.Read.Root.t) = root.id in
  let root_items =
    List.map view.roots ~f:(fun root -> root.Sources.Read.Root.display_name, root)
  in
  let root =
    if List.is_empty root_items
    then
      [ Theme.text
          ~tone:Muted
          ~size:12.
          (if view.busy then "Checking access…" else "No authorized source roots")
      ]
    else
      [ choice
          ~label:"Source root"
          ~values:root_items
          ~selected:
            (selected_index view.roots view.root (fun a b ->
               Agent_protocol.Id.Authoring_root.equal (root_id a) (root_id b)))
          ~changed:(fun root ->
            Studio.act studio view (fun () -> Studio.open_root studio root))
      ]
  in
  let local =
    match view.local_copies with
    | [] -> []
    | copies ->
      [ choice
          ~label:"Local working copy"
          ~values:copies
          ~selected:
            (selected_index
               (List.map copies ~f:snd)
               (Option.map view.local ~f:snd)
               Int.equal)
          ~changed:(fun id ->
            Studio.act studio view (fun () -> Studio.select_local studio id))
      ]
  in
  let root = if Option.is_some view.local then [] else root in
  let parent =
    Option.to_list
      (Option.map view.directory ~f:(fun member ->
         button "Up to parent folder" (fun () ->
           let parent = Filename.dirname member in
           Studio.act studio view (fun () ->
             Studio.browse studio (Option.some_if (not (String.equal parent ".")) parent)))))
  in
  let docs = Studio.documents studio in
  let active = Option.map (Docs.current docs) ~f:Tab.label in
  let disabled = view.busy || Docs.busy docs in
  let members =
    List.map view.members ~f:(fun (entry : Studio.explorer_entry) ->
      let member = entry.member in
      let browse () =
        Studio.act studio view (fun () -> Studio.browse studio (Some member))
      in
      let open_source () =
        Studio.act studio view (fun () -> Studio.open_member studio member ~on_selected)
      in
      match entry.kind with
      | Directory ->
        file_button
          resources
          ~label:"Browse folder"
          ~directory:true
          member
          ~active:false
          ~disabled
          browse
      | Unsupported ->
        file_button
          resources
          ~label:"Unavailable source"
          member
          ~active:false
          ~disabled:true
          (fun () -> Effect.Ignore)
      | File | Unknown ->
        let is_project =
          Studio_source_kind.equal (Studio_source_kind.of_member member) Project_json
        in
        let browse =
          match entry.kind with
          | Unknown ->
            [ member_action ~label:"Browse folder" ~text:"Browse" member ~disabled browse
            ]
          | File | Directory | Unsupported -> []
        in
        let label, activate, secondary =
          if is_project
          then (
            let select () =
              Studio.act studio view (fun () -> Studio.read_project studio member)
            in
            let select =
              member_action ~label:"Select Project" ~text:"Select" member ~disabled select
            in
            "Edit", open_source, select :: browse)
          else "Open", open_source, browse
        in
        let primary =
          file_button
            resources
            ~label
            ~adjacent:(not (List.is_empty secondary))
            member
            ~disabled
            ~active:(Option.exists active ~f:(String.equal member))
            activate
        in
        (match secondary with
         | [] -> primary
         | _ ->
           View.row
             ~style:(css [ Width (pc 100.); Gap (px 4.); Align_items Center ])
             (primary :: secondary)))
  in
  let captured =
    Option.bind view.project ~f:(fun project -> project.capture)
    |> Option.value_map ~default:[] ~f:(fun capture ->
      heading "Captured sources"
      :: List.map (Sources.Capture.sources capture) ~f:(fun source ->
        let id = Sources.A.Source.id source in
        let member = Chatml_source.Id.relative_path id in
        file_button
          resources
          ~label:"Open captured"
          ~source_namespace:(Chatml_source.Id.package_namespace id)
          member
          ~disabled
          ~active:(Option.exists active ~f:(String.equal member))
          (fun () ->
             Studio.act studio view (fun () ->
               Studio.open_captured studio id ~on_selected))))
  in
  let notice =
    Option.map notice ~f:(Theme.text ~size:11. ~tone:Attention) |> Option.to_list
  in
  [ button "Choose local folder…" choose_folder ]
  @ local
  @ root
  @ notice
  @ parent
  @ members
  @ captured
;;

let inspected studio (view : Studio.view) resources =
  let optional names default =
    (default, None) :: List.map names ~f:(fun name -> name, Some name)
  in
  let tab =
    if Option.is_none view.endpoint && Option.is_none view.local
    then None
    else (
      let documents = Studio.documents studio in
      let definition tab =
        Studio_source_kind.equal (Studio_source_kind.of_member (Tab.label tab)) Chatmd
      in
      Option.first_some
        (Option.filter (Docs.current documents) ~f:definition)
        (List.find (List.rev (Docs.tabs documents)) ~f:definition))
  in
  let tab_rows =
    match tab with
    | None -> [ Theme.text ~size:12. ~tone:Muted "No agent definition selected" ]
    | Some tab ->
      let status =
        match Tab.status tab with
        | Clean -> "Matches opened source"
        | Dirty -> "Unsaved draft"
        | Composing -> "Composing text"
      in
      let source = Tab.source tab in
      let base_revision =
        Sources.A.Source.digest source
        |> Chatml_source.Digest.to_hex
        |> Fn.flip String.prefix 12
      in
      [ View.column
          ~style:
            (css
               [ Padding (px 8.)
               ; Gap (px 7.)
               ; Border_color rule
               ; Border_width 1.
               ; Radius 6.
               ; fill (rgb 0x292b39)
               ])
          [ View.row
              ~style:(css [ Align_items Center; Gap (px 8.) ])
              [ icon resources Bot ~size:19. Accent
              ; heading (Filename.basename (Tab.label tab))
              ]
          ; Theme.text ~size:12. ~tone:Muted ("Draft · " ^ status)
          ; Theme.mono ~size:10. ~tone:Muted ("Opened " ^ base_revision)
          ]
      ]
  in
  let choices label names selected ~default ~on_change =
    let values = optional names default in
    let index =
      List.find_mapi values ~f:(fun index (_, other) ->
        Option.some_if (Option.equal String.equal selected other) index)
    in
    choice ~label ~values ~selected:index ~changed:(fun value ->
      Studio.act studio view (fun () -> on_change value))
  in
  let target entries environments ~entry ~environment =
    [ heading "Target"
    ; choices
        "Project entry"
        entries
        entry
        ~default:"Library"
        ~on_change:(Studio.select_entry studio)
    ; choices
        "Project environment"
        environments
        environment
        ~default:"Project default"
        ~on_change:(Studio.select_environment studio)
    ]
  in
  let source_controls =
    match view.local_project, view.project with
    | Some project, _ ->
      target
        (Studio.Saved.entries project.declaration)
        (Studio.Saved.environments project.declaration)
        ~entry:project.entry
        ~environment:project.environment
      @ [ button
            ~kind:Primary_button
            ~enabled:((not view.busy) && not (Docs.busy (Studio.documents studio)))
            "Capture saved sources"
            (fun () -> Studio.act studio view (fun () -> Studio.capture_saved studio))
        ]
    | None, Some project ->
      target
        (Sources.Project.entries project.declaration)
        (Sources.Project.environments project.declaration)
        ~entry:project.entry
        ~environment:project.environment
      @ [ button ~kind:Primary_button ~enabled:(not view.busy) "Open Project" (fun () ->
            Studio.act studio view (fun () -> Studio.open_project studio))
        ]
      @ Option.to_list
          (Option.bind project.entry ~f:(fun entry ->
             Sources.Project.entry_source project.declaration ~entry)
           |> Option.map ~f:(Theme.mono ~tone:Muted ~size:10.))
    | None, None -> []
  in
  let saved_evidence =
    Option.map view.saved ~f:(fun saved ->
      let digest = Studio.Saved.fingerprint saved |> Chatml_source.Digest.to_hex in
      View.column
        ~style:(css [ Padding (px 8.); Gap (px 6.) ])
        [ heading "Saved capture"
        ; Theme.mono ~size:10. ~tone:Muted (String.prefix digest 12)
        ; Theme.text
            ~size:11.
            ~tone:Muted
            (sprintf "%d saved sources" (List.length (Studio.Saved.members saved)))
        ])
    |> Option.to_list
  in
  let runtime_capture =
    List.map view.saved_projects ~f:(fun (name, id) ->
      button ~enabled:(not view.busy) ("Verify saved Project · " ^ name) (fun () ->
        Studio.act studio view (fun () -> Studio.prepare_saved studio id)))
  in
  let prepared =
    Option.map view.prepared ~f:(fun summary ->
      View.column
        ~style:(css [ Padding (px 8.); Gap (px 6.) ])
        [ heading "Verified for Developer"
        ; Theme.text
            ~size:11.
            ~tone:Muted
            (summary.entrypoint ^ " · " ^ summary.environment)
        ; Theme.mono
            ~size:10.
            ~tone:Muted
            (String.prefix (Chatml_source.Digest.to_hex summary.basis) 12)
        ])
    |> Option.to_list
  in
  let verified_bundle =
    Option.to_list
      (Option.map
         (Studio.verified_bundle studio)
         ~f:(fun { Studio_publication_owner.summary; can_check; label } ->
           let id =
             match summary.source with
             | Published id -> Agent_protocol.Id.Authoring_bundle.to_string id
             | Saved -> summary.entrypoint
           in
           View.column
             ~style:(css [ Padding (px 8.); Gap (px 6.) ])
             [ View.row
                 ~style:(css [ Align_items Center; Gap (px 8.) ])
                 [ icon resources Cloud_upload ~size:17. Accent
                 ; heading "Verified bundle"
                 ]
             ; Theme.text
                 ~size:11.
                 ~tone:Muted
                 (summary.entrypoint ^ " · " ^ summary.environment)
             ; View.text
                 ~style:
                   (css
                      (Theme.mono_style ~size:10. ~weight:500 ~tone:Muted
                       @ [ Min_width (px 0.); Text_overflow Ellipsis ]))
                 id
             ; Theme.text ~size:11. ~tone:Muted label
             ; button ~enabled:can_check "Check published bundle" (fun () ->
                 Studio.act studio view (fun () -> Studio.check_verified_bundle studio))
             ]))
  in
  tab_rows
  @ source_controls
  @ saved_evidence
  @ runtime_capture
  @ prepared
  @ verified_bundle
;;

let close_command on_invoke =
  let id = Command.Id.of_string "ochat.studio.hide-pane" |> Or_error.ok_exn in
  let shortcut =
    Shortcut.create ~key:"escape" ~priority:Override ~text_input:Never ()
    |> Or_error.ok_exn
  in
  let command =
    Command.create ~id ~label:"Hide Studio pane" ~shortcuts:[ shortcut ] ~on_invoke ()
    |> Or_error.ok_exn
  in
  Command.Registry.create [ command ] |> Or_error.ok_exn
;;

let side resources pane controls ~footer ~width ~overlaid ~close =
  let title =
    match pane with
    | Explorer -> "Explorer"
    | Inspector -> "Agent definition"
  in
  let position : Style.Property.t list =
    if overlaid
    then (
      let offset_x = if equal pane Explorer then 8. else -8. in
      let shadow =
        Shadow.create
          ~color:(Color.rgba ~red:0 ~green:0 ~blue:0 ~alpha:84 |> Or_error.ok_exn)
          ~offset_x
          ~offset_y:0.
          ~blur:16.
          ~spread:0.
          ()
        |> Or_error.ok_exn
      in
      [ Position Absolute
      ; (match pane with
         | Explorer -> Style.Property.Left (px 0.)
         | Inspector -> Right (px 0.))
      ; Top (px 40.)
      ; Bottom (px 0.)
      ; Shadows [ shadow ]
      ])
    else [ Height (pc 100.) ]
  in
  let surface =
    css
      ([ Width (px width)
       ; Min_height (px 0.)
       ; Shrink 0.
       ; Direction Column
       ; fill toolbar
       ; Border_color rule
       ; (match pane with
          | Explorer -> Style.Property.Border_right_width 1.
          | Inspector -> Border_left_width 1.)
       ]
       @ position)
  in
  let header =
    View.row
      ~style:
        (css
           [ Min_height (px 40.)
           ; Align_items Center
           ; Justify_content Space_between
           ; Padding_left (px 12.)
           ; Padding_right (px 9.)
           ; Border_bottom_width 1.
           ; Border_color rule
           ])
      [ heading ~size:12. title
      ; glyph_button
          resources
          (if overlaid
           then Close
           else if equal pane Explorer
           then Sidebar
           else Inspector_panel_right)
          ~label:("Hide " ^ title)
          ~size:(if overlaid then 32. else 27.)
          close
      ]
  in
  let panel =
    View.column
      ~style:
        (css
           [ Grow 1.
           ; Width (pc 100.)
           ; Min_height (px 0.)
           ; Overflow_y Scroll
           ; Padding (px 7.)
           ; Gap (px 6.)
           ])
      controls
  in
  let content = header :: panel :: Option.to_list footer in
  if overlaid
  then
    View.focus_scope
      ~key:(key ("studio-pane-" ^ title))
      ~style:surface
      ~config:(Focus_scope.create ~trap:true ~auto_focus:true ())
      [ View.command_scope
          ~style:(css [ Direction Column; Grow 1.; Min_height (px 0.) ])
          ~commands:(close_command close)
          content
      ]
  else View.column ~key:(key ("studio-pane-" ^ title)) ~style:surface content
;;

let working_copy_footer resources (view : Studio.view) =
  Option.map (Option.both view.root view.endpoint) ~f:(fun (_, endpoint) ->
    let label =
      if Studio.Endpoint.is_borrowed endpoint
      then "Copy · " ^ Studio.Endpoint.name endpoint
      else "Local working copy"
    in
    View.row
      ~style:
        (css
           [ Min_height (px 39.)
           ; Padding_left (px 12.)
           ; Padding_right (px 12.)
           ; Align_items Center
           ; Gap (px 7.)
           ; Border_top_width 1.
           ; Border_color rule
           ])
      [ icon resources Workspace ~size:14. Muted
      ; View.text
          ~style:
            (css
               (Min_width (px 0.)
                :: Shrink 1.
                :: Text_overflow Ellipsis
                :: Theme.text_style ~size:10.5 ~weight:500 ~tone:Muted))
          label
      ])
;;

let toggle resources pane ~restored ~on_open =
  let label =
    match pane with
    | Explorer -> "Toggle Explorer"
    | Inspector -> "Toggle agent definition"
  in
  let glyph =
    match pane with
    | Explorer -> Resources.Icon.Sidebar
    | Inspector -> Inspector_panel_right
  in
  let button = glyph_button resources glyph ~label ~size:32. on_open in
  match restored with
  | Some generation ->
    View.focus_scope
      ~key:(key (sprintf "studio-return-%s-%d" label generation))
      ~config:(Focus_scope.create ~auto_focus:true ())
      [ button ]
  | None -> button
;;

let width pane ~available ~overlaid =
  match pane, overlaid with
  | Explorer, true -> Float.min available 150.
  | Inspector, true -> Float.min available 182.
  | Explorer, false -> if Float.(available <= 940.) then 150. else 178.
  | Inspector, false -> if Float.(available <= 940.) then 182. else 218.
;;

let render
      pane
      studio
      view
      resources
      ~width:available
      ~overlaid
      ~notice
      ~origin_note
      ~on_selected
      ~choose_folder
      ~close
  =
  let controls, footer =
    match pane with
    | Explorer ->
      ( explorer studio view resources ~notice ~on_selected ~choose_folder
      , working_copy_footer resources view )
    | Inspector ->
      let provenance =
        Option.map origin_note ~f:(fun note ->
          View.text
            ~style:
              (css
                 (Theme.text_style ~size:11. ~weight:500 ~tone:Muted
                  @ [ Min_width (px 0.); White_space Normal ]))
            note)
        |> Option.to_list
      in
      provenance @ inspected studio view resources, None
  in
  let width = width pane ~available ~overlaid in
  side resources pane controls ~footer ~width ~overlaid ~close
;;
