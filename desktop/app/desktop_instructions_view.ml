open! Core
open Gpuio
open Ochat_desktop_ui
open Style.Property
module Model = Desktop_instructions
module W = Model.W
module Package = Model.Package
module Theme = Desktop_theme

let style = Style.create_exn
let px = Length.px_exn
let rgb = Color.rgb_exn
let key = Key.of_string_exn
let fill color = Background (Background.solid color)
let text = Theme.text
let muted = text ~size:12. ~tone:Muted
let title = text ~size:13. ~weight:645
let gap length = style [ Gap (px length); Min_width (px 0.) ]

let stable_key prefix identity =
  Chatml_source.Digest.of_contents identity ~checkpoint:ignore
  |> Chatml_source.Digest.to_hex
  |> fun digest -> key (prefix ^ "-" ^ digest)
;;

let member_path (member : W.Member.t) = Source.Portable_path.to_string member.member

let qualified (member : W.Member.t) =
  String.concat ~sep:" · " [ W.Root_id.to_string member.root; member_path member ]
;;

let short digest = String.prefix (Chatml_source.Digest.to_hex digest) 12

let row contents =
  View.row ~style:(style [ Gap (px 7.); Align_items Center; Wrap Wrap ]) contents
;;

let button ~resources ~icon ~enabled ~label action =
  let tone = if enabled then Theme.Primary else Muted in
  let contents =
    View.row
      ~style:(style [ Align_items Center; Gap (px 6.); Min_width (px 0.) ])
      [ Resources.icon resources icon ~size:13. ~color:(Theme.color tone) ()
      ; View.text
          ~style:
            (style (White_space No_wrap :: Theme.text_style ~size:12. ~weight:600 ~tone))
          label
      ]
  in
  let button_style =
    Style.merge
      [ Theme.button_style ~kind:Default ~compact:false
      ; style
          [ Min_height (px 30.)
          ; Padding_top (px 3.)
          ; Padding_bottom (px 3.)
          ; Padding_left (px 8.)
          ; Padding_right (px 8.)
          ; Radius 6.
          ]
      ]
  in
  View.button_with_content
    ~key:(key label)
    ~style:button_style
    ~disabled:(not enabled)
    ~accessible_name:label
    ~on_click:action
    contents
  |> Or_error.ok_exn
;;

let note ~key:note_key (preview : W.Preview.t) =
  View.column
    ~key:note_key
    ~style:
      (style
         [ Padding (px 8.)
         ; Border_left_width 2.
         ; Border_color Theme.focus
         ; fill Theme.panel
         ; Min_width (px 0.)
         ; Max_height (px 220.)
         ; Overflow_y Scroll
         ])
    [ (let style =
         style (User_select true :: Theme.text_style ~size:12. ~weight:500 ~tone:Secondary)
       in
       match
         Studio_source_highlighting.Source_preview.markdown_text
           ~contents:preview.contents
       with
       | Some content -> View.styled_text ~style content
       | None -> View.text ~style preview.contents)
    ]
;;

let disclosure ~key:disclosure_key ~enabled ~label ~preview action =
  let expanded = Option.is_some preview in
  let trigger_style =
    style
      [ Padding (px 0.)
      ; Padding_left (px 3.)
      ; Border_width 1.
      ; Border_color (Color.with_opacity Theme.line 0. |> Or_error.ok_exn)
      ; fill Theme.canvas
      ; Justify_content Start
      ; Min_height (px 24.)
      ; Min_width (px 0.)
      ; Radius 4.
      ]
    |> fun base ->
    Style.with_state_exn base Focused [ fill Theme.panel; Border_color Theme.focus ]
  in
  let trigger =
    View.button_with_content
      ~style:trigger_style
      ~disabled:(not enabled)
      ~accessible_name:label
      ~on_click:action
      (View.row
         ~style:(style [ Gap (px 6.); Align_items Center; Min_width (px 0.) ])
         [ muted (if expanded then "▾" else "▸"); muted label ])
    |> Or_error.ok_exn
  in
  View.disclosure_with_header
    ~key:disclosure_key
    ~style:(gap 2.)
    ~header_style:(style [ Direction Row_reverse; Gap (px 0.) ])
    ~label
    ~expanded
    ~hidden:Unmount
    ~header:[]
    ~trigger
    (Option.to_list (Option.map preview ~f:(note ~key:(key "body"))))
  |> Or_error.ok_exn
;;

let disclosures ~enabled ~label ~package ~preview do_disclose =
  match Package.members package with
  | [] -> []
  | members ->
    let many = List.length members > 1 in
    List.map members ~f:(fun member ->
      let name = if many then label ^ " · " ^ member_path member else label in
      let preview =
        Option.filter preview ~f:(fun (preview : W.Preview.t) ->
          W.Member.equal preview.member member)
      in
      disclosure
        ~key:(stable_key label (qualified member))
        ~enabled
        ~label:name
        ~preview
        (fun () -> do_disclose package member))
;;

let pin_line revision (pinned : Package.t) =
  match Package.members pinned with
  | [] -> muted (sprintf "Effective selection · r%Ld" revision)
  | [ member ] ->
    let digest = Chatml_source.Digest.to_hex member.digest in
    let accessible =
      Accessibility.create
        ~role:Group
        ~label:(sprintf "Effective selection · r%Ld · SHA-256 %s" revision digest)
        ()
      |> Or_error.ok_exn
    in
    View.with_accessibility
      (muted (sprintf "Effective selection · r%Ld · %s" revision (short member.digest)))
      accessible
    |> Or_error.ok_exn
  | members ->
    muted
      (sprintf
         "Effective selection · r%Ld · %d pinned members"
         revision
         (List.length members))
;;

let labeled_source ~label ~identity =
  let accessible =
    Accessibility.create ~role:Group ~label:identity () |> Or_error.ok_exn
  in
  View.with_accessibility (muted label) accessible |> Or_error.ok_exn
;;

let source_line ~discovered package =
  match package with
  | Package.Skill member ->
    let prefix = if discovered then "Discovered in " else "Pinned source · " in
    labeled_source
      ~label:(prefix ^ member_path member)
      ~identity:(prefix ^ qualified member)
  | Project source ->
    (match W.Source_request.selection source with
     | Project { root; scope } ->
       let location =
         Option.value_map
           scope
           ~default:"configured root"
           ~f:Source.Portable_path.to_string
       in
       labeled_source
         ~label:("Authorized project source · " ^ location)
         ~identity:(W.Root_id.to_string root ^ " · " ^ location)
     | Skills _ -> muted "Authorized instruction source")
;;

let card t access ~resources ~show_refresh ~ready (card : Model.card) =
  let package = card.offered in
  let selected = Option.is_some card.selected in
  let action ~icon ~enabled ~label f = button ~resources ~icon ~enabled ~label f in
  let refresh =
    if show_refresh
    then
      [ action
          ~icon:Refresh_cw
          ~enabled:ready.Model.can_refresh
          ~label:"Refresh discovery"
          (fun () -> Model.refresh t access)
      ]
    else []
  in
  let read_source =
    disclosures
      ~enabled:ready.can_preview
      ~label:"Inspect source instructions"
      ~package
      ~preview:card.source_preview
      (Model.disclose t access Source)
  in
  let captured =
    Option.value_map card.captured ~default:[] ~f:(fun capture ->
      let described =
        match Package.members package with
        | [ member ] -> " · " ^ Filename.basename (member_path member)
        | _ -> ""
      in
      muted ("Captured sha256 " ^ short capture.capture_id ^ described)
      :: disclosures
           ~enabled:ready.can_preview
           ~label:"Read captured snapshot"
           ~package
           ~preview:card.captured_preview
           (Model.disclose t access Captured))
  in
  let write =
    Option.to_list
      (Option.map card.captured ~f:(fun _ ->
         action
           ~icon:Circle_check
           ~enabled:ready.can_activate
           ~label:(if selected then "Replace with capture" else "Activate capture")
           (fun () -> Model.activate t access package)))
    @ Option.to_list
        (Option.map card.selected ~f:(fun pinned ->
           action
             ~icon:Close
             ~enabled:ready.can_remove
             ~label:"Remove selection"
             (fun () -> Model.remove t access pinned)))
  in
  let accessible =
    Accessibility.create ~role:Group ~label:(Package.name package) () |> Or_error.ok_exn
  in
  View.column
    ~style:
      (style
         [ Gap (px 7.)
         ; Padding_left (px 10.)
         ; Padding_right (px 10.)
         ; Padding_top (px 8.)
         ; Padding_bottom (px 9.)
         ; fill Theme.canvas
         ; Border_width 1.
         ; Border_color Theme.line
         ; Radius 7.
         ; Min_width (px 0.)
         ])
    ([ text ~size:13. ~weight:630 (Package.name package)
     ; muted (if selected then "Selected by this session" else "Available on this host")
     ]
     @ Option.to_list (Option.map card.selected ~f:(pin_line ready.selected_revision))
     @ [ source_line ~discovered:card.discovered package ]
     @ (match package, card.selected with
        | Skill member, Some pinned
          when card.discovered && not (Package.equal package pinned) ->
          [ labeled_source
              ~label:("Source changed · " ^ short member.digest)
              ~identity:
                ("Source changed · SHA-256 " ^ Chatml_source.Digest.to_hex member.digest)
          ]
        | _ -> [])
     @ read_source
     @ [ row
           (refresh
            @ [ action
                  ~icon:Inspector_layers
                  ~enabled:ready.can_capture
                  ~label:"Capture snapshot"
                  (fun () -> Model.capture t access package)
              ])
       ]
     @ captured
     @ if List.is_empty write then [] else [ row write ])
  |> fun contents -> View.with_accessibility contents accessible |> Or_error.ok_exn
;;

let rows mounted ~resources =
  let t, access = Desktop_conversation.instructions mounted in
  let heading = key "instruction-packages", title "Instruction packages" in
  let guidance =
    ( key "instruction-authority"
    , muted "Instructions provide guidance. Tool permissions follow the host policy." )
  in
  let refresh ~enabled =
    button ~resources ~icon:Refresh_cw ~enabled ~label:"Refresh discovery" (fun () ->
      Model.refresh t access)
  in
  let body =
    match Model.present t access with
    | Checking -> [ key "checking-instructions", muted "Checking instruction packages…" ]
    | Unavailable { message; can_retry } ->
      [ ( key "unavailable-instructions"
        , View.column
            ~style:(gap 8.)
            ([ text ~tone:Secondary ~size:13. message ]
             @ if can_retry then [ row [ refresh ~enabled:true ] ] else []) )
      ]
    | Ready ready ->
      let single = Int.equal (List.length ready.cards) 1 in
      let cards =
        List.map ready.cards ~f:(fun item ->
          ( stable_key "package" (Package.key item.offered)
          , card t access ~resources ~show_refresh:single ~ready item ))
      in
      let intro =
        if single
        then []
        else
          [ ( key "instruction-discovery"
            , View.column
                ~style:(gap 7.)
                ((if List.is_empty ready.cards
                  then
                    [ muted
                        "Refresh discovery to find instruction packages on this runtime."
                    ]
                  else [])
                 @ [ row [ refresh ~enabled:ready.can_refresh ] ]) )
          ]
      in
      let projects =
        List.map ready.roots ~f:(fun root ->
          let name = W.Root_id.to_string root in
          ( stable_key "project-source" name
          , View.column
              ~style:(gap 5.)
              [ labeled_source
                  ~label:("Project guidance · " ^ String.prefix name 17)
                  ~identity:("Project guidance · " ^ name)
              ; row
                  [ button
                      ~resources
                      ~icon:Inspector_layers
                      ~enabled:ready.can_refresh
                      ~label:"Discover project guidance"
                      (fun () -> Model.discover_project t access root)
                  ]
              ] ))
      in
      let skipped =
        if ready.skipped = 0
        then []
        else
          [ ( key "instruction-skipped"
            , muted (sprintf "%d source entries could not be offered." ready.skipped) )
          ]
      in
      let decision =
        Option.to_list
          (Option.map ready.guidance ~f:(fun reason ->
             ( key "instruction-selection-guidance"
             , View.column
                 ~style:(gap 6.)
                 ([ muted reason ]
                  @
                  if ready.can_retry
                  then
                    [ row
                        [ button
                            ~resources
                            ~icon:Refresh_cw
                            ~enabled:true
                            ~label:"Retry original change"
                            (fun () -> Model.retry t access)
                        ]
                    ]
                  else []) )))
      in
      let issue =
        Option.to_list
          (Option.map ready.issue ~f:(fun issue ->
             key "instruction-issue", text ~size:12. ~tone:Attention issue))
      in
      intro @ cards @ decision @ issue @ skipped @ projects
  in
  heading :: (body @ [ guidance ])
;;
