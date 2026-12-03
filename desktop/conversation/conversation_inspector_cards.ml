open! Core
open Gpuio
module Resources = Ochat_desktop_ui.Resources
module Theme = Ochat_desktop_ui.Desktop_theme
module Details = Conversation_details
module P = Agent_protocol

let key = Key.of_string_exn
let px = Length.px_exn
let rgb = Color.rgb_exn
let style = Style.create_exn
let fill color = Style.Property.Background (Background.solid (rgb color))

type palette =
  { accent : int
  ; border : int
  ; gradient_start : int
  ; mark_border : int
  ; mark_fill : int
  }

let attached =
  { accent = 0x86ddc8
  ; border = 0x485c65
  ; gradient_start = 0x1e252d
  ; mark_border = 0x4b636a
  ; mark_fill = 0x29353d
  }
;;

let disconnected =
  { accent = 0xf3bd88
  ; border = 0x605557
  ; gradient_start = 0x252328
  ; mark_border = 0x675b59
  ; mark_fill = 0x363135
  }
;;

let pinned =
  { accent = 0xbbadff
  ; border = 0x535271
  ; gradient_start = 0x222231
  ; mark_border = 0x595678
  ; mark_fill = 0x2f2f44
  }
;;

let identified ?(style = Style.empty) ~label id value =
  let label = label ^ " " ^ id in
  let info = Accessibility.create ~role:Group ~label () |> Or_error.ok_exn in
  View.with_accessibility (View.row ~style [ value ]) info |> Or_error.ok_exn
;;

let identity_name name =
  View.text
    ~style:
      (style
         (Theme.text_style ~size:14. ~weight:670 ~tone:Primary
          @ [ Grow 1.; Min_width (px 0.); Text_overflow Ellipsis; White_space No_wrap ]))
    name
;;

let identity_card ~resources palette ~label ~name ~decoration ~icon extra =
  let mark =
    View.row
      ~style:
        (style
           [ Width (px 33.)
           ; Height (px 33.)
           ; Shrink 0.
           ; Align_items Center
           ; Justify_content Center
           ; Radius 7.
           ; Border_width 1.
           ; Border_color (rgb palette.mark_border)
           ; fill palette.mark_fill
           ])
      [ Resources.icon resources icon ~size:17. ~color:(rgb palette.accent) () ]
  in
  View.column
    ~style:
      (style
         [ Gap (px 7.)
         ; Min_height (px 60.)
         ; Padding (px 10.)
         ; Radius 9.
         ; Border_width 1.
         ; Border_color (rgb palette.border)
         ; Background (Theme.gradient ~angle:118. palette.gradient_start 0x191a25)
         ])
    (View.row
       ~style:(style [ Gap (px 8.); Align_items Center ])
       [ mark
       ; View.column
           ~style:(style [ Grow 1.; Min_width (px 0.) ])
           [ Theme.text ~size:11. ~tone:Muted label; name ]
       ; decoration
       ]
     :: extra)
;;

let host_card ~resources palette host status =
  let name =
    identity_name (Details.Host.name host)
    |> identified ~label:"Verified runtime" (P.Id.Server.to_string (Details.Host.id host))
  in
  let decoration =
    View.row
      ~style:(style [ Align_items Center; Gap (px 5.); Shrink 0. ])
      [ View.row
          ~style:
            (style [ Width (px 5.); Height (px 5.); Radius 2.5; fill palette.accent ])
          []
      ; View.text
          ~style:
            (style [ Font_size 11.5; Font_weight 590; Foreground (rgb palette.accent) ])
          status
      ]
  in
  identity_card
    ~resources
    palette
    ~label:"Runtime host"
    ~name
    ~decoration
    ~icon:Runtime
    []
;;

let pin_card ~resources (facts : Details.facts) =
  let decoration =
    match facts.pin with
    | None -> Theme.text ~size:11.5 ~tone:Muted "Revision unavailable"
    | Some pin ->
      View.text
        ~style:
          (style
             (Theme.mono_style ~size:11. ~weight:500 ~tone:Accent
              @ [ Padding_left (px 4.)
                ; Padding_right (px 4.)
                ; Border_width 1.
                ; Border_color (rgb pinned.border)
                ; Radius 4.
                ; fill pinned.mark_fill
                ]))
        (Details.fingerprint pin)
      |> identified ~label:"Pinned revision" (P.Id.Prompt_revision.to_string pin)
  in
  let workspace =
    let value =
      View.text
        ~style:
          (style
             (Theme.text_style ~size:12. ~weight:600 ~tone:Secondary
              @ [ Grow 1.
                ; Min_width (px 0.)
                ; Text_overflow Ellipsis
                ; White_space No_wrap
                ; Text_align Right
                ]))
        facts.workspace
    in
    let value =
      match facts.workspace_id with
      | None -> value
      | Some id ->
        identified
          ~style:(style [ Grow 1.; Min_width (px 0.) ])
          ~label:"Workspace instance"
          (P.Id.Workspace_instance.to_string id)
          value
    in
    View.row
      ~style:(style [ Align_items Center; Gap (px 6.) ])
      [ Resources.icon resources Workspace ~size:12. ~color:(Theme.color Accent) ()
      ; Theme.text ~size:12. ~tone:Muted "Workspace"
      ; value
      ]
  in
  identity_card
    ~resources
    pinned
    ~label:"Pinned agent"
    ~name:
      (identity_name facts.agent
       |> identified
            ~style:(style [ Min_width (px 0.) ])
            ~label:"Pinned agent source"
            facts.agent)
    ~decoration
    ~icon:Bot
    [ workspace ]
;;

let row label value =
  View.row
    ~style:(style [ Gap (px 8.); Justify_content Space_between; Align_items Center ])
    [ Theme.text ~size:12. ~tone:Muted label; Theme.text ~size:12. ~tone:Secondary value ]
;;

let unavailable title detail =
  View.column
    ~style:
      (style
         [ Gap (px 6.)
         ; Padding (px 10.)
         ; Radius 8.
         ; Border_width 1.
         ; Border_color Theme.line
         ])
    [ Theme.text ~size:13. ~weight:650 title; Theme.text ~size:12. ~tone:Muted detail ]
;;

let detail_rows ~resources ~activity ~controls ~configuration ~prompt_upgrade = function
  | Details.Current facts ->
    let status =
      match facts.access with
      | Reader -> "Read-only"
      | Owner | Writer -> "Attached"
    in
    let lifecycle =
      match facts.desired with
      | Running -> "Running"
      | Stopped -> "Stopped"
    in
    [ key "host", host_card ~resources attached facts.host status
    ; key "pin", pin_card ~resources facts
    ]
    @ Option.to_list prompt_upgrade
    @ Option.to_list configuration
    @ [ ( key "lifecycle"
        , View.column
            ~style:
              (style
                 [ Gap (px 6.)
                 ; Margin_top (px 6.)
                 ; Padding_top (px 13.)
                 ; Border_top_width 1.
                 ; Border_color Theme.line
                 ])
            ([ identified
                 ~label:"Session"
                 (P.Id.Session.to_string facts.session)
                 (View.row
                    ~style:(style [ Align_items Center; Gap (px 6.) ])
                    [ Resources.icon
                        resources
                        Power
                        ~size:13.
                        ~color:(Theme.color Muted)
                        ()
                    ; Theme.text ~size:13.5 ~weight:660 "Session controls"
                    ])
             ; row "Attachment" (Details.Access.label facts.access)
             ; row "Lifecycle" lifecycle
             ; row "Activity" activity
             ]
             @ controls) )
      ]
  | Reconnecting host ->
    [ key "connection", host_card ~resources disconnected host "Reconnecting" ]
  | Disconnected host ->
    [ key "connection", host_card ~resources disconnected host "Disconnected" ]
  | Unavailable ->
    [ ( key "unavailable"
      , unavailable
          "Session details unavailable"
          "Verify access to this session to see its details." )
    ]
;;
