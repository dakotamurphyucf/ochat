open! Core
open Gpuio
open Ochat_desktop_ui
module Effect = Bonsai.Effect
module Theme = Desktop_theme
module Hosts = Desktop_hosts
module Profile = Hosts.Profile
module P = Agent_protocol
module Access = Ochat_desktop_hosts.Runtime_access
module Authority = Ochat_desktop_session.Session_runtime.Authority

let px = Length.px_exn
let pct = Length.percent_exn
let rgb = Color.rgb_exn
let style = Style.create_exn
let key = Key.of_string_exn
let solid color = Style.Property.Background (Background.solid color)
let line = Theme.line

let role ?description ?current role view =
  let accessibility =
    Accessibility.create ?description ?current ?role () |> Or_error.ok_exn
  in
  View.with_accessibility view accessibility |> Or_error.ok_exn
;;

let focus_after_write id view =
  (* A fresh scope requests native entry once for this settled dialog. *)
  View.focus_scope
    ~key:(key ("runtime-focus:" ^ Int.to_string id))
    ~config:(Focus_scope.create ~auto_focus:true ())
    [ view ]
;;

let glyph resources icon size color = Resources.icon resources icon ~size ~color ()

let mark resources ~large ~local =
  let size = if large then 50. else 35. in
  View.row
    ~style:
      (style
         [ Width (px size)
         ; Height (px size)
         ; Shrink 0.
         ; Align_items Center
         ; Justify_content Center
         ; Radius (if large then 13. else 8.)
         ; Border_width 1.
         ; Border_color (if large then rgb 0x48636c else line)
         ; solid (if large then rgb 0x2d4049 else Theme.raised)
         ])
    [ glyph
        resources
        (if local then Laptop else Server)
        (if large then 25. else 19.)
        (rgb (if large then 0xb2e8e5 else if local then 0x9fe1ce else 0xadcbff))
    ]
;;

let badge ~compact text (tone : Theme.tone) =
  let background, border =
    match tone with
    | Success -> 0x293b3c, 0x425c58
    | Attention -> 0x392f31, 0x605046
    | Danger -> 0x3b2a37, 0x64404f
    | _ -> 0x282a36, 0x494b58
  in
  let color = Theme.color tone in
  View.row
    ~style:
      (style
         [ Align_self Start
         ; Align_items Center
         ; Shrink 0.
         ; Gap (px 6.)
         ; Padding_left (px (if compact then 6. else 8.))
         ; Padding_right (px (if compact then 6. else 8.))
         ; Padding_top (px (if compact then 2. else 4.))
         ; Padding_bottom (px (if compact then 2. else 4.))
         ; Radius 20.
         ; solid (rgb background)
         ; Border_width 1.
         ; Border_color (rgb border)
         ])
    [ View.row ~style:(style [ Width (px 5.); Height (px 5.); Radius 3.; solid color ]) []
    ; Theme.text ~size:(if compact then 10. else 11.) ~weight:560 ~tone text
    ]
;;

let remote_status = function
  | Hosts.Saved -> "Disconnected", Theme.Attention
  | Checking -> "Verifying access", Attention
  | Verified _ -> "Verified", Success
  | Identity_changed (Server_changed _) -> "Identity mismatch", Danger
  | Identity_changed (Account_changed _) -> "Access changed", Danger
  | Offline _ -> "Disconnected", Attention
;;

let selector resources ~selected ~compact ~local ~press ~name ~status =
  let state, tone = status in
  let surface =
    style
      [ Display Flex
      ; Width (pct 100.)
      ; Padding_left (px 12.)
      ; Padding_right (px 12.)
      ; Padding_top (px 11.)
      ; Padding_bottom (px 11.)
      ; Radius 11.
      ; Border_width 1.
      ; Border_color (if selected then rgb 0x736684 else line)
      ; solid (if selected then rgb 0x323041 else Theme.panel)
      ]
    |> fun surface ->
    Style.with_state_exn surface Hovered [ solid Theme.raised ]
    |> fun surface ->
    Style.with_state_exn surface Focused [ Border_color Theme.focus; Border_width 2. ]
  in
  let view =
    View.button_with_content
      ~key:(key ((if local then "local:" else "peer:") ^ name))
      ~style:surface
      ~accessible_name:name
      ~on_click:press
      (View.row
         ~style:(style [ Width (pct 100.); Align_items Start; Gap (px 10.) ])
         [ mark resources ~large:false ~local
         ; View.column
             ~style:(style [ Min_width (px 0.); Grow 1.; Gap (px 2.) ])
             [ Theme.text ~size:13. ~weight:610 name
             ; Theme.text
                 ~size:11.
                 ~tone:Muted
                 (if local then "Local runtime" else "Remote runtime")
             ; badge ~compact state tone
             ]
         ])
    |> Or_error.ok_exn
  in
  if selected then role ~description:"Selected runtime" ~current:True None view else view
;;

let fact ?(flex = false) label value =
  View.column
    ~style:
      (style
         ([ Style.Property.Min_width (px 0.); Gap (px 4.) ]
          @ if flex then [ Basis (px 0.); Grow 1. ] else []))
    [ role (Some Term) (Theme.text ~size:12. ~tone:Muted label)
    ; role (Some Definition) (Theme.text ~size:13. ~weight:550 value)
    ]
;;

let account (account : Profile.Account.t) =
  P.Id.Principal.to_string account.principal ^ " · " ^ account.authentication_kind
;;

let authority_facts ~(authority : Profile.Authority.t) ~saved ~session_access ~compact =
  let host =
    fact
      ~flex:true
      (if saved then "Saved host identity" else "Host identity")
      (P.Id.Server.to_string authority.server)
  in
  let principal =
    fact
      ~flex:true
      (if saved then "Saved account" else "Authenticated account")
      (account authority.account)
  in
  let row children = View.row ~style:(style [ Gap (px 12.) ]) children in
  (if compact
   then
     View.column
       ~style:(style [ Gap (px 12.) ])
       [ row [ host; principal ]; fact "Session access" session_access ]
   else row [ host; principal; fact ~flex:true "Session access" session_access ])
  |> role (Some Description_list)
;;

let session_access_label : Access.session -> string = function
  | Read_and_write -> "Read and write"
  | Read_only -> "Read only"
  | Read_and_control -> "Read and permitted controls"
  | Send_only -> "Messaging without transcript access"
  | Create -> "Can create sessions"
  | Limited -> "Limited session access"
  | Unavailable -> "Unavailable"
;;

let diagram resources ~compact ~local ~live ~transport ~name =
  let color = Theme.color (if live then Success else Muted) in
  let endpoint icon caption =
    let group = if compact then View.column else View.row in
    group
      ~style:
        (style
           [ Basis (px 0.)
           ; Grow 1.
           ; Min_width (px 0.)
           ; Min_height (px (if compact then 55. else 39.))
           ; Padding_top (px 6.)
           ; Padding_bottom (px 6.)
           ; Padding_left (px 8.)
           ; Padding_right (px 8.)
           ; Gap (px (if compact then 3. else 7.))
           ; Align_items Center
           ; Justify_content Center
           ; Radius 8.
           ; Border_width 1.
           ; Border_color line
           ; solid Theme.panel
           ])
      [ glyph resources icon 18. color
      ; View.text
          ~style:
            (style
               (Text_align Center :: Theme.text_style ~size:11. ~weight:500 ~tone:Primary))
          caption
      ]
  in
  let dash () =
    View.row ~style:(style [ Width (px 3.); Height (px 2.); Shrink 0.; solid color ]) []
  in
  let node () =
    View.row
      ~style:(style [ Width (px 6.); Height (px 6.); Shrink 0.; Radius 3.; solid color ])
      []
  in
  View.row
    ~style:
      (style
         [ Align_items Center
         ; Min_height (px 108.)
         ; Padding (px (if compact then 8. else 16.))
         ; Radius 10.
         ; Gap (px (if compact then 6. else 12.))
         ; solid Theme.canvas
         ; Border_width 1.
         ; Border_color line
         ])
    [ endpoint App_window "OChat Desktop"
    ; View.column
        ~style:
          (style
             [ Align_items Center
             ; Basis (px 4.)
             ; Grow 1.5
             ; Min_width (px 40.)
             ; Gap (px 6.)
             ])
        [ Theme.text ~size:10. ~tone:(if live then Success else Muted) transport
        ; View.row
            ~style:
              (style
                 [ Width (pct 100.); Min_width (px 0.); Align_items Center; Gap (px 3.) ])
            [ node ()
            ; View.row
                ~style:
                  (style
                     [ Grow 1.
                     ; Basis (px 0.)
                     ; Align_items Center
                     ; Gap (px 5.)
                     ; Overflow_x Hidden
                     ])
                (List.init 44 ~f:(fun _ -> dash ()))
            ; node ()
            ]
        ]
    ; endpoint
        (if local then Laptop else Server)
        (if local then "Embedded runtime" else name)
    ]
;;

let notice resources ~title ~detail ~icon =
  View.row
    ~style:
      (style
         [ Gap (px 11.)
         ; Padding (px 12.)
         ; Radius 9.
         ; Align_items Start
         ; solid (rgb 0x302c37)
         ; Border_width 1.
         ; Border_color (rgb 0x66544c)
         ])
    [ glyph resources icon 18. (Theme.color Attention)
    ; View.column
        ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 3.) ])
        [ Theme.text ~size:12. ~weight:650 title
        ; Theme.text ~size:11. ~tone:Secondary detail
        ]
    ]
  |> role (Some Status)
;;

let supporting resources ~stack ~compact ~local ~provider ~permission ~run_recovery =
  let card icon title body =
    View.column
      ~style:
        (style
           ([ Style.Property.Padding (px 17.)
            ; Gap (px 11.)
            ; Radius 15.
            ; solid Theme.panel
            ; Border_width 1.
            ; Border_color line
            ; Min_width (px 0.)
            ]
            @ if stack then [] else [ Basis (px 0.); Grow 1. ]))
      (View.row
         ~style:(style [ Align_items Center; Gap (px 8.) ])
         [ glyph resources icon 18. (Theme.color Accent)
         ; Theme.text ~size:15. ~weight:650 title
         ]
       :: body)
  in
  let container = if stack then View.column else View.row in
  container
    ~style:(style [ Gap (px 12.); Align_items Stretch ])
    [ card
        Key_round
        "Provider access"
        (Provider_access_view.card
           provider
           ~resources
           ~compact
           ~fallback:
             (match permission with
              | Some false -> "This account cannot view provider status."
              | Some true -> "This account has provider view permission."
              | None -> "Verify this runtime to see the account’s provider access."))
    ; (if local
       then
         card
           Power
           "Runtime lifetime"
           [ Theme.text
               ~size:13.
               ~tone:Secondary
               "OChat owns this runtime. Quitting ends local work. Saved sessions reopen \
                with the app."
           ]
       else
         card
           History
           "Session recovery"
           (Theme.text
              ~size:13.
              ~tone:Secondary
              "Reconnect to verify this runtime and its account. Named runtime work can \
               continue independently."
            :: List.map run_recovery ~f:(Runtime_run_receipt_view.render ~compact)))
    ]
;;

let control
      resources
      ~compact
      ?(kind = Theme.Default)
      ?(enabled = true)
      ?(loading = false)
      ~icon
      ~label
      press
  =
  let ink =
    match kind with
    | Theme.Primary_button -> rgb 0x231a3c
    | _ -> Theme.color Primary
  in
  View.button_with_content
    ~key:(key label)
    ~style:(Theme.button_style ~kind ~compact)
    ~accessible_name:label
    ~config:(Button.Config.create ~loading ())
    ~on_click:press
    ~disabled:(not enabled)
    (View.row
       ~style:(style [ Align_items Center; Gap (px 7.) ])
       [ glyph resources icon 15. ink
       ; View.text ~style:(style [ Foreground ink; Font_size 13.; Font_weight 560 ]) label
       ])
  |> Or_error.ok_exn
;;

type detail =
  { name : string
  ; endpoint : string
  ; transport : string
  ; status : string * Theme.tone
  ; active : bool
  ; authority : Profile.Authority.t option
  ; saved : bool
  ; access : string
  ; provider : bool option
  ; warning : (string * string * Resources.Icon.t) option
  ; actions : Workbench.action View.t list
  }

let local_detail local ~resources ~compact ~browse ~setup =
  let principal, authority =
    match local with
    | None -> None, None
    | Some host ->
      let connected =
        Ochat_desktop_session.Session_runtime.authority (Local_host.runtime host)
      in
      let principal = Authority.principal connected in
      ( Some principal
      , Some
          (Profile.Authority.of_identity
             ~server:(Authority.server_id connected)
             ~principal) )
  in
  let status, actions =
    if Option.is_some local
    then
      ( ("Connected", Theme.Success)
      , [ control
            resources
            ~compact
            ~label:"Browse sessions"
            ~kind:Primary_button
            ~icon:Arrow_right
            browse
        ] )
    else
      ( ("Not configured", Theme.Muted)
      , [ control
            resources
            ~compact
            ~label:"Configure local runtime"
            ~kind:Primary_button
            ~icon:Arrow_right
            setup
        ] )
  in
  { name = "This Mac"
  ; endpoint = "In-process · Embedded runtime"
  ; transport = "In-process"
  ; status
  ; active = Option.is_some local
  ; authority
  ; saved = false
  ; access =
      Option.value_map principal ~default:"Unavailable" ~f:(fun principal ->
        session_access_label (Access.of_principal principal).session)
  ; provider =
      Option.map principal ~f:(fun principal ->
        (Access.of_principal principal).provider_view)
  ; warning = None
  ; actions
  }
;;

let remote_detail hosts profile state ~resources ~compact ~browse =
  let authority, saved, access, provider, warning, primary =
    let check kind ~loading =
      control
        resources
        ~compact
        ~loading
        ~kind
        ~icon:Refresh_cw
        ~label:"Reconnect"
        (fun () -> Hosts.reconnect hosts profile)
    in
    match (state : Hosts.remote_state) with
    | Verified initialized ->
      let access = Access.of_principal initialized.principal in
      let warning =
        if Access.equal_session access.session Read_only
        then
          Some
            ( "Read-only access"
            , "This account can read transcripts. Sending messages and session controls \
               require additional grants."
            , Resources.Icon.Shield_alert )
        else None
      in
      ( Some (Profile.Authority.of_initialize initialized)
      , false
      , session_access_label access.session
      , Some access.provider_view
      , warning
      , (match Hosts.verified hosts with
         | Some verified
           when P.Principal.has_scope initialized.principal View_session_transcript ->
           [ control
               resources
               ~compact
               ~kind:Primary_button
               ~label:"Browse sessions"
               ~icon:Arrow_right
               (fun () ->
                  Hosts.visit_verified verified ~f:(fun profile ->
                    browse (Library_hosts.Named profile)))
           ; check Theme.Default ~loading:false
           ]
         | _ -> [ check Theme.Primary_button ~loading:false ])
        @ [ control
              resources
              ~compact
              ~kind:Default
              ~label:"Disconnect catalog"
              ~icon:Unplug
              (fun () -> Hosts.disconnect hosts profile initialized)
          ] )
    | Identity_changed mismatch ->
      let title =
        match mismatch with
        | Server_changed _ -> "Host identity changed"
        | Account_changed _ -> "Authenticated account changed"
      in
      ( None
      , false
      , "Unavailable"
      , None
      , Some
          (title, "Review the changed identity before using this runtime.", Shield_alert)
      , [ control
            resources
            ~compact
            ~kind:Primary_button
            ~icon:Shield_alert
            ~label:"Review connection"
            (fun () -> Hosts.review hosts profile)
        ] )
    | Checking ->
      ( Some (Profile.authority profile)
      , true
      , "Verifying access"
      , None
      , Some
          ( "Verifying host and account"
          , "Checking the saved identity and current account."
          , Refresh_cw )
      , [ check Theme.Primary_button ~loading:true ] )
    | Saved | Offline _ ->
      let explanation =
        match state with
        | Offline detail -> detail
        | _ -> "Reconnect to verify access to this saved runtime."
      in
      ( Some (Profile.authority profile)
      , true
      , "Unavailable"
      , None
      , Some
          ( (match state with
             | Offline _ -> "Connection interrupted"
             | _ -> "Disconnected")
          , explanation
          , Unplug )
      , [ check Theme.Primary_button ~loading:false ] )
  in
  let descriptor = Profile.descriptor profile in
  let active =
    match state with
    | Verified _ -> true
    | _ -> false
  in
  { name = Profile.name profile
  ; endpoint = Profile.Descriptor.description descriptor
  ; transport =
      (match Profile.Descriptor.transport descriptor with
       | Unix_socket -> "Unix socket"
       | Http -> "HTTP"
       | Https -> "HTTPS")
  ; status = remote_status state
  ; active
  ; authority
  ; saved
  ; access
  ; provider
  ; warning
  ; actions =
      primary
      @ [ Theme.button
            ~compact
            ~enabled:(Hosts.can_pair hosts)
            ~label:"Forget profile"
            ~on_press:(fun () -> Hosts.forget hosts profile)
            ()
        ]
  }
;;

let overview resources ~compact ~stack ~local details =
  let status, tone = details.status in
  let label =
    View.column
      ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 4.) ])
      [ Theme.text ~size:(if stack then 19. else 22.) ~weight:650 details.name
      ; Theme.text ~size:12. ~tone:Muted details.endpoint
      ]
  in
  View.column
    ~style:
      (style
         [ Padding (px (if stack then 13. else 24.))
         ; Min_width (px 0.)
         ; Gap (px 19.)
         ; Radius 15.
         ; Border_width 1.
         ; Border_color (rgb 0x424858)
         ; Background (Theme.gradient ~angle:145. 0x293744 0x20232f)
         ])
    ([ View.row
         ~style:(style [ Gap (px 13.); Align_items Center ])
         [ mark resources ~large:true ~local; label; badge ~compact status tone ]
     ; diagram
         resources
         ~compact:stack
         ~local
         ~live:details.active
         ~transport:details.transport
         ~name:details.name
     ; (match details.authority with
        | None -> fact "Session access" details.access
        | Some authority ->
          authority_facts
            ~authority
            ~saved:details.saved
            ~session_access:details.access
            ~compact:stack)
     ]
     @ Option.value_map details.warning ~default:[] ~f:(fun (title, detail, icon) ->
       [ notice resources ~title ~detail ~icon ])
     @ [ View.row
           ~style:(style [ Gap (px 8.); Wrap Wrap; Align_items Center ])
           details.actions
       ])
;;

let render hosts ~provider ~run_recovery ~local ~layout ~resources ~browse ~setup_local =
  let width = Workbench.Layout.width layout in
  let inset = Float.clamp_exn (0.039 *. width) ~min:24. ~max:54. in
  let available =
    Float.min 1270. (Workbench.Layout.content_width layout) -. (2. *. inset)
  in
  let compact = Workbench.Layout.compact layout in
  let stack = Float.(available <= 710.) in
  let details_compact = Float.(available <= 420.) in
  let detail_local, details =
    match Hosts.selection hosts with
    | This_mac ->
      let browse () =
        Effect.bind
          (Effect.of_thunk (fun () -> Hosts.selection hosts))
          ~f:(function
            | This_mac -> browse Library_hosts.This_mac
            | Named _ -> Effect.Ignore)
      in
      true, local_detail local ~resources ~compact ~browse ~setup:setup_local
    | Named (profile, state) ->
      false, remote_detail hosts profile state ~resources ~compact ~browse
  in
  let selector_width = Float.max 186. (available *. 0.26) in
  let selectors =
    (* Keep each row's parent across the responsive breakpoint. In particular,
       changing the layout must not mount a fresh post-pair focus scope. *)
    let cell_width =
      if stack
      then
        px
          (Float.max
             1.
             (if Float.(available >= 300.) then (available -. 7.) /. 2. else available))
      else pct 100.
    in
    let cell id row =
      View.column ~key:(key id) ~style:(style [ Width cell_width; Shrink 0. ]) [ row ]
    in
    let rows =
      cell
        "runtime-local-cell"
        (selector
           resources
           ~selected:detail_local
           ~compact:true
           ~local:true
           ~press:(fun () -> Hosts.select_local hosts)
           ~name:"This Mac"
           ~status:
             (if Option.is_some local
              then "Connected", Theme.Success
              else "Not configured", Muted))
      :: List.map (Hosts.profiles hosts) ~f:(fun profile ->
        let selected, state =
          match Hosts.selection hosts with
          | Named (selected, state) when phys_equal selected profile -> true, state
          | _ -> false, Hosts.Saved
        in
        let name = Profile.name profile in
        let row =
          selector
            resources
            ~selected
            ~compact:true
            ~local:false
            ~press:(fun () -> Hosts.select hosts profile)
            ~name
            ~status:(remote_status state)
        in
        let row =
          match Hosts.requested_focus hosts with
          | Some (id, Paired_profile exact) when selected && phys_equal exact profile ->
            focus_after_write id row
          | _ -> row
        in
        cell ("runtime-named-cell:" ^ name) row)
    in
    let view =
      if stack
      then View.row ~style:(style [ Width (pct 100.); Wrap Wrap; Gap (px 7.) ]) rows
      else
        View.column
          ~style:(style [ Width (px selector_width); Shrink 0.; Gap (px 7.) ])
          rows
    in
    role (Some Navigation) view
  in
  let grid = if stack then View.column else View.row in
  let title_size = Float.clamp_exn (0.032 *. width) ~min:27. ~max:38. in
  let pair =
    control
      resources
      ~compact
      ~kind:Quiet
      ~enabled:(Hosts.can_pair hosts)
      ~icon:Link
      ~label:"Pair runtime"
      (fun () -> Hosts.pair hosts)
  in
  let pair =
    match Hosts.requested_focus hosts with
    | Some (id, Pair_runtime) -> focus_after_write id pair
    | _ -> pair
  in
  let body =
    View.column
      ~key:(key "runtime-hosts-scroll")
      ~style:
        (style
           [ Width (pct 100.)
           ; Grow 1.
           ; Min_height (px 0.)
           ; Overflow_y Scroll
           ; Align_items Center
           ])
      [ View.column
          ~style:
            (style
               [ Width (pct 100.)
               ; Max_width (px 1270.)
               ; Padding_left (px inset)
               ; Padding_right (px inset)
               ; Padding_bottom (px inset)
               ; Padding_top (px (inset -. if details_compact then 5. else 7.))
               ; Gap (px 24.)
               ])
          ([ View.column
               ~style:(style [ Gap (px (if details_compact then 4. else 1.)) ])
               [ View.row
                   ~style:
                     (style
                        [ Align_items Center
                        ; Justify_content Space_between
                        ; Wrap Wrap
                        ; Gap (px 6.)
                        ])
                   [ View.text
                       ~style:
                         (style
                            (Line_height (px (title_size *. 1.1))
                             :: Theme.text_style
                                  ~size:title_size
                                  ~weight:680
                                  ~tone:Primary))
                       "Runtime hosts"
                     |> role (Some (Heading 1))
                   ; pair
                   ]
               ; Theme.text
                   ~size:(if details_compact then 12. else 14.)
                   ~tone:Muted
                   "Manage connections and provider access."
               ]
           ]
           @ [ grid
                 ~style:
                   (style [ Gap (px (if stack then 16. else 22.)); Align_items Start ])
                 [ selectors
                 ; View.column
                     ~style:
                       (style
                          [ Width (pct 100.); Grow 1.; Min_width (px 0.); Gap (px 12.) ])
                     [ overview
                         resources
                         ~compact
                         ~stack:details_compact
                         ~local:detail_local
                         details
                     ; supporting
                         resources
                         ~stack:details_compact
                         ~local:detail_local
                         ~compact
                         ~provider
                         ~permission:details.provider
                         ~run_recovery
                     ]
                 ]
             ]
           @ Option.value_map (Hosts.notice hosts) ~default:[] ~f:(fun (text, tone) ->
             [ Theme.text ~size:13. ~tone text |> role (Some Status) ]))
      ]
  in
  { Workbench.title = "Runtime hosts"; body; inspector = None; developer_dock = None }
;;
