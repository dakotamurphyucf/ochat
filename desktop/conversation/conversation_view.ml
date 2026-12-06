open! Core
open Gpuio
module Workbench = Ochat_desktop_ui.Workbench
module Theme = Ochat_desktop_ui.Desktop_theme
module Resources = Ochat_desktop_ui.Resources
module Controller = Ochat_desktop_session.Session_controller
module Protocol = Agent_protocol
module Projection = Agent_client.Projection
module Public = Protocol.Public
module Effect = Bonsai.Effect

type identity =
  { agent : string
  ; workspace : string
  ; host : string
  }

type composer =
  { editor : style:Style.t -> Workbench.action View.t
  ; has_text : bool
  ; draft_restored : bool
  ; command_line : bool
  ; command_button : Workbench.action Gpuio.View.t option
  ; command_menu : Workbench.action Gpuio.View.t option
  ; submitting : bool
  ; cancelling : bool
  }

type actions =
  { overview : unit -> Workbench.action
  ; submit : (unit -> Workbench.action) option
  ; cancel : (unit -> Workbench.action) option
  ; start : (unit -> Workbench.action) option
  ; reconnect : (unit -> Workbench.action) option
  ; manage_connection : (unit -> Workbench.action) option
  ; reconcile : (unit -> Workbench.action) option
  ; load_older : (unit -> Workbench.action) option
  ; jump_to_latest : (unit -> Workbench.action) option
  }

type notice =
  { title : string
  ; detail : string
  ; tone : Theme.tone
  }

module Reading = Conversation_reading

let px = Length.px_exn
let pc = Length.percent_exn
let rgb = Color.rgb_exn
let key = Key.of_string_exn
let style = Style.create_exn
let fill color = Style.Property.Background (Background.solid color)
let state_view state = Option.map state ~f:Controller.State.view

let projection = function
  | Some (Controller.State.Ready { projection; _ } | Recovering (Some projection, _)) ->
    Some projection
  | Some
      ( Opening | Unattached _ | Created_unattached _
      | Recovering (None, _)
      | Failed _ | Access_fenced _ | Detached )
  | None -> None
;;

let can_write = function
  | Some (Controller.State.Ready { projection; mode = Read_write | Owner_read_write }) ->
    (match Projection.synchronization projection with
     | Current -> true
     | Snapshot_required _ -> false)
  | _ -> false
;;

let access_fenced = function
  | Some (Controller.State.Access_fenced _) -> true
  | _ -> false
;;

let status_line ~resources label ~tone =
  let icon =
    match tone with
    | Theme.Success -> Resources.Icon.Circle_check
    | Danger -> Circle_x
    | Attention -> Circle_minus
    | Primary | Secondary | Muted | Accent -> Activity
  in
  let node =
    View.row
      ~style:(style [ Align_items Center; Gap (px 7.); Padding_left (px 3.) ])
      [ Resources.icon resources icon ~size:13. ~color:(Theme.color tone) ()
      ; Theme.text ~size:12. ~weight:610 ~tone label
      ]
  in
  let accessibility = Accessibility.create ~role:Status () |> Or_error.ok_exn in
  View.with_accessibility node accessibility |> Or_error.ok_exn
;;

let session_status ~can_reconnect view composer : string * Theme.tone =
  let ready (snapshot : Public.Snapshot.Fields.t) =
    match snapshot.session.observed_state with
    | Stopped -> "Stopped", Theme.Muted
    | Queued_for_slot -> "Waiting to start", Attention
    | Starting -> "Starting", Attention
    | Recovering -> "Recovering", Attention
    | Idle -> "Ready", Success
    | Running_turn _ when composer.cancelling -> "Cancelling", Attention
    | Running_turn _ ->
      (match snapshot.session.active_operation with
       | Some { state = Cancelling; _ } -> "Cancelling", Attention
       | _ -> "Running", Success)
    | Compacting _ -> "Compacting", Accent
    | Waiting_for_permission _ -> "Needs approval", Attention
    | Stopping -> "Stopping", Attention
    | Failed _ -> "Failed", Danger
  in
  match view with
  | Some (Controller.State.Ready { projection; _ }) ->
    (match Projection.synchronization projection with
     | Snapshot_required _ -> "Refreshing", Attention
     | Current -> ready (Public.Snapshot.fields (Projection.snapshot projection)))
  | Some (Recovering (_, Reconnecting _)) -> "Reconnecting", Attention
  | Some
      ( Recovering (_, (Connected | Disconnected | Failed _))
      | Unattached _ | Created_unattached _ | Detached ) -> "Disconnected", Attention
  | Some (Failed _) -> "Unavailable", Danger
  | Some (Access_fenced _) when can_reconnect -> "Disconnected", Attention
  | Some (Access_fenced _) -> "Access unavailable", Attention
  | Some Opening | None -> "Opening", Attention
;;

let session_title fields =
  match fields with
  | Some (snapshot : Public.Snapshot.Fields.t) ->
    Option.value snapshot.session.spec.display_name ~default:"Conversation"
  | None -> "Conversation"
;;

let prompt_revision fields =
  Option.bind fields ~f:(fun (snapshot : Public.Snapshot.Fields.t) ->
    snapshot.session.prompt_revision)
;;

let status_capsule ~compact ~show_host identity (label, tone) =
  let ink = Theme.color tone in
  let border, background =
    match tone with
    | Theme.Success -> rgb 0x485e66, rgb 0x222933
    | Attention | Danger -> rgb 0x615757, rgb 0x282730
    | Primary | Secondary | Muted | Accent -> rgb 0x555768, rgb 0x252733
  in
  let host =
    Option.some_if
      show_host
      (View.text
         ~style:
           (style
              (Theme.text_style ~size:11.5 ~weight:500 ~tone:Muted
               @ [ Min_width (px 0.); White_space No_wrap; Text_overflow Ellipsis ]))
         identity.host)
  in
  let activity =
    View.text
      ~style:
        (style
           (Theme.text_style ~size:(if compact then 10.5 else 11.5) ~weight:610 ~tone
            @ [ Shrink 0.; White_space No_wrap ]))
      label
  in
  View.row
    ~style:
      (style
         [ Align_items Center
         ; Shrink 0.
         ; Gap (px 7.)
         ; Min_height (px (if compact then 22. else 28.))
         ; Max_width (px (if compact then 120. else 200.))
         ; Padding_left (px (if compact then 6. else 9.))
         ; Padding_right (px (if compact then 6. else 9.))
         ; Border_width 1.
         ; Border_color border
         ; Radius 7.
         ; Overflow_x Hidden
         ; fill background
         ])
    ([ View.row
         ~style:(style [ Width (px 6.); Height (px 6.); Shrink 0.; Radius 3.; fill ink ])
         []
     ]
     @ Option.to_list host
     @ [ activity ])
;;

let header
      ~resources
      ~identity
      ~title
      ~revision
      ~status
      ~fenced
      ~overview
      ~inspector
      ~find
      ~content_width
  =
  let inset control = if Option.is_some control then 35. else 0. in
  let inspector_inset = inset inspector +. inset find in
  let find =
    Option.map find ~f:(fun find ->
      Conversation_find_view.trigger
        find
        ~width:content_width
        ~inspector:(Option.is_some inspector)
        ~resources)
  in
  let compact_id = Container_query.Branch_id.of_string "compact" |> Or_error.ok_exn in
  let narrow_id = Container_query.Branch_id.of_string "narrow" |> Or_error.ok_exn in
  let medium_id = Container_query.Branch_id.of_string "medium" |> Or_error.ok_exn in
  let wide_id = Container_query.Branch_id.of_string "regular" |> Or_error.ok_exn in
  let at_most limit branch =
    (* The design includes the breakpoint. GPUIO's upper bounds are exclusive. *)
    let maximum = Stdlib.Float.next_after limit Float.infinity in
    let width = Container_query.Range.create ~maximum () |> Or_error.ok_exn in
    let condition = Container_query.Predicate.create ~width () in
    Container_query.Rule.create ~condition ~branch
  in
  let config =
    Container_query.Config.create
      ~default:wide_id
      [ at_most 440. compact_id; at_most 540. narrow_id; at_most 760. medium_id ]
    |> Or_error.ok_exn
  in
  let overview_button =
    let button_style =
      Style.merge
        [ Theme.button_style ~kind:Quiet ~compact:false
        ; style [ Min_width (px 26.); Padding_left (px 5.); Padding_right (px 5.) ]
        ]
    in
    View.button
      ~key:(key "conversation-overview")
      ~style:button_style
      ~accessible_name:"Session overview"
      ~on_click:overview
      "‹"
  in
  let headline ~compact =
    let properties =
      Theme.text_style ~size:(if compact then 15. else 18.) ~weight:680 ~tone:Primary
      @ [ White_space No_wrap
        ; Text_overflow Ellipsis
        ; Min_width (px 0.)
        ; Accessible_name title
        ]
    in
    View.text ~style:(style properties) title
  in
  let meta ~compact =
    let open Style.Property in
    let gap = 8. in
    let ellipsis = [ Min_width (px 0.); White_space No_wrap; Text_overflow Ellipsis ] in
    let label text =
      let size = if compact then 11. else 12. in
      View.text
        ~style:(style (Theme.text_style ~size ~weight:500 ~tone:Muted @ ellipsis))
        text
    in
    let pinned_revision full = "Pinned revision " ^ full in
    let pin_label full =
      let prefix, limit = if compact then 8, 9 else 14, 18 in
      let text =
        if String.length full <= limit then full else String.prefix full prefix ^ "…"
      in
      let accessibility =
        Accessibility.create ~role:Label ~label:(pinned_revision full) ()
        |> Or_error.ok_exn
      in
      let view =
        View.text
          ~style:
            (style
               (Theme.mono_style ~size:11. ~weight:500 ~tone:Secondary
                @ ellipsis
                @ [ Shrink 0. ]))
          text
      in
      View.with_accessibility view accessibility |> Or_error.ok_exn
    in
    let row ?(grow = false) labels =
      View.row
        ~style:
          (style
             ([ Gap (px gap); Align_items Center; Min_width (px 0.); Overflow_x Hidden ]
              @ if grow then [ Grow 1. ] else []))
        labels
    in
    if fenced
    then row ~grow:compact []
    else (
      let agent = label identity.agent in
      let pin = Option.map revision ~f:Protocol.Id.Prompt_revision.to_string in
      if not compact
      then
        row
          ([ agent; label "·"; label identity.workspace ]
           @ Option.to_list (Option.map pin ~f:pin_label))
      else (
        match pin with
        | None -> row ~grow:true [ agent ]
        | Some full ->
          let agent_only =
            Container_query.Branch_id.of_string "agent" |> Or_error.ok_exn
          in
          let agent_and_pin =
            Container_query.Branch_id.of_string "with-pin" |> Or_error.ok_exn
          in
          (* The 60pt abbreviated pin can share the row when at least 48pt remains for
             the leading name. Measure the actual slot left by the status and actions. *)
          let config =
            Container_query.Config.create
              ~default:agent_and_pin
              [ at_most (48. +. gap +. 60.) agent_only ]
            |> Or_error.ok_exn
          in
          let accessibility =
            Accessibility.create
              ~role:Label
              ~label:identity.agent
              ~description:(pinned_revision full)
              ()
            |> Or_error.ok_exn
          in
          let named_agent =
            View.with_accessibility agent accessibility |> Or_error.ok_exn
          in
          View.container_query
            ~key:(key "compact-conversation-provenance")
            ~style:(style [ Grow 1.; Min_width (px 0.); Height (px 16.) ])
            config
            [ agent_only, row [ named_agent ]
            ; agent_and_pin, row [ agent; pin_label full ]
            ]
          |> Or_error.ok_exn))
  in
  let regular ~padding ~gap ~show_host =
    let emblem =
      let frame =
        style
          [ Width (px 40.)
          ; Min_width (px 40.)
          ; Max_width (px 40.)
          ; Height (px 40.)
          ; Min_height (px 40.)
          ; Max_height (px 40.)
          ; Padding (px 0.)
          ; Shrink 0.
          ; Align_items Center
          ; Justify_content Center
          ; Radius 11.
          ; Border_width 1.
          ; Border_color (rgb 0x565475)
          ; fill (rgb 0x36374e)
          ]
      in
      View.button_with_content
        ~key:(key "conversation-overview")
        ~style:(Style.merge [ Theme.button_style ~kind:Quiet ~compact:false; frame ])
        ~accessible_name:"Session overview"
        ~on_click:overview
        (View.row
           ~style:
             (style
                [ Width (px 38.)
                ; Height (px 38.)
                ; Align_items Center
                ; Justify_content Center
                ])
           [ Resources.icon resources Messages ~size:21. ~color:(Theme.color Accent) () ])
      |> Or_error.ok_exn
    in
    View.row
      ~style:
        (style
           [ Height (pc 100.)
           ; Padding_left (px padding)
           ; Padding_right (px (padding +. inspector_inset))
           ; Gap (px gap)
           ; Align_items Center
           ])
      [ emblem
      ; View.column
          ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 5.) ])
          [ headline ~compact:false; meta ~compact:false ]
      ; status_capsule ~compact:false ~show_host:(show_host && not fenced) identity status
      ]
  in
  let compact =
    View.column
      ~style:
        (style
           [ Height (pc 100.)
           ; Padding_left (px 10.)
           ; Padding_right (px 10.)
           ; Gap (px 3.)
           ; Justify_content Center
           ])
      [ View.row
          ~style:(style [ Align_items Center; Gap (px 7.); Min_width (px 0.) ])
          [ overview_button; headline ~compact:true ]
      ; View.row
          ~style:
            (style
               [ Align_items Center
               ; Justify_content Space_between
               ; Gap (px 8.)
               ; Padding_left (px 33.)
               ; Padding_right (px inspector_inset)
               ])
          [ meta ~compact:true
          ; status_capsule ~compact:true ~show_host:false identity status
          ]
      ]
  in
  let layout =
    View.container_query
      ~key:(key "conversation-header-layout")
      ~style:(style [ Height (px 73.) ])
      config
      [ wide_id, regular ~padding:23. ~gap:13. ~show_host:true
      ; medium_id, regular ~padding:15. ~gap:9. ~show_host:true
      ; narrow_id, regular ~padding:10. ~gap:9. ~show_host:false
      ; compact_id, compact
      ]
    |> Or_error.ok_exn
  in
  View.column
    ~key:(key "conversation-header")
    ~style:
      (style
         [ Position Relative
         ; Height (px 73.)
         ; Shrink 0.
         ; Border_bottom_width 1.
         ; Border_color Theme.line
         ; Background (Theme.gradient ~angle:106. 0x232533 0x1c1e2a)
         ])
    ((layout :: Option.to_list find) @ Option.to_list inspector)
;;

let empty_timeline ~resources ~identity ~can_reconnect view =
  let title, detail, tone =
    match view with
    | Some (Controller.State.Ready _) ->
      ( "Start the conversation"
      , sprintf "Your message will go to %s in %s." identity.agent identity.workspace
      , Theme.Secondary )
    | Some (Access_fenced _) when can_reconnect ->
      ( "Connection interrupted"
      , sprintf "Reconnect to %s to view this conversation." identity.host
      , Attention )
    | Some (Access_fenced _) ->
      ( "Session access unavailable"
      , "Return to the original host or session to verify access."
      , Attention )
    | Some (Unattached _ | Created_unattached _ | Recovering _ | Failed _ | Detached) ->
      ( "Session is unavailable"
      , "Connect to the session to view its conversation."
      , Attention )
    | Some Opening | None ->
      "Opening conversation…", "Connecting to the selected session.", Muted
  in
  View.column
    ~style:
      (style
         [ Grow 1.
         ; Min_height (px 0.)
         ; Gap (px 8.)
         ; Align_items Center
         ; Padding_top (px 50.)
         ; Padding_bottom (px 35.)
         ])
    [ Resources.icon resources Messages ~size:29. ~color:(Theme.color Accent) ()
    ; Theme.text ~size:16. ~weight:650 title
    ; Theme.text ~size:13. ~tone detail
    ]
;;

let history_divider ~loading ~actions ~jump_to_approval =
  let rule = View.row ~style:(style [ Grow 1.; Height (px 1.); fill Theme.line ]) [] in
  let load label = Theme.button ~key:(key "conversation-load-older") ~kind:Quiet ~label in
  let navigation =
    match loading, actions.load_older, actions.jump_to_latest with
    | true, _, _ ->
      [ Theme.text ~size:12. ~tone:Muted "Older history" ]
      @ Option.to_list
          (Option.map jump_to_approval ~f:(fun on_press ->
             Theme.button ~kind:Quiet ~label:"Go to approval" ~on_press ()))
      @ Option.to_list
          (Option.map actions.jump_to_latest ~f:(fun on_press ->
             Theme.button ~kind:Quiet ~label:"Jump to latest" ~on_press ()))
      @ Option.to_list
          (Option.map actions.load_older ~f:(fun on_press ->
             load "Load older history" ~on_press ()))
    | false, Some on_press, _ -> [ load "Load older history" ~on_press () ]
    | false, None, _ -> []
  in
  let divider =
    View.row
      ~style:(style [ Align_items Center; Gap (px 12.); Margin_bottom (px 16.) ])
      [ rule; Theme.text ~size:11.5 ~weight:590 ~tone:Muted "Conversation history"; rule ]
  in
  divider :: navigation
;;

let timeline
      ~resources
      ~identity
      ~can_reconnect
      ~view
      ~reading
      ~compact
      ~actions
      ~page
      ~found
      ~copy_history
      ~edit_history
      ~continue_history
      ~(input : Conversation_input_view.t)
      ~projection
  =
  match projection with
  | None -> empty_timeline ~resources ~identity ~can_reconnect view
  | Some projection ->
    let fields = Public.Snapshot.fields (Projection.snapshot projection) in
    let page =
      Option.value_map found ~default:page ~f:(fun result ->
        Some result.Conversation_find_view.page)
    in
    let page =
      match view with
      | Some (Controller.State.Ready _) ->
        Option.filter page ~f:(fun page ->
          match Agent_client.Session_handle.history_page_status page ~projection with
          | Current -> true
          | Awaiting_projection | Stale -> false)
      | _ -> None
    in
    let window =
      Option.value_map page ~default:fields.canonical_history ~f:(fun page -> page.window)
    in
    let live =
      match page, view with
      | None, Some (Controller.State.Ready _) -> Some (Projection.live projection)
      | _ -> None
    in
    let copies =
      Option.value_map copy_history ~default:String.Map.empty ~f:(fun allow ->
        let offer = allow projection in
        List.filter_map window.entries ~f:(fun entry ->
          Option.map (offer entry) ~f:(fun run ->
            Transcript_view.history_key entry.id, run))
        |> Map.of_alist_exn (module String))
    in
    let edit_history =
      match
        found, view, fields.session.active_operation, fields.session.observed_state
      with
      | ( None
        , Some (Controller.State.Ready { mode = Owner_read_write | Read_write; _ })
        , None
        , (Idle | Stopped) ) -> edit_history
      | _ -> None
    in
    let edits =
      Option.value_map edit_history ~default:String.Map.empty ~f:(fun allow ->
        History_edit_offer.for_window
          window
          ~session_id:fields.session.id
          ~generation:fields.session.generation
          ~revision:fields.revision
        |> List.filter_map ~f:(fun offer ->
          Option.map (allow offer) ~f:(fun run ->
            Transcript_view.history_key (History_edit_offer.id offer), run))
        |> Map.of_alist_exn (module String))
    in
    let entries = Transcript_view.rows window ~live in
    if List.is_empty entries && (Option.is_some page || List.is_empty input.approvals)
    then empty_timeline ~resources ~identity ~can_reconnect view
    else (
      let loading = Option.is_some page in
      let config =
        Virtual_list.Config.create
          ~height:(Estimated 96.)
          ~overscan:160.
          ~max_active:24
          ~scroll:(if loading then Keep_position else Follow_tail_when_at_end)
          ()
        |> Or_error.ok_exn
      in
      let header =
        let loading, actions, jump_to_approval, continue_history =
          match found with
          | None -> loading, actions, input.jump_to_approval, continue_history
          | Some _ ->
            false, { actions with load_older = None; jump_to_latest = None }, None, None
        in
        View.column
          ~style:
            (style
               [ Padding_top (px (if compact then 16. else 25.)); Padding_bottom (px 6.) ])
          (history_divider ~loading ~actions ~jump_to_approval
           @ Option.to_list
               (Option.map continue_history ~f:(fun on_press ->
                  Theme.button ~kind:Quiet ~label:"Continue saved history" ~on_press ()))
          )
      in
      let rows =
        ((key "conversation-history-divider", header)
         :: Conversation_rows.rows
              ~copy:(Map.find copies)
              ~edit:(Map.find edits)
              ~match_fragment:(fun key ->
                Option.bind found ~f:(fun result ->
                  let hit = result.Conversation_find_view.hit in
                  Option.some_if
                    (String.equal key (Transcript_view.history_key hit.anchor.id))
                    (hit.part, result.fragment)))
              ~resources
              ~agent:identity.agent
              ~compact
              ~expanded:(Reading.is_open reading)
              ~toggle:(Reading.toggle reading)
              entries)
        @
        if loading
        then []
        else
          List.map
            input.approvals
            ~f:
              (Conversation_input_view.approval
                 ~resources
                 ~compact
                 ~agent:identity.agent
                 ~host:identity.host)
      in
      let timeline, list_key =
        match found with
        | Some _ -> Reading.Timeline.Find, key "conversation-find-history"
        | None when loading ->
          let first = (List.hd_exn entries).key in
          Reading.Timeline.Earlier (key first), key ("older-" ^ first)
        | None -> Reading.Timeline.Latest, key "conversation-live-history"
      in
      let contains row =
        List.exists rows ~f:(fun (candidate, _) -> Key.equal candidate row)
      in
      View.virtual_list
        ~key:list_key
        ?scroll:(Reading.scroll reading ~timeline ~contains)
        ~on_viewport:(Reading.on_viewport reading ~timeline)
        ~style:(style [ Grow 1.; Min_height (px 0.); Min_width (px 0.) ])
        ~config
        rows
      |> Or_error.ok_exn)
;;

let connection_notice ~can_reconnect view =
  let error title (error : Protocol.Error.t) =
    { title; detail = error.message; tone = Danger }
  in
  match view with
  | Some (Controller.State.Access_fenced _) when can_reconnect -> None
  | Some (Controller.State.Access_fenced _) ->
    Some
      { title = "Access unavailable"
      ; detail = "Verify your current session on the original host."
      ; tone = Attention
      }
  | Some (Created_unattached (_, Some cause)) ->
    Some (error "Session created, connection needed" cause)
  | Some (Unattached (_, Some cause) | Recovering (_, Failed cause)) ->
    Some (error "Session connection interrupted" cause)
  | Some (Failed cause) -> Some (error "Session unavailable" cause)
  | Some (Recovering (_, (Connected | Reconnecting _ | Disconnected))) ->
    Some
      { title = "Session connection interrupted"
      ; detail = "The conversation may be out of date."
      ; tone = Attention
      }
  | Some (Ready { mode = Read_only; _ }) ->
    Some
      { title = "Read-only session"
      ; detail = "This attachment cannot send messages."
      ; tone = Muted
      }
  | Some (Ready _ | Opening | Unattached _ | Created_unattached _ | Detached) | None ->
    None
;;

let operation_status view projection composer : (string * Theme.tone) option =
  let open Protocol.Operation in
  match view, projection with
  | Some (Controller.State.Ready _), _ when composer.cancelling ->
    Some ("Cancellation requested…", Theme.Attention)
  | Some (Controller.State.Ready _), Some projection ->
    let fields = Public.Snapshot.fields (Projection.snapshot projection) in
    (match fields.session.active_operation, fields.session.observed_state with
     | Some { state = Cancelling; _ }, _ ->
       Some ("Cancellation requested…", Theme.Attention)
     | Some { state = Starting | Running; _ }, Waiting_for_permission _ ->
       Some ("Waiting for approval", Theme.Attention)
     | Some { state = Starting | Running; _ }, _ -> Some ("Working…", Theme.Accent)
     | (Some { state = Completed | Failed _ | Cancelled | Interrupted _; _ } | None), _ ->
       Option.bind (Projection.terminal_operation projection) ~f:(fun operation ->
         let subject =
           match operation.kind with
           | Turn _ -> "Turn"
           | Compaction -> "History compaction"
         in
         match operation.state with
         | Starting | Running | Cancelling -> None
         | Completed -> Some (subject ^ " completed", Theme.Success)
         | Failed _ -> Some (subject ^ " failed", Theme.Danger)
         | Cancelled -> Some (subject ^ " cancelled", Theme.Attention)
         | Interrupted _ -> Some (subject ^ " interrupted", Theme.Attention)))
  | _ -> None
;;

let notice_view ~resources (notice : notice) =
  let detail, _ = Conversation_rows.preview notice.detail ~bytes:512 in
  let border, background, icon =
    match notice.tone with
    | Theme.Secondary -> Theme.line, Theme.panel, Resources.Icon.List_end
    | Success -> Theme.line, Theme.panel, Circle_check
    | Primary | Muted | Accent | Attention | Danger ->
      rgb 0x72635d, rgb 0x2c2a32, Circle_alert
  in
  View.column
    ~style:
      (style
         [ Padding (px 9.)
         ; Gap (px 3.)
         ; Border_width 1.
         ; Border_color border
         ; Radius 10.
         ; fill background
         ])
    [ View.row
        ~style:(style [ Align_items Center; Gap (px 9.) ])
        [ Resources.icon resources icon ~size:17. ~color:(Theme.color notice.tone) ()
        ; Theme.text ~size:13. ~weight:650 ~tone:notice.tone notice.title
        ]
    ; Theme.text ~size:12. ~tone:Secondary detail
    ]
;;

let composer_shelf
      ~saved
      ~resources
      ~inset:reading_inset
      ~compact
      ~view
      ~can_reconnect
      ~projection
      ~composer
      ~actions
      ~delivery_actions
      ~notice
      ~configuration_shortcut
      ~(input : Conversation_input_view.t)
  =
  let fenced = access_fenced view in
  let writable = can_write view in
  let field_style =
    style
      [ Min_height (px 46.)
      ; Max_height (px 135.)
      ; Height (px 46.)
      ; Min_width (px 0.)
      ; Font_size 14.
      ; Line_height (pc 145.)
      ; Padding_top (px 4.)
      ; Padding_bottom (px 4.)
      ; Padding_left (px 5.)
      ; Padding_right (px 5.)
      ; Foreground (Theme.color Primary)
      ]
  in
  let queueing = Option.is_some input.timing in
  let send_label =
    if composer.command_line
    then "Run command"
    else (
      match composer.submitting, queueing with
      | true, true -> "Queueing…"
      | true, false -> "Sending…"
      | false, true -> "Queue"
      | false, false -> "Send")
  in
  let send =
    let action =
      if writable && composer.has_text && not composer.submitting
      then actions.submit
      else None
    in
    let enabled = Option.is_some action in
    let primary = Theme.button_style ~kind:Primary_button ~compact:false in
    let height = px (if compact then 36. else 32.) in
    let button_style =
      Style.merge
        [ primary; style [ Height height; Min_height height; Max_height height ] ]
      |> fun merged ->
      Style.with_state_exn
        merged
        Disabled
        [ Opacity 1.
        ; fill (rgb 0x35384b)
        ; Border_color (rgb 0x35384b)
        ; Foreground (Theme.color Secondary)
        ]
    in
    let ink = if enabled then rgb 0x231a3c else Theme.color Secondary in
    View.button_with_content
      ~key:(key "conversation-send")
      ~style:button_style
      ~disabled:(not enabled)
      ~accessible_name:send_label
      ~on_click:(Option.value action ~default:(fun () -> Effect.Ignore))
      (View.row
         ~style:(style [ Gap (px 5.); Align_items Center; Justify_content Center ])
         ([ View.text
              ~style:(style [ Font_size 13.; Font_weight 650; Foreground ink ])
              (send_label ^ if queueing || composer.command_line then "" else "  ↑")
          ]
          @
          if queueing && not composer.command_line
          then [ Resources.icon resources List_end ~size:14. ~color:ink () ]
          else []))
    |> Or_error.ok_exn
  in
  let available label callback =
    Option.map callback ~f:(fun on_press -> Theme.button ~label ~on_press ())
  in
  let actions_row =
    let cancel_action =
      if writable && not composer.cancelling
      then
        Option.map actions.cancel ~f:(fun on_click ->
          let size = px (if compact then 44. else 32.) in
          let button_style =
            Style.merge
              [ Theme.button_style ~kind:Quiet ~compact
              ; style
                  [ Min_width size
                  ; Height size
                  ; Min_height size
                  ; Align_items Center
                  ; Justify_content Center
                  ]
              ]
          in
          View.button_with_content
            ~key:(key "conversation-cancel-operation")
            ~style:button_style
            ~accessible_name:"Cancel operation"
            ~on_click
            (View.row
               ~style:
                 (style
                    [ Width (px 9.)
                    ; Height (px 9.)
                    ; Radius 1.5
                    ; fill (Theme.color Secondary)
                    ])
               [])
          |> Or_error.ok_exn)
      else None
    in
    let assists =
      if fenced
      then []
      else
        List.filter_opt
          [ available "Start" actions.start
          ; available "Reconnect" actions.reconnect
          ; available "Check delivery" actions.reconcile
          ]
    in
    View.row
      ~style:(style [ Gap (px 5.); Justify_content Space_between; Align_items Center ])
      [ View.row
          ~style:(style [ Align_items Center; Gap (px 5.) ])
          (Option.to_list composer.command_button @ Option.to_list configuration_shortcut)
      ; View.row
          ~style:
            (style
               [ Grow 1.
               ; Min_width (px 0.)
               ; Wrap Wrap
               ; Gap (px 5.)
               ; Justify_content End
               ; Align_items Center
               ])
          (Option.to_list (Option.map input.timing ~f:Conversation_input_view.timing)
           @ assists
           @ Option.to_list cancel_action
           @ [ send ])
      ]
  in
  let inset = if compact then 7. else 9. in
  let box =
    View.column
      ~key:(key "conversation-composer-box")
      ~style:
        (style
           ([ Style.Property.Gap (px 5.)
            ; Position Relative
            ; Padding (px inset)
            ; Border_width 1.
            ; Border_color (rgb 0x4b4b66)
            ; Radius 13.
            ; fill Theme.panel
            ]
            @ if fenced then [ Style.Property.Display Hidden ] else []))
      ([ composer.editor ~style:field_style; actions_row ]
       @ Option.to_list composer.command_menu)
  in
  let status =
    if saved
    then None
    else
      Option.map (operation_status view projection composer) ~f:(fun (label, tone) ->
        status_line ~resources label ~tone)
  in
  let operation_notice =
    if saved
    then None
    else (
      match view, projection with
      | Some (Controller.State.Ready _), Some projection ->
        Option.bind
          (Projection.terminal_operation projection)
          ~f:Operation_outcome.of_operation
        |> Option.map ~f:(fun outcome ->
          { title = outcome.title; detail = outcome.detail; tone = outcome.tone })
      | _ -> None)
  in
  let notices =
    let connection = if saved then None else connection_notice ~can_reconnect view in
    if fenced
    then Option.to_list connection
    else List.filter_opt [ connection; notice; operation_notice ]
  in
  let recovery =
    if fenced
    then
      List.filter_opt
        [ available "Manage connection" actions.manage_connection
        ; (if can_reconnect then available "Reconnect" actions.reconnect else None)
        ]
    else []
  in
  let recovery =
    match recovery with
    | [] -> []
    | buttons ->
      [ View.row ~style:(style [ Wrap Wrap; Gap (px 5.); Justify_content End ]) buttons ]
  in
  let help =
    if compact || (not writable) || Option.is_none actions.submit
    then []
    else (
      let keycap =
        View.row
          ~style:
            (style
               [ Border_width 1.
               ; Border_color Theme.line
               ; Radius 4.
               ; Padding_left (px 4.)
               ; Padding_right (px 4.)
               ])
          [ Theme.text ~size:11. ~tone:Muted "⌘ ↵" ]
      in
      [ View.row
          ~style:(style [ Justify_content End; Align_items Center; Gap (px 7.) ])
          [ keycap
          ; Theme.text ~size:11.5 ~tone:Muted (if queueing then "to queue" else "to send")
          ]
      ])
  in
  let draft_help =
    if writable && composer.draft_restored
    then [ Theme.text ~size:11.5 ~tone:Muted "Draft restored from this Mac" ]
    else []
  in
  let details =
    draft_help
    @ Option.to_list status
    @ List.map notices ~f:(notice_view ~resources)
    @ recovery
    @ (match delivery_actions with
       | [] -> []
       | actions ->
         [ View.row
             ~style:(style [ Wrap Wrap; Gap (px 5.) ])
             (List.map actions ~f:(fun (label, on_press) ->
                Theme.button ~compact:true ~kind:Quiet ~label ~on_press ()))
         ])
    @ Option.to_list
        (Option.map input.review ~f:(fun on_press ->
           Theme.button
             ~kind:Quiet
             ~compact:true
             ~label:"Review queued input"
             ~on_press
             ()))
    @ Option.to_list
        (Option.map input.refresh_queue ~f:(fun on_press ->
           Theme.button
             ~kind:Quiet
             ~compact:true
             ~label:"Refresh queued messages"
             ~on_press
             ()))
    @ Option.to_list
        (Option.map input.queue ~f:(Conversation_input_view.queue ~resources ~compact))
  in
  let details =
    if List.is_empty details
    then []
    else
      [ View.column
          ~key:(key "conversation-composer-details")
          ~style:(style [ Shrink 1.; Min_height (px 0.); Gap (px 7.); Overflow_y Scroll ])
          details
      ]
  in
  let column =
    View.column
      ~style:
        (style
           [ Width (pc 100.)
           ; Max_width (px 725.)
           ; Min_width (px 0.)
           ; Min_height (px 0.)
           ; Shrink 1.
           ; Gap (px 7.)
           ])
      (details @ (if saved then [] else [ box ]) @ help)
  in
  View.column
    ~key:(key "conversation-composer-shelf")
    ~style:
      (style
         [ Shrink 0.
         ; Align_items Center
         ; Padding_left (px reading_inset)
         ; Padding_right (px reading_inset)
         ; Padding_top (px 12.)
         ; Padding_bottom (px 10.)
         ; Border_top_width 1.
         ; Border_color Theme.line
         ; Max_height (pc 58.)
         ])
    [ column ]
;;

let render
      ~layout
      ~resources
      ~identity
      ~state
      ~composer
      ~actions
      ~reading
      ~notice
      ?(delivery_actions = [])
      ?saved_projection
      ?stop_session
      ?copy_history
      ?edit_history
      ?continue_history
      ?(input = Conversation_input_view.empty)
      ?history_page
      ?checkpoint_history
      ?find
      ?inspector
      ?inspector_rows
      ?configuration
      ?prompt_upgrade
      ()
  =
  let view =
    match saved_projection with
    | None -> state_view state
    | Some projection -> Some (Controller.State.Ready { projection; mode = Read_only })
  in
  let can_reconnect = Option.exists state ~f:Controller.State.can_reconnect_verified in
  let projection = projection view in
  let fields =
    Option.map projection ~f:(fun p -> Public.Snapshot.fields (Projection.snapshot p))
  in
  let title = session_title fields in
  let content_width = Workbench.Layout.content_width layout in
  let compact = Float.(content_width <= 440.) in
  let inset =
    if Float.(content_width <= 540.)
    then 12.
    else if Float.(content_width <= 760.)
    then 18.
    else 26.
  in
  let status =
    if Option.is_some saved_projection
    then "Saved history", Theme.Muted
    else session_status ~can_reconnect view composer
  in
  let fenced = access_fenced view in
  let pane =
    Option.filter inspector ~f:(fun inspector ->
      Conversation_inspector.is_open inspector ~width:content_width)
  in
  let track_width =
    if
      Option.is_some pane
      && Conversation_inspector.equal_placement
           (Conversation_inspector.placement ~width:content_width)
           Docked
    then content_width -. Conversation_inspector.dock_width
    else content_width
  in
  let configuration_shortcut =
    match view, configuration, inspector with
    | ( Some (Controller.State.Ready { mode = Owner_read_write | Read_write; _ })
      , Some model
      , Some inspector )
      when Float.(track_width > 440.) ->
      Some
        (Conversation_inspector.model_shortcut
           inspector
           ~resources
           ~model:(Conversation_configuration.model_label model))
    | _ -> None
  in
  let trigger =
    Option.map inspector ~f:(fun inspector ->
      Conversation_inspector.trigger
        inspector
        ~model_available:(Option.is_some configuration_shortcut)
        ~width:content_width
        ~resources)
  in
  let covered =
    Option.is_some pane
    && Conversation_inspector.equal_placement
         (Conversation_inspector.placement ~width:content_width)
         Full_track
  in
  let find_bar = Option.bind find ~f:(fun view -> view.Conversation_find_view.bar) in
  let found = Option.bind find_bar ~f:(fun bar -> bar.result) in
  let track =
    View.column
      ~key:(key "conversation-track")
      ~style:(style [ Grow 1.; Min_height (px 0.); Min_width (px 0.); Inert covered ])
      (Option.to_list (Option.map find_bar ~f:(Conversation_find_view.render ~resources))
       @ [ View.column
             ~style:
               (style
                  [ Grow 1.
                  ; Min_height (px 0.)
                  ; Align_items Center
                  ; Padding_left (px inset)
                  ; Padding_right (px inset)
                  ])
             [ View.column
                 ~style:
                   (style
                      [ Grow 1.
                      ; Min_height (px 0.)
                      ; Min_width (px 0.)
                      ; Width (pc 100.)
                      ; Max_width (px 725.)
                      ])
                 [ (match checkpoint_history, found with
                    | Some history, None -> history
                    | _ ->
                      timeline
                        ~resources
                        ~identity
                        ~can_reconnect
                        ~view
                        ~reading
                        ~compact
                        ~actions
                        ~copy_history
                        ~edit_history
                        ~continue_history
                        ~page:history_page
                        ~found
                        ~input
                        ~projection)
                 ]
             ]
         ; composer_shelf
             ~saved:(Option.is_some saved_projection)
             ~resources
             ~inset
             ~compact
             ~view
             ~can_reconnect
             ~projection
             ~composer
             ~actions
             ~notice
             ~delivery_actions
             ~configuration_shortcut
             ~input
         ])
  in
  let inspector =
    Option.map pane ~f:(fun pane ->
      Conversation_inspector.pane
        pane
        ~width:content_width
        ~resources
        ~activity:(fst status)
        ?section_rows:inspector_rows
        ~controls:
          (match view, projection with
           | Some (Controller.State.Ready _), Some projection ->
             Conversation_lifecycle_view.controls
               projection
               ~stop:stop_session
               ~start:actions.start
               ~cancel:actions.cancel
           | _ -> [])
        ?configuration
        ?prompt_upgrade
        ())
  in
  let body =
    View.column
      ~key:(key "conversation")
      ~style:(style [ Grow 1.; Min_width (px 0.); Min_height (px 0.); fill Theme.canvas ])
      [ header
          ~resources
          ~identity
          ~title
          ~revision:(prompt_revision fields)
          ~status
          ~fenced
          ~overview:actions.overview
          ~inspector:trigger
          ~find
          ~content_width
      ; View.row
          ~key:(key "conversation-reading-area")
          ~style:
            (style [ Position Relative; Grow 1.; Min_height (px 0.); Min_width (px 0.) ])
          (track :: Option.to_list inspector)
      ]
  in
  { Workbench.title; body; inspector = None; developer_dock = None }
;;
