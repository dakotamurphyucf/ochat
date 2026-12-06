open! Core
open Gpuio
module P = Agent_protocol
module Resources = Ochat_desktop_ui.Resources
module Workbench = Ochat_desktop_ui.Workbench
module Theme = Ochat_desktop_ui.Desktop_theme
module Model = Conversation_input
module Effect = Bonsai.Effect

type action = Workbench.action

type timing =
  { value : P.Pending_input.Timing.t
  ; set : P.Pending_input.Timing.t -> action
  }

type approval =
  { request : P.Permission.t
  ; open_details : bool
  ; toggle_details : unit -> action
  ; choose : P.Permission.choice -> (unit -> action) option
  }

type pending =
  { item : P.Pending_query.Item.t
  ; edit : (unit -> action) option
  ; remove : (unit -> action) option
  }

type queue =
  { rows : pending list
  ; offset : int
  ; first : (unit -> action) option
  ; next : (unit -> action) option
  }

type t =
  { timing : timing option
  ; approvals : approval list
  ; queue : queue option
  ; review : (unit -> action) option
  ; jump_to_approval : (unit -> action) option
  ; refresh_queue : (unit -> action) option
  }

let empty =
  { timing = None
  ; approvals = []
  ; queue = None
  ; review = None
  ; jump_to_approval = None
  ; refresh_queue = None
  }
;;

let px = Length.px_exn
let rgb = Color.rgb_exn
let key = Key.of_string_exn
let style = Style.create_exn
let fill value = Style.Property.Background (Background.solid value)

let text ?(size = 12.5) ?(weight = 500) ?(tone = Theme.Secondary) value =
  View.text
    ~style:
      (style
         (Theme.text_style ~size ~weight ~tone @ [ Min_width (px 0.); White_space Normal ]))
    value
;;

let timing t =
  let choices =
    List.map
      [ P.Pending_input.Timing.After_current_operation, "after-current"
      ; Safe_boundary, "safe-boundary"
      ]
      ~f:(fun (value, id) ->
        let id = Choice.Id.of_string id |> Or_error.ok_exn in
        ( value
        , id
        , Choice.create ~id ~label:(Model.Timing.label value) () |> Or_error.ok_exn ))
  in
  let selected =
    List.find_map choices ~f:(fun (value, id, _) ->
      Option.some_if (P.Pending_input.Timing.equal value t.value) id)
  in
  let options =
    List.map choices ~f:(fun (_, _, choice) -> choice)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  View.select
    ~key:(key "conversation-input-timing")
    ~style:
      (style
         [ Min_height (px 29.)
         ; Max_width (px 127.)
         ; Border_color Theme.line
         ; Border_width 1.
         ; Radius 6.
         ; fill (rgb 0x1c1e2a)
         ; Font_size 11.5
         ; Foreground (Theme.color Secondary)
         ])
    ~config:
      (Choice.Config.create ~label:"Pending input timing" ~options ~selected ()
       |> Or_error.ok_exn)
    ~on_select:(fun selected ->
      match List.find choices ~f:(fun (_, id, _) -> Choice.Id.equal id selected) with
      | Some (value, _, _) -> t.set value
      | None -> Effect.Ignore)
    ()
;;

let icon_button ~resources ~compact ~label ~icon ~key action =
  let side = if compact then 40. else 28. in
  let button_style =
    Style.merge
      [ Theme.button_style ~kind:Quiet ~compact:true
      ; style
          [ Width (px side); Height (px side); Padding (px 0.); Justify_content Center ]
      ]
  in
  View.button_with_content
    ~key
    ~style:button_style
    ~accessible_name:label
    ~on_click:(Option.value action ~default:(fun () -> Effect.Ignore))
    ~disabled:(Option.is_none action)
    (Resources.icon resources icon ~size:15. ~color:(Theme.color Secondary) ())
  |> Or_error.ok_exn
;;

let pending_card ~resources ~compact ~multiple ~position { item; edit; remove } =
  let timing = Model.Timing.pending_label item.binding in
  let item_id = P.History.Id.to_string item.history.id in
  let subject =
    if multiple then sprintf "pending input %d" position else "queued message"
  in
  let title =
    if multiple then sprintf "Pending input %d · %s" position timing else timing
  in
  View.row
    ~key:(key ("queued-" ^ item_id))
    ~style:
      (style
         [ Padding (px 9.)
         ; Gap (px 8.)
         ; Min_width (px 0.)
         ; Align_items Center
         ; Border_width 1.
         ; Border_color Theme.line
         ; Radius 8.
         ; fill (rgb 0x1c1e2a)
         ])
    [ Resources.icon resources List_end ~size:16. ~color:(Theme.color Accent) ()
    ; View.column
        ~style:(style [ Grow 1.; Min_width (px 0.); Gap (px 3.) ])
        [ text ~weight:650 ~tone:Primary title; text (Model.Pending.excerpt item) ]
    ; icon_button
        ~resources
        ~compact
        ~key:(key ("edit-queued-" ^ item_id))
        ~label:("Edit " ^ subject)
        ~icon:Pencil
        edit
    ; icon_button
        ~resources
        ~compact
        ~key:(key ("remove-queued-" ^ item_id))
        ~label:("Remove " ^ subject)
        ~icon:Close
        remove
    ]
;;

let queue ~resources ~compact t =
  let multiple = List.length t.rows > 1 || t.offset > 0 || Option.is_some t.next in
  let rows =
    List.mapi t.rows ~f:(fun index ->
      pending_card ~resources ~compact ~multiple ~position:(t.offset + index + 1))
  in
  let pages =
    List.filter_opt
      [ Option.map t.first ~f:(fun on_press ->
          Theme.button ~kind:Quiet ~label:"First queued messages" ~on_press ())
      ; Option.map t.next ~f:(fun on_press ->
          Theme.button ~kind:Quiet ~label:"More queued messages" ~on_press ())
      ]
  in
  View.column
    ~key:(key "conversation-pending-input")
    ~style:
      (style
         [ Gap (px 5.)
         ; Max_height (px (if compact then 118. else 156.))
         ; Overflow_y Scroll
         ; Shrink 0.
         ])
    (rows
     @
     if List.is_empty pages
     then []
     else [ View.row ~style:(style [ Wrap Wrap; Gap (px 5.) ]) pages ])
;;

let bounded value =
  let prefix, clipped = Conversation_rows.preview value ~bytes:2048 in
  if clipped then prefix ^ "…" else prefix
;;

let approval_details (request : P.Permission.t) =
  let owner =
    match request.owner with
    | Operation id -> "Operation " ^ P.Id.Operation.to_string id
    | Invocation id -> "Invocation " ^ P.Id.Invocation.to_string id
  in
  let resolution =
    Option.value_map request.resolution ~default:[] ~f:(fun resolution ->
      [ (if Option.is_none resolution.principal_id
         then "Resolved without an operator"
         else "Resolved by an operator")
      ; "Resolved " ^ P.Timestamp.to_string resolution.resolved_at
      ]
      @ Option.to_list resolution.reason)
  in
  let fields =
    [ sprintf
        "Request %s · generation %d"
        (P.Id.Permission.to_string request.id)
        request.generation
    ; owner
    ; "Call " ^ request.call_id
    ]
    @ Option.to_list
        (Option.map request.expires_at ~f:(fun at ->
           "Expires " ^ P.Timestamp.to_string at))
    @ Option.to_list request.rationale
    @ request.effects
    @ resolution
    @
    if Model.Approval.offers request Approve_once
    then [ "Allow once applies to this invocation." ]
    else []
  in
  View.column
    ~style:(style [ Gap (px 3.); Min_width (px 0.) ])
    (List.map fields ~f:(fun value -> text ~size:12. (bounded value)))
;;

let approval_key id = key ("conversation-approval-" ^ P.Id.Permission.to_string id)

let approval ~resources ~compact ~agent ~host t =
  let request = t.request in
  let id = approval_key request.id in
  let inset = if compact then 34. else 44. in
  let outer children =
    ( id
    , View.column
        ~style:
          (style [ Margin_left (px inset); Margin_bottom (px 20.); Min_width (px 0.) ])
        children )
  in
  match Model.Approval.terminal_label request.state with
  | Some label ->
    let approved = P.Permission.equal_state request.state Approved in
    let tone = if approved then Theme.Success else Attention in
    outer
      ([ View.row
           ~style:(style [ Align_items Center; Gap (px 8.) ])
           [ Resources.icon
               resources
               (if approved then Circle_check else Shield_alert)
               ~size:14.
               ~color:(Theme.color tone)
               ()
           ; text ~size:12. ~tone label
           ]
       ]
       @ if t.open_details then [ approval_details request ] else [])
  | None ->
    let action_row choices =
      View.row
        ~style:(style [ Wrap Wrap; Gap (px 7.); Justify_content End ])
        (List.map choices ~f:(fun choice ->
           let action = t.choose choice in
           let label = Model.Approval.label choice in
           let on_click = Option.value action ~default:(fun () -> Effect.Ignore) in
           let enabled = Option.is_some action in
           match choice with
           | P.Permission.Approve_once ->
             View.button_with_content
               ~style:(Theme.button_style ~kind:Primary_button ~compact)
               ~accessible_name:label
               ~disabled:(not enabled)
               ~on_click
               (View.row
                  ~style:(style [ Align_items Center; Gap (px 5.) ])
                  [ Resources.icon
                      resources
                      Shield_check
                      ~size:12.
                      ~color:(rgb 0x211d36)
                      ()
                  ; View.text label
                  ])
             |> Or_error.ok_exn
           | Deny | Approve_session | Approve_prefix | Durable_exact ->
             Theme.button ~compact ~label ~enabled ~on_press:on_click ()))
    in
    let immediate =
      List.filter [ P.Permission.Deny; Approve_once ] ~f:(Model.Approval.offers request)
    in
    let broader =
      List.filter
        [ P.Permission.Approve_session; Approve_prefix; Durable_exact ]
        ~f:(Model.Approval.offers request)
    in
    let disclosure =
      Theme.button
        ~kind:Quiet
        ~compact:true
        ~label:
          (if t.open_details
           then "Hide scope and request details"
           else "Scope and request details")
        ~on_press:t.toggle_details
        ()
    in
    let accent = Theme.color Attention in
    let heading =
      View.row
        ~style:(style [ Align_items Center; Gap (px 8.) ])
        [ View.row
            ~style:
              (style
                 [ Width (px 28.)
                 ; Height (px 28.)
                 ; Align_items Center
                 ; Justify_content Center
                 ; Radius 7.
                 ; Border_width 1.
                 ; Border_color (rgb 0x72635d)
                 ; fill (rgb 0x393437)
                 ])
            [ Resources.icon resources Shield_alert ~size:17. ~color:accent () ]
        ; text ~size:14. ~weight:660 ~tone:Primary "Tool permission requested"
        ]
    in
    let token_block =
      View.row
        ~style:
          (style
             [ Wrap Wrap
             ; Gap (px 5.)
             ; Padding (px 7.)
             ; Padding_left (px 9.)
             ; Padding_right (px 9.)
             ; Border_width 1.
             ; Border_color Theme.line
             ; Radius 6.
             ; fill (rgb 0x161721)
             ])
        [ Theme.mono ~size:12. ~tone:Attention (bounded request.tool_name)
        ; Theme.mono ~size:12. ~tone:Muted "→"
        ; View.text
            ~style:
              (style
                 (Theme.mono_style ~size:12. ~weight:450 ~tone:Primary
                  @ [ Min_width (px 0.); White_space Normal ]))
            (bounded request.invocation_display)
        ]
    in
    outer
      [ View.column
          ~style:
            (style
               [ Padding (px 13.)
               ; Gap (px 9.)
               ; Border_width 1.
               ; Border_color (rgb 0x72635d)
               ; Radius 10.
               ; Background (Theme.gradient ~angle:112. 0x302d33 0x23242e)
               ])
          ([ heading
           ; text
               (sprintf
                  "%s requests permission for this %s on %s."
                  agent
                  (match request.owner with
                   | Operation _ -> "operation"
                   | Invocation _ -> "invocation")
                  host)
           ; token_block
           ; View.row [ disclosure ]
           ]
           @ (if t.open_details
              then
                approval_details request
                :: (if List.is_empty broader then [] else [ action_row broader ])
              else [])
           @ if List.is_empty immediate then [] else [ action_row immediate ])
      ]
;;
