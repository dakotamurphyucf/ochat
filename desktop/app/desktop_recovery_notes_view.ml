open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme
module Model = Desktop_recovery_notes
module Mounted = Desktop_conversation
module P = Agent_protocol
module Share = Model.Share
module Delivery = Model.Delivery

let key = Key.of_string_exn
let px = Length.px_exn
let pc = Length.percent_exn
let style = Style.create_exn
let fill color = Style.Property.Background (Background.solid color)

let text ?(size = 12.) ?(weight = 500) ?(tone = Theme.Secondary) value =
  View.text
    ~style:
      (style
         (Theme.text_style ~size ~weight ~tone
          @ [ Min_width (px 0.); White_space Normal; Line_height (pc 150.) ]))
    value
;;

let card content =
  View.column
    ~style:
      (style
         [ Gap (px 8.)
         ; Padding_top (px 8.)
         ; Padding_bottom (px 8.)
         ; Padding_left (px 9.)
         ; Padding_right (px 9.)
         ; Border_width 1.
         ; Border_color Theme.line
         ; Radius 7.
         ; fill Theme.canvas
         ])
    content
;;

let button ?(enabled = true) ?(kind = Theme.Quiet) label on_press =
  Theme.button ~key:(key label) ~kind ~label ~compact:true ~enabled ~on_press ()
;;

let snippet contents =
  View.column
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
    [ View.text
        ~style:
          (style
             (Theme.text_style ~size:12. ~weight:500 ~tone:Secondary
              @ [ User_select true; Min_width (px 0.); Line_height (pc 150.) ]))
        contents
    ]
;;

let title = text ~size:13. ~weight:650 ~tone:Primary
let note_title note = Share.Path.to_string note.Model.Read.Metadata.path

let note_revision note catalog =
  sprintf "Note r%Ld · Catalog r%Ld" note.Model.Read.Metadata.selection.revision catalog
;;

let formatted_expiry expires_at = P.Timestamp.to_string expires_at
let session_identity session = P.Session_ref.session_id session |> P.Id.Session.to_string

let display_disclosure controller access body disclosure ~label ~enabled =
  let is_current = Model.equal_disclosure disclosure in
  let expanded, contents =
    match body with
    | Model.Open (current, contents) when is_current current -> true, [ snippet contents ]
    | Opening current when is_current current -> true, [ text ~tone:Muted "Reading…" ]
    | Closed | Opening _ | Open _ -> false, []
  in
  let trigger_style =
    style
      [ Padding (px 2.)
      ; Min_height (px 26.)
      ; Justify_content Start
      ; Border_width 1.
      ; Border_color (Color.with_opacity Theme.line 0. |> Or_error.ok_exn)
      ; Radius 4.
      ; fill Theme.canvas
      ]
    |> fun base ->
    let focused =
      Style.with_state_exn base Focused [ fill Theme.panel; Border_color Theme.focus ]
    in
    Style.with_state_exn focused Pressed [ fill Theme.panel ]
  in
  let action () =
    if expanded
    then Model.close_body controller access
    else Model.disclose controller access disclosure
  in
  let trigger =
    View.button_with_content
      ~key:(key "note-trigger")
      ~style:trigger_style
      ~disabled:(not enabled)
      ~accessible_name:(if expanded then "Close note" else label)
      ~on_click:action
      (View.row
         ~style:(style [ Gap (px 5.); Align_items Center ])
         [ text ~tone:Muted (if expanded then "▾" else "▸"); text ~tone:Muted label ])
    |> Or_error.ok_exn
  in
  [ View.disclosure_with_header
      ~key:(key "note-disclosure")
      ~style:(style [ Gap (px 1.) ])
      ~header_style:(style [ Direction Row_reverse; Gap (px 0.) ])
      ~label
      ~expanded
      ~hidden:Unmount
      ~header:[]
      ~trigger
      contents
    |> Or_error.ok_exn
  ]
;;

let owned controller access (state : Model.notes) =
  List.map state.owned ~f:(fun note ->
    let readable =
      display_disclosure
        controller
        access
        state.body
        (Owned note.selection)
        ~label:"Read note"
        ~enabled:true
    in
    let share =
      Option.some_if
        state.can_manage
        (button ~kind:Default "Share a note" (fun () ->
           Model.open_share controller access note))
    in
    ( key (sprintf "owned-note-%Ld" note.selection.id)
    , card
        ([ title (note_title note) ]
         @ Option.to_list
             (Option.map state.catalog_revision ~f:(fun revision ->
                text ~tone:Muted (note_revision note revision)))
         @ readable
         @ Option.to_list share) ))
;;

let issued controller access (state : Model.notes) =
  List.map state.issued ~f:(fun grant ->
    let status, tone =
      match grant.Delivery.Issued.status with
      | Shared ->
        if P.Timestamp.compare (P.Timestamp.now ()) grant.expires_at < 0
        then "Shared", Theme.Success
        else "Expired", Muted
      | Expired -> "Expired", Muted
      | Revoked -> "Revoked", Muted
      | Unavailable -> "Unavailable", Attention
    in
    let live =
      Delivery.Status.equal grant.status Shared
      && P.Timestamp.compare (P.Timestamp.now ()) grant.expires_at < 0
    in
    ( key (sprintf "issued-note-%Ld" (Share.Reference.id grant.reference))
    , card
        ([ title (session_identity grant.recipient)
         ; text ~tone (status ^ " · " ^ formatted_expiry grant.expires_at)
         ]
         @
         if state.can_manage && live
         then
           [ button "Revoke share" (fun () -> Model.open_revoke controller access grant) ]
         else []) ))
;;

let received controller access (state : Model.notes) =
  List.mapi state.received ~f:(fun index grant ->
    ( key (sprintf "received-note-%d" index)
    , card
        ([ title "Shared with this session"
         ; text
             ~tone:Muted
             (session_identity (Share.Reference.source grant.reference)
              ^ " · expires "
              ^ formatted_expiry grant.expires_at)
         ]
         @ display_disclosure
             controller
             access
             state.body
             (Received grant.reference)
             ~label:"Read shared note"
             ~enabled:state.can_read_shared) ))
;;

let rows mounted =
  let controller, access = Mounted.recovery_notes mounted in
  let heading =
    ( key "recovery-notes-heading"
    , View.column
        ~style:
          (style [ Border_top_width 1.; Border_color Theme.line; Padding_top (px 9.) ])
        [ title "Recovery notes" ] )
  in
  heading
  ::
  (match Model.present controller access with
   | Checking ->
     [ key "recovery-notes-status", text ~tone:Muted "Checking recovery notes…" ]
   | Unavailable error ->
     [ ( key "recovery-notes-status"
       , card
           [ text ~tone:Muted error
           ; button "Refresh recovery notes" (fun () -> Model.refresh controller access)
           ] )
     ]
   | Notes state ->
     let cards =
       owned controller access state
       @ issued controller access state
       @ received controller access state
     in
     let status =
       List.filter_opt
         [ Option.map state.message ~f:(text ~tone:Muted)
         ; Option.some_if
             (not state.management_available)
             (text
                ~tone:Muted
                "Sharing requires host support and an authorized owner attachment.")
         ; (if state.uncertain
            then
              Some
                (button
                   ~kind:Default
                   ~enabled:(not state.checking_receipt)
                   "Check note receipt"
                   (fun () -> Model.check_receipt controller access))
            else if state.checking_receipt
            then Some (text ~tone:Muted "Waiting for the runtime…")
            else None)
         ; Some
             (button "Refresh recovery notes" (fun () -> Model.refresh controller access))
         ]
     in
     cards
     @ (if List.is_empty cards
        then
          [ ( key "recovery-notes-empty"
            , text ~tone:Muted "No recovery notes visible to this session." )
          ]
        else [])
     @ [ key "recovery-notes-status", View.column ~style:(style [ Gap (px 6.) ]) status ])
;;
