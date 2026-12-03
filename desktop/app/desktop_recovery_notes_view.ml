open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme
module Model = Desktop_recovery_notes
module Mounted = Desktop_conversation
module P = Agent_protocol
module Share = Model.Share
module Delivery = Model.Delivery
module Effect = Bonsai.Effect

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

let actions children = View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) children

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

let label_of_row (row : P.Session_catalog.t) =
  Option.value
    row.session.spec.display_name
    ~default:(P.Id.Session.to_string row.session.id)
;;

let select ~compact ~label ~placeholder ~disabled ~chosen ~choices ~pick =
  let id value = Choice.Id.of_string value |> Or_error.ok_exn in
  let selected =
    Option.value_map chosen ~default:(id "unselected") ~f:(fun (identity, _) ->
      id identity)
  in
  let options =
    (Choice.create ~id:(id "unselected") ~label:placeholder ~disabled:true ()
     |> Or_error.ok_exn)
    :: List.map choices ~f:(fun (identity, rendered) ->
      Choice.create ~id:(id identity) ~label:rendered () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let control =
    View.select
      ~key:(key label)
      ~style:
        (style
           [ Width (pc 100.)
           ; Min_width (px 0.)
           ; Min_height (px (if compact then 44. else 39.))
           ; Padding_left (px 10.)
           ; Padding_right (px 10.)
           ; Radius 8.
           ; Border_width 1.
           ; Border_color Theme.line
           ; fill Theme.canvas
           ; White_space No_wrap
           ; Text_overflow Ellipsis
           ])
      ~config:
        (Choice.Config.create ~label ~options ~selected:(Some selected) ~disabled ()
         |> Or_error.ok_exn)
      ~on_select:(fun choice ->
        List.find choices ~f:(fun (identity, _) -> Choice.Id.equal (id identity) choice)
        |> Option.value_map ~default:Effect.Ignore ~f:(fun (identity, _) -> pick identity))
      ()
  in
  View.column
    ~style:(style [ Gap (px 7.); Min_width (px 0.) ])
    [ text ~size:13. ~weight:600 ~tone:Primary label; control ]
;;

let form_body controller access form (review : Model.review) ~compact =
  let children =
    match review.dialog with
    | Revoking issued ->
      [ text
          (session_identity issued.recipient
           ^ " will lose future access to this shared note.")
      ]
    | Sharing choice ->
      let row_id row = P.Id.Session.to_string row.P.Session_catalog.session.id in
      let describe row = row_id row, label_of_row row in
      let recipient =
        select
          ~compact
          ~label:"Recipient"
          ~placeholder:"Select a session on this host"
          ~disabled:(review.busy || List.is_empty choice.choices)
          ~chosen:(Option.map choice.recipient ~f:describe)
          ~choices:(List.map choice.choices ~f:describe)
          ~pick:(fun identity ->
            List.find choice.choices ~f:(fun row -> String.equal identity (row_id row))
            |> Option.value_map
                 ~default:Effect.Ignore
                 ~f:(Model.choose controller access form))
      in
      let duration_name = function
        | Model.One_hour -> "1 hour"
        | One_day -> "24 hours"
      in
      let duration_choice duration =
        let label = duration_name duration in
        label, label
      in
      let duration =
        select
          ~compact
          ~label:"Expires after"
          ~placeholder:"Select an expiry"
          ~disabled:review.busy
          ~chosen:(Some (duration_choice choice.duration))
          ~choices:(List.map Model.all_of_duration ~f:duration_choice)
          ~pick:(fun identity ->
            List.find Model.all_of_duration ~f:(fun duration ->
              String.equal identity (duration_name duration))
            |> Option.value_map
                 ~default:Effect.Ignore
                 ~f:(Model.duration controller access form))
      in
      let pages =
        if choice.has_previous || choice.has_next
        then
          [ actions
              [ button
                  ~enabled:(choice.has_previous && not review.busy)
                  "Previous sessions"
                  (fun () -> Model.page controller access form `Previous)
              ; button
                  ~enabled:(choice.has_next && not review.busy)
                  "More sessions"
                  (fun () -> Model.page controller access form `Next)
              ]
          ]
        else []
      in
      [ card
          [ View.text
              ~style:
                (style
                   (Theme.mono_style ~size:12. ~weight:400 ~tone:Primary
                    @ [ Min_width (px 0.); White_space Normal ]))
              (note_title choice.note
               ^ " · "
               ^ note_revision choice.note choice.expected.catalog_revision)
          ]
      ; recipient
      ]
      @ pages
      @ (if review.busy
         then [ text ~tone:Muted "Checking the selected host…" ]
         else if List.is_empty choice.choices
         then [ text ~tone:Muted "No eligible recipients on this page." ]
         else [])
      @ [ duration ]
  in
  View.column
    ~style:(style [ Gap (px 14.); Min_width (px 0.) ])
    (children @ Option.to_list (Option.map review.message ~f:(text ~tone:Attention)))
;;

let sheet mounted ~resources ~compact =
  let controller, access = Mounted.recovery_notes mounted in
  Option.map (Model.form controller access) ~f:(fun form ->
    let review = Model.review form in
    let title, subtitle, confirm_label, destructive =
      match review.dialog with
      | Sharing _ ->
        ( "Share recovery note"
        , Some
            ("Share the exact note revision with one session on "
             ^ Mounted.host_name mounted
             ^ ".")
        , "Share exact revision"
        , false )
      | Revoking _ -> "Revoke recovery note share", None, "Revoke share", true
    in
    Confirmation_sheet.create_with_content
      ~key:(key (sprintf "recovery-note-form-%d" (Model.form_id form)))
      ~title
      ~standard:(not destructive)
      ?subtitle
      ~width:468.
      ~body_max_height:(if compact then 310. else 420.)
      ~close:(resources, "Close recovery note sheet")
      ~content:(form_body controller access form review ~compact)
      ~focus_cancel:destructive
      ~cancel:(fun () -> Model.dismiss controller access form)
      ~confirm_label
      ~confirm_enabled:review.can_submit
      ~confirm:(fun () -> Model.submit controller access form)
      ~destructive
      ~compact
      ())
;;
