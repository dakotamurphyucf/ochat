open! Core
open Gpuio
open Ochat_desktop_ui
module Theme = Desktop_theme
module Model = Desktop_recovery_notes
module Mounted = Desktop_conversation
module P = Agent_protocol
module Share = Model.Share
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
         [ Gap (px 6.)
         ; Padding_top (px 7.)
         ; Padding_bottom (px 7.)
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

let note_title note = Share.Path.to_string note.Model.Read.Metadata.path

let note_revision note catalog =
  sprintf "Note r%Ld · Catalog r%Ld" note.Model.Read.Metadata.selection.revision catalog
;;

let session_identity session = P.Session_ref.session_id session |> P.Id.Session.to_string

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
           ; Min_height (px (if compact then 36. else 33.))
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
    ~style:(style [ Gap (px 5.); Min_width (px 0.) ])
    [ text ~tone:Secondary label; control ]
;;

let form_body controller access form (review : Model.review) ~host ~compact =
  let children =
    match review.dialog with
    | Revoking { issued; recipient_name } ->
      let recipient = Option.value recipient_name ~default:"The selected recipient" in
      let reference = host ^ " · " ^ session_identity issued.recipient in
      [ text (recipient ^ " will lose future access to this shared note.")
      ; View.text
          ~style:
            (style
               (Theme.mono_style ~size:11. ~weight:400 ~tone:Muted
                @ [ Min_width (px 0.); White_space No_wrap; Text_overflow Ellipsis ]))
          reference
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
    ~style:(style [ Gap (px 8.); Min_width (px 0.) ])
    (children @ Option.to_list (Option.map review.message ~f:(text ~tone:Attention)))
;;

let render mounted ~resources ~compact =
  let controller, access = Mounted.recovery_notes mounted in
  let host = Mounted.host_name mounted in
  Option.map (Model.form controller access) ~f:(fun form ->
    let review = Model.review form in
    let title, subtitle, confirm_label, destructive =
      match review.dialog with
      | Sharing _ ->
        ( "Share recovery note"
        , Some ("Share the exact note revision with one session on " ^ host ^ ".")
        , "Share exact revision"
        , false )
      | Revoking _ -> "Revoke recovery note share", None, "Revoke share", true
    in
    Confirmation_sheet.create_with_content
      ~key:(key (sprintf "recovery-note-form-%d" (Model.form_id form)))
      ~title
      ~standard:(not destructive)
      ~appearance:Compact_decision
      ?subtitle
      ~width:(if compact then 356. else 510.)
      ~body_max_height:(if compact then 310. else 420.)
      ~close:(resources, "Close recovery note sheet")
      ~content:(form_body controller access form review ~host ~compact)
      ~focus_cancel:destructive
      ~cancel:(fun () -> Model.dismiss controller access form)
      ~confirm_label
      ~confirm_enabled:review.can_submit
      ~confirm:(fun () -> Model.submit controller access form)
      ~destructive
      ~compact
      ())
;;
