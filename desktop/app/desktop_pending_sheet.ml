open! Core
open Gpuio
open Ochat_desktop_ui
module Mounted = Desktop_conversation
module Form = Desktop_conversation_input.Form
module Input = Gpuio_eio.Text_input
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn

let config ~read_only =
  Text_input.Config.create
    ~mode:Multiline
    ~label:"Queued message"
    ~auto_focus:true
    ~submit_on_enter:false
    ~min_rows:3
    ~max_rows:8
    ~read_only
    ()
  |> Or_error.ok_exn
;;

let render ~compact resources mounted form editor =
  let dismiss () = Mounted.dismiss_pending mounted form in
  let working = Form.working form in
  let field =
    Option.map editor ~f:(fun editor ->
      View.column
        ~style:(style [ Gap (px 7.) ])
        [ Desktop_theme.text ~size:13. ~weight:600 "Message"
        ; Input.view
            editor
            ?initial_text:(Form.text form)
            ~style:
              (Style.merge
                 [ New_session.input_style ~compact; style [ Min_height (px 88.) ] ])
            ~on_event:(function
              | Text_input.Event.Changed snapshot
                when Option.is_none (Text_input.Snapshot.composition snapshot) ->
                Mounted.edit_pending mounted form (Text_input.Snapshot.text snapshot)
              | Changed _ | Submitted _ | Search_changed _ -> Effect.Ignore)
        ])
  in
  let kind = Form.kind form in
  let title, description, confirm_label =
    match kind with
    | Edit ->
      ( "Edit queued message"
      , "The updated message keeps its current timing."
      , "Save queued message" )
    | Remove ->
      ( "Remove queued message?"
      , "This withdraws the queued message before the host admits it."
      , "Remove message" )
  in
  let subject =
    match Form.kind form with
    | Edit -> None
    | Remove ->
      Option.map (Form.original form) ~f:(fun text ->
        Desktop_theme.text ~tone:Secondary text)
  in
  let confirm_label, confirm, enabled =
    if working
    then "Checking…", (fun () -> Effect.Ignore), false
    else if Form.can_check_receipt form
    then "Check receipt", (fun () -> Mounted.check_pending_receipt mounted form), true
    else if Form.can_review_queue form
    then
      "Review current queue", (fun () -> Mounted.review_pending_queue mounted form), true
    else if Form.can_check_item form
    then "Check queued item", (fun () -> Mounted.check_pending_item mounted form), true
    else if Form.can_reveal form
    then "Open saved message", (fun () -> Mounted.reveal_pending mounted form), true
    else
      ( confirm_label
      , (fun () ->
          match kind, editor with
          | Edit, Some editor -> Effect.map (Input.submit editor) ~f:ignore
          | Remove, _ -> Mounted.submit_pending mounted form ~text:None
          | Edit, None -> Effect.Ignore)
      , Form.can_submit form )
  in
  let issue =
    Option.map (Form.issue form) ~f:(fun issue ->
      Desktop_theme.text ~tone:Attention issue)
  in
  Confirmation_sheet.create_with_content
    ~key:(key ("queue-review-" ^ Form.Id.to_string (Form.id form)))
    ~title
    ~standard:
      (match kind with
       | Edit -> true
       | Remove -> false)
    ~leading:
      (Resources.icon
         resources
         (match kind with
          | Edit -> Pencil
          | Remove -> List_end)
         ~size:21.
         ~color:(Desktop_theme.color Accent)
         ())
    ~width:468.
    ~body_max_height:(if compact then 260. else 370.)
    ~content:
      (View.column
         ~style:(style [ Gap (px 12.); Min_width (px 0.) ])
         (Desktop_theme.text ~tone:Secondary description
          :: List.filter_opt [ subject; field; issue ]))
    ~cancel:dismiss
    ~confirm_label
    ~confirm
    ~confirm_enabled:enabled
    ~destructive:
      (match kind with
       | Remove -> Form.can_submit form
       | Edit -> false)
    ~compact
    ()
;;

let component state ~window ~changes graph =
  let open Cont.Let_syntax in
  let form =
    let%arr _revision = changes in
    Option.bind (Desktop_state.mounted state) ~f:(fun mounted ->
      Option.map (Mounted.pending_form mounted) ~f:(fun form -> mounted, form))
  in
  let editing =
    let%arr form = form in
    match form with
    | Some (mounted, form)
      when match Form.kind form with
           | Edit -> true
           | Remove -> false ->
      Map.singleton (module Form.Id) (Form.id form) (mounted, form)
    | _ -> Map.empty (module Form.Id)
  in
  let editors =
    Cont.assoc
      (module Form.Id)
      editing
      ~f:(fun _id item graph ->
        let config =
          let%arr _, form = item
          and _revision = changes in
          config ~read_only:(Form.working form)
        in
        let on_submit =
          let%arr mounted, form = item in
          fun submission ->
            Mounted.submit_pending
              mounted
              form
              ~text:(Some (Text_input.Submission.text submission))
        in
        Input.create window ~config ~on_submit graph)
      graph
  in
  let%arr form = form
  and editors = editors in
  fun ~compact ~resources ->
    Option.map form ~f:(fun (mounted, form) ->
      render ~compact resources mounted form (Map.find editors (Form.id form)))
;;
