open! Core
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
open Gpuio
open Ochat_desktop_ui
module Form = Desktop_history_review
module Mounted = Desktop_conversation
module Input = Gpuio_eio.Text_input

let config ~read_only =
  Text_input.Config.create
    ~mode:Multiline
    ~label:"Saved message text"
    ~auto_focus:true
    ~submit_on_enter:false
    ~min_rows:3
    ~max_rows:8
    ~read_only
    ()
  |> Or_error.ok_exn
;;

let render ~compact mounted (form : Form.t) editor =
  let open Desktop_theme in
  let field =
    Input.view
      editor
      ~initial_text:form.text
      ~style:
        (Style.merge
           [ New_session.input_style ~compact
           ; Style.create_exn [ Min_height (Length.px_exn 96.) ]
           ])
      ~on_event:(function
        | Text_input.Event.Changed snapshot
          when Option.is_none (Text_input.Snapshot.composition snapshot) ->
          Mounted.edit_history_text mounted form (Text_input.Snapshot.text snapshot)
        | _ -> Effect.Ignore)
  in
  let issue, confirm_label, confirm, enabled =
    match form.status with
    | Form.Uncertain _ ->
      ( Some "The host may have saved this edit. Check its original receipt."
      , "Check receipt"
      , (fun () -> Mounted.check_history_receipt mounted form)
      , true )
    | Saving -> None, "Saving…", (fun () -> Effect.Ignore), false
    | Review | Conflict _ | Rejected _ ->
      let message =
        match form.status with
        | Conflict msg | Rejected msg -> Some msg
        | _ -> None
      in
      ( message
      , "Save edit"
      , (fun () -> Effect.map (Input.submit editor) ~f:ignore)
      , Form.can_save form )
  in
  Confirmation_sheet.create_with_content
    ~key:(Key.of_string_exn ("history-edit-" ^ Form.Id.to_string form.id))
    ~standard:true
    ~title:"Edit saved message"
    ~width:510.
    ~consequence:(Form.consequence form)
    ~subtitle:"Continue saved history starts a separate turn."
    ~body_max_height:(if compact then 290. else 390.)
    ~content:
      (View.column
         ~style:
           (Style.create_exn [ Gap (Length.px_exn 10.); Min_width (Length.px_exn 0.) ])
         ([ text ~size:13. ~weight:600 "Message"; field ]
          @ Option.to_list (Option.map issue ~f:(text ~size:13. ~tone:Attention))))
    ~cancel:(fun () -> Mounted.dismiss_history mounted form)
    ~confirm_label
    ~confirm
    ~confirm_enabled:enabled
    ~destructive:false
    ~compact
    ()
;;

let component state ~window ~changes graph =
  let open Cont.Let_syntax in
  let forms =
    let%arr _revision = changes in
    match
      Option.bind (Desktop_state.mounted state) ~f:(fun mounted ->
        Option.map (Mounted.history_form mounted) ~f:(fun form -> mounted, form))
    with
    | Some (mounted, form) -> Map.singleton (module Form.Id) form.id (mounted, form)
    | None -> Map.empty (module Form.Id)
  in
  let views =
    Cont.assoc
      (module Form.Id)
      forms
      ~f:(fun _ item graph ->
        let config =
          let%arr _, form = item
          and _revision = changes in
          config ~read_only:(not (Form.editable form))
        in
        let on_submit =
          let%arr mounted, form = item in
          fun submission ->
            Mounted.save_history
              mounted
              form
              ~text:(Text_input.Submission.text submission)
        in
        let editor = Input.create window ~config ~on_submit graph in
        let%arr mounted, form = item
        and editor = editor
        and _revision = changes in
        fun ~compact -> render ~compact mounted form editor)
      graph
  in
  let%arr views = views in
  fun ~compact -> Option.map (Map.min_elt views) ~f:(fun (_, show) -> show ~compact)
;;
