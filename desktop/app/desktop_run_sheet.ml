open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Input = Gpuio_eio.Text_input
module Model = Desktop_runs
module Mounted = Desktop_conversation
module P = Agent_protocol
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn
let label text = Theme.text ~size:12. ~tone:Secondary text

let config ~read_only =
  Text_input.Config.create
    ~mode:Multiline
    ~label:"Message for the existing session"
    ~auto_focus:true
    ~submit_on_enter:false
    ~min_rows:3
    ~max_rows:7
    ~read_only
    ()
  |> Or_error.ok_exn
;;

let modes =
  [ "single-turn", "Single turn", P.Run.Mode.Single_turn
  ; "workflow", "Workflow", Workflow
  ]
;;

let choice_id id = Choice.Id.of_string id |> Or_error.ok_exn

let mode_field model access form ~compact =
  let options =
    List.map modes ~f:(fun (id, label, _) ->
      Choice.create ~id:(choice_id id) ~label () |> Or_error.ok_exn)
    |> Choice.Collection.create
    |> Or_error.ok_exn
  in
  let selected =
    List.find_map modes ~f:(fun (id, _, mode) ->
      Option.some_if (P.Run.Mode.equal mode (Model.Form.mode form)) (choice_id id))
  in
  View.select
    ~key:(key "managed-run-mode")
    ~style:(New_session.input_style ~compact)
    ~config:
      (Choice.Config.create
         ~label:"Mode"
         ~options
         ~selected
         ~disabled:(Model.Form.submitting form)
         ()
       |> Or_error.ok_exn)
    ~on_select:(fun selected ->
      Effect.of_thunk (fun () ->
        List.iter modes ~f:(fun (id, _, mode) ->
          if Choice.Id.equal (choice_id id) selected
          then Model.choose_mode model access form mode)))
    ()
;;

let target mounted access =
  let session =
    Option.map (access.Model.input.projection ()) ~f:(fun projection ->
      let fields = P.Public.Snapshot.fields (Model.C.Projection.snapshot projection) in
      fields.session)
  in
  let name =
    Option.bind session ~f:(fun session -> session.spec.display_name)
    |> Option.value ~default:"Conversation"
  in
  let source =
    [ Some (Mounted.host_name mounted)
    ; Some (Mounted.agent mounted)
    ; Option.bind session ~f:(fun session ->
        Option.map session.prompt_revision ~f:P.Id.Prompt_revision.to_string)
    ]
    |> List.filter_opt
    |> String.concat ~sep:" · "
  in
  let summary =
    style
      [ Min_width (px 0.)
      ; Padding (px 8.)
      ; Radius 6.
      ; Border_width 1.
      ; Border_color Theme.line
      ; Background (Background.solid Theme.canvas)
      ]
  in
  [ View.column
      ~style:(style [ Gap (px 6.) ])
      [ label "Run target"
      ; View.column ~style:summary [ Theme.text ~size:13. ("Existing session · " ^ name) ]
      ; View.column ~style:summary [ Theme.mono ~size:12. ~tone:Secondary source ]
      ]
  ]
;;

let render mounted model access form editor ~compact =
  let dismiss () = Effect.of_thunk (fun () -> Model.dismiss model access form) in
  let field =
    Input.view
      editor
      ~initial_text:(Model.Form.text form)
      ~style:
        (Style.merge [ New_session.input_style ~compact; style [ Min_height (px 92.) ] ])
      ~on_event:(function
        | Text_input.Event.Changed snapshot
          when Option.is_none (Text_input.Snapshot.composition snapshot) ->
          Effect.of_thunk (fun () ->
            Model.edit model access form (Text_input.Snapshot.text snapshot))
        | Changed _ | Submitted _ | Search_changed _ -> Effect.Ignore)
  in
  let subject =
    target mounted access
    @ [ label "Mode"
      ; mode_field model access form ~compact
      ; label "Message for the existing session"
      ; field
      ]
    @ List.filter_opt
        [ Option.map (Model.Form.issue form) ~f:(Theme.text ~size:12. ~tone:Attention) ]
  in
  Confirmation_sheet.create_with_content
    ~key:(key ("managed-run-" ^ Model.Form.Id.to_string (Model.Form.id form)))
    ~title:"Start managed run"
    ~standard:true
    ~subtitle:"Start host-owned work in the selected conversation."
    ~width:510.
    ~body_max_height:(if compact then 352. else 406.)
    ~content:(View.column ~style:(style [ Gap (px 9.); Min_width (px 0.) ]) subject)
    ~cancel:dismiss
    ~confirm_label:(if Model.Form.submitting form then "Starting…" else "Start run")
    ~confirm:(fun () -> Effect.map (Input.submit editor) ~f:ignore)
    ~confirm_enabled:(Model.can_submit model access form)
    ~destructive:false
    ~compact
    ()
;;

let component state ~window ~changes graph =
  let open Cont.Let_syntax in
  let form =
    let%arr _revision = changes in
    Option.bind (Desktop_state.mounted state) ~f:(fun mounted ->
      let model, access = Mounted.runs mounted in
      Option.map (Model.form model access) ~f:(fun form -> mounted, model, access, form))
  in
  let editors =
    let%arr form = form in
    match form with
    | None -> Map.empty (module Model.Form.Id)
    | Some ((_, _, _, form) as item) ->
      Map.singleton (module Model.Form.Id) (Model.Form.id form) item
  in
  let editors =
    Cont.assoc
      (module Model.Form.Id)
      editors
      ~f:(fun _id item graph ->
        let config =
          let%arr _, _, _, form = item
          and _revision = changes in
          config ~read_only:(Model.Form.submitting form)
        in
        let on_submit =
          let%arr _, model, access, form = item in
          fun submission ->
            Effect.of_thunk (fun () ->
              Model.submit model access form (Text_input.Submission.text submission))
        in
        Input.create window ~config ~on_submit graph)
      graph
  in
  let%arr form = form
  and editors = editors in
  fun ~compact ->
    Option.bind form ~f:(fun (mounted, model, access, form) ->
      Option.map
        (Map.find editors (Model.Form.id form))
        ~f:(fun editor -> render mounted model access form editor ~compact))
;;
