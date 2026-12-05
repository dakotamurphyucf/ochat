open! Core
open Ochat_desktop_ui
module State = Desktop_state
module Setup = Desktop_setup
module Input = Gpuio_eio.Text_input
module Text = Gpuio.Text_input
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

let key = Gpuio.Key.of_string_exn

let name_fields state window changes graph =
  let config =
    Text.Config.create
      ~mode:Single_line
      ~label:"Session name"
      ~placeholder:"e.g. Review the editor changes"
      ~auto_focus:true
      ~submit_on_enter:true
      ()
    |> Or_error.ok_exn
  in
  let forms =
    Cont.map changes ~f:(fun _ ->
      Option.value_map
        (State.form state)
        ~default:(Map.empty (module Setup.Id))
        ~f:(fun form -> Map.singleton (module Setup.Id) (Setup.id form) form))
  in
  Cont.assoc
    (module Setup.Id)
    forms
    ~f:(fun _id form graph ->
      let open Cont.Let_syntax in
      let on_submit =
        let%arr form = form
        and _revision = changes in
        let selection = Setup.review form in
        fun submission ->
          State.submit_form state ~window selection (Text.Submission.text submission)
      in
      Input.create window ~config:(Cont.return config) ~on_submit graph)
    graph
;;

let session_setup_sheet t form ~name ~window ~layout ~resources =
  let fields = State.form_fields t form in
  let submission = Setup.submission form in
  let reviewed = Setup.review form in
  let runtime_picker =
    Option.map (Setup.runtimes form) ~f:(fun runtimes ->
      ( Desktop_creation_hosts.config runtimes ~busy:fields.busy
      , State.choose_runtime t form ~window ~submission ))
  in
  let actions =
    { New_session.choose_workspace = (fun () -> State.pick_workspace t form window)
    ; choose_agent = (fun () -> State.pick_definition t form window)
    ; cancel = (fun () -> State.dismiss_form t form)
    ; create =
        (fun () ->
          match fields.intent, fields.checking_creation with
          | New_session.Create, false ->
            Option.value_map name ~default:Effect.Ignore ~f:(fun name ->
              Effect.map (Input.submit name) ~f:ignore)
          | (Connect | Create), _ -> State.submit_form t ~window reviewed "")
    }
  in
  let name =
    match fields.intent with
    | Connect -> None
    | Create ->
      let compact = Workbench.Layout.compact layout in
      Option.map name ~f:(Input.view ~style:(New_session.input_style ~compact))
  in
  New_session.render
    ~layout
    ~resources
    ~fields
    ?catalog:(Option.filter (Setup.catalog form) ~f:Library_chooser.is_current)
    ?runtime_picker
    ~name
    ~actions
    ()
;;

let session_setup_overlay ~setup ~quit =
  let setup =
    Option.map setup ~f:(fun (id, sheet) ->
      (* Quit temporarily hides setup. Keep its native name editor alive. *)
      Gpuio.View.panel
        ~key:(key ("session-setup-" ^ Setup.Id.to_string id))
        ~label:"Session setup"
        ~active:(Option.is_none quit)
        ~hidden:Retain
        [ sheet ])
  in
  Gpuio.View.column ~key:(key "session-setup-and-quit") (List.filter_opt [ setup; quit ])
;;

let component t ~window ~changes graph =
  let names = name_fields t window changes graph in
  let open Cont.Let_syntax in
  let%arr _revision = changes
  and names = names in
  fun ~layout ~resources ~quit ->
    match State.form t, quit with
    | None, None -> None
    | (Some _ as form), quit | (None as form), (Some _ as quit) ->
      let setup =
        Option.map form ~f:(fun form ->
          let id = Setup.id form in
          let name = Map.find names id in
          id, session_setup_sheet t form ~name ~window ~layout ~resources)
      in
      Some (session_setup_overlay ~setup ~quit)
;;
