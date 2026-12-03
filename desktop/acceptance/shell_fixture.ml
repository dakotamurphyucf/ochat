open! Core
open Gpuio
open Ochat_desktop_ui
module App = Gpuio_eio.App
module Cont = Bonsai.Cont
open Cont.Let_syntax

module Confirmation = struct
  type t =
    | Save
    | Delete

  let title = function
    | Save -> "Save test draft?"
    | Delete -> "Delete test draft?"
  ;;

  let action = function
    | Save -> "Save draft"
    | Delete -> "Delete draft"
  ;;
end

let shell_fixture ~app ~resources ~window ~width ~height graph =
  let selected, select = Cont.state (None : Confirmation.t option) graph in
  let result, set_result = Cont.state "Draft unchanged" graph in
  let open Agent_protocol in
  let generator byte = Id.Generator.create ~bytes:(fun size -> String.make size byte) in
  let session_id = Id.Session.create_with (generator 's') in
  let host byte =
    Session_ref.create ~server_id:(Id.Server.create_with (generator byte)) ~session_id
  in
  let host_a = host 'a' in
  let host_b = host 'b' in
  let selection reference : Workbench.Route.selection =
    { reference; generation = 1; approval = Some (Workbench.Route.Approval_id.create ()) }
  in
  let selection_a = selection host_a in
  let selection_b = selection host_b in
  let other_profile = selection host_a in
  let other_incarnation = { selection_a with generation = selection_a.generation + 1 } in
  let label session = if Session_ref.equal session host_a then "Host A" else "Host B" in
  let slots =
    let%arr selected = selected
    and select = select
    and result = result
    and set_result = set_result in
    let content title body =
      { Workbench.title; body; inspector = None; developer_dock = None }
    in
    let button label on_press = Desktop_theme.button ~label ~on_press () in
    let library (context : Workbench.context) =
      let open_session label selection =
        button label (fun () -> context.navigate (Selected_conversation selection))
      in
      let controls =
        [ open_session "Open Host A session" selection_a
        ; open_session "Open Host B session" selection_b
        ; button "Show save confirmation" (fun () -> select (Some Save))
        ; button "Show delete confirmation" (fun () -> select (Some Delete))
        ; open_session "Open other profile" other_profile
        ; open_session "Open other incarnation" other_incarnation
        ; View.text result
        ]
      in
      let alert =
        Option.map selected ~f:(fun selection ->
          let dismiss outcome () =
            Bonsai.Effect.Many [ set_result outcome; select None ]
          in
          Confirmation_sheet.create
            ~key:(Key.of_string_exn "fixture-confirmation")
            ~title:(Confirmation.title selection)
            ~description:"Change the local fixture draft."
            ~cancel:(dismiss "Draft unchanged")
            ~confirm_label:(Confirmation.action selection)
            ~confirm:(dismiss (Confirmation.action selection ^ " accepted"))
            ~confirm_enabled:true
            ~destructive:
              (match selection with
               | Delete -> true
               | Save -> false)
            ~compact:(Workbench.Layout.compact context.layout))
      in
      content "Sessions" (View.column (controls @ Option.to_list alert))
    in
    let conversation session (context : Workbench.context) =
      match context.route with
      | Selected_conversation selected ->
        let name =
          if Workbench.Route.equal_selection selected other_profile
          then "Other profile"
          else if Workbench.Route.equal_selection selected other_incarnation
          then "Other incarnation"
          else label session
        in
        content
          (name ^ " conversation")
          (View.column
             [ button ("Open Agent Studio from " ^ name) (fun () ->
                 context.navigate (Studio { origin = Some selected }))
             ; button "Reopen Host A workspace" (fun () ->
                 context.navigate (Studio { origin = Some selection_a }))
             ])
      | _ -> content "Unqualified conversation" (View.text "No observed selection")
    in
    let studio ~origin (context : Workbench.context) =
      let title =
        Option.value_map
          origin
          ~default:"Agent Studio"
          ~f:(fun (selected : Workbench.Route.selection) ->
            "Agent Studio from " ^ label selected.reference)
      in
      let back =
        Option.map context.return_to_origin ~f:(button "Return to session")
      in
      content title (View.column (View.text title :: Option.to_list back))
    in
    fun ~layout:_ ~resources:_ ->
      { Workbench.library
      ; conversation = Some conversation
      ; studio = Some studio
      ; runtime_hosts = None
      ; sidebar = None
      ; status = "Shell fixture"
      }
  in
  Workbench.component
    ~app
    ~resources
    ~window
    ~initial_width:width
    ~initial_height:height
    ~slots
    graph
;;

let () =
  let directory = Stdlib.Sys.argv.(1) in
  let width = Float.of_string Stdlib.Sys.argv.(2) in
  let height = Float.of_string Stdlib.Sys.argv.(3) in
  let (_ : Desktop_theme.mono_face) =
    Desktop_theme.configure_mono ~resource_directory:directory
  in
  App.run ~motion:System (fun env app ->
    let resources = Resources.load Eio.Path.(Eio.Stdenv.fs env / directory) in
    App.open_window
      app
      ~chrome:Custom
      ~title:"OChat shell qualification"
      ~width
      ~height
      (fun window -> shell_fixture ~app ~resources ~window ~width ~height)
    |> Or_error.ok_exn
    |> (ignore : App.Window.t -> unit))
;;
