open! Core
module Mounted = Desktop_conversation
module Workbench = Ochat_desktop_ui.Workbench
module Find = Desktop_conversation_find
module View = Ochat_desktop_conversation.Conversation_find_view
module Input = Gpuio_eio.Text_input
module Text = Gpuio.Text_input
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

let editor window graph =
  let config =
    Text.Config.create
      ~mode:Single_line
      ~label:"Find in conversation"
      ~placeholder:"Find in conversation"
      ~submit_on_enter:true
      ~auto_focus:true
      ()
    |> Or_error.ok_exn
  in
  Input.create window ~config:(Cont.return config) graph
;;

let open_command mounted ~editor ~close_inspector ~from_draft query =
  let find, access = Mounted.find mounted in
  let open Effect.Let_syntax in
  let%bind already_open = Effect.of_thunk (fun () -> Find.is_open find) in
  let%bind () =
    Mounted.open_find mounted ~close_inspector ~return_to_composer:from_draft
  in
  match already_open, query, editor with
  | false, Some query, _ -> Find.change find access query
  | false, None, _ | true, _, None -> Effect.Ignore
  | true, None, Some input -> Effect.map (Input.focus input) ~f:ignore
  | true, Some query, Some input ->
    let%bind current = Input.read_snapshot input in
    (match current with
     | Error _ -> Effect.Ignore
     | Ok snapshot when Option.is_some (Text.Snapshot.composition snapshot) ->
       Effect.Ignore
     | Ok snapshot ->
       let%bind replaced =
         Input.replace_if_unchanged input snapshot ~selection:End ~undo:Record query
       in
       (match replaced with
        | Error _ -> Effect.Ignore
        | Ok snapshot ->
          let%bind () = Find.change find access (Text.Snapshot.text snapshot) in
          Effect.map (Input.focus input) ~f:ignore))
;;

let open_ mounted ~editor ~close_inspector =
  let find, _ = Mounted.find mounted in
  let open Effect.Let_syntax in
  let%bind already_open = Effect.of_thunk (fun () -> Find.is_open find) in
  let%bind () = Mounted.open_find mounted ~close_inspector in
  if already_open
  then
    Option.value_map editor ~default:Effect.Ignore ~f:(fun input ->
      Effect.map (Input.focus input) ~f:ignore)
  else Effect.Ignore
;;

let status_controls find access =
  let next () = Find.next find access in
  match Find.status find with
  | Empty -> "", None
  | Invalid message -> message, None
  | Finding -> "Finding…", None
  | Stale -> "History changed", Some ("Refresh", next)
  | Unavailable -> "Search unavailable", Some ("Refresh", next)
  | Results { count; partial; omitted; can_advance } ->
    let status =
      if partial
      then sprintf "%d found · Earlier pages" count
      else if omitted
      then sprintf "%d found · Some text unavailable" count
      else
        sprintf
          "%d matching %s"
          count
          (if Int.equal count 1 then "message" else "messages")
    in
    status, Option.some_if can_advance ("Next match", next)
;;

let render mounted ~editor ~close_inspector =
  let find, access = Mounted.find mounted in
  if not (Find.available access)
  then None
  else (
    let open_ () = open_ mounted ~editor ~close_inspector in
    let bar =
      let open Option.Let_syntax in
      let%bind editor = editor in
      let%map opening = Find.opening find in
      let if_current action =
        let open Effect.Let_syntax in
        let%bind current =
          Effect.of_thunk (fun () ->
            Option.exists (Find.opening find) ~f:(Int.equal opening))
        in
        if current then action () else Effect.Ignore
      in
      let input ~style =
        Input.view editor ~style ~initial_text:(Find.input find) ~on_event:(function
          | Changed snapshot when Option.is_none (Text.Snapshot.composition snapshot) ->
            if_current (fun () -> Find.change find access (Text.Snapshot.text snapshot))
          | Submitted submission ->
            if_current (fun () ->
              Find.submit find access (Text.Submission.text submission))
          | Changed _ | Search_changed _ -> Effect.Ignore)
      in
      let status, advance = status_controls find access in
      let result =
        Option.map (Find.location find access) ~f:(fun location ->
          { View.page = location.page; hit = location.hit; fragment = location.fragment })
      in
      { View.input; status; advance; close = (fun () -> Find.close find access); result }
    in
    Some { View.open_; focus_return = Find.focus_return find; bar })
;;
