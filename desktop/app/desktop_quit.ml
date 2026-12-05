open! Core
module Store = Desktop_draft_checkpoint
module Effect = Bonsai.Effect
module Scope = Gpuio_eio.Scope

type draft_choice =
  | Keep
  | Discard

module Consequences = struct
  type t =
    { local_work : bool
    ; local_turn : bool
    ; session_request : bool
    ; library_change : bool
    }

  let empty t = not (t.local_work || t.local_turn || t.session_request || t.library_change)

  let covers t ~current =
    ((not current.local_work) || t.local_work)
    && ((not current.local_turn) || t.local_turn)
    && ((not current.session_request) || t.session_request)
    && ((not current.library_change) || t.library_change)
  ;;
end

type drafts_review =
  | No_drafts
  | Drafts of Store.review
  | Unavailable of string

type review =
  { consequences : Consequences.t
  ; drafts : drafts_review
  }

let needs_confirmation t =
  match t.drafts with
  | Drafts _ | Unavailable _ -> true
  | No_drafts -> not (Consequences.empty t.consequences)
;;

let describe t =
  let { Consequences.local_work; local_turn; session_request; library_change } =
    t.consequences
  in
  let drafts =
    match t.drafts with
    | Drafts _ -> true
    | No_drafts | Unavailable _ -> false
  in
  let title =
    match local_work, session_request, drafts with
    | true, _, true -> "Quit with local work and unsent drafts?"
    | true, _, false ->
      if local_turn
      then "Quit while a local turn is running?"
      else "Quit while local work is unresolved?"
    | false, true, true -> "Quit with an unresolved session request and unsent drafts?"
    | false, true, false -> "Quit with an unresolved session request?"
    | false, false, true -> "Quit with unsent drafts?"
    | false, false, false when library_change -> "Quit with an unresolved Library change?"
    | false, false, false -> "Quit OChat?"
  in
  let description =
    List.filter_opt
      [ Option.some_if
          local_work
          "Quitting ends the runtime owned by this Mac app. Local work can be \
           interrupted."
      ; Option.some_if
          session_request
          "Quitting discards this app's request record. Keep OChat open to check it if \
           the original runtime and approval are available."
      ; Option.some_if
          library_change
          "After quitting, this window cannot check the original Library change receipt."
      ; Option.some_if
          drafts
          "Keep stores the unsent drafts on this Mac. To restore them, reopen their \
           original session or working copy with current access. Discard removes the \
           drafts and their saved copies."
      ]
    |> String.concat ~sep:"\n\n"
  in
  title, description
;;

let draft_changed =
  "The work or drafts changed. Review the updated choices before quitting."
;;

let unavailable = "Draft storage is unavailable. OChat is still open."

let inspect_drafts scope f =
  Effect.Expert.of_fun ~f:(fun ~callback ->
    match
      Scope.start scope ~f ~on_result:(fun result ->
        Effect.of_thunk (fun () ->
          callback (Result.ok result |> Option.value ~default:(Error unavailable))))
    with
    | Ok _ -> ()
    | Error _ -> callback (Error unavailable))
;;

let review_drafts store ~scope =
  inspect_drafts scope (fun () ->
    Result.map_error (Store.review store) ~f:(fun _ -> unavailable))
  |> Effect.map ~f:(function
    | Ok review -> Drafts review
    | Error message -> Unavailable message)
;;

let apply_drafts store ~review ~scope changes ~still_current =
  let error = function
    | Store.Unavailable -> unavailable
    | Busy -> "Draft storage is busy. Try again, or keep OChat open."
    | Corrupt ->
      "OChat couldn’t read its saved drafts. Your open drafts are still available."
    | Limit ->
      "The drafts exceed the storage limit. Your open drafts are still available."
    | Changed -> draft_changed
    | Durability_unknown ->
      "OChat couldn’t confirm the change to saved drafts. Your open drafts are still \
       available."
  in
  inspect_drafts scope (fun () ->
    let result = Store.apply store ~review changes ~still_current in
    (match result with
     | Ok () | Error (Unavailable | Busy | Corrupt | Limit | Changed) -> ()
     | Error Durability_unknown ->
       List.iter changes ~f:(fun change ->
         let key =
           match change with
           | Store.Keep { key; _ } | Discard { key; _ } -> key
         in
         ignore (Store.observe store key : (Store.revision option, Store.error) result)));
    Result.map_error result ~f:error)
;;

let prepare_conversation = function
  | None -> Effect.return (Ok ())
  | Some conversation -> Desktop_conversation.prepare_draft_quit conversation
;;

let commit_drafts store ~review ~scope ~drafts ~studio ~mounted choice ~still_current =
  let module Conversation = Desktop_conversation_draft in
  let module Studio = Desktop_studio.Draft_quit_plan in
  let mount = mounted () in
  let keep, studio_choice =
    match choice with
    | Keep -> true, `Keep
    | Discard -> false, `Discard
  in
  let ( let* ) operation f =
    Effect.bind operation ~f:(function
      | Ok value -> f value
      | Error message -> Effect.return (Error message))
  in
  let* () = prepare_conversation mount in
  let* studio = Desktop_studio.draft_quit_plan studio store studio_choice in
  let* conversation =
    inspect_drafts scope (fun () -> Conversation.plan_quit drafts store ~keep)
  in
  let still_current () =
    still_current ()
    && Option.equal phys_equal mount (mounted ())
    && Conversation.still_current conversation
    && Studio.still_current studio
  in
  let recheck () =
    let open Effect.Let_syntax in
    let%bind studio_current = Studio.recheck studio in
    if not (studio_current && still_current ())
    then Effect.return (Error draft_changed)
    else (
      let%map prepared = prepare_conversation mount in
      Result.bind prepared ~f:(fun () ->
        if still_current () then Ok () else Error draft_changed))
  in
  let* () = recheck () in
  let changes = Conversation.changes conversation @ Studio.changes studio in
  let* () = apply_drafts store ~review ~scope changes ~still_current in
  let* () = recheck () in
  Effect.return (Ok still_current)
;;

let flush_route writer ~scope =
  Effect.Expert.of_fun ~f:(fun ~callback ->
    match
      Scope.start
        scope
        ~f:(fun () -> Desktop_route_store.Writer.flush writer)
        ~on_result:(fun _ -> Effect.of_thunk (fun () -> callback ()))
    with
    | Ok _ -> ()
    | Error _ -> callback ())
;;
