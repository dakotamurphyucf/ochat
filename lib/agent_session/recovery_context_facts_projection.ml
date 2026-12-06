open! Core
module P = Agent_protocol
module Wire = P.Recovery_context_facts
module Reply = Wire.Reply
module Scope = P.Recovery_window.Scope
module Citation = P.Recovery_window.Citation
module Ledger = Recovery_window_ledger
module Window = Ledger.Window
module Member = Ledger.Member
module Rollover = Recovery_rollover
module Source = Recovery_source_reader
module Work = Recovery_source_work
module Text = Recovery_item_text

let source_result result = Result.map_error result ~f:(fun _ -> Source.Corrupt)

let within_work f =
  try f () with
  | Work.Exhausted -> Error Source.Budget_exhausted
  | Work.Inactive -> Error Source.Denied
;;

let previous_window ledger active =
  match Window.origin active with
  | Successor { previous; operation } ->
    List.find (Ledger.windows ledger) ~f:(fun window ->
      P.Id.Context_window.equal previous (Window.id window))
    |> Option.map ~f:(fun window -> window, operation)
  | Root | New_generation _ -> None
;;

let eligible_members work ledger visibility window =
  Window.fold_members window ~init:([], []) ~f:(fun (live, archived) member ->
    Work.charge_source work 1;
    let citation = Member.citation member in
    if Ledger.is_derived_summary ledger citation
    then Ok (live, archived)
    else (
      match Recovery_visibility.select visibility citation with
      | Eligible selected when Member.equal member selected ->
        (match Member.source member with
         | Live _ -> Ok (member :: live, archived)
         | Archive root -> Ok (live, (root, member) :: archived))
      | Withdrawn | Expired -> Ok (live, archived)
      | Eligible _ | Unavailable -> Error Source.Corrupt))
;;

let count_members work ~max_payload_bytes history members count =
  let open Result.Let_syntax in
  let members =
    List.sort members ~compare:(Comparable.lift Int.compare ~f:Member.source_ordinal)
  in
  let rec count_at count index history members =
    match history, members with
    | _, [] -> Ok count
    | [], _ :: _ -> Error Source.Corrupt
    | row :: rest, member :: tail ->
      let selected = Member.source_ordinal member in
      Work.charge_source work 1;
      if index < selected
      then count_at count (index + 1) rest members
      else if index > selected || not (Member.matches member row)
      then Error Source.Corrupt
      else (
        let%bind kind = Text.ordinary_canonical work ~max_payload_bytes row in
        let count =
          match kind with
          | Ordinary_message -> count + 1
          | Hidden_message | Non_message -> count
        in
        count_at count (index + 1) rest tail)
  in
  count_at count 0 history members
;;

let message_count work state ledger visibility window ~max_payload_bytes ~archive_history =
  let open Result.Let_syntax in
  let count history members count =
    count_members work ~max_payload_bytes history members count
  in
  let%bind live, archived = eligible_members work ledger visibility window in
  let%bind initial = count state.Session_state.conversation.canonical_history live 0 in
  archived
  |> List.sort_and_group ~compare:(fun (first, _) (second, _) ->
    P.Id.Operation.compare first.Ledger.Source.operation second.operation)
  |> List.fold_result ~init:initial ~f:(fun total -> function
    | [] -> Ok total
    | (root, _) :: _ as group ->
      if
        List.for_all group ~f:(fun (candidate, _) ->
          Ledger.Source.equal (Archive root) (Archive candidate))
      then (
        let%bind rows = archive_history root in
        count rows (List.map group ~f:snd) total)
      else Error Source.Corrupt)
;;

let last_included work ledger scope history ~max_payload_bytes =
  let open Result.Let_syntax in
  let rec find = function
    | [] -> Ok None
    | (row : P.History.entry) :: older ->
      Work.charge_source work 1;
      let%bind citation =
        Citation.create
          scope
          ~occurrence:row.id
          ~version:(P.Recovery_item_version.canonical row.content_revision)
        |> source_result
      in
      if Ledger.is_derived_summary ledger citation
      then find older
      else (
        let%bind kind = Text.ordinary_canonical work ~max_payload_bytes row in
        match kind with
        | Non_message -> find older
        | Hidden_message -> Ok None
        | Ordinary_message -> Ok (Some (citation, row)))
  in
  find (List.rev history)
;;

let checkpoint_target
      work
      ledger
      visibility
      previous
      ~max_payload_bytes
      ~archive_history
      (receipt : Rollover.Receipt.t)
      (committed : Rollover.Receipt.committed)
      checkpoint
  =
  let open Result.Let_syntax in
  let scope = Window.scope previous in
  let checkpoint_basis = Rollover.Checkpoint.expected checkpoint in
  let%bind () =
    if Scope.equal scope checkpoint_basis.scope then Ok () else Error Source.Corrupt
  in
  let%bind basis =
    Ledger.Source.basis
      ~owner:(Scope.session scope)
      ~generation:(Scope.generation scope)
      ~revision:committed.cut_revision
    |> source_result
  in
  let archive =
    Ledger.Source.archive
      basis
      ~kind:Rollover
      ~operation:receipt.intent.id
      ~digest:committed.archive
  in
  let%bind history =
    match archive with
    | Live _ -> Error Source.Corrupt
    | Archive root -> archive_history root
  in
  let%bind covered =
    Rollover.Checkpoint.verify_archived_history checkpoint history |> source_result
  in
  let%bind selected = last_included work ledger scope covered ~max_payload_bytes in
  match selected with
  | None -> Ok None
  | Some (citation, row) ->
    (match Recovery_visibility.select visibility citation with
     | Withdrawn | Expired | Unavailable -> Ok None
     | Eligible _ ->
       let%bind ordinal =
         P.Recovery_window.ordinal (Window.manifest previous) citation
         |> Result.of_option ~error:Source.Corrupt
       in
       let%bind excerpt = Text.canonical_excerpt work ~max_payload_bytes citation row in
       Wire.Target.create citation ~ordinal ~excerpt
       |> source_result
       |> Result.map ~f:Option.some)
;;

let committed_receipt state active previous operation =
  let open Option.Let_syntax in
  let%bind retained = state.Session_state.recovery_rollover in
  let%bind exact = Rollover.find retained ~id:operation in
  match exact.status with
  | Terminal (Committed committed)
    when Scope.equal exact.intent.expected.scope (Window.scope previous)
         && Scope.equal committed.successor (Window.scope active) ->
    Some (exact, committed)
  | _ -> None
;;

let project work state ledger visibility ~max_payload_bytes ~archive_history =
  let open Result.Let_syntax in
  let active = Ledger.active ledger in
  let facts window =
    within_work (fun () ->
      message_count
        work
        state
        ledger
        visibility
        window
        ~max_payload_bytes
        ~archive_history)
    |> Result.ok
  in
  let%bind basis =
    P.Recovery_rollover_control.Basis.create
      (Window.scope active)
      ~revision:state.counters.revision
    |> source_result
  in
  let current = Reply.{ basis; message_count = facts active } in
  let%map previous, commit =
    match previous_window ledger active with
    | None -> Ok (None, None)
    | Some (previous, operation) ->
      let expired = Window.equal_state (Window.state previous) Expired in
      let previous_facts =
        Reply.
          { scope = Window.scope previous
          ; expired
          ; message_count = (if expired then None else facts previous)
          }
      in
      (match committed_receipt state active previous operation with
       | None -> Ok (Some previous_facts, None)
       | Some (exact, committed) ->
         let%map receipt = Recovery_rollover_projection.receipt exact |> source_result in
         let target =
           match expired, committed.checkpoint with
           | false, Checkpointed checkpoint ->
             within_work (fun () ->
               checkpoint_target
                 work
                 ledger
                 visibility
                 previous
                 ~max_payload_bytes
                 ~archive_history
                 exact
                 committed
                 checkpoint)
             |> Result.ok
             |> Option.join
           | true, _ | false, Archive_only _ -> None
         in
         Some previous_facts, Some Reply.{ receipt; target })
  in
  Reply.Available { current; previous; commit }
;;

let read
      store
      ~handle
      ~checkpoint
      ~current
      ~max_frame_bytes
      ~max_payload_bytes
      (request : Wire.t)
  =
  let open Result.Let_syntax in
  let%bind (accepted : Session_state.t) =
    current () |> Result.map_error ~f:(fun _ -> Source.Denied)
  in
  let check () =
    let%bind latest = current () |> Result.map_error ~f:(fun _ -> Source.Denied) in
    if phys_equal accepted latest then Ok () else Error Source.Stale
  in
  let%bind view =
    match accepted.recovery_windows with
    | _ when not (Int.equal accepted.identity.generation request.generation) ->
      Error Source.Stale
    | None -> Ok Reply.Unavailable
    | Some ledger ->
      Source.with_allowance store ~handle ~checkpoint ~f:(fun work ->
        Work.borrow work store ~handle ~f:(fun () ->
          within_work (fun () ->
            let%bind visibility =
              Recovery_visibility.create ~work accepted ~owner:request.session
              |> source_result
            in
            (* A committed target and its predecessor count often use the same
               exact rollover archive. Keep one decoded root within this borrow. *)
            let recent = ref None in
            let archive_history root =
              let%bind () = check () in
              match !recent with
              | Some (cached, history)
                when Ledger.Source.equal (Archive cached) (Archive root) -> Ok history
              | _ ->
                recent := None;
                let%map history =
                  Source.read_archive_history work handle accepted root ~max_frame_bytes
                in
                recent := Some (root, history);
                history
            in
            project work accepted ledger visibility ~max_payload_bytes ~archive_history))
        |> Option.value ~default:(Error Source.Denied))
  in
  let%bind () = check () in
  let%map result = Reply.create request view |> source_result in
  result, accepted
;;
