open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module Offer = Ochat_desktop_conversation.History_edit_offer
module Access = Desktop_conversation_input
module D = Desktop_drafts.Entry
module Form = Desktop_history_review
module Effect = Bonsai.Effect

let fields (access : Access.access) =
  Option.map (access.projection ()) ~f:(fun projection ->
    P.Public.Snapshot.fields (C.Projection.snapshot projection))
;;

let idle (s : P.Session.t) =
  Option.is_none s.active_operation
  &&
  match s.observed_state with
  | Idle | Stopped -> true
  | _ -> false
;;

let original_session (s : P.Session.t) offer =
  P.Id.Session.equal s.id (Offer.session_id offer)
  && Int.equal s.generation (Offer.generation offer)
;;

let command offer edit =
  C.Reconnect.Selected.Edit_history
    { generation = Offer.generation offer; revision = Offer.revision offer; edit }
;;

let authorized (access : Access.access) offer =
  access.can_show_draft ()
  && access.can_inspect_full_history ()
  && Option.exists (fields access) ~f:(fun fields ->
    original_session fields.session offer)
  && access.can_write (command offer (Offer.intent offer))
;;

let fresh (access : Access.access) offer =
  Option.exists (fields access) ~f:(fun fields ->
    original_session fields.session offer
    && idle fields.session
    && Int64.equal fields.revision (Offer.revision offer))
;;

let form (access : Access.access) =
  Option.filter (D.history_edit access.draft) ~f:(fun form ->
    authorized access form.Form.offer)
;;

let current access review = Option.exists (form access) ~f:(phys_equal review)

let can_open (access : Access.access) offer =
  Option.for_all (D.history_edit access.draft) ~f:(fun existing ->
    not (Int.equal (Offer.generation existing.offer) (Offer.generation offer)))
;;

let show (access : Access.access) offer =
  if authorized access offer && fresh access offer && can_open access offer
  then
    Some
      (fun () ->
        Effect.of_thunk (fun () ->
          if authorized access offer && fresh access offer && can_open access offer
          then (
            D.set_history_edit access.draft (Some (Form.create offer));
            access.changed ())))
  else None
;;

let edit access form text =
  Effect.of_thunk (fun () ->
    if current access form && Form.editable form
    then (
      form.text <- text;
      access.changed ()))
;;

let dismiss access form =
  Effect.of_thunk (fun () ->
    if current access form
    then (
      match form.status with
      | Saving -> ()
      | Review | Conflict _ | Rejected _ | Uncertain _ ->
        D.set_history_edit access.draft None;
        access.changed ()))
;;

let stale =
  "The saved history changed. Your proposed text is still here. Reopen the message to \
   review its current version."
;;

let matches_save offer ~session_id ~history_id ~content_revision ~continuation =
  P.Id.Session.equal session_id (Offer.session_id offer)
  && P.History.Id.equal history_id (Offer.id offer)
  && Option.exists
       (P.History.Content_revision.succ (Offer.content_revision offer) |> Result.ok)
       ~f:(P.History.Content_revision.equal content_revision)
  && P.History_edit.Continuation.equal continuation Not_requested
;;

let accepted offer (saved : P.Method_result.History_edit.t) =
  Int.equal saved.session.generation (Offer.generation offer)
  && matches_save
       offer
       ~session_id:saved.session.id
       ~history_id:saved.history_id
       ~content_revision:saved.content_revision
       ~continuation:saved.continuation
;;

let save (access : Access.access) (review : Form.t) ~text =
  Effect.of_thunk (fun () ->
    if current access review && Form.editable review
    then (
      review.text <- text;
      if not (fresh access review.offer)
      then (
        review.status <- Conflict stale;
        access.changed ())
      else if Form.can_save review
      then (
        match Offer.edit review.offer ~text with
        | Error error ->
          review.status <- Rejected error.message;
          access.changed ()
        | Ok edit ->
          let command = command review.offer edit in
          review.status <- Saving;
          access.changed ();
          let record result =
            if Option.exists (D.history_edit access.draft) ~f:(phys_equal review)
            then (
              (match result with
               | Ok (Controller.Outcome.Accepted (saved : P.Method_result.History_edit.t))
                 ->
                 if accepted review.offer saved
                 then D.set_history_edit access.draft None
                 else
                   review.status
                   <- Conflict
                        "The host returned a different edit. Review the saved history."
               | Ok (Uncertain token) -> review.status <- Uncertain token
               | Error error -> review.status <- Conflict error.P.Error.message
               | Ok (Rejected error) ->
                 review.status
                 <- (match error.P.Error.code with
                     | Conflict -> Conflict stale
                     | _ -> Rejected error.message));
              access.changed ())
          in
          access.write
            command
            ~on_accept:(fun saved ->
              if accepted review.offer saved then access.note_mutation saved.mutation)
            ~record
            ~apply:(function
              | Ok (Accepted saved) when accepted review.offer saved ->
                access.notice
                  ~title:"History edit saved"
                  Success
                  "Continue saved history starts a separate turn."
              | _ -> ()))))
;;

let check (access : Access.access) (review : Form.t) =
  Effect.of_thunk (fun () ->
    match review.status with
    | Uncertain token when current access review ->
      review.status <- Saving;
      access.changed ();
      let record result =
        if Option.exists (D.history_edit access.draft) ~f:(phys_equal review)
        then (
          (match result with
           | Ok (P.Command_receipt.Committed (Edited_history saved))
             when matches_save
                    review.offer
                    ~session_id:saved.session_id
                    ~history_id:saved.history_id
                    ~content_revision:saved.content_revision
                    ~continuation:saved.continuation ->
             D.set_history_edit access.draft None;
             access.note_mutation saved.mutation
           | Ok (Failed error) -> review.status <- Conflict error.message
           | _ -> review.status <- Uncertain token);
          access.changed ())
      in
      access.reconcile token ~record ~apply:ignore
    | _ -> ())
;;

let continuation (access : Access.access) =
  let open Option.Let_syntax in
  let%bind basis = fields access in
  let session = basis.session in
  let%bind tail = List.last basis.canonical_history.entries in
  let%bind () =
    Option.some_if
      (basis.canonical_history.reached_end
       && (not
             (P.History.Content_revision.equal
                tail.content_revision
                P.History.Content_revision.zero))
       && idle session
       && P.Session.equal_desired_state session.desired_state Running)
      ()
  in
  let%bind payload = P.Public.History.full_payload tail in
  let%bind _ = P.History_edit.plain_user_parts payload ~provenance:tail.provenance in
  let command =
    C.Reconnect.Selected.Continue_history
      { generation = session.generation; revision = basis.revision }
  in
  let valid () =
    access.can_write command
    && Option.exists (fields access) ~f:(fun f ->
      P.Id.Session.equal f.session.id session.id
      && Int.equal f.session.generation session.generation
      && Int64.equal f.revision basis.revision
      && idle f.session)
  in
  Option.some_if (valid ()) (fun () ->
    Effect.of_thunk (fun () ->
      if valid ()
      then
        access.write
          command
          ~on_accept:(fun result -> access.note_mutation result.mutation)
          ~record:ignore
          ~apply:(function
            | Ok (Controller.Outcome.Accepted result) ->
              (match result.continuation with
               | Started _ ->
                 access.notice
                   ~title:"Continuing saved history"
                   Success
                   "The host started a turn from the saved conversation."
               | Not_started Stopped ->
                 access.notice
                   ~title:"Continuation unavailable"
                   Attention
                   "Start this session to continue."
               | Not_started Runtime_unavailable | Not_requested ->
                 access.notice
                   ~title:"Continuation unavailable"
                   Attention
                   "The host did not start a turn.")
            | Ok (Uncertain _) ->
              access.notice
                ~title:"Continuation outcome unknown"
                Attention
                "Check the original receipt before continuing."
            | Error error | Ok (Rejected error) ->
              access.notice ~title:"Could not continue" Attention error.message)))
;;
