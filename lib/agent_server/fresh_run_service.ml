open! Core
module P = Agent_protocol
module A = Agent_session
module F = P.Fresh_run
module D = Agent_store.Delegation_store
module Store = Agent_store.Session_store

type t =
  { factory : Session_factory.t
  ; registry : Session_registry.t
  ; store : Store.t
  }

let create ~factory ~registry ~store = { factory; registry; store }
let error code message = P.Error.create code ~message ~retryable:false ()

let negotiate t ~actor context =
  let principal = Operator_authorization.principal actor in
  match Connection_context.authoring_negotiation context with
  | Some lease
    when Session_factory.supports_fresh_authored_runs t.factory
         && Connection_context.Authoring_negotiation.selected lease F.feature ->
    Ok
      (fun () ->
        Operator_authorization.is_current actor
        && P.Principal.has_scope principal View_session_transcript
        && Connection_context.current_authoring_negotiation context lease)
  | _ ->
    Error (error Incompatible_protocol "fresh authored Run support was not negotiated")
;;

let check_release current () =
  if current ()
  then Ok ()
  else Error (error Permission_denied "fresh Run response authority expired")
;;

let authorize_session ~current ~principal summary =
  if
    current ()
    && Option.exists summary.P.Session.creator ~f:(P.Id.Principal.equal principal)
  then Ok ()
  else
    Error (error Permission_denied "fresh Run requires current original session access")
;;

let check_parent t (parent : F.Parent.t) =
  if P.Id.Server.equal (Store.server_id t.store) (P.Session_ref.server_id parent.session)
  then Ok (P.Session_ref.session_id parent.session)
  else Error (error Permission_denied "fresh Run parent belongs to another host")
;;

let original_run_phase ~principal ~original ~child state =
  let open Result.Let_syntax in
  match state.A.Session_state.run_state with
  | None -> Ok F.Receipt.Child_created
  | Some runs ->
    let%bind key = F.Receipt_query.child_run_key original in
    let%bind admission =
      A.Run_state.receipt
        runs
        ~principal_id:principal
        ~key
        ~request_sha256:(F.Receipt_query.child_run_digest original ~child)
    in
    (match admission with
     | None -> Ok F.Receipt.Child_created
     | Some admission ->
       let%bind () =
         match A.Run_state.find runs admission.run_id with
         | Some run
           when P.Session_ref.equal run.session child
                && P.Run_source.equal admission.source run.source -> Ok ()
         | None | Some _ ->
           Error (error Conflict "original Run has a different retained child source")
       in
       let terminal =
         List.find (A.Run_state.receipts runs) ~f:(fun terminal ->
           P.Run_receipt.Kind.equal terminal.kind Terminal
           && P.Id.Run.equal terminal.run_id admission.run_id)
       in
       Ok (F.Receipt.Run_admitted { admission; terminal }))
;;

let read_original t ~current ~principal (original : F.Receipt_query.t) =
  let open Result.Let_syntax in
  let authorize = authorize_session ~current ~principal in
  let%bind parent_id = check_parent t original.parent in
  let%bind parent, check_parent =
    Session_registry.read_state_with_release t.registry ~authorize parent_id
  in
  let%bind () =
    if Int.equal parent.identity.generation original.parent.generation
    then Ok ()
    else Error (error Conflict "fresh Run parent generation changed")
  in
  let%bind key = Fresh_run_source.delegation_key original ~principal in
  let ledger = Store.delegations t.store in
  let%bind found =
    D.find ledger key |> Result.map_error ~f:Agent_store.Store_error.to_protocol_error
  in
  let check_current () =
    let%bind () = check_parent () in
    check_release current ()
  in
  match found with
  | None ->
    let%map () = check_current () in
    None, check_current
  | Some record ->
    let%bind () = check_current () in
    let%bind () =
      if not (String.equal record.request_sha256 original.request_sha256)
      then
        Error (error Idempotency_conflict "fresh Run key has different original inputs")
      else if
        Option.is_some record.revocation || Option.is_none record.admission.authored_tool
      then
        Error
          (error Permission_denied "original fresh Run no longer permits receipt access")
      else if
        not
          (P.Id.Prompt_revision.equal
             parent.spec.prompt_revision_id
             record.admission.parent_revision_id)
      then Error (error Conflict "fresh Run parent source revision changed")
      else Ok ()
    in
    let reference = D.reference record in
    let child_id = record.admission.child_session_id in
    let child =
      P.Session_ref.create ~server_id:(Store.server_id t.store) ~session_id:child_id
    in
    let%bind phase, check_child =
      match record.stage with
      | Reserved | Artifact_installed | Child_installed ->
        Ok (F.Receipt.Reserved, fun () -> Ok ())
      | Linked ->
        let%bind state, check_child =
          Session_registry.read_state_with_release t.registry ~authorize child_id
        in
        let%bind () =
          if Option.exists state.spec.delegation ~f:(D.Reference.equal reference)
          then Ok ()
          else
            Error (error Conflict "original child has a different retained association")
        in
        let%map phase = original_run_phase ~principal ~original ~child state in
        phase, check_child
    in
    let%bind current_record =
      D.resolve ledger reference
      |> Result.map_error ~f:Agent_store.Store_error.to_protocol_error
    in
    let%bind () =
      if Option.is_none current_record.revocation
      then Ok ()
      else
        Error
          (error Permission_denied "original fresh Run no longer permits receipt access")
    in
    let release () =
      let%bind () = check_child () in
      check_current ()
    in
    let%bind () = release () in
    let%map receipt = F.Receipt.create ~original ~child ~phase in
    Some receipt, release
;;

let connection_writer context ~current ~session_id ~attachment_id () =
  current ()
  && Connection_context.owns_attachment context ~session_id ~attachment_id
  && List.exists (Connection_context.attachments context) ~f:(fun attachment ->
    P.Id.Attachment.equal attachment.id attachment_id
    &&
    match attachment.mode with
    | Read_only -> false
    | Read_write | Owner_read_write -> true)
;;

let with_writer t context ~current ~session_id ~attachment_id f =
  let open Result.Let_syntax in
  let owns_writer = connection_writer context ~current ~session_id ~attachment_id in
  if not (owns_writer ())
  then
    Error (error Permission_denied "fresh Run requires this connection's parent writer")
  else (
    let%bind entry =
      Session_registry.find t.registry session_id
      |> Result.of_option
           ~error:(error Lease_stale "fresh Run parent writer is no longer installed")
    in
    f entry ~owns_writer)
;;

let query t ~actor ~on_release context request =
  let open Result.Let_syntax in
  let%bind current = negotiate t ~actor context in
  let principal = (Operator_authorization.principal actor).id in
  match request with
  | F.Query.Receipt original ->
    let%map receipt, release = read_original t ~current ~principal original in
    on_release release;
    F.Observation.Receipt receipt
  | Offers parent ->
    let%bind session_id = check_parent t parent in
    let%bind attachment =
      List.find (Connection_context.attachments context) ~f:(fun attachment ->
        P.Id.Session.equal attachment.session_id session_id
        &&
        match attachment.mode with
        | Read_only -> false
        | Read_write | Owner_read_write -> true)
      |> Result.of_option
           ~error:(error Permission_denied "fresh Run requires a parent writer")
    in
    with_writer
      t
      context
      ~current
      ~session_id
      ~attachment_id:attachment.id
      (fun entry ~owns_writer ->
         let%bind _, check_parent =
           Session_registry.read_state_with_release
             t.registry
             ~authorize:(authorize_session ~current ~principal)
             session_id
         in
         let%bind offers =
           Session_factory.fresh_run_offers
             t.factory
             entry
             ~actor
             ~parent
             ~attachment_id:attachment.id
             ~owns_writer
         in
         let release () =
           let%bind () = check_parent () in
           check_release owns_writer ()
         in
         let%map () = release () in
         on_release release;
         F.Observation.Offers offers)
;;

let finish_child t ~actor ~check_parent ~original child =
  let open Result.Let_syntax in
  let%bind state = A.Session_actor.state child.Session_registry.actor in
  let%bind () = check_parent () in
  let%bind association =
    state.spec.delegation
    |> Result.of_option
         ~error:(error Conflict "fresh Run child lost its original association")
  in
  let summary = A.Session_state.summary state in
  let child_session =
    P.Session_ref.create ~server_id:(Store.server_id t.store) ~session_id:summary.id
  in
  let%bind request =
    A.Run_admission_request.Headless.create_fresh_child
      ~intent:original
      ~child:child_session
      ~expected_revision:summary.revision
  in
  let original = F.Receipt_query.of_intent original in
  let%bind key = F.Receipt_query.child_run_key original in
  let request_sha256 = F.Receipt_query.child_run_digest original ~child:child_session in
  let service =
    Run_start_service.create
      ~server_id:(Store.server_id t.store)
      ~authorize:(fun actor state ->
        let principal = (Operator_authorization.principal actor).id in
        let%bind () =
          authorize_session
            ~current:(fun () -> Operator_authorization.is_current actor)
            ~principal
            (A.Session_state.summary state)
        in
        let%bind () =
          if Option.exists state.spec.delegation ~f:(D.Reference.equal association)
          then Ok ()
          else Error (error Conflict "fresh Run child source association changed")
        in
        (* Before the child's ACK, the original physical parent writer admits
           the effect. After it, the child owns exactly that Run; dropping the
           request connection must not withdraw its original earned authority. *)
        let%bind admitted =
          Option.value_map state.run_state ~default:(Ok None) ~f:(fun runs ->
            A.Run_state.receipt runs ~principal_id:principal ~key ~request_sha256)
        in
        match admitted with
        | Some { P.Run_receipt.kind = Admission; _ } -> Ok ()
        | Some _ ->
          Error (error Conflict "fresh Run receipt is not its original admission")
        | None -> check_parent ())
  in
  match
    Run_start_service.start_headless_command
      service
      ~actor
      ~entry:child
      ~request
      ~command_audit:None
  with
  | Admitted _ -> Ok ()
  | Rejected failure | Uncertain failure -> Error failure
;;

let start t ~actor ~on_release context (request : F.Start_request.t) =
  let open Result.Let_syntax in
  let%bind current = negotiate t ~actor context in
  on_release (check_release current);
  let original = F.Receipt_query.of_intent request.intent in
  let principal = Operator_authorization.principal actor in
  let%bind () =
    if
      current ()
      && P.Principal.has_scope principal Create_sessions
      && P.Principal.has_scope principal Send_messages
    then Ok ()
    else
      Error
        (error
           Permission_denied
           "fresh Run start requires current create and send authority")
  in
  let principal = principal.id in
  let%bind session_id = check_parent t original.parent in
  with_writer
    t
    context
    ~current
    ~session_id
    ~attachment_id:request.attachment_id
    (fun parent ~owns_writer ->
       let read () = read_original t ~current ~principal original in
       let replay receipt =
         match receipt.F.Receipt.phase with
         | Run_admitted _ -> F.Outcome.Admitted receipt
         | Reserved | Child_created ->
           Partial (receipt, error Conflict "fresh Run original has unconfirmed startup")
       in
       let deliver release (outcome : F.Outcome.t) =
         on_release release;
         Ok outcome
       in
       let%bind previous, release = read () in
       match previous with
       | Some receipt -> deliver release (replay receipt)
       | None ->
         let attempted = ref false in
         let attempt =
           let%bind child, check_parent =
             Session_factory.create_fresh_run_child
               t.factory
               parent
               ~actor
               ~intent:request.intent
               ~attachment_id:request.attachment_id
               ~owns_writer
               ~reserving:(fun () -> attempted := true)
           in
           finish_child t ~actor ~check_parent ~original:request.intent child
         in
         let failure =
           match attempt with
           | Error failure -> failure
           | Ok () -> error Conflict "fresh Run admission could not be confirmed"
         in
         (match read () with
          | Ok (Some ({ phase = Run_admitted _; _ } as receipt), release) ->
            deliver release (Admitted receipt)
          | Ok (Some receipt, release) -> deliver release (Partial (receipt, failure))
          | Ok (None, release) when not !attempted -> deliver release (Rejected failure)
          | Ok (None, release) -> deliver release (Uncertain failure)
          | Error { code = Permission_denied | Idempotency_conflict | Conflict; _ } as
            denied -> denied
          | Error _ -> Ok (Uncertain failure)))
;;
