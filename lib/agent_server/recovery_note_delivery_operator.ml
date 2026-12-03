open! Core
module P = Agent_protocol
module W = P.Recovery_note_delivery_control
module S = Agent_session.Recovery_note_share
module C = Recovery_notes.Catalog
module Delivery = Session_factory.Recovery_note_delivery

let unavailable = S.unavailable

let dispatch factory ~context ~actor ~registry ~server_id ~on_release request =
  let open Result.Let_syntax in
  let%bind factory, original, negotiation =
    match
      ( factory
      , Connection_context.original_actor context
      , Connection_context.authoring_negotiation context )
    with
    | Some factory, Some original, Some negotiation
      when Connection_context.Authoring_negotiation.selected negotiation W.feature ->
      Ok (factory, original, negotiation)
    | _ ->
      Error
        (P.Error.create
           Method_not_found
           ~message:"recovery note delivery was not negotiated"
           ~retryable:false
           ())
  in
  let actor =
    Operator_authorization.restrict actor ~is_current:(fun () ->
      Operator_authorization.is_current original
      && Connection_context.current_authoring_negotiation context negotiation)
  in
  let { W.Share.Source.session; attachment_id; expected_generation } =
    W.Request.selected request
  in
  let principal = Operator_authorization.principal actor in
  let session_id = P.Session_ref.session_id session in
  let management =
    match request with
    | List_received _ -> false
    | Observe_recipient _ | Share_and_deliver _ | List_issued _ -> true
  in
  let current () =
    Operator_authorization.is_current actor
    && P.Principal.has_scope principal View_session_transcript
    && ((not management) || P.Principal.has_scope principal Manage_grants)
    && Connection_context.owns_attachment context ~session_id ~attachment_id
  in
  let%bind entry =
    if P.Id.Server.equal (P.Session_ref.server_id session) server_id && current ()
    then
      Result.of_option (Session_registry.find registry session_id) ~error:(unavailable ())
    else Error (unavailable ())
  in
  let authorize (state : Agent_session.Session_state.t) =
    if
      current ()
      && P.Id.Session.equal session_id state.identity.session_id
      && Authorization.session_creator_visible_to
           principal
           ~creator:state.identity.creating_principal
      && List.exists state.attachments ~f:(fun attachment ->
        P.Id.Attachment.equal attachment.id attachment_id)
    then Ok ()
    else Error (unavailable ())
  in
  let access =
    Agent_session.Recovery_note_access.operator
      actor
      ~owner:session
      ~generation:expected_generation
      ~attachment_id:(Some attachment_id)
      ~authorize
  in
  let%bind response, operation_current =
    match request with
    | Observe_recipient { recipient; _ } ->
      let%map target, check =
        Delivery.observe factory ~source:entry ~access ~principal ~current recipient
      in
      W.Response.Observed_recipient target, check
    | Share_and_deliver { recipient; expected; selection; expires_at; key; _ } ->
      let%bind expected_revision = S.Revision.of_int64 expected.share_revision in
      let%bind expected_catalog_revision =
        C.Catalog_revision.of_int64 expected.catalog_revision
      in
      let%bind id = C.Note_id.of_int64 selection.id in
      let%bind revision = C.Note_revision.of_int64 selection.revision in
      let%bind receipt, check =
        Delivery.deliver
          factory
          ~source:entry
          ~access
          ~principal
          ~current
          ~recipient
          ~key
          { expected_revision
          ; expected_catalog_revision
          ; selection = { id; revision }
          ; expires_at
          }
      in
      let%map receipt =
        W.Share.Receipt.create
          (S.Receipt.reference receipt)
          ~share_revision:(S.Revision.to_int64 (S.Receipt.revision receipt))
      in
      W.Response.Delivered receipt, check
    | List_issued _ ->
      let%map rows, check = Delivery.issued factory ~source:entry ~access in
      W.Response.Issued rows, check
    | List_received _ ->
      let%map rows, check = Delivery.received factory ~recipient:entry ~access in
      W.Response.Received rows, check
  in
  let check () =
    let%bind () =
      if management
      then
        Session_factory.Recovery_note_shares.check_management_now
          factory
          ~source:entry
          ~access
      else if current ()
      then Ok ()
      else Error (unavailable ())
    in
    operation_current ()
  in
  let%bind () = W.Response.validate response ~request in
  let%map () = check () in
  on_release check;
  response
;;
