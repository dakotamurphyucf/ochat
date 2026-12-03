open! Core
module P = Agent_protocol
module W = P.Recovery_note_shared_read

let unavailable () = Error (W.unavailable ())
let hide_denial result = Result.map_error result ~f:(fun _ -> W.unavailable ())

let dispatch
      factory
      ~context
      ~actor
      ~registry
      ~server_id
      ~on_release
      (request : W.Request.t)
  =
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
           ~message:"this connection has no shared recovery note read feature"
           ~retryable:false
           ())
  in
  let { W.Share.Source.session; attachment_id; expected_generation } =
    request.recipient
  in
  let session_id = P.Session_ref.session_id session in
  let principal = Operator_authorization.principal actor in
  let actor =
    Operator_authorization.restrict actor ~is_current:(fun () ->
      Operator_authorization.is_current original
      && Connection_context.current_authoring_negotiation context negotiation)
  in
  let current () =
    Operator_authorization.is_current actor
    && P.Principal.has_scope principal View_session_transcript
    && Connection_context.owns_attachment context ~session_id ~attachment_id
  in
  let%bind recipient =
    if P.Id.Server.equal server_id (P.Session_ref.server_id session) && current ()
    then
      Result.of_option
        (Session_registry.find registry session_id)
        ~error:(W.unavailable ())
    else unavailable ()
  in
  let authorize (state : Agent_session.Session_state.t) =
    if
      current ()
      && P.Id.Session.equal session_id state.identity.session_id
      && Authorization.session_creator_visible_to
           principal
           ~creator:state.identity.creating_principal
    then Ok ()
    else unavailable ()
  in
  let access =
    Agent_session.Recovery_note_access.operator
      actor
      ~owner:session
      ~generation:expected_generation
      ~attachment_id:(Some attachment_id)
      ~authorize
  in
  let%bind materialize =
    Session_factory.Recovery_note_shares.prepare_selected_read
      factory
      ~recipient
      ~access
      request.reference
    |> hide_denial
  in
  let disclose () = materialize () |> hide_denial in
  let%bind content = disclose () in
  let%map reply =
    W.Reply.create request (Recovery_notes.Catalog.Content.to_string content)
    |> hide_denial
  in
  on_release (fun () -> Result.map (disclose ()) ~f:ignore);
  reply
;;
