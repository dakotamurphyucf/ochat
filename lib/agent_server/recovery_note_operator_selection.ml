open! Core
module P = Agent_protocol
module A = Agent_session

type t =
  { factory : Session_factory.t
  ; entry : Session_registry.entry
  ; access : A.Recovery_note_access.t
  ; principal : P.Principal.t
  ; current : unit -> bool
  }

let admit
      factory
      ~context
      ~actor
      ~registry
      ~server_id
      ~feature
      ~not_negotiated
      ~unavailable
      ~scopes
      (subject : P.Recovery_note_share_control.Source.t)
  =
  let open Result.Let_syntax in
  let%bind factory, original, negotiation =
    match
      ( factory
      , Connection_context.original_actor context
      , Connection_context.authoring_negotiation context )
    with
    | Some factory, Some original, Some negotiation
      when Connection_context.Authoring_negotiation.selected negotiation feature ->
      Ok (factory, original, negotiation)
    | _ ->
      Error (P.Error.create Method_not_found ~message:not_negotiated ~retryable:false ())
  in
  let actor =
    Operator_authorization.restrict actor ~is_current:(fun () ->
      Operator_authorization.is_current original
      && Connection_context.current_authoring_negotiation context negotiation)
  in
  let { P.Recovery_note_share_control.Source.session; attachment_id; expected_generation }
    =
    subject
  in
  let session_id = P.Session_ref.session_id session in
  let principal = Operator_authorization.principal actor in
  let current () =
    Operator_authorization.is_current actor
    && List.for_all scopes ~f:(P.Principal.has_scope principal)
    && Connection_context.owns_attachment context ~session_id ~attachment_id
  in
  let%map entry =
    if P.Id.Server.equal server_id (P.Session_ref.server_id session) && current ()
    then
      Result.of_option (Session_registry.find registry session_id) ~error:(unavailable ())
    else Error (unavailable ())
  in
  let authorize (state : A.Session_state.t) =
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
    A.Recovery_note_access.operator
      actor
      ~owner:session
      ~generation:expected_generation
      ~attachment_id:(Some attachment_id)
      ~authorize
  in
  { factory; entry; access; principal; current }
;;
