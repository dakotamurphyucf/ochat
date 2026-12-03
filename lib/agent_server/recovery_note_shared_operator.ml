open! Core
module P = Agent_protocol
module W = P.Recovery_note_shared_read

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
  let%bind { Recovery_note_operator_selection.factory; entry = recipient; access; _ } =
    Recovery_note_operator_selection.admit
      factory
      ~context
      ~actor
      ~registry
      ~server_id
      ~feature:W.feature
      ~not_negotiated:"this connection has no shared recovery note read feature"
      ~unavailable:W.unavailable
      ~scopes:[ View_session_transcript ]
      request.recipient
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
