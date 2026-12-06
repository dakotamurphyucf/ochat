open! Core
module P = Agent_protocol
module W = P.Recovery_note_delivery_control
module S = Agent_session.Recovery_note_share
module C = Recovery_notes.Catalog
module Delivery = Session_factory.Recovery_note_delivery

let unavailable = S.unavailable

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
  let management =
    match request with
    | List_received _ -> false
    | Observe_recipient _ | Share_and_deliver _ | List_issued _ -> true
  in
  let scopes =
    if management
    then [ P.Scope.View_session_transcript; Manage_grants ]
    else [ View_session_transcript ]
  in
  let%bind { Recovery_note_operator_selection.factory; entry; access; principal; current }
    =
    Recovery_note_operator_selection.admit
      factory
      ~context
      ~actor
      ~registry
      ~server_id
      ~feature:W.feature
      ~not_negotiated:"recovery note delivery was not negotiated"
      ~unavailable
      ~scopes
      (W.Request.selected request)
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
