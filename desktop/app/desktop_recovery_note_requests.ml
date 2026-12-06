open! Core
module P = Agent_protocol
module Share = P.Recovery_note_share_control
module Delivery = P.Recovery_note_delivery_control
module Client = Agent_client.Recovery_windows.Selected

type management =
  { basis : Share.Basis.t
  ; issued : Delivery.Issued.t list
  }

let changed () =
  P.Error.invalid_request "The recovery notes changed. Review the latest state."
;;

let same_basis (left : Share.Basis.t) (right : Share.Basis.t) =
  Int64.equal left.share_revision right.share_revision
  && Int64.equal left.catalog_revision right.catalog_revision
;;

let management client source =
  let open Result.Let_syntax in
  let%bind first = Client.Note_shares.inspect client source () in
  match%bind Client.Note_delivery.request client (List_issued source) with
  | Issued issued ->
    let%bind current = Client.Note_shares.inspect client source () in
    if same_basis first.basis current.basis
    then Ok { basis = current.basis; issued }
    else Error (changed ())
  | _ -> Error (changed ())
;;

let list_received client source =
  match%bind.Result Client.Note_delivery.request client (List_received source) with
  | Received rows -> Ok rows
  | _ -> Error (changed ())
;;

let observe_recipient client (source : Share.Source.t) row =
  let open Result.Let_syntax in
  let%bind recipient =
    P.Session_catalog.lifecycle_expected
      row
      ~server_id:(P.Session_ref.server_id source.session)
  in
  match%bind
    Client.Note_delivery.request client (Observe_recipient { source; recipient })
  with
  | Observed_recipient receipt -> Ok receipt
  | _ -> Error (changed ())
;;

type intent =
  | Deliver of Delivery.Request.create
  | Revoke of
      { source : Share.Source.t
      ; basis : Share.Basis.t
      ; reference : Share.Reference.t
      ; key : P.Idempotency_key.t
      }

let source = function
  | Deliver request -> request.source
  | Revoke request -> request.source
;;

let same_incarnation (first : Share.Source.t) (next : Share.Source.t) =
  P.Session_ref.equal first.session next.session
  && Int.equal first.expected_generation next.expected_generation
;;

let send intent client ~(source : Share.Source.t) =
  let open Result.Let_syntax in
  let original =
    match intent with
    | Deliver request -> request.source
    | Revoke request -> request.source
  in
  if not (same_incarnation original source)
  then Error (changed ())
  else (
    match intent with
    | Deliver request ->
      (match%bind
         Client.Note_delivery.request client (Share_and_deliver { request with source })
       with
       | Delivered receipt -> Ok receipt
       | _ -> Error (changed ()))
    | Revoke request ->
      Client.Note_shares.revoke
        client
        source
        ~expected_share_revision:request.basis.share_revision
        request.reference
        ~key:request.key)
;;
