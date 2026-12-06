open! Core
module P = Agent_protocol
module F = P.Fresh_run

type t =
  { initialization : unit -> P.Initialize.Response.t option
  ; request : P.Command.t -> (P.Method_result.t, P.Error.t) result
  ; session : P.Session_ref.t
  ; attachment : unit -> P.Id.Attachment.t
  }

let create connection ~session ~attachment =
  { initialization = (fun () -> Connection.initialization connection)
  ; request = Connection.request_without_history connection
  ; session
  ; attachment
  }
;;

let create_selected selected ~session ~attachment =
  { initialization = (fun () -> Some (Connection.Selected_session.admitted_as selected))
  ; request = Connection.Selected_session.request selected
  ; session
  ; attachment
  }
;;

let verify t (parent : F.Parent.t) =
  match t.initialization () with
  | Some initialized
    when P.Session_ref.equal t.session parent.session
         && P.Id.Server.equal initialized.server_id (P.Session_ref.server_id t.session) ->
    if List.mem initialized.enabled_features F.feature ~equal:String.equal
    then Ok initialized.principal.id
    else
      Error
        (P.Error.create
           Incompatible_protocol
           ~message:"fresh authored Run support was not negotiated"
           ~retryable:false
           ())
  | Some _ | None ->
    Error (P.Error.invalid_request "fresh Run targets another parent or host")
;;

let unexpected () =
  Error (P.Error.invalid_request "unexpected fresh authored Run response")
;;

let matches_receipt principal original (receipt : F.Receipt.t) =
  F.Receipt_query.equal original receipt.original
  &&
  match receipt.phase with
  | Reserved | Child_created -> true
  | Run_admitted { admission; terminal = _ } ->
    P.Id.Principal.equal principal admission.principal_id
;;

let offers t ~parent =
  let%bind.Result _ = verify t parent in
  match t.request (Session_run_fresh_query (Offers parent)) with
  | Ok (Session_run_fresh_query (Offers offers))
    when List.for_all offers ~f:(fun (offer : F.Offer.t) ->
           F.Parent.equal parent offer.parent) -> Ok offers
  | Ok _ -> unexpected ()
  | Error _ as error -> error
;;

let start t (intent : F.Intent.t) =
  let%bind.Result principal = verify t intent.offer.parent in
  let%bind.Result request =
    F.Start_request.create ~intent ~attachment_id:(t.attachment ())
  in
  let original = F.Receipt_query.of_intent intent in
  match t.request (Session_run_fresh_start request) with
  | Ok (Session_run_fresh_start ((Admitted receipt | Partial (receipt, _)) as result))
    when matches_receipt principal original receipt -> Ok result
  | Ok (Session_run_fresh_start ((Uncertain _ | Rejected _) as result)) -> Ok result
  | Ok _ -> unexpected ()
  | Error _ as error -> error
;;

let receipt t (original : F.Receipt_query.t) =
  let%bind.Result principal = verify t original.parent in
  match t.request (Session_run_fresh_query (Receipt original)) with
  | Ok (Session_run_fresh_query (Receipt found))
    when Option.for_all found ~f:(matches_receipt principal original) -> Ok found
  | Ok _ -> unexpected ()
  | Error _ as error -> error
;;
