open! Core
module P = Agent_protocol
module Q = P.Recurrence_query
module W = P.Recurrence_control

type t =
  { initialization : unit -> P.Initialize.Response.t option
  ; request : P.Command.t -> (P.Method_result.t, P.Error.t) result
  ; selected : Connection.Selected_session.t option
  ; session : P.Session_ref.t
  ; attachment : (unit -> P.Id.Attachment.t) option
  }

let create connection ~session ?attachment () =
  let request = Connection.request_without_history connection in
  { initialization = (fun () -> Connection.initialization connection)
  ; request
  ; selected = None
  ; session
  ; attachment
  }
;;

let create_selected selected ~session ~attachment =
  { initialization = (fun () -> Some (Connection.Selected_session.admitted_as selected))
  ; request = Connection.Selected_session.request selected
  ; selected = Some selected
  ; session
  ; attachment = Some attachment
  }
;;

let initialized t =
  match t.initialization () with
  | None ->
    Error
      (P.Error.invalid_request "recurrence operations require an initialized connection")
  | Some initialized ->
    if P.Id.Server.equal initialized.server_id (P.Session_ref.server_id t.session)
    then Ok initialized
    else Error (P.Error.invalid_request "recurrence operation belongs to another host")
;;

let supports_inspection t =
  match initialized t with
  | Error _ -> false
  | Ok initialized ->
    List.mem initialized.enabled_features Q.Features.inspect ~equal:String.equal
;;

let supports_recoverable_control t =
  match initialized t with
  | Error _ -> false
  | Ok initialized ->
    let enabled = List.mem initialized.enabled_features ~equal:String.equal in
    enabled W.Features.control && enabled W.Features.acknowledgement
;;

let query t selector =
  let%bind.Result _ = initialized t in
  let attachment_id = Option.map t.attachment ~f:(fun attachment -> attachment ()) in
  t.request (P.Command.Recurrence_query { session = t.session; attachment_id; selector })
;;

let matches_query t outcome = P.Session_ref.equal t.session (Q.Result.session outcome)

let matches_entry id outcome ~entry =
  match outcome with
  | Q.Result.Unavailable _ -> true
  | Available { value; _ } -> P.Id.Recurrence.equal id (entry value).Q.Definition.id
;;

let invalid_query () =
  Error (P.Error.invalid_request "unexpected recurrence query response")
;;

let list t =
  match query t List with
  | Ok (P.Method_result.Recurrence_query (List outcome)) when matches_query t outcome ->
    Ok outcome
  | Ok _ -> invalid_query ()
  | Error _ as error -> error
;;

let get t id =
  match query t (Get id) with
  | Ok (P.Method_result.Recurrence_query (Get outcome))
    when matches_query t outcome && matches_entry id outcome ~entry:Fn.id -> Ok outcome
  | Ok _ -> invalid_query ()
  | Error _ as error -> error
;;

let status t id =
  match query t (Status id) with
  | Ok (P.Method_result.Recurrence_query (Status outcome))
    when matches_query t outcome
         && matches_entry id outcome ~entry:(fun status -> status.Q.Status.entry) ->
    Ok outcome
  | Ok _ -> invalid_query ()
  | Error _ as error -> error
;;

let history t id =
  match query t (History id) with
  | Ok (P.Method_result.Recurrence_query (History outcome))
    when matches_query t outcome
         && matches_entry id outcome ~entry:(fun history -> history.Q.History.entry) ->
    Ok outcome
  | Ok _ -> invalid_query ()
  | Error _ as error -> error
;;

let occurrence_run t occurrence ~attempt ~(target : Q.Target.t) =
  let%bind.Result _ = initialized t in
  match t.selected, target with
  | Some selected, Visible { session; run = Some run; _ } ->
    (match
       Connection.Selected_session.request_occurrence_run
         selected
         occurrence
         ~attempt
         ~target
     with
     | Ok (Some (P.Method_result.Session_run (Available view)))
       when P.Session_ref.equal view.run.session session
            && P.Id.Run.equal view.run.id run.id -> Ok (Some view)
     | Ok (Some (P.Method_result.Session_run (Unavailable id)))
       when P.Id.Run.equal id run.id -> Ok None
     | Ok None -> Ok None
     | Ok (Some _) -> invalid_query ()
     | Error _ as error -> error)
  | None, _ | _, (Visible { run = None; _ } | Denied | Unavailable) -> Ok None
;;

let command t (intent : W.Intent.t) =
  let open Result.Let_syntax in
  let%bind initialized = initialized t in
  let%bind attachment_id =
    match t.attachment with
    | Some attachment -> Ok (attachment ())
    | None ->
      Error (P.Error.invalid_request "recurrence command requires a writer attachment")
  in
  let%bind request = W.Request.create ~session:t.session ~attachment_id intent in
  match%bind t.request (P.Command.Recurrence_control request) with
  | P.Method_result.Recurrence_control receipt ->
    let%map () =
      W.Receipt.check_intent
        receipt
        ~session:t.session
        ~principal_id:initialized.principal.id
        ~intent
      |> Result.map_error ~f:W.Acknowledgement.unavailable
    in
    receipt
  | _ ->
    Error
      (P.Error.invalid_request "unexpected recurrence command response"
       |> W.Acknowledgement.unavailable)
;;
