open! Core
module P = Agent_protocol

let admit initialized request =
  let module Operator = P.Provider_operator in
  match initialized with
  | Some (current : P.Initialize.Response.t)
    when List.mem current.enabled_features Operator.observed_feature ~equal:String.equal
    ->
    (match request with
     | Operator.Observed_request.Status _ -> Ok ()
     | Login { observation; _ } | Logout { observation; _ } ->
       if P.Id.Server.equal current.server_id observation.server_id
       then Ok ()
       else Error (P.Error.invalid_request "provider observation belongs to another host"))
  | Some _ | None ->
    Error
      (P.Error.create
         Incompatible_protocol
         ~message:"observed provider operations were not negotiated"
         ~retryable:false
         ())
;;

let flow_matches
      (observation : P.Provider_operator.Observation.t)
      (flow : P.Provider_operator.Flow_ref.t)
  =
  P.Id.Server.equal observation.server_id flow.server_id
  && P.Provider_operator.Profile_id.equal observation.profile flow.profile
;;

let logout_matches
      (observation : P.Provider_operator.Observation.t)
      (result : P.Provider_operator.Logout_result.t)
  =
  P.Provider_operator.Profile_id.equal observation.profile result.profile
  && Option.exists observation.auth_epoch ~f:(fun epoch ->
    (not (Int64.equal epoch Int64.max_value))
    && Int64.equal result.auth_epoch (Int64.succ epoch))
;;

let response_matches ~initialized request value =
  let module Operator = P.Provider_operator in
  match value with
  | P.Public.Result.Non_history public ->
    (match request, P.Public.Result.Non_history.value public with
     | ( Operator.Observed_request.Status { profile }
       , P.Method_result.Provider_status status ) ->
       Option.exists initialized ~f:(fun (identity : P.Initialize.Response.t) ->
         P.Id.Server.equal identity.server_id status.server_id)
       && List.for_all status.profiles ~f:(fun (row : Operator.Status_result.profile) ->
         Option.is_some row.access
         && Option.for_all profile ~f:(Operator.Profile_id.equal row.profile))
       && Option.for_all profile ~f:(fun requested ->
         List.for_all status.flows ~f:(fun (row : Operator.Flow_result.t) ->
           Operator.Profile_id.equal row.flow.profile requested))
     | Login { observation; _ }, Provider_login_begin result ->
       flow_matches observation result
     | Logout { observation; _ }, Provider_logout result ->
       logout_matches observation result
     | _, _ -> false)
  | _ -> false
;;

let receipt_matches request outcome =
  match request, outcome with
  | ( P.Provider_operator.Observed_request.Login { observation; _ }
    , P.Command_receipt.Provider_login flow ) -> flow_matches observation flow
  | Logout { observation; _ }, Provider_logout result -> logout_matches observation result
  | _, _ -> false
;;
