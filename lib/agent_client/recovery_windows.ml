open! Core
module P = Agent_protocol
module Q = P.Recovery_query
module Scope = P.Recovery_window.Scope

let check_host connection ~feature session =
  match Connection.initialization connection with
  | Some negotiated
    when P.Id.Server.equal negotiated.server_id (P.Session_ref.server_id session) ->
    if List.mem negotiated.enabled_features feature ~equal:String.equal
    then Ok negotiated
    else
      Error
        (P.Error.create
           Method_not_found
           ~message:"this connection has no requested recovery feature"
           ~retryable:false
           ())
  | Some _ | None ->
    Error
      (P.Error.invalid_request "recovery requires initialization on the selected host")
;;

type endpoint =
  | Host of Connection.t
  | Selected of Connection.Selected_session.t

let send endpoint ~feature session command =
  match endpoint with
  | Host connection ->
    let%bind.Result initialized_as = check_host connection ~feature session in
    Connection.request_recovery connection ~initialized_as command
  | Selected selected -> Connection.request_selected_recovery selected command
;;

let enable_on endpoint (request : Q.Enable.t) =
  let open Result.Let_syntax in
  let%bind result =
    send endpoint ~feature:Q.Features.windows request.session (Enable request)
  in
  match result with
  | Recovery_enable scope
    when P.Session_ref.equal request.session (Scope.session scope)
         && request.expected_generation = Scope.generation scope -> Ok scope
  | _ -> Error (P.Error.invalid_request "unexpected recovery activation result")
;;

let list_on endpoint (request : Q.List_windows.t) =
  let open Result.Let_syntax in
  let%bind result =
    send endpoint ~feature:Q.Features.windows request.session (List_windows request)
  in
  match result with
  | Recovery_windows page
    when List.length page.items <= request.page.limit
         && List.for_all page.items ~f:(fun (row : Q.Summary.t) ->
           P.Session_ref.equal request.session (Scope.session row.scope)
           && Option.for_all
                request.generation
                ~f:(Int.equal (Scope.generation row.scope))
           && Option.for_all request.state ~f:(Q.State.equal row.state)) -> Ok page
  | _ -> Error (P.Error.invalid_request "unexpected recovery window page")
;;

let query_on endpoint (request : P.Recovery_history_request.t) =
  let open Result.Let_syntax in
  let%bind result =
    send
      endpoint
      ~feature:P.Recovery_history_request.feature
      request.session
      (Query_history request)
  in
  match result with
  | Recovery_history page ->
    let%map () = P.Recovery_history_page.validate page ~request in
    page
  | _ -> Error (P.Error.invalid_request "unexpected recovery history result")
;;

let read_text_on endpoint request =
  let module Range = P.Recovery_text_range in
  let open Result.Let_syntax in
  let%bind result =
    send endpoint ~feature:Range.feature (Range.session request) (Read_text request)
  in
  match result with
  | Recovery_range slice ->
    let%map () = Range.Reply.validate slice ~request in
    slice
  | _ -> Error (P.Error.invalid_request "unexpected recovery text range result")
;;

let read_asset_on endpoint request =
  let module Asset = P.Recovery_asset_read in
  let open Result.Let_syntax in
  let%bind result =
    send endpoint ~feature:Asset.feature (Asset.session request) (Read_asset request)
  in
  match result with
  | Recovery_asset_read chunk ->
    let%map () = Asset.Reply.validate chunk ~request in
    chunk
  | _ -> Error (P.Error.invalid_request "unexpected recovery asset result")
;;

let context_facts_on endpoint (request : P.Recovery_context_facts.t) =
  let module W = P.Recovery_context_facts in
  let open Result.Let_syntax in
  let%bind result =
    send endpoint ~feature:W.feature request.session (Inspect_context_facts request)
  in
  match result with
  | Recovery_context_facts reply ->
    let%map () = W.Reply.validate reply ~request in
    reply
  | _ -> Error (P.Error.invalid_request "unexpected context facts result")
;;

module Control = P.Recovery_rollover_control

let inspect_rollover_on endpoint (request : Control.Inspect.t) =
  let open Result.Let_syntax in
  let%bind result =
    send endpoint ~feature:Control.feature request.session (Inspect_rollover request)
  in
  match result with
  | Recovery_status status ->
    let%map () = Control.Status.validate status ~request in
    status
  | _ -> Error (P.Error.invalid_request "unexpected recovery status result")
;;

let request_rollover_on endpoint request =
  let open Result.Let_syntax in
  let%bind result =
    send
      endpoint
      ~feature:Control.feature
      (Control.Request.session request)
      (Request_rollover request)
  in
  match result with
  | Recovery_rollover receipt ->
    let%map () = Control.Receipt.validate receipt ~request in
    receipt
  | _ -> Error (P.Error.invalid_request "unexpected recovery rollover result")
;;

module Note_delivery_on = struct
  module Wire = P.Recovery_note_delivery_control

  let request endpoint command =
    let open Result.Let_syntax in
    let source = (Wire.Request.selected command).session in
    let%bind result =
      send endpoint ~feature:Wire.feature source (Note_delivery command)
    in
    match result with
    | Recovery_note_delivery response ->
      let%map () = Wire.Response.validate response ~request:command in
      response
    | _ -> Error (P.Error.invalid_request "unexpected recovery note delivery result")
  ;;
end

module Note_delivery = struct
  module Wire = Note_delivery_on.Wire

  let request connection = Note_delivery_on.request (Host connection)
end

let checkpoint_and_rollover_on endpoint request =
  let open Result.Let_syntax in
  let%bind result =
    send
      endpoint
      ~feature:Control.checkpoint_feature
      (Control.Checkpoint_request.session request)
      (Checkpoint_and_rollover request)
  in
  match result with
  | Recovery_checkpoint_rollover receipt ->
    let%map () = Control.Receipt.validate_checkpoint receipt ~request in
    receipt
  | _ -> Error (P.Error.invalid_request "unexpected checkpoint rollover result")
;;

module Note_shares_on = struct
  module Wire = P.Recovery_note_share_control
  module W = Wire

  let execute endpoint command =
    let open Result.Let_syntax in
    let source = W.Request.source command in
    let%bind result =
      send endpoint ~feature:W.feature source.session (Note_shares command)
    in
    match result with
    | Recovery_note_shares result ->
      let%map () = W.Response.validate result ~request:command in
      result
    | _ -> Error (P.Error.invalid_request "unexpected recovery note management reply")
  ;;

  let inspect endpoint source ?path () =
    match%bind.Result execute endpoint (Inspect { source; path }) with
    | Inspected metadata -> Ok metadata
    | Shared _ | Revoked _ ->
      Error (P.Error.invalid_request "unexpected note metadata reply")
  ;;

  let create endpoint source ~expected ~selection ~recipient ~expires_at ~key =
    match%bind.Result
      execute endpoint (Share { source; expected; selection; recipient; expires_at; key })
    with
    | Shared receipt -> Ok receipt
    | Inspected _ | Revoked _ ->
      Error (P.Error.invalid_request "unexpected note share receipt")
  ;;

  let revoke endpoint source ~expected_share_revision reference ~key =
    match%bind.Result
      execute endpoint (Revoke { source; expected_share_revision; reference; key })
    with
    | Revoked receipt -> Ok receipt
    | Inspected _ | Shared _ ->
      Error (P.Error.invalid_request "unexpected note revocation receipt")
  ;;
end

let followup_on endpoint command =
  let module F = P.Recovery_followup in
  let open Result.Let_syntax in
  match%bind
    send endpoint ~feature:F.feature (F.session command) (Control_followup command)
  with
  | Recovery_followup reply ->
    let%map () = F.validate reply ~request:command in
    reply
  | _ -> Error (P.Error.invalid_request "unexpected recovery follow-up result")
;;

let enable connection = enable_on (Host connection)
let list connection = list_on (Host connection)
let query connection = query_on (Host connection)
let read_text connection = read_text_on (Host connection)
let read_asset connection = read_asset_on (Host connection)
let context_facts connection = context_facts_on (Host connection)
let inspect_rollover connection = inspect_rollover_on (Host connection)
let request_rollover connection = request_rollover_on (Host connection)
let checkpoint_and_rollover connection = checkpoint_and_rollover_on (Host connection)
let followup connection = followup_on (Host connection)

module Note_shares = struct
  module Wire = Note_shares_on.Wire

  let inspect connection = Note_shares_on.inspect (Host connection)
  let create connection = Note_shares_on.create (Host connection)
  let revoke connection = Note_shares_on.revoke (Host connection)
end

module Selected = struct
  type t = Connection.Selected_session.t

  let checkpoint_and_rollover t = checkpoint_and_rollover_on (Selected t)
  let create = Fn.id
  let enable t = enable_on (Selected t)
  let list t = list_on (Selected t)
  let query t = query_on (Selected t)
  let read_text t = read_text_on (Selected t)
  let read_asset t = read_asset_on (Selected t)
  let context_facts t = context_facts_on (Selected t)
  let inspect_rollover t = inspect_rollover_on (Selected t)
  let request_rollover t = request_rollover_on (Selected t)
  let followup t = followup_on (Selected t)

  let read_shared_note t request =
    let open Result.Let_syntax in
    let%bind result =
      Connection.Selected_session.request t (Recovery_note_shared_read request)
    in
    match result with
    | Recovery_note_shared_read reply ->
      let%map () = P.Recovery_note_shared_read.Reply.validate reply ~request in
      reply
    | _ -> Error (P.Error.invalid_request "unexpected shared recovery note reply")
  ;;

  module Owned_notes = struct
    module Wire = P.Recovery_note_read

    let execute selected request =
      let open Result.Let_syntax in
      let%bind result =
        Connection.Selected_session.request selected (Recovery_owned_notes request)
      in
      match result with
      | Recovery_owned_notes result ->
        let%map () = Wire.Response.validate result ~request in
        result
      | _ -> Error (P.Error.invalid_request "unexpected owned recovery note reply")
    ;;

    let list endpoint source =
      match%bind.Result execute endpoint (List source) with
      | Listed { catalog_revision; notes } -> Ok (catalog_revision, notes)
      | Contents _ -> Error (P.Error.invalid_request "expected owned note list")
    ;;

    let read endpoint source selection =
      match%bind.Result execute endpoint (Read (source, selection)) with
      | Contents { text; _ } -> Ok text
      | Listed _ -> Error (P.Error.invalid_request "expected owned note contents")
    ;;
  end

  type note_access =
    { owned : bool
    ; received : bool
    ; read_shared : bool
    ; manage : bool
    }

  let note_access t =
    let module S = Connection.Selected_session in
    let can access = S.require t access |> Result.is_ok in
    let can_read feature = can (S.read ~feature ()) in
    { owned = can_read P.Recovery_note_read.feature
    ; received = can_read P.Recovery_note_delivery_control.feature
    ; read_shared = can_read P.Recovery_note_shared_read.feature
    ; manage =
        can_read P.Recovery_note_read.feature
        && can_read P.Recovery_note_share_control.feature
        && can S.note_delivery_management
    }
  ;;

  let recipient_candidates t ?cursor () =
    let open Result.Let_syntax in
    let%bind page = P.Page.Request.create ~limit:24 ?cursor () in
    let request : P.Session.List_request.t =
      { organization = P.Session_organization.Query.default
      ; page
      ; desired_state = None
      ; prompt_id = None
      ; workspace_id = None
      ; owner_principal_id = None
      ; creator_principal_id = None
      ; active_owner_principal_id = None
      ; sort = P.Session_catalog_query.Sort.default
      ; archive = Active
      ; labels = []
      }
    in
    match%bind Connection.Selected_session.request t (Session_list request) with
    | Session_list catalog -> Ok catalog
    | _ -> Error (P.Error.invalid_request "unexpected recipient catalog result")
  ;;

  module Note_delivery = struct
    module Wire = Note_delivery_on.Wire

    let request t = Note_delivery_on.request (Selected t)
  end

  module Note_shares = struct
    module Wire = Note_shares_on.Wire

    let inspect t = Note_shares_on.inspect (Selected t)
    let create t = Note_shares_on.create (Selected t)
    let revoke t = Note_shares_on.revoke (Selected t)
  end
end
