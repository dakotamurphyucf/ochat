open! Core
module J = Json_codec
module W = Recovery_wire
module Share = Recovery_note_share_control

let feature = "recovery.note_share_delivery"
let max_envelope_bytes = 128 * 1024
let max_received = 32
let max_issued = 128
let invalid message = Error (Protocol_error.invalid_request message)
let observe_method = "session.recovery.notes.observe_recipient"
let deliver_method = "session.recovery.notes.share_and_deliver"
let issued_method = "session.recovery.notes.list_issued"
let received_method = "session.recovery.notes.list_received"
let same_host a b = Id.Server.equal (Session_ref.server_id a) (Session_ref.server_id b)
let adjacent a b = same_host a b && not (Session_ref.equal a b)

let session_of_json json =
  let%bind.Result _ = W.fields json [ "server_id"; "session_id" ] in
  Session_ref.of_json json
;;

module Recipient = struct
  type t =
    { session : Session_ref.t
    ; nonce : Id.Session_incarnation.t
    ; generation : int
    }
  [@@deriving equal]

  let create ~session ~nonce ~generation =
    let open Result.Let_syntax in
    let%bind session = session_of_json (Session_ref.to_json session) in
    let%bind nonce =
      Id.Session_incarnation.of_json (Id.Session_incarnation.to_json nonce)
    in
    if generation >= 0
    then Ok { session; nonce; generation }
    else invalid "invalid recovery note recipient generation"
  ;;

  let session t = t.session
  let generation t = t.generation

  let to_json t =
    `Object
      [ "session", Session_ref.to_json t.session
      ; "nonce", Id.Session_incarnation.to_json t.nonce
      ; "generation", `Number (Int.to_string t.generation)
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "session"; "nonce"; "generation" ] in
    let%bind session = J.required_as fields "session" session_of_json in
    let%bind nonce = J.required_as fields "nonce" Id.Session_incarnation.of_json in
    let%bind generation =
      J.required_as fields "generation" (J.bounded_int ~min:0 ~max:Int.max_value)
    in
    create ~session ~nonce ~generation
  ;;
end

module Status = struct
  type t =
    | Shared
    | Expired
    | Revoked
    | Unavailable
  [@@deriving equal]

  let to_json = function
    | Shared -> `String "shared"
    | Expired -> `String "expired"
    | Revoked -> `String "revoked"
    | Unavailable -> `String "unavailable"
  ;;

  let of_json = function
    | `String "shared" -> Ok Shared
    | `String "expired" -> Ok Expired
    | `String "revoked" -> Ok Revoked
    | `String "unavailable" -> Ok Unavailable
    | _ -> invalid "invalid recovery note share status"
  ;;
end

module Issued = struct
  type t =
    { reference : Share.Reference.t
    ; recipient : Session_ref.t
    ; selection : Share.Selection.t
    ; expires_at : Timestamp.t
    ; status : Status.t
    }
  [@@deriving equal]

  let to_json t =
    `Object
      [ "reference", Share.Reference.to_json t.reference
      ; "recipient", Session_ref.to_json t.recipient
      ; "selection", Share.Selection.to_json t.selection
      ; "expires_at", Timestamp.to_json t.expires_at
      ; "status", Status.to_json t.status
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields =
      W.fields json [ "reference"; "recipient"; "selection"; "expires_at"; "status" ]
    in
    let%bind reference = J.required_as fields "reference" Share.Reference.of_json in
    let%bind recipient = J.required_as fields "recipient" session_of_json in
    let%bind selection = J.required_as fields "selection" Share.Selection.of_json in
    let%bind expires_at = J.required_as fields "expires_at" Timestamp.of_json in
    let%map status = J.required_as fields "status" Status.of_json in
    { reference; recipient; selection; expires_at; status }
  ;;
end

module Received = struct
  type t =
    { reference : Share.Reference.t
    ; expires_at : Timestamp.t
    }

  let to_json t =
    `Object
      [ "reference", Share.Reference.to_json t.reference
      ; "expires_at", Timestamp.to_json t.expires_at
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "reference"; "expires_at" ] in
    let%bind reference = J.required_as fields "reference" Share.Reference.of_json in
    let%map expires_at = J.required_as fields "expires_at" Timestamp.of_json in
    { reference; expires_at }
  ;;
end

module Request = struct
  type create =
    { source : Share.Source.t
    ; recipient : Recipient.t
    ; expected : Share.Basis.t
    ; selection : Share.Selection.t
    ; expires_at : Timestamp.t
    ; key : Idempotency_key.t
    }

  type t =
    | Observe_recipient of
        { source : Share.Source.t
        ; recipient : Session_lifecycle.Expected.t
        }
    | Share_and_deliver of create
    | List_issued of Share.Source.t
    | List_received of Share.Source.t

  let selected = function
    | Observe_recipient { source; _ } | Share_and_deliver { source; _ } -> source
    | List_issued source | List_received source -> source
  ;;

  let methods = [ observe_method; deliver_method; issued_method; received_method ]

  let method_name = function
    | Observe_recipient _ -> observe_method
    | Share_and_deliver _ -> deliver_method
    | List_issued _ -> issued_method
    | List_received _ -> received_method
  ;;

  let to_json t =
    let selected = Share.Source.fields (selected t) in
    let payload =
      match t with
      | Observe_recipient { recipient; _ } ->
        [ "recipient", Session_lifecycle.Expected.to_json recipient ]
      | Share_and_deliver { recipient; expected; selection; expires_at; key; _ } ->
        [ "recipient", Recipient.to_json recipient
        ; "expected", Share.Basis.to_json expected
        ; "selection", Share.Selection.to_json selection
        ; "expires_at", Timestamp.to_json expires_at
        ; "key", Idempotency_key.to_json key
        ]
      | List_issued _ | List_received _ -> []
    in
    `Object (selected @ payload)
  ;;

  let of_method_and_params ~method_ json =
    let open Result.Let_syntax in
    let fields names =
      let limits = W.limits ~max_bytes:4096 ~max_fields:48 ~max_nodes:96 in
      let%bind _ = W.measure ~limits json in
      W.fields json (Share.Source.names @ names)
    in
    match method_ with
    | method_ when String.equal method_ observe_method ->
      let%bind fields = fields [ "recipient" ] in
      let%bind source = Share.Source.of_fields fields in
      let%bind recipient =
        J.required_as fields "recipient" Session_lifecycle.Expected.of_json
      in
      if adjacent source.session (Session_lifecycle.Expected.reference recipient)
      then Ok (Observe_recipient { source; recipient })
      else invalid "invalid recovery note recipient"
    | method_ when String.equal method_ deliver_method ->
      let%bind fields =
        fields [ "recipient"; "expected"; "selection"; "expires_at"; "key" ]
      in
      let%bind source = Share.Source.of_fields fields in
      let%bind recipient = J.required_as fields "recipient" Recipient.of_json in
      let%bind expected = J.required_as fields "expected" Share.Basis.of_json in
      let%bind selection = J.required_as fields "selection" Share.Selection.of_json in
      let%bind expires_at = J.required_as fields "expires_at" Timestamp.of_json in
      let%bind key = J.required_as fields "key" Idempotency_key.of_json in
      if adjacent source.session (Recipient.session recipient)
      then
        Ok (Share_and_deliver { source; recipient; expected; selection; expires_at; key })
      else invalid "invalid recovery note recipient"
    | method_ when String.equal method_ issued_method ->
      let%bind fields = fields [] in
      let%map source = Share.Source.of_fields fields in
      List_issued source
    | method_ when String.equal method_ received_method ->
      let%bind fields = fields [] in
      let%map source = Share.Source.of_fields fields in
      List_received source
    | _ -> invalid "unknown recovery note delivery method"
  ;;
end

module Response = struct
  type t =
    | Observed_recipient of Recipient.t
    | Delivered of Share.Receipt.t
    | Issued of Issued.t list
    | Received of Received.t list

  let method_name = function
    | Observed_recipient _ -> observe_method
    | Delivered _ -> deliver_method
    | Issued _ -> issued_method
    | Received _ -> received_method
  ;;

  let to_json = function
    | Observed_recipient value -> Recipient.to_json value
    | Delivered value -> Share.Receipt.to_json value
    | Issued rows -> `Array (List.map rows ~f:Issued.to_json)
    | Received rows -> `Array (List.map rows ~f:Received.to_json)
  ;;

  let decode_list ~max decode = function
    | `Array values when List.length values <= max ->
      Result.all (List.map values ~f:decode)
    | _ -> invalid "invalid recovery note delivery list size"
  ;;

  let of_method_and_json ~method_ json =
    let open Result.Let_syntax in
    let limits =
      W.limits ~max_bytes:max_envelope_bytes ~max_fields:4096 ~max_nodes:8192
    in
    let%bind _ = W.measure ~limits json in
    match method_ with
    | name when String.equal name observe_method ->
      let%map value = Recipient.of_json json in
      Observed_recipient value
    | name when String.equal name deliver_method ->
      let%map value = Share.Receipt.of_json json in
      Delivered value
    | name when String.equal name issued_method ->
      let%map value = decode_list ~max:max_issued Issued.of_json json in
      Issued value
    | name when String.equal name received_method ->
      let%map value = decode_list ~max:max_received Received.of_json json in
      Received value
    | _ -> invalid "unknown recovery note delivery result"
  ;;

  let distinct rows ~reference =
    not (List.contains_dup (List.map rows ~f:reference) ~compare:Share.Reference.compare)
  ;;

  let validate t ~request =
    let selected = (Request.selected request).session in
    let reference_source = Share.Reference.source in
    let matches =
      match t, request with
      | Observed_recipient actual, Observe_recipient { recipient; _ } ->
        let reference = Session_lifecycle.Expected.reference recipient in
        adjacent selected reference
        && Session_ref.equal reference (Recipient.session actual)
        && Int.equal
             (Session_lifecycle.Expected.generation recipient)
             (Recipient.generation actual)
      | ( Delivered receipt
        , Share_and_deliver { source; expected; selection; recipient; expires_at; key } )
        ->
        Share.Response.validate
          (Shared receipt)
          ~request:
            (Share
               { source
               ; expected
               ; selection
               ; recipient = Recipient.session recipient
               ; expires_at
               ; key
               })
        |> Result.is_ok
      | Issued rows, List_issued _ ->
        List.length rows <= max_issued
        && distinct rows ~reference:(fun row -> row.Issued.reference)
        && List.for_all rows ~f:(fun row ->
          Session_ref.equal selected (reference_source row.reference)
          && adjacent selected row.recipient)
      | Received rows, List_received _ ->
        List.length rows <= max_received
        && distinct rows ~reference:(fun row -> row.Received.reference)
        && List.for_all rows ~f:(fun row ->
          adjacent selected (reference_source row.reference))
      | (Observed_recipient _ | Delivered _ | Issued _ | Received _), _ -> false
    in
    if matches
    then Ok ()
    else invalid "recovery note delivery result differs from request"
  ;;
end
