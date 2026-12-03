open! Core
module J = Json_codec
module W = Goal_wire

let feature = "sessions.goal_operator_input.v1"

module Selection = struct
  type t =
    { session : Session_ref.t
    ; goal_id : Id.Goal.t
    ; run_id : Id.Run.t
    ; source : Run_source.t
    ; checkpoint : Id.Moderator_execution.t
    ; event_sequence : int64
    ; configuration_revision : int64
    ; catalog_revision : int64
    ; goal_revision : int64
    ; run_revision : int64
    }
  [@@deriving equal]

  let create
        ~session
        ~goal_id
        ~run_id
        ~source
        ~checkpoint
        ~event_sequence
        ~configuration_revision
        ~catalog_revision
        ~goal_revision
        ~run_revision
    =
    let open Result.Let_syntax in
    let%bind _ = W.session (Session_ref.to_json session) in
    let%bind () = Extension_codec.validate_id Id.Goal.to_json Id.Goal.of_json goal_id in
    let%bind () = Extension_codec.validate_id Id.Run.to_json Id.Run.of_json run_id in
    let%bind () = Run_source.validate source in
    let%bind () =
      Extension_codec.validate_id
        Id.Moderator_execution.to_json
        Id.Moderator_execution.of_json
        checkpoint
    in
    if
      Int64.(
        event_sequence < 0L
        || configuration_revision < 0L
        || catalog_revision < 0L
        || goal_revision < 0L
        || run_revision < 0L)
    then W.invalid "invalid Goal input selection revision"
    else
      Ok
        { session
        ; goal_id
        ; run_id
        ; source
        ; checkpoint
        ; event_sequence
        ; configuration_revision
        ; catalog_revision
        ; goal_revision
        ; run_revision
        }
  ;;

  let to_json t =
    `Object
      [ "session", Session_ref.to_json t.session
      ; "goal_id", Id.Goal.to_json t.goal_id
      ; "run_id", Id.Run.to_json t.run_id
      ; "source", Run_source.to_json t.source
      ; "checkpoint", Id.Moderator_execution.to_json t.checkpoint
      ; "event_sequence", W.counter_json t.event_sequence
      ; "configuration_revision", W.counter_json t.configuration_revision
      ; "catalog_revision", W.counter_json t.catalog_revision
      ; "goal_revision", W.counter_json t.goal_revision
      ; "run_revision", W.counter_json t.run_revision
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields =
      W.fields
        json
        [ "session"
        ; "goal_id"
        ; "run_id"
        ; "source"
        ; "checkpoint"
        ; "event_sequence"
        ; "configuration_revision"
        ; "catalog_revision"
        ; "goal_revision"
        ; "run_revision"
        ]
    in
    let%bind session = J.required_as fields "session" W.session in
    let%bind goal_id = J.required_as fields "goal_id" Id.Goal.of_json in
    let%bind run_id = J.required_as fields "run_id" Id.Run.of_json in
    let%bind source = J.required_as fields "source" W.source in
    let%bind checkpoint =
      J.required_as fields "checkpoint" Id.Moderator_execution.of_json
    in
    let%bind event_sequence = J.required_as fields "event_sequence" W.counter in
    let%bind configuration_revision =
      J.required_as fields "configuration_revision" W.counter
    in
    let%bind catalog_revision = J.required_as fields "catalog_revision" W.counter in
    let%bind goal_revision = J.required_as fields "goal_revision" W.counter in
    let%bind run_revision = J.required_as fields "run_revision" W.counter in
    create
      ~session
      ~goal_id
      ~run_id
      ~source
      ~checkpoint
      ~event_sequence
      ~configuration_revision
      ~catalog_revision
      ~goal_revision
      ~run_revision
  ;;
end

module Offer = struct
  type t =
    { selection : Selection.t
    ; reason : Goal_text.Reason.t
    }
  [@@deriving equal]

  let to_json t =
    `Object
      [ "selection", Selection.to_json t.selection
      ; "reason", Goal_text.Reason.to_json t.reason
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "selection"; "reason" ] in
    let%bind selection = J.required_as fields "selection" Selection.of_json in
    let%map reason = J.required_as fields "reason" Goal_text.Reason.of_json in
    { selection; reason }
  ;;
end

module Intent = struct
  type t =
    { selection : Selection.t
    ; key : Idempotency_key.t
    ; input : Goal_text.Operator_input.t
    }
  [@@deriving equal]

  let create ~selection ~key ~input =
    let%map.Result () =
      Extension_codec.validate_id Idempotency_key.to_json Idempotency_key.of_json key
    in
    { selection; key; input }
  ;;

  let to_json t =
    `Object
      [ "selection", Selection.to_json t.selection
      ; "key", Idempotency_key.to_json t.key
      ; "input", Goal_text.Operator_input.to_json t.input
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "selection"; "key"; "input" ] in
    let%bind selection = J.required_as fields "selection" Selection.of_json in
    let%bind key = J.required_as fields "key" Idempotency_key.of_json in
    let%bind input = J.required_as fields "input" Goal_text.Operator_input.of_json in
    create ~selection ~key ~input
  ;;

  let digest t =
    to_json t
    |> Jsonaf.to_string
    |> fun encoded ->
    Digestif.SHA256.digest_string ("goal-operator-input-v1\000" ^ encoded)
    |> Digestif.SHA256.to_hex
  ;;
end

let valid_digest digest =
  let sha256_digit c = Char.is_digit c || Char.between c ~low:'a' ~high:'f' in
  Int.equal (String.length digest) 64 && String.for_all digest ~f:sha256_digit
;;

module Receipt_query = struct
  type t =
    { selection : Selection.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    }

  let of_intent (intent : Intent.t) =
    { selection = intent.selection
    ; key = intent.key
    ; request_sha256 = Intent.digest intent
    }
  ;;

  let to_json t =
    `Object
      [ "selection", Selection.to_json t.selection
      ; "key", Idempotency_key.to_json t.key
      ; "request_sha256", `String t.request_sha256
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = W.fields json [ "selection"; "key"; "request_sha256" ] in
    let%bind selection = J.required_as fields "selection" Selection.of_json in
    let%bind key = J.required_as fields "key" Idempotency_key.of_json in
    let%bind request_sha256 = J.required_as fields "request_sha256" J.string in
    if valid_digest request_sha256
    then Ok { selection; key; request_sha256 }
    else W.invalid "invalid Goal input digest"
  ;;
end

module Receipt = struct
  type t =
    { selection : Selection.t
    ; principal_id : Id.Principal.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    ; history_id : History.Id.t
    ; operation_id : Id.Operation.t
    ; session_revision : int64
    }
  [@@deriving equal]

  let validate t =
    let open Result.Let_syntax in
    let%bind () =
      Extension_codec.validate_id Id.Principal.to_json Id.Principal.of_json t.principal_id
    in
    let%bind () =
      Extension_codec.validate_id Idempotency_key.to_json Idempotency_key.of_json t.key
    in
    let%bind () =
      Extension_codec.validate_id History.Id.to_json History.Id.of_json t.history_id
    in
    let%bind () =
      Extension_codec.validate_id Id.Operation.to_json Id.Operation.of_json t.operation_id
    in
    if valid_digest t.request_sha256 && Int64.(t.session_revision > 0L)
    then Ok t
    else W.invalid "invalid Goal input receipt"
  ;;

  let create
        ~(intent : Intent.t)
        ~principal_id
        ~history_id
        ~operation_id
        ~session_revision
    =
    validate
      { selection = intent.selection
      ; principal_id
      ; key = intent.key
      ; request_sha256 = Intent.digest intent
      ; history_id
      ; operation_id
      ; session_revision
      }
  ;;

  let matches_query t (query : Receipt_query.t) =
    Selection.equal t.selection query.selection
    && Idempotency_key.equal t.key query.key
    && String.equal t.request_sha256 query.request_sha256
  ;;

  let matches_intent t intent = matches_query t (Receipt_query.of_intent intent)

  let to_json t =
    `Object
      [ "selection", Selection.to_json t.selection
      ; "principal_id", Id.Principal.to_json t.principal_id
      ; "key", Idempotency_key.to_json t.key
      ; "request_sha256", `String t.request_sha256
      ; "history_id", History.Id.to_json t.history_id
      ; "operation_id", Id.Operation.to_json t.operation_id
      ; "session_revision", W.counter_json t.session_revision
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields =
      W.fields
        json
        [ "selection"
        ; "principal_id"
        ; "key"
        ; "request_sha256"
        ; "history_id"
        ; "operation_id"
        ; "session_revision"
        ]
    in
    let%bind selection = J.required_as fields "selection" Selection.of_json in
    let%bind principal_id = J.required_as fields "principal_id" Id.Principal.of_json in
    let%bind key = J.required_as fields "key" Idempotency_key.of_json in
    let%bind request_sha256 = J.required_as fields "request_sha256" J.string in
    let%bind history_id = J.required_as fields "history_id" History.Id.of_json in
    let%bind operation_id = J.required_as fields "operation_id" Id.Operation.of_json in
    let%bind session_revision = J.required_as fields "session_revision" W.counter in
    validate
      { selection
      ; principal_id
      ; key
      ; request_sha256
      ; history_id
      ; operation_id
      ; session_revision
      }
  ;;
end

module Query = struct
  type t =
    | Offer of Id.Goal.t
    | Receipt of Receipt_query.t

  let to_json = function
    | Offer id -> W.tagged "offer" [ "goal_id", Id.Goal.to_json id ]
    | Receipt query -> W.tagged "receipt" [ "original", Receipt_query.to_json query ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind kind, fields = W.tag json in
    match kind with
    | "offer" ->
      let%bind () = Extension_codec.closed fields [ "kind"; "goal_id" ] in
      let%map goal_id = J.required_as fields "goal_id" Id.Goal.of_json in
      Offer goal_id
    | "receipt" ->
      let%bind () = Extension_codec.closed fields [ "kind"; "original" ] in
      let%map query = J.required_as fields "original" Receipt_query.of_json in
      Receipt query
    | _ -> W.invalid "unknown Goal input query"
  ;;
end

module Observation = struct
  type t =
    | Offer of Offer.t option
    | Receipt of Receipt.t option

  let to_json = function
    | Offer offer -> W.tagged "offer" [ "offer", W.option_json Offer.to_json offer ]
    | Receipt receipt ->
      W.tagged "receipt" [ "receipt", W.option_json Receipt.to_json receipt ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind kind, fields = W.tag json in
    match kind with
    | "offer" ->
      let%bind () = Extension_codec.closed fields [ "kind"; "offer" ] in
      let%map offer = J.required_as fields "offer" (W.nullable Offer.of_json) in
      Offer offer
    | "receipt" ->
      let%bind () = Extension_codec.closed fields [ "kind"; "receipt" ] in
      let%map receipt = J.required_as fields "receipt" (W.nullable Receipt.of_json) in
      Receipt receipt
    | _ -> W.invalid "unknown Goal input observation"
  ;;
end

module Outcome = struct
  type t =
    | Admitted of Receipt.t
    | Retained of Receipt.t
    | Rejected of Protocol_error.t
    | Uncertain of Protocol_error.t

  let to_json = function
    | Admitted receipt -> W.tagged "admitted" [ "receipt", Receipt.to_json receipt ]
    | Retained receipt -> W.tagged "retained" [ "receipt", Receipt.to_json receipt ]
    | Rejected error -> W.tagged "rejected" [ "error", Protocol_error.to_json error ]
    | Uncertain error -> W.tagged "uncertain" [ "error", Protocol_error.to_json error ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind kind, fields = W.tag json in
    match kind with
    | "admitted" | "retained" ->
      let%bind () = Extension_codec.closed fields [ "kind"; "receipt" ] in
      let%map receipt = J.required_as fields "receipt" Receipt.of_json in
      if String.equal kind "admitted" then Admitted receipt else Retained receipt
    | "rejected" | "uncertain" ->
      let%bind () = Extension_codec.closed fields [ "kind"; "error" ] in
      let%map error = J.required_as fields "error" Protocol_error.of_json in
      if String.equal kind "rejected" then Rejected error else Uncertain error
    | _ -> W.invalid "unknown Goal input outcome"
  ;;
end
