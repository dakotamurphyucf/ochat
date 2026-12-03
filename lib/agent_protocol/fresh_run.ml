open! Core
module J = Json_codec
module Error = Protocol_error

let feature = "sessions.fresh_authored_runs.v1"
let max_offers = 64
let invalid message = Result.Error (Error.invalid_request message)

let fields json allowed =
  let open Result.Let_syntax in
  let%bind fields = J.fields json in
  let%map () = J.check_allowed_fields fields ~allowed in
  fields
;;

let of_domain json values decode =
  let open Result.Let_syntax in
  let%bind fields = J.fields json in
  let%bind kind = J.required_as fields "kind" (J.enum ~name:"fresh Run kind" values) in
  decode kind fields
;;

let valid_digest digest =
  Int.equal (String.length digest) 64
  && String.for_all digest ~f:(fun c ->
    Char.is_digit c || Char.between c ~low:'a' ~high:'f')
;;

module Parent = struct
  type t =
    { session : Session_ref.t
    ; generation : int
    }
  [@@deriving equal]

  let create ~session ~generation =
    let open Result.Let_syntax in
    let%bind _ = Session_ref.of_json (Session_ref.to_json session) in
    if generation < 0
    then invalid "fresh Run parent generation is negative"
    else Ok { session; generation }
  ;;

  let to_json t =
    `Object
      [ "session", Session_ref.to_json t.session
      ; "generation", `Number (Int.to_string t.generation)
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = fields json [ "session"; "generation" ] in
    let%bind session = J.required_as fields "session" Session_ref.of_json in
    let%bind generation =
      J.required_as fields "generation" (J.bounded_int ~min:0 ~max:Int.max_value)
    in
    create ~session ~generation
  ;;
end

module Offer = struct
  type t =
    { parent : Parent.t
    ; parent_revision : Id.Prompt_revision.t
    ; worker : string
    ; capture_revision : Id.Prompt_revision.t
    ; capture_sha256 : string
    ; mode : Run.Mode.t
    }
  [@@deriving equal]

  let create ~parent ~parent_revision ~worker ~capture_revision ~capture_sha256 ~mode =
    let open Result.Let_syntax in
    let%bind () =
      Extension_codec.validate_id
        Id.Prompt_revision.to_json
        Id.Prompt_revision.of_json
        parent_revision
    in
    let%bind () =
      Extension_codec.validate_id
        Id.Prompt_revision.to_json
        Id.Prompt_revision.of_json
        capture_revision
    in
    if
      String.is_empty (String.strip worker)
      || String.length worker > 256
      || (not (Stdlib.String.is_valid_utf_8 worker))
      || String.exists worker ~f:(fun c -> Char.to_int c < 32 || Char.equal c '\127')
      || not (valid_digest capture_sha256)
    then invalid "invalid fresh Run worker or capture"
    else Ok { parent; parent_revision; worker; capture_revision; capture_sha256; mode }
  ;;

  let to_json t =
    `Object
      [ "parent", Parent.to_json t.parent
      ; "parent_revision", Id.Prompt_revision.to_json t.parent_revision
      ; "worker", `String t.worker
      ; "capture_revision", Id.Prompt_revision.to_json t.capture_revision
      ; "capture_sha256", `String t.capture_sha256
      ; "mode", Run.Mode.to_json t.mode
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields =
      fields
        json
        [ "parent"
        ; "parent_revision"
        ; "worker"
        ; "capture_revision"
        ; "capture_sha256"
        ; "mode"
        ]
    in
    let%bind parent = J.required_as fields "parent" Parent.of_json in
    let%bind parent_revision =
      J.required_as fields "parent_revision" Id.Prompt_revision.of_json
    in
    let%bind worker = J.required_as fields "worker" J.string in
    let%bind capture_revision =
      J.required_as fields "capture_revision" Id.Prompt_revision.of_json
    in
    let%bind capture_sha256 = J.required_as fields "capture_sha256" J.string in
    let%bind mode = J.required_as fields "mode" Run.Mode.of_json in
    create ~parent ~parent_revision ~worker ~capture_revision ~capture_sha256 ~mode
  ;;
end

module Intent = struct
  type t =
    { offer : Offer.t
    ; key : Idempotency_key.t
    }
  [@@deriving equal]

  let create ~offer ~key =
    let%map.Result () =
      Extension_codec.validate_id Idempotency_key.to_json Idempotency_key.of_json key
    in
    { offer; key }
  ;;

  let to_json t =
    `Object
      [ "offer", Offer.to_json t.offer
      ; "input", `String "authored_start"
      ; "key", Idempotency_key.to_json t.key
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = fields json [ "offer"; "input"; "key" ] in
    let%bind () =
      J.required_as
        fields
        "input"
        (J.enum ~name:"fresh Run input" [ "authored_start", () ])
    in
    let%bind offer = J.required_as fields "offer" Offer.of_json in
    let%bind key = J.required_as fields "key" Idempotency_key.of_json in
    create ~offer ~key
  ;;

  let digest t =
    let encoded = Jsonaf.to_string (to_json t) in
    Digestif.SHA256.(
      digest_string ("ochat.fresh-authored-run.v1\000" ^ encoded) |> to_hex)
  ;;
end

module Start_request = struct
  type t =
    { intent : Intent.t
    ; attachment_id : Id.Attachment.t
    }

  let create ~intent ~attachment_id =
    let%map.Result () =
      Extension_codec.validate_id
        Id.Attachment.to_json
        Id.Attachment.of_json
        attachment_id
    in
    { intent; attachment_id }
  ;;

  let to_json t =
    `Object
      [ "intent", Intent.to_json t.intent
      ; "attachment_id", Id.Attachment.to_json t.attachment_id
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = fields json [ "intent"; "attachment_id" ] in
    let%bind intent = J.required_as fields "intent" Intent.of_json in
    let%bind attachment_id = J.required_as fields "attachment_id" Id.Attachment.of_json in
    create ~intent ~attachment_id
  ;;
end

module Receipt_query = struct
  type t =
    { parent : Parent.t
    ; key : Idempotency_key.t
    ; request_sha256 : string
    }
  [@@deriving equal]

  let of_intent (intent : Intent.t) =
    { parent = intent.offer.parent
    ; key = intent.key
    ; request_sha256 = Intent.digest intent
    }
  ;;

  let child_run_key t =
    Idempotency_key.of_string ("fresh-authored-run/" ^ t.request_sha256)
  ;;

  let child_run_digest t ~child =
    let identity = Jsonaf.to_string (Session_ref.to_json child) in
    let encoded =
      "ochat.fresh-authored-child-start.v1\000" ^ t.request_sha256 ^ identity
    in
    Digestif.SHA256.(digest_string encoded |> to_hex)
  ;;

  let to_json t =
    `Object
      [ "parent", Parent.to_json t.parent
      ; "key", Idempotency_key.to_json t.key
      ; "request_sha256", `String t.request_sha256
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = fields json [ "parent"; "key"; "request_sha256" ] in
    let%bind parent = J.required_as fields "parent" Parent.of_json in
    let%bind key = J.required_as fields "key" Idempotency_key.of_json in
    let%bind request_sha256 = J.required_as fields "request_sha256" J.string in
    if valid_digest request_sha256
    then Ok { parent; key; request_sha256 }
    else invalid "invalid fresh Run request digest"
  ;;
end

module Receipt = struct
  type phase =
    | Reserved
    | Child_created
    | Run_admitted of
        { admission : Run_receipt.t
        ; terminal : Run_receipt.t option
        }
  [@@deriving equal]

  type t =
    { original : Receipt_query.t
    ; child : Session_ref.t
    ; phase : phase
    }
  [@@deriving equal]

  let validate_phase ~original ~child = function
    | Reserved | Child_created -> Ok ()
    | Run_admitted { admission; terminal } ->
      let valid terminal =
        Run_receipt.Kind.equal terminal.Run_receipt.kind Terminal
        && Id.Run.equal terminal.run_id admission.run_id
        && Id.Principal.equal terminal.principal_id admission.principal_id
        && Run_source.equal terminal.source admission.source
        && Int64.(terminal.run_revision >= admission.run_revision)
        && Int64.(terminal.session_revision >= admission.session_revision)
      in
      let%bind.Result key = Receipt_query.child_run_key original in
      if
        Run_receipt.Kind.equal admission.kind Admission
        && Idempotency_key.equal admission.key key
        && String.equal
             admission.request_sha256
             (Receipt_query.child_run_digest original ~child)
        && Option.for_all terminal ~f:valid
      then Ok ()
      else invalid "fresh Run requires consistent admission and terminal receipts"
  ;;

  let create ~original ~child ~phase =
    let open Result.Let_syntax in
    let%bind _ = Session_ref.of_json (Session_ref.to_json child) in
    let parent = original.Receipt_query.parent.session in
    let%bind () = validate_phase ~original ~child phase in
    if
      Id.Server.equal (Session_ref.server_id parent) (Session_ref.server_id child)
      && not (Session_ref.equal parent child)
    then Ok { original; child; phase }
    else invalid "fresh Run requires a different child session on the original host"
  ;;

  let phase_to_json = function
    | Reserved -> `Object [ "kind", `String "reserved" ]
    | Child_created -> `Object [ "kind", `String "child_created" ]
    | Run_admitted { admission; terminal } ->
      `Object
        ([ "kind", `String "run_admitted"; "admission", Run_receipt.to_json admission ]
         @ Option.to_list
             (Option.map terminal ~f:(fun r -> "terminal", Run_receipt.to_json r)))
  ;;

  let phase_of_json json =
    let open Result.Let_syntax in
    of_domain
      json
      [ "reserved", `Reserved
      ; "child_created", `Child_created
      ; "run_admitted", `Run_admitted
      ]
      (fun kind fields ->
         match kind with
         | `Reserved ->
           let%map () = J.check_allowed_fields fields ~allowed:[ "kind" ] in
           Reserved
         | `Child_created ->
           let%map () = J.check_allowed_fields fields ~allowed:[ "kind" ] in
           Child_created
         | `Run_admitted ->
           let%bind () =
             J.check_allowed_fields fields ~allowed:[ "kind"; "admission"; "terminal" ]
           in
           let%bind admission = J.required_as fields "admission" Run_receipt.of_json in
           let%map terminal = J.optional_as fields "terminal" Run_receipt.of_json in
           Run_admitted { admission; terminal })
  ;;

  let to_json t =
    `Object
      [ "original", Receipt_query.to_json t.original
      ; "child", Session_ref.to_json t.child
      ; "phase", phase_to_json t.phase
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = fields json [ "original"; "child"; "phase" ] in
    let%bind original = J.required_as fields "original" Receipt_query.of_json in
    let%bind child = J.required_as fields "child" Session_ref.of_json in
    let%bind phase = J.required_as fields "phase" phase_of_json in
    create ~original ~child ~phase
  ;;
end

module Query = struct
  type t =
    | Offers of Parent.t
    | Receipt of Receipt_query.t

  let parent = function
    | Offers parent -> parent
    | Receipt query -> query.parent
  ;;

  let to_json = function
    | Offers parent ->
      `Object [ "kind", `String "offers"; "parent", Parent.to_json parent ]
    | Receipt query ->
      `Object [ "kind", `String "receipt"; "original", Receipt_query.to_json query ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    of_domain
      json
      [ "offers", `Offers; "receipt", `Receipt ]
      (fun kind fields ->
         match kind with
         | `Offers ->
           let%bind () = J.check_allowed_fields fields ~allowed:[ "kind"; "parent" ] in
           let%map parent = J.required_as fields "parent" Parent.of_json in
           Offers parent
         | `Receipt ->
           let%bind () = J.check_allowed_fields fields ~allowed:[ "kind"; "original" ] in
           let%map original = J.required_as fields "original" Receipt_query.of_json in
           Receipt original)
  ;;
end

module Observation = struct
  type t =
    | Offers of Offer.t list
    | Receipt of Receipt.t option

  let to_json = function
    | Offers offers ->
      `Object
        [ "kind", `String "offers"; "offers", `Array (List.map offers ~f:Offer.to_json) ]
    | Receipt found ->
      `Object
        [ "kind", `String "receipt"
        ; "receipt", Option.value_map found ~default:`Null ~f:Receipt.to_json
        ]
  ;;

  let offers_of_json = function
    | `Array offers as json when List.length offers <= max_offers ->
      J.list Offer.of_json json
    | _ -> invalid "invalid bounded list of fresh Run offers"
  ;;

  let of_json json =
    let open Result.Let_syntax in
    of_domain
      json
      [ "offers", `Offers; "receipt", `Receipt ]
      (fun kind fields ->
         match kind with
         | `Offers ->
           let%bind () = J.check_allowed_fields fields ~allowed:[ "kind"; "offers" ] in
           let%map offers = J.required_as fields "offers" offers_of_json in
           Offers offers
         | `Receipt ->
           let%bind () = J.check_allowed_fields fields ~allowed:[ "kind"; "receipt" ] in
           let%bind receipt = J.required fields "receipt" in
           (match receipt with
            | `Null -> Ok (Receipt None)
            | some ->
              let%map receipt = Receipt.of_json some in
              Receipt (Some receipt)))
  ;;
end

module Outcome = struct
  type t =
    | Admitted of Receipt.t
    | Partial of Receipt.t * Error.t
    | Rejected of Error.t
    | Uncertain of Error.t

  let to_json = function
    | Admitted receipt ->
      `Object [ "kind", `String "admitted"; "receipt", Receipt.to_json receipt ]
    | Partial (receipt, error) ->
      `Object
        [ "kind", `String "partial"
        ; "receipt", Receipt.to_json receipt
        ; "error", Error.to_json error
        ]
    | Rejected error ->
      `Object [ "kind", `String "rejected"; "error", Error.to_json error ]
    | Uncertain error ->
      `Object [ "kind", `String "uncertain"; "error", Error.to_json error ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    of_domain
      json
      [ "admitted", `Admitted
      ; "partial", `Partial
      ; "rejected", `Rejected
      ; "uncertain", `Uncertain
      ]
      (fun kind fields ->
         match kind with
         | `Admitted ->
           let%bind () = J.check_allowed_fields fields ~allowed:[ "kind"; "receipt" ] in
           let%bind receipt = J.required_as fields "receipt" Receipt.of_json in
           (match receipt.phase with
            | Run_admitted _ -> Ok (Admitted receipt)
            | Reserved | Child_created -> invalid "fresh Run admission has no Run receipt")
         | `Partial ->
           let%bind () =
             J.check_allowed_fields fields ~allowed:[ "kind"; "receipt"; "error" ]
           in
           let%bind receipt = J.required_as fields "receipt" Receipt.of_json in
           let%bind error = J.required_as fields "error" Error.of_json in
           (match receipt.phase with
            | Reserved | Child_created -> Ok (Partial (receipt, error))
            | Run_admitted _ ->
              invalid "partial fresh Run already has an admitted receipt")
         | `Rejected ->
           let%bind () = J.check_allowed_fields fields ~allowed:[ "kind"; "error" ] in
           let%map error = J.required_as fields "error" Error.of_json in
           Rejected error
         | `Uncertain ->
           let%bind () = J.check_allowed_fields fields ~allowed:[ "kind"; "error" ] in
           let%map error = J.required_as fields "error" Error.of_json in
           Uncertain error)
  ;;
end
