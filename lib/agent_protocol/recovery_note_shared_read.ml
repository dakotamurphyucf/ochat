open! Core
module Share = Recovery_note_share_control
module J = Json_codec
module W = Recovery_wire

let feature = "recovery.note_shared_read"
let method_name = "session.recovery.notes.read_shared"
let max_request_bytes = 4096
let max_reply_bytes = (6 * Recovery_note_read.max_note_bytes) + max_request_bytes

let unavailable () =
  Protocol_error.create
    Permission_denied
    ~message:"shared recovery note is unavailable"
    ~retryable:false
    ()
;;

module Request = struct
  type t =
    { recipient : Share.Source.t
    ; reference : Share.Reference.t
    }

  let equal t other =
    let left, right = t.recipient, other.recipient in
    Session_ref.equal left.session right.session
    && Id.Attachment.equal left.attachment_id right.attachment_id
    && Int.equal left.expected_generation right.expected_generation
    && Share.Reference.equal t.reference other.reference
  ;;

  let to_json t =
    `Object
      [ "recipient", Share.Source.to_json t.recipient
      ; "reference", Share.Reference.to_json t.reference
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let limits = W.limits ~max_bytes:max_request_bytes ~max_fields:32 ~max_nodes:64 in
    let%bind _ = W.measure ~limits json in
    let%bind fields = W.fields json [ "recipient"; "reference" ] in
    let%bind recipient = J.required_as fields "recipient" Share.Source.of_json in
    let%map reference = J.required_as fields "reference" Share.Reference.of_json in
    { recipient; reference }
  ;;
end

module Reply = struct
  type t =
    { request : Request.t
    ; text : string
    }

  let create request text =
    let%map.Result () = Recovery_note_read.validate_text text in
    { request; text }
  ;;

  let to_json t = `Object [ "request", Request.to_json t.request; "text", `String t.text ]

  let of_json json =
    let open Result.Let_syntax in
    let limits = W.limits ~max_bytes:max_reply_bytes ~max_fields:40 ~max_nodes:80 in
    let%bind _ = W.measure ~limits json in
    let%bind fields = W.fields json [ "request"; "text" ] in
    let%bind request = J.required_as fields "request" Request.of_json in
    let%bind text = J.required_as fields "text" J.string in
    create request text
  ;;

  let validate t ~request =
    if Request.equal t.request request
    then Ok ()
    else
      Error
        (Protocol_error.invalid_request "shared recovery note reply changed selection")
  ;;
end
