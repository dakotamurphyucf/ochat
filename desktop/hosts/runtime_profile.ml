open! Core
module Descriptor = Agent_transport_client.Connection_profile
module Protocol = Agent_protocol

module Account = struct
  type t =
    { principal : Protocol.Id.Principal.t
    ; authentication_kind : string
    }
  [@@deriving equal]

  let of_principal (principal : Protocol.Principal.t) =
    { principal = principal.id; authentication_kind = principal.authentication_kind }
  ;;
end

module Authority = struct
  type t =
    { server : Protocol.Id.Server.t
    ; account : Account.t
    }
  [@@deriving equal]

  let of_identity ~server ~principal =
    { server; account = Account.of_principal principal }
  ;;

  let of_initialize (initialized : Protocol.Initialize.Response.t) =
    of_identity ~server:initialized.server_id ~principal:initialized.principal
  ;;
end

type proposal =
  { descriptor : Descriptor.t
  ; authority : Authority.t
  }

type t =
  { proposal : proposal
  ; approval : string
  }

let validate_descriptor descriptor =
  let name = Descriptor.name descriptor in
  if
    String.length name > 192
    || String.Caseless.equal (String.strip name) "This Mac"
    || (not (Stdlib.String.is_valid_utf_8 name))
    || String.exists name ~f:(fun character ->
      let code = Char.to_int character in
      code < 32 || Int.equal code 127)
  then Error (Protocol.Error.invalid_request "Enter a different runtime profile name.")
  else if Descriptor.is_local_or_tls descriptor
  then Ok descriptor
  else
    Error
      (Protocol.Error.invalid_request
         "Use HTTPS or a literal loopback address for a desktop HTTP runtime.")
;;

let create_descriptor ~home ~name ~endpoint ~daemon_credential_file =
  Result.bind
    (Descriptor.create
       ~home
       ~name
       ~endpoint
       ~expected_server:None
       ~daemon_credential_file)
    ~f:validate_descriptor
;;

let confirm descriptor ~(authority : Authority.t) =
  let%bind.Result descriptor = validate_descriptor descriptor in
  if
    Option.for_all
      (Descriptor.expected_server descriptor)
      ~f:(Protocol.Id.Server.equal authority.server)
  then Ok { descriptor; authority }
  else Error (Protocol.Error.invalid_request "the paired server differs from the profile")
;;

let approve proposal ~env =
  let reader = Eio.Buf_read.of_flow (Eio.Stdenv.secure_random env) ~max_size:16 in
  let random = Eio.Buf_read.take 16 reader in
  let approval =
    String.to_list random
    |> List.map ~f:(fun byte -> Printf.sprintf "%02x" (Char.to_int byte))
    |> String.concat
  in
  { proposal; approval }
;;

let descriptor t = t.proposal.descriptor
let authority t = t.proposal.authority
let name t = Descriptor.name (descriptor t)

type mismatch =
  | Server_changed of
      { expected : Protocol.Id.Server.t
      ; received : Protocol.Id.Server.t
      }
  | Account_changed of
      { expected : Account.t
      ; received : Account.t
      }

type 'a verification =
  | Verified of 'a
  | Mismatch of mismatch

let check ~(expected : Authority.t) (received : Authority.t) =
  if not (Protocol.Id.Server.equal expected.server received.server)
  then Some (Server_changed { expected = expected.server; received = received.server })
  else if not (Account.equal expected.account received.account)
  then Some (Account_changed { expected = expected.account; received = received.account })
  else None
;;

let superseded () =
  Protocol.Error.create
    Interrupted
    ~message:"the selected runtime changed"
    ~retryable:false
    ()
;;

let close (opened : Descriptor.initialized_connection) =
  Eio.Cancel.protect (fun () -> Agent_client.Connection.close opened.connection)
;;

let open_checked
      descriptor
      ~sw
      ~env
      ~expected
      ~still_current
      ~recheck
      ~probe_only
      ~notification_capacity
      ?max_inbound_event_bytes
      ~features
      ()
  =
  let open Result.Let_syntax in
  let admit () =
    if not (still_current ())
    then Error (superseded ())
    else (
      let%bind () = recheck () in
      if still_current () then Ok () else Error (superseded ()))
  in
  let%bind descriptor = validate_descriptor descriptor in
  let result =
    Descriptor.connect_checked
      descriptor
      ~sw
      ~env
      ~notification_capacity
      ~probe_only
      ?max_inbound_event_bytes
      ~admit
      ~features
      ()
  in
  match result with
  | Error error ->
    let%bind () = admit () in
    Error error
  | Ok (Different_server { expected; received }) ->
    let%map () = admit () in
    Mismatch (Server_changed { expected; received })
  | Ok (Connected opened) ->
    let transferred = ref false in
    Exn.protect
      ~finally:(fun () -> if not !transferred then close opened)
      ~f:(fun () ->
        let%bind () = admit () in
        if not (still_current ())
        then Error (superseded ())
        else (
          let received = Authority.of_initialize opened.initialized in
          match Option.bind expected ~f:(fun expected -> check ~expected received) with
          | Some mismatch -> Ok (Mismatch mismatch)
          | None ->
            transferred := true;
            Ok (Verified opened)))
;;

let probe descriptor ~sw ~env ~still_current ?(recheck = fun () -> Ok ()) ?expected () =
  let%bind.Result result =
    open_checked
      descriptor
      ~sw
      ~env
      ~expected
      ~still_current
      ~recheck
      ~probe_only:true
      ~notification_capacity:1
      ~features:[]
      ()
  in
  match result with
  | Mismatch mismatch -> Ok (Mismatch mismatch)
  | Verified opened ->
    close opened;
    if not (still_current ())
    then Error (superseded ())
    else (
      let%bind.Result () = recheck () in
      if still_current () then Ok (Verified opened.initialized) else Error (superseded ()))
;;

let connect
      t
      ~sw
      ~env
      ~still_current
      ~recheck
      ~notification_capacity
      ?max_inbound_event_bytes
      ~features
      ()
  =
  open_checked
    (descriptor t)
    ~sw
    ~env
    ~expected:(Some (authority t))
    ~still_current
    ~recheck
    ~probe_only:false
    ~notification_capacity
    ?max_inbound_event_bytes
    ~features
    ()
;;

let to_json t =
  let%map.Result document = Descriptor.to_document (descriptor t) in
  let authority = authority t in
  `Object
    [ "descriptor", Document_schema.Document.json document
    ; "approval", `String t.approval
    ; "server", Protocol.Id.Server.to_json authority.server
    ; "principal", Protocol.Id.Principal.to_json authority.account.principal
    ; "authentication_kind", `String authority.account.authentication_kind
    ]
;;

let of_json ~home json =
  let open Result.Let_syntax in
  let module J = Protocol.Json_codec in
  let%bind fields = J.fields json in
  let%bind descriptor = J.required fields "descriptor" in
  let%bind descriptor =
    Document_schema.Document.inspect ~limits:Document_schema.Limits.default descriptor
    |> Result.map_error ~f:(fun _ ->
      Protocol.Error.invalid_request "invalid runtime profile descriptor")
  in
  let%bind descriptor = Descriptor.of_document ~home descriptor in
  let%bind server = J.required_as fields "server" Protocol.Id.Server.of_json in
  let%bind id = J.required_as fields "principal" Protocol.Id.Principal.of_json in
  let%bind authentication_kind = J.required_as fields "authentication_kind" J.string in
  let%bind principal =
    Protocol.Principal.create
      ~id
      ~authentication_kind
      ~scopes:Protocol.Scope.Set.empty
      ~attributes:[]
  in
  let%bind proposal =
    confirm descriptor ~authority:{ server; account = Account.of_principal principal }
  in
  let%bind approval = J.required_as fields "approval" J.string in
  if
    Int.equal (String.length approval) 32
    && String.for_all approval ~f:(function
      | '0' .. '9' | 'a' .. 'f' -> true
      | _ -> false)
  then Ok { proposal; approval }
  else Error (Protocol.Error.invalid_request "invalid runtime approval identity")
;;

let same_approval left right =
  if not (String.equal left.approval right.approval)
  then Ok false
  else (
    let canonical t = Result.bind (to_json t) ~f:Protocol.Json_codec.canonical_string in
    let open Result.Let_syntax in
    let%bind left = canonical left in
    let%map right = canonical right in
    String.equal left right)
;;
