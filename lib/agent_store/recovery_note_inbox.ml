open! Core
module P = Agent_protocol
module Wire = P.Recovery_note_delivery_control
module J = P.Json_codec

let basename = "recovery-note-inbox.json"
let max_bytes = 32 * 1024

let same_reference a b =
  Wire.Share.Reference.equal a.Wire.Received.reference b.Wire.Received.reference
;;

let active ~now row = P.Timestamp.compare row.Wire.Received.expires_at now > 0
let encoding_error _ = Store_error.Corrupt "invalid private recovery note inbox"

let decode bytes =
  let open Result.Let_syntax in
  let decode =
    let%bind value =
      Result.try_with (fun () -> Jsonaf.of_string bytes)
      |> Result.map_error ~f:(fun _ ->
        P.Error.invalid_request "invalid private recovery note inbox encoding")
    in
    let%bind fields = J.fields value in
    let%bind () =
      J.check_allowed_fields fields ~allowed:[ "version"; "recipient"; "records" ]
    in
    let%bind _ = J.required_as fields "version" (J.bounded_int ~min:1 ~max:1) in
    let%bind owner = J.required_as fields "recipient" Wire.Recipient.of_json in
    let%bind rows = J.required_as fields "records" (J.list Wire.Received.of_json) in
    let%map () =
      let recipient = Wire.Recipient.session owner in
      let valid_row row =
        let source = Wire.Share.Reference.source row.Wire.Received.reference in
        P.Id.Server.equal
          (P.Session_ref.server_id source)
          (P.Session_ref.server_id recipient)
        && not (P.Session_ref.equal source recipient)
      in
      let routes = List.map rows ~f:(fun row -> row.Wire.Received.reference) in
      if
        List.length rows <= Wire.max_received
        && List.for_all rows ~f:valid_row
        && not (List.contains_dup routes ~compare:Wire.Share.Reference.compare)
      then Ok ()
      else Error (P.Error.invalid_request "invalid private recovery note inbox rows")
    in
    owner, rows
  in
  Result.map_error decode ~f:encoding_error
;;

let read directory ~recipient =
  match Durable_file.load_bounded_in ~directory ~basename ~max_bytes with
  | Ok bytes ->
    let%map.Result owner, rows = decode bytes in
    if Wire.Recipient.equal owner recipient then rows else []
  | Error (Store_error.Missing _) -> Ok []
  | Error error -> Error error
;;

let with_directory ~env directory ~f =
  Eio.Switch.run (fun sw ->
    let path = Eio.Path.(Eio.Stdenv.fs env / directory) in
    match Eio.Path.open_dir ~sw path with
    | owned -> f owned
    | exception ((Eio.Io _ | Core_unix.Unix_error _) as exn) ->
      Error
        (Store_error.of_exn
           ~operation:"open recovery note inbox owner"
           ~path:directory
           exn))
;;

let list_in_directory ~env ~directory ~recipient ~now =
  with_directory ~env directory ~f:(fun directory ->
    let%map.Result rows = read directory ~recipient in
    List.filter rows ~f:(active ~now))
;;

let stage_in_directory ~env ~directory ~recipient ~now ~discard row =
  let unavailable error =
    Result.map_error error ~f:(fun _ ->
      P.Error.create
        Persistence_error
        ~message:"private recovery note inbox is unavailable"
        ~retryable:true
        ())
  in
  let capacity message =
    Error (P.Error.create Resource_limit ~message ~retryable:true ())
  in
  with_directory ~env directory ~f:(fun directory ->
    Ok
      (let open Result.Let_syntax in
       let%bind rows = read directory ~recipient |> unavailable in
       let rows =
         List.filter rows ~f:(fun old ->
           (not (same_reference old row)) && active ~now old)
       in
       let rows =
         if List.length rows < Wire.max_received
         then rows
         else List.filter rows ~f:(fun old -> not (discard old))
       in
       if List.length rows >= Wire.max_received
       then capacity "private recovery note inbox is full"
       else (
         let bytes =
           Jsonaf.to_string
             (`Object
                 [ "version", `Number "1"
                 ; "recipient", Wire.Recipient.to_json recipient
                 ; "records", `Array (List.map (row :: rows) ~f:Wire.Received.to_json)
                 ])
         in
         if String.length bytes > max_bytes
         then capacity "private recovery note inbox exceeds its limit"
         else
           Durable_file.replace_in
             ~directory
             ~durability:Flush_file_and_directory
             ~basename
             bytes
           |> unavailable)))
  |> unavailable
  |> Result.join
;;

type stage_error =
  | Unavailable
  | Rejected of P.Error.t

let with_recipient store ~handle ~recipient ~f =
  let session = Wire.Recipient.session recipient in
  if
    P.Id.Server.equal (P.Session_ref.server_id session) (Session_store.server_id store)
    && P.Id.Session.equal
         (P.Session_ref.session_id session)
         (Session_store.Handle.session_id handle)
  then
    Session_store.with_recovery_assets store ~handle ~f:(fun ~env ->
      f ~env ~directory:(Session_store.Handle.directory handle))
  else
    Error (Store_error.Corrupt "private routing recipient differs from its store handle")
;;

let list store ~handle ~recipient ~now =
  with_recipient store ~handle ~recipient ~f:(fun ~env ~directory ->
    list_in_directory ~env ~directory ~recipient ~now)
;;

let stage store ~handle ~recipient ~now ~discard row =
  match
    with_recipient store ~handle ~recipient ~f:(fun ~env ~directory ->
      Ok (stage_in_directory ~env ~directory ~recipient ~now ~discard row))
  with
  | Error _ -> Error Unavailable
  | Ok result -> Result.map_error result ~f:(fun error -> Rejected error)
;;
