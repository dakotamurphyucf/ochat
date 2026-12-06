open! Core

let invalid message =
  Agent_protocol.Error.create Invalid_request ~message ~retryable:false ()
;;

let same_blob
      (left : Agent_protocol.Blob.Metadata.t)
      (right : Agent_protocol.Blob.Metadata.t)
  =
  Agent_protocol.Id.Blob.compare left.id right.id = 0
  && Agent_protocol.Blob.equal_kind left.kind right.kind
  && String.equal left.media_type right.media_type
  && Int64.equal left.byte_length right.byte_length
  && String.Caseless.equal left.digest right.digest
  && Option.equal String.equal left.display_name right.display_name
;;

let request connection ~session_id ~attachment_id ~blob_id ~offset =
  let request =
    Agent_protocol.Blob.Read_request.
      { session_id; attachment_id; blob_id; offset; max_bytes = max_chunk_bytes }
  in
  match Connection.request_without_history connection (Blob_read request) with
  | Ok (Blob_read chunk) -> Ok chunk
  | Ok _ -> Error (invalid "unexpected blob.read result")
  | Error _ as failure -> failure
;;

let decode chunk =
  Base64.decode chunk.Agent_protocol.Blob.Chunk.data_base64
  |> Result.map_error ~f:(fun _ -> invalid "blob.read returned invalid base64")
;;

let validate_chunk expected offset chunk data =
  if not (same_blob expected chunk.Agent_protocol.Blob.Chunk.blob)
  then Error (invalid "blob.read metadata changed during download")
  else if not (Int64.equal chunk.offset offset)
  then Error (invalid "blob.read returned a discontinuous offset")
  else if String.is_empty data && not chunk.eof
  then Error (invalid "blob.read made no progress before end of file")
  else if not (Int64.equal chunk.next_offset Int64.(offset + of_int (String.length data)))
  then Error (invalid "blob.read returned an inconsistent next offset")
  else if Int64.(chunk.next_offset > expected.byte_length)
  then Error (invalid "blob.read exceeded the advertised byte length")
  else if String.length data > Agent_protocol.Blob.Read_request.max_chunk_bytes
  then Error (invalid "blob.read exceeded the requested chunk bound")
  else Ok ()
;;

let validate_complete (blob : Agent_protocol.Blob.Metadata.t) next_offset digest =
  let actual = Digestif.SHA256.(get digest |> to_hex) in
  if not (Int64.equal next_offset blob.byte_length)
  then Error (invalid "blob download ended at the wrong byte length")
  else if not (String.Caseless.equal actual blob.digest)
  then Error (invalid "blob download digest does not match metadata")
  else Ok ()
;;

let download
      ~connection
      ~session_id
      ~attachment_id
      ~(blob : Agent_protocol.Blob.Metadata.t)
      ~output
  =
  let rec loop offset digest =
    let open Result.Let_syntax in
    let%bind chunk =
      request connection ~session_id ~attachment_id ~blob_id:blob.id ~offset
    in
    let%bind data = decode chunk in
    let%bind () = validate_chunk blob offset chunk data in
    Eio.Flow.copy_string data output;
    let digest = Digestif.SHA256.feed_string digest data in
    if chunk.eof
    then validate_complete blob chunk.next_offset digest
    else loop chunk.next_offset digest
  in
  loop Int64.zero Digestif.SHA256.empty
;;

let install ~path ~download ~create_parent ~publish =
  try
    let open Or_error.Let_syntax in
    let parent, _ = Eio.Path.split path |> Option.value_exn in
    if create_parent then Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 parent;
    let nonce = Agent_protocol.Id.Transaction.(create () |> to_string) in
    let temporary = Eio.Path.(parent / (".ochat-part-" ^ nonce)) in
    let owned = ref false in
    Exn.protect
      ~finally:(fun () ->
        if !owned
        then
          Eio.Cancel.protect (fun () ->
            ignore (Option.try_with (fun () -> Eio.Path.unlink temporary) : unit option)))
      ~f:(fun () ->
        let%bind () =
          Eio.Switch.run (fun sw ->
            let output = Eio.Path.open_out ~sw ~create:(`Exclusive 0o600) temporary in
            owned := true;
            let%map () =
              download (output :> Eio.Flow.sink_ty Eio.Resource.t)
              |> Result.map_error ~f:(fun error ->
                Error.of_string error.Agent_protocol.Error.message)
            in
            Eio.File.sync output)
        in
        let%map () = publish ~temporary ~path in
        owned := false)
  with
  | Eio.Cancel.Cancelled _ as exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    Stdlib.Printexc.raise_with_backtrace exn backtrace
  | exn -> Error (Error.of_exn exn)
;;

let install_atomic ~path ~download =
  install ~path ~download ~create_parent:true ~publish:(fun ~temporary ~path ->
    Eio.Path.rename temporary path;
    Ok ())
;;

let install_atomic_guarded ~path ~download ~publish =
  install ~path ~download ~create_parent:false ~publish
;;
