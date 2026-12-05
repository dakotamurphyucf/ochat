open! Core
module Storage = Private_storage

type t = string

let key_bytes = 32
let unavailable = Store_error.Corrupt "authoring root recovery identity is unavailable"

let load_or_create anchor =
  let open Result.Let_syntax in
  let storage_result result = Result.map_error result ~f:(fun _ -> unavailable) in
  let%bind component = Storage.Name.create "indexes" |> storage_result in
  let%bind filename =
    Storage.Name.create "authoring-root-recovery-key.v1" |> storage_result
  in
  let%bind durability_sentinel =
    Storage.Name.create "authoring-root-recovery-key.v1.sync" |> storage_result
  in
  Eio.Switch.run (fun sw ->
    let%bind directory =
      Storage.Directory.open_or_create ~sw ~anchor ~components:[ component ]
      |> storage_result
    in
    match Storage.Directory.read_bounded directory filename ~max_bytes:key_bytes with
    | Ok key when Bytes.length key = key_bytes ->
      let%map () =
        Storage.Directory.confirm_absent directory durability_sentinel |> storage_result
      in
      Bytes.to_string key
    | Error error when Storage.Error.equal_code (Storage.Error.code error) Missing ->
      Eio.Cancel.protect (fun () ->
        let key = Mirage_crypto_rng.generate key_bytes |> Bytes.of_string in
        let%map () =
          Storage.Directory.create_immutable directory filename key |> storage_result
        in
        Bytes.to_string key)
    | Ok _ | Error _ -> Error unavailable)
;;

let bind key ~server_id ~credential ~configured_root ~directory =
  let message =
    `Array
      [ `String "ochat.authoring.root-recovery.v1"
      ; Agent_protocol.Id.Server.to_json server_id
      ; `String (Chatml_source.Digest.to_hex credential)
      ; `String configured_root
      ; `String directory
      ]
    |> Jsonaf.to_string
  in
  Digestif.SHA256.(hmac_string ~key message |> to_hex)
  |> Chatml_source.Digest.of_hex
  |> Or_error.ok_exn
;;
