open! Core
module Profile = Agent_transport_client.Connection_profile
module P = Agent_protocol

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let expect_failure result code =
  match result with
  | Error (error : P.Error.t) ->
    [%test_eq: P.Error.code] error.code code;
    assert (not error.retryable)
  | Ok _ -> failwith "unexpected profile success"
;;

let profile ~pin ~reference =
  Profile.create
    ~home:None
    ~name:"pinned"
    ~endpoint:"https://fixture.invalid"
    ~expected_server:(Some pin)
    ~daemon_credential_file:(Some reference)
  |> ok
;;

let encode t = Profile.to_document t |> ok |> Document_schema.Document.to_string

let%expect_test "profile replacement is private, bounded and keeps the server pin" =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let suffix = P.Id.Transaction.create () |> P.Id.Transaction.to_string in
    let root = Eio.Path.(Eio.Stdenv.fs env / "/tmp" / ("ochat-profile-" ^ suffix)) in
    Eio.Path.mkdir ~perm:0o700 root;
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree root)
      ~f:(fun () ->
        let file = Eio.Path.(root / "profile") in
        let path = Eio.Path.native_exn file in
        let pin = P.Id.Server.of_string "srv_selected" |> ok in
        let initial = profile ~pin ~reference:"x" in
        let sized bytes =
          profile
            ~pin
            ~reference:(String.make (bytes - String.length (encode initial) + 1) 'x')
        in
        expect_failure (Profile.load ~env ~path ~home:None) Persistence_error;
        Profile.save initial ~env ~path |> ok;
        let stat () = Eio.Path.stat ~follow:false file in
        let first = stat () in
        let limit = 65_536 in
        let exact = sized limit in
        Profile.save exact ~env ~path |> ok;
        assert (not (Int64.equal first.ino (stat ()).ino));
        assert ((stat ()).perm land 0o777 = 0o600);
        let restored = Profile.load ~env ~path ~home:None |> ok in
        assert (
          Option.equal P.Id.Server.equal (Profile.expected_server restored) (Some pin));
        assert (String.equal (encode restored) (encode exact));
        let oversized = sized (limit + 1) in
        expect_failure (Profile.save oversized ~env ~path) Invalid_request;
        let published = Eio.Path.load file in
        assert (String.equal published (encode exact));
        Eio.Path.save file ~create:(`Or_truncate 0o600) (encode oversized);
        expect_failure (Profile.load ~env ~path ~home:None) Persistence_error;
        print_s
          [%sexp
            { published_bytes = (String.length published : int)
            ; files = (Eio.Path.read_dir root : string list)
            }]));
  [%expect {| ((published_bytes 65536) (files (profile))) |}]
;;
