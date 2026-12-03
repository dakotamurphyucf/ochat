open! Core
module C = Agent_client
module P = Agent_protocol
module B = P.Authoring_bundle.Bundle
module S = Agent_server
module Files = Studio_workspace_files.Workspace_files
module Saved = Studio_workspace_files.Workspace_saved_capture
module Publication = Studio_publication

let remote_ok = Testing_fixture.ok

let initialize connection =
  ignore
    (C.Session_handle.initialize_with_features
       connection
       ~implementation_name:"Studio publication custody fixture"
       ~implementation_version:"1"
       ~features:[ P.Authoring.Features.core; P.Authoring.Features.bundle ]
     |> remote_ok
     : P.Initialize.Response.t)
;;

let require_denial result =
  match result with
  | Error error when P.Error.equal_code error.P.Error.code Permission_denied -> ()
  | Error error -> raise_s [%sexp (error : P.Error.t)]
  | Ok () -> failwith "the remote receipt was released without current authority"
;;

let require_unknown publication =
  match Publication.state publication with
  | Outcome_unknown _ -> ()
  | _ -> failwith "a withheld reply released original publication custody"
;;

let exercise ~sw ~env ~root host =
  let project_root = Eio.Path.(Eio.Stdenv.fs env / root / "project") in
  let files =
    Files.create (Eio.Path.open_dir ~sw project_root) ~max_bytes:262_144
    |> Result.map_error ~f:(fun error -> [%sexp (error : Files.Error.t)])
    |> Result.map_error ~f:Sexp.to_string_hum
    |> Result.ok_or_failwith
  in
  let declaration =
    Source.Portable_path.create "testing.project.json" |> Or_error.ok_exn
  in
  let project = Saved.read_project files declaration |> Result.ok_or_failwith in
  let saved =
    Studio_portable_project.capture
      files
      project
      ~entry:"main"
      ~environment:None
      ~clock:(Eio.Stdenv.mono_clock env)
    |> Result.ok_or_failwith
  in
  let begin_key = P.Idempotency_key.of_string "publication-custody-begin" |> remote_ok in
  let commit_key =
    P.Idempotency_key.of_string "publication-custody-commit" |> remote_ok
  in
  let authority_error =
    P.Error.create Permission_denied ~message:"Approval expired" ~retryable:false ()
  in
  let permitted = ref true in
  let authorize () = if !permitted then Ok () else Error authority_error in
  let begun = ref None in
  let published = ref None in
  let begin_calls = ref 0 in
  let commit_calls = ref 0 in
  let actual = S.Embedded.connect_host host |> remote_ok in
  let request command =
    let result = C.Connection.request actual command in
    let reply =
      match result with
      | Ok (P.Public.Result.Non_history response) ->
        Some (P.Public.Result.Non_history.value response)
      | _ -> None
    in
    match command, reply with
    | P.Command.Authoring (Bundle_begin request), Some (Authoring (Bundle_begin response))
      ->
      incr begin_calls;
      assert (P.Idempotency_key.equal begin_key request.idempotency_key);
      begun := Some (B.Begin.upload_id response);
      (* The real daemon admitted Begin. A transport-side final authorization
         check can redact that committed receipt before this client receives it. *)
      Error authority_error
    | Authoring (Bundle_commit request), Some (Authoring (Bundle_commit response)) ->
      incr commit_calls;
      assert (P.Idempotency_key.equal commit_key request.idempotency_key);
      assert (P.Id.Authoring_upload.equal request.upload_id (Option.value_exn !begun));
      (match B.Commit.outcome response with
       | Published receipt -> published := Some receipt
       | _ -> failwith "expected real published receipt");
      permitted := false;
      result
    | _ -> result
  in
  let connection =
    C.Transport.create
      ~request
      ~next_notification:(fun () -> C.Connection.next_notification actual)
      ~close:(fun () -> C.Connection.close actual)
    |> C.Connection.create
  in
  let observe_status publication =
    let connection = S.Embedded.connect_host host |> remote_ok in
    Exn.protect
      ~finally:(fun () -> C.Connection.close connection)
      ~f:(fun () ->
        initialize connection;
        Publication.check publication ~connection ~authorize |> remote_ok)
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close connection)
    ~f:(fun () ->
      initialize connection;
      let publication =
        Publication.prepare saved ~connection ~parent:Independent ~begin_key ~commit_key
        |> remote_ok
      in
      Publication.publish publication ~connection ~authorize |> require_denial;
      require_unknown publication;
      observe_status publication;
      (match Publication.state publication with
       | Observed (Staging _) -> ()
       | _ -> failwith "fresh lookup did not observe the original upload");
      Publication.resume publication ~connection ~authorize |> require_denial;
      require_unknown publication;
      permitted := true;
      observe_status publication;
      (match Publication.state publication with
       | Observed (Published receipt) ->
         assert (B.Receipt.equal receipt (Option.value_exn !published));
         assert (
           Chatml_source.Digest.equal
             (B.Receipt.manifest_fingerprint receipt)
             (Publication.fingerprint publication))
       | _ -> failwith "fresh status did not return the exact published receipt");
      printf "begin=%d commit=%d original receipt recovered\n" !begin_calls !commit_calls)
;;

let%expect_test "publication preserves custody when final authority hides real receipts" =
  Eio_main.run (fun env ->
    let root =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-publication-XXXXXX")
    in
    Fun.protect
      ~finally:(fun () -> Eio.Path.rmtree Eio.Path.(Eio.Stdenv.fs env / root))
      (fun () ->
         Eio.Switch.run (fun sw ->
           Testing_fixture.with_host
             ~bundle:true
             ~sw
             ~env
             ~root
             ~live:false
             (exercise ~sw ~env ~root))));
  [%expect {| begin=1 commit=1 original receipt recovered |}]
;;
