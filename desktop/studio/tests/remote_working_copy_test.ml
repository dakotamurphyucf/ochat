open! Core
module P = Agent_protocol
module C = Agent_client
module Files = Studio_workspace_files.Workspace_files
module Saved = Studio_workspace_files.Workspace_saved_capture
module Copy = Studio_remote_working_copy.Remote_working_copy
module Workspace = Copy.Workspace

let remote_ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let local_ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : Files.Error.t)]
;;

let require condition message = if not condition then failwith message
let copy_name name = Files.Copy_name.create name |> Or_error.ok_exn
let member path = Source.Portable_path.create path |> Or_error.ok_exn

let%expect_test "real captured Project is installed independently on the local filesystem"
  =
  Eio_main.run (fun env ->
    let fixture =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-remote-working-copy-XXXXXX")
    in
    let path = Eio.Path.(env#fs / fixture) in
    let helper = "src/nested/other.chatml" in
    let nested = "let original = \"π\"\r\n" in
    let project_declaration =
      String.substr_replace_first
        Testing_fixture.project
        ~pattern:{|["src"]|}
        ~with_:{|["src","src/nested"]|}
    in
    Fun.protect
      ~finally:(fun () -> Eio.Path.rmtree path)
      (fun () ->
         Eio.Switch.run (fun sw ->
           Testing_fixture.with_host
             ~project_declaration
             ~additional_sources:[ helper, nested ]
             ~sw
             ~env
             ~root:fixture
             ~live:false
             (fun host ->
                Testing_fixture.with_connection host (fun connection ->
                  let workspace = Workspace.create connection |> remote_ok in
                  let root = List.hd_exn (Workspace.roots workspace |> remote_ok) in
                  let project =
                    Workspace.read_project workspace ~root ~member:"testing.project.json"
                    |> remote_ok
                  in
                  let capture =
                    Workspace.open_project
                      workspace
                      project
                      ~dependency_roots:[]
                      ~target:(Entry "main")
                      ~environment:None
                    |> remote_ok
                  in
                  let still_selected = Fn.const true in
                  let check_approval = ref (fun () -> Ok ()) in
                  let authorize () = !check_approval () in
                  let plan =
                    Copy.prepare workspace capture ~still_selected ~authorize |> remote_ok
                  in
                  let provenance = Copy.provenance plan in
                  let initialized =
                    C.Connection.initialization connection |> Option.value_exn
                  in
                  let expected = Copy.Provenance.capture provenance in
                  require
                    (P.Id.Server.equal initialized.server_id expected.host)
                    "provenance follows the initialized physical server";
                  print_s
                    [%sexp
                      (Copy.members plan |> List.map ~f:Source.Portable_path.to_string
                       : string list)];
                  let dest = Eio.Path.(path / "destination") in
                  Eio.Path.mkdir ~perm:0o700 dest;
                  let dir = Eio.Path.open_dir ~sw dest in
                  let destination = Files.create dir ~max_bytes:262_144 |> local_ok in
                  let local =
                    match
                      Copy.install
                        plan
                        ~sw
                        ~destination
                        ~name:(copy_name "Review")
                        ~still_reviewed:(Fn.const true)
                    with
                    | Ok local -> local
                    | Error (Remote error) -> remote_ok (Error error)
                    | Error (Local error) -> local_ok (Error error)
                  in
                  let nested_path = member helper in
                  let before = Files.observe local nested_path |> local_ok in
                  require
                    (String.equal nested (Files.Observation.contents before))
                    "exact nested source";
                  let after =
                    Files.replace local ~expected:before ~contents:"let changed = 2\n"
                    |> local_ok
                  in
                  print_endline (String.strip (Files.Observation.contents after));
                  require
                    (String.equal
                       (Eio.Path.load Eio.Path.(path / ("project/" ^ helper)))
                       nested)
                    "ordinary local Save leaves the host bytes alone";
                  let manifest = Copy.Provenance.declaration provenance in
                  let project =
                    Result.ok_or_failwith (Saved.read_project local manifest)
                  in
                  let saved =
                    Saved.capture local project ~entry:(Some "main") ~environment:None
                    |> Result.ok_or_failwith
                  in
                  require
                    (List.length (Saved.members saved) = List.length (Copy.members plan))
                    "the same complete local inventory remains eligible for saved capture";
                  let validations = ref 0 in
                  (check_approval
                   := fun () ->
                        incr validations;
                        if Int.equal !validations (List.length (Copy.members plan) + 1)
                        then Workspace.close_capture workspace capture
                        else Ok ());
                  (match
                     Copy.install
                       plan
                       ~sw
                       ~destination
                       ~name:(copy_name "Retired")
                       ~still_reviewed:(Fn.const true)
                   with
                   | Error (Remote error) -> print_s [%sexp (error.code : P.Error.code)]
                   | Ok _ | Error (Local _) ->
                     failwith "retired capture installation was not fenced");
                  print_s [%sexp (Eio.Path.read_dir dir : string list)])))));
  [%expect
    {|
    (src/main.chatml src/nested/other.chatml testing.project.json)
    let changed = 2
    Conflict
    (Review)
    |}]
;;
