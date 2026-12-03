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

module Captured = Chatml_source
module Bundle = P.Authoring_bundle.Bundle
module Portable = Studio_portable_project
module Validate = Chatml_authoring_bundle_project

let portable_root_declaration =
  {|{"schema_version":1,"namespace":"portable-root","source_dirs":["src"],"dependencies":{"dep":{"source":{"kind":"local","path":"packages/utility"},"project":"manifests/child.project.json"}},"default_environment":"default","environments":{"default":{"modules":{"Imported":"dep.Util"}}},"entries":{"main":{"source":"src/main.chatml","target":"one_off_v1"}}}|}
;;

let portable_child_declaration =
  {|{"schema_version":1,"namespace":"portable-util","source_dirs":["src"],"dependencies":{"shared":{"source":{"kind":"local","path":"../common"},"project":"shared.project.json"}},"default_environment":"default","environments":{"default":{"modules":{"Shared":"shared.Common"}}}}|}
;;

let portable_shared_declaration =
  {|{"schema_version":1,"namespace":"portable-shared","source_dirs":["src"],"default_environment":"default","environments":{"default":{"modules":{}}}}|}
;;

let portable_root_source = "let main input = Task.pure(Imported.value)\n"
let portable_util_source = "let value = Shared.value\n"
let portable_util_path = "packages/utility/src/util.chatml"

let recapture ~local ~declaration ~clock =
  let project = Saved.read_project local declaration |> Result.ok_or_failwith in
  let saved =
    Portable.capture local project ~entry:"main" ~environment:None ~clock
    |> Result.ok_or_failwith
  in
  let manifest = Portable.manifest saved |> remote_ok in
  let limits =
    Validate.Limits.create
      ~max_work_steps:2_000_000
      ~max_retained_input_bytes:(8 * 1024 * 1024)
      ~document:Document_schema.Limits.default
    |> Or_error.ok_exn
  in
  let checkpoint = Eio.Fiber.check in
  let attempt =
    match
      Validate.Attempt.admit manifest ~sources:(Saved.members saved) ~limits ~checkpoint
    with
    | Ok attempt -> attempt
    | Error _ -> failwith "the immutable upload validator refused the saved inventory"
  in
  let contract = Chatml.Chatml_compiler_contract.for_target One_off_v1 ~checkpoint in
  let built =
    match
      Validate.Attempt.validate_top_project attempt ~previous:None ~contract ~checkpoint
    with
    | Ok verified -> Validate.Validated.build verified
    | Error _ ->
      failwith "the immutable upload validator refused the saved Project routes"
  in
  let captured_lock = Saved.portable_lock saved |> Option.value_exn in
  let admitted_lock = Chatml_project_build.lock built in
  require
    (Captured.Digest.equal
       (Chatml_project.Lock.compiler_contract captured_lock)
       (Chatml_project.Lock.compiler_contract admitted_lock))
    "manifest selected a different compiler contract";
  saved, manifest
;;

let check_upload manifest ~namespace ~path ~contents =
  let source =
    Bundle.Manifest.members manifest
    |> List.map ~f:Bundle.Member.source
    |> List.find_exn ~f:(fun source ->
      let id = P.Authoring.Source.id source in
      String.equal namespace (Captured.Id.package_namespace id)
      && String.equal path (Captured.Id.relative_path id))
  in
  require
    (Captured.Digest.equal
       (P.Authoring.Source.digest source)
       (Captured.Digest.of_contents contents ~checkpoint:Eio.Fiber.check))
    "upload manifest changed a qualified member's saved digest"
;;

let%expect_test
    "authorized relative dependencies survive copy, Save and composed recapture"
  =
  Eio_main.run (fun env ->
    let fixture =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-portable-catalog-XXXXXX")
    in
    let path = Eio.Path.(env#fs / fixture) in
    Fun.protect
      ~finally:(fun () -> Eio.Path.rmtree path)
      (fun () ->
         Eio.Switch.run (fun sw ->
           Testing_fixture.with_host
             ~project_folder:"working-copy"
             ~project_declaration:portable_root_declaration
             ~source:portable_root_source
             ~additional_sources:
               [ ( "packages/utility/manifests/child.project.json"
                 , portable_child_declaration )
               ; portable_util_path, portable_util_source
               ; ( "packages/utility/common/shared.project.json"
                 , portable_shared_declaration )
               ; "packages/utility/common/src/common.chatml", "let value = 42\n"
               ]
             ~sw
             ~env
             ~root:fixture
             ~live:false
             (fun host ->
                Testing_fixture.with_connection host (fun connection ->
                  let workspace = Workspace.create connection |> remote_ok in
                  let root = List.hd_exn (Workspace.roots workspace |> remote_ok) in
                  let open_capture () =
                    let project =
                      Workspace.read_project
                        workspace
                        ~root
                        ~member:"testing.project.json"
                      |> remote_ok
                    in
                    Workspace.open_project
                      workspace
                      project
                      ~dependency_roots:[]
                      ~target:(Entry "main")
                      ~environment:None
                    |> remote_ok
                  in
                  let plan capture =
                    Copy.prepare
                      workspace
                      capture
                      ~still_selected:(Fn.const true)
                      ~authorize:(fun () -> Ok ())
                  in
                  let capture = open_capture () in
                  let admitted = plan capture |> remote_ok in
                  print_s
                    [%sexp
                      (Copy.members admitted |> List.map ~f:Source.Portable_path.to_string
                       : string list)];
                  let destination = Eio.Path.(path / "destination") in
                  Eio.Path.mkdir ~perm:0o700 destination;
                  let destination = Eio.Path.open_dir ~sw destination in
                  let files = Files.create destination ~max_bytes:262_144 |> local_ok in
                  let local =
                    match
                      Copy.install
                        admitted
                        ~sw
                        ~destination:files
                        ~name:(copy_name "Review")
                        ~still_reviewed:(Fn.const true)
                    with
                    | Ok local -> local
                    | Error (Remote error) -> remote_ok (Error error)
                    | Error (Local error) -> local_ok (Error error)
                  in
                  let declaration =
                    Copy.provenance admitted |> Copy.Provenance.declaration
                  in
                  let _, original =
                    recapture ~local ~declaration ~clock:(Eio.Stdenv.mono_clock env)
                  in
                  let edit name original changed =
                    let before = Files.observe local (member name) |> local_ok in
                    require
                      (String.equal (Files.Observation.contents before) original)
                      "working copy changed captured bytes";
                    ignore
                      (Files.replace local ~expected:before ~contents:changed |> local_ok
                       : Files.Observation.t);
                    require
                      (String.equal
                         (Eio.Path.load Eio.Path.(path / "working-copy" / name))
                         original)
                      "ordinary Save changed the original host source"
                  in
                  let main = "let main input = Task.pure(Imported.value + 1)\n" in
                  let util = "let value = Shared.value + 1\n" in
                  edit "src/main.chatml" portable_root_source main;
                  edit portable_util_path portable_util_source util;
                  let saved, revised =
                    recapture ~local ~declaration ~clock:(Eio.Stdenv.mono_clock env)
                  in
                  check_upload
                    revised
                    ~namespace:"portable-root"
                    ~path:"src/main.chatml"
                    ~contents:main;
                  check_upload
                    revised
                    ~namespace:"portable-util"
                    ~path:"src/util.chatml"
                    ~contents:util;
                  check_upload
                    revised
                    ~namespace:"portable-shared"
                    ~path:"src/common.chatml"
                    ~contents:"let value = 42\n";
                  require
                    (List.length (Saved.members saved) = 6)
                    "saved closure omitted a Project member";
                  require
                    (not
                       (Captured.Digest.equal
                          (Bundle.Manifest.fingerprint original)
                          (Bundle.Manifest.fingerprint revised)))
                    "changed source bytes reused the original manifest identity";
                  print_endline
                    "both local edits verified in one composed three-package revision";
                  Workspace.close_capture workspace capture |> remote_ok;
                  let replace_route member text ~pattern ~with_ =
                    let changed = String.substr_replace_first text ~pattern ~with_ in
                    Eio.Path.save
                      ~create:(`Or_truncate 0o600)
                      Eio.Path.(path / "working-copy" / member)
                      changed
                  in
                  let refuse label =
                    let capture = open_capture () in
                    (match plan capture with
                     | Error { code = Invalid_request; _ } -> print_endline label
                     | Error error -> remote_ok (Error error)
                     | Ok _ -> failwith label);
                    Workspace.close_capture workspace capture |> remote_ok
                  in
                  replace_route
                    "testing.project.json"
                    portable_root_declaration
                    ~pattern:"packages/utility"
                    ~with_:(Filename.concat fixture "working-copy/packages/utility");
                  refuse "host-admitted absolute dependency refused";
                  replace_route
                    "testing.project.json"
                    portable_root_declaration
                    ~pattern:"packages/utility"
                    ~with_:"../working-copy/packages/utility";
                  refuse "relative return after leaving root refused";
                  replace_route
                    "testing.project.json"
                    portable_root_declaration
                    ~pattern:"packages/utility"
                    ~with_:"packages/utility";
                  replace_route
                    "packages/utility/manifests/child.project.json"
                    portable_child_declaration
                    ~pattern:"../common"
                    ~with_:"../../../../working-copy/packages/utility/common";
                  refuse "relative return after leaving nested dependency refused";
                  require
                    (List.equal String.equal (Eio.Path.read_dir destination) [ "Review" ])
                    "refused route affected an existing working copy")))));
  [%expect
    {|
    (packages/utility/common/shared.project.json
     packages/utility/common/src/common.chatml
     packages/utility/manifests/child.project.json
     packages/utility/src/util.chatml src/main.chatml testing.project.json)
    both local edits verified in one composed three-package revision
    host-admitted absolute dependency refused
    relative return after leaving root refused
    relative return after leaving nested dependency refused
    |}]
;;
