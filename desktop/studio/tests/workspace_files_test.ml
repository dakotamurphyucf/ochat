open! Core
module Files = Studio_workspace_files.Workspace_files
module Observed = Files.Observation
module Saved = Studio_workspace_files.Workspace_saved_capture

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : Files.Error.t)]
;;

let member name = Source.Portable_path.create name |> Or_error.ok_exn
let name name = Files.Name.create name |> Or_error.ok_exn

let show_error = function
  | Error error ->
    print_s
      [%sexp
        (Files.Error.code error : Files.Error.code)
      , (Files.Error.progress error : Files.Error.progress)]
  | Ok _ -> failwith "workbench filesystem operation unexpectedly succeeded"
;;

let%expect_test
    "local changes retain exact backing, use exclusive names and reject unsupported \
     entries"
  =
  Eio_main.run (fun env ->
    let folder =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-studio-files-XXXXXX")
    in
    let fixture = Eio.Path.(env#fs / folder) in
    Fun.protect
      ~finally:(fun () -> Eio.Path.rmtree fixture)
      (fun () ->
         Eio.Path.with_open_dir fixture (fun root ->
           let files = Files.create root ~max_bytes:1024 |> ok in
           let path = Eio.Path.(root / "draft.chatmd") in
           let path_name = Eio.Path.native_exn path in
           let save path bytes = Eio.Path.save ~create:(`Or_truncate 0o640) path bytes in
           save path "original\r\n";
           Eio.Process.run env#process_mgr [ "/bin/chmod"; "640"; path_name ];
           let first = Files.observe files (member "draft.chatmd") |> ok in
           let saved =
             Files.replace files ~expected:first ~contents:"saved π\r\n" |> ok
           in
           printf
             "%o %B %B %B\n"
             (Observed.mode saved)
             (String.equal (Observed.contents saved) (Eio.Path.load path))
             (not
                (String.equal
                   (Observed.backing_version first)
                   (Observed.backing_version saved)))
             (List.equal String.equal (Eio.Path.read_dir root) [ "draft.chatmd" ]);
           save path "external\r\n";
           show_error (Files.replace files ~expected:saved ~contents:"overwrite");
           print_endline (String.strip (Eio.Path.load path));
           let replace ~expected ?(allowed = true) ?(sync = true) ?(after = ignore) before
             =
             Files.For_testing.replace_at_boundary
               files
               ~expected
               ~contents:"candidate"
               ~exchange_allowed:allowed
               ~parent_sync_allowed:sync
               ~before_rename:before
               ~after_rename:after
           in
           let observe () = Files.observe files (member "draft.chatmd") |> ok in
           let show_recovery expected result =
             show_error result;
             let error = Result.error result |> Option.value_exn in
             let recovery = Files.Error.recovery error |> Option.value_exn in
             let path = Source.Portable_path.to_string recovery in
             let displaced = Files.observe files recovery |> ok in
             printf
               "%B %S %S %B\n"
               (String.is_prefix path ~prefix:".ochat-save-"
                && String.is_suffix path ~suffix:"/previous")
               (Eio.Path.load Eio.Path.(root / path))
               (Eio.Path.load Eio.Path.(root / "draft.chatmd"))
               (String.equal
                  (Observed.backing_version expected)
                  (Observed.backing_version displaced))
           in
           let observed = observe () in
           let before = Eio.Path.read_dir root in
           let unsupported = replace ~expected:observed ~allowed:false ignore in
           show_error unsupported;
           printf
             "%B %B\n"
             (String.equal (Eio.Path.load path) (Observed.contents observed))
             (List.equal String.equal before (Eio.Path.read_dir root));
           let arrived, wake = Eio.Promise.create () in
           Eio.Fiber.first
             (fun () ->
                ignore
                  (replace ~expected:observed (fun () ->
                     Eio.Promise.resolve wake ();
                     Eio.Fiber.await_cancel ())
                   : (Observed.t, Files.Error.t) Result.t))
             (fun () -> Eio.Promise.await arrived);
           printf
             "%B %B\n"
             (String.equal (Eio.Path.load path) (Observed.contents observed))
             (List.equal String.equal before (Eio.Path.read_dir root));
           show_recovery
             observed
             (replace ~expected:observed (fun () -> save path "second writer's bytes"));
           let observed = observe () in
           let other = Eio.Path.(root / "replacement.chatmd") in
           save other (Observed.contents observed);
           show_recovery
             observed
             (replace ~expected:observed (fun () -> Eio.Path.rename other path));
           let observed = observe () in
           show_recovery
             observed
             (replace
                ~expected:observed
                ~after:(fun () -> save path "later canonical write")
                ignore);
           let observed = observe () in
           show_recovery observed (replace ~expected:observed ~sync:false ignore);
           save path "external\r\n";
           let fresh = Files.observe files (member "draft.chatmd") |> ok in
           let created = Files.create_chatmd files (name "New.chatmd") |> ok in
           printf
             "%B\n"
             (String.is_prefix (Observed.contents created) ~prefix:"<developer>");
           show_error (Files.create_chatmd files (name "New.chatmd"));
           show_error (Files.rename_chatmd files ~expected:fresh (name "New.chatmd"));
           let moved =
             Files.rename_chatmd files ~expected:fresh (name "Renamed.chatmd") |> ok
           in
           printf
             "%B %B\n"
             (String.equal
                (Observed.backing_version moved)
                (Observed.backing_version fresh))
             (String.equal (Observed.contents moved) "external\r\n");
           Eio.Path.symlink Eio.Path.(root / "link.chatmd") ~link_to:"Renamed.chatmd";
           show_error (Files.observe files (member "link.chatmd"));
           Eio.Process.run
             env#process_mgr
             [ "/bin/ln"
             ; Eio.Path.native_exn Eio.Path.(root / "Renamed.chatmd")
             ; Eio.Path.native_exn Eio.Path.(root / "hard.chatmd")
             ];
           show_error (Files.observe files (member "hard.chatmd"));
           Eio.Process.run
             env#process_mgr
             [ "/usr/bin/mkfifo"; Eio.Path.native_exn Eio.Path.(root / "pipe.chatmd") ];
           show_error (Files.observe files (member "pipe.chatmd"));
           let raced = Eio.Path.(root / "raced.chatmd") in
           let observe_after replacing =
             save raced "ordinary before open";
             Files.For_testing.observe_at_open
               files
               (member "raced.chatmd")
               ~before_open:(fun () ->
                 Eio.Path.unlink raced;
                 replacing ())
             |> show_error;
             Eio.Path.unlink raced
           in
           observe_after (fun () ->
             Eio.Process.run
               env#process_mgr
               [ "/usr/bin/mkfifo"; Eio.Path.native_exn raced ]);
           observe_after (fun () -> Eio.Path.symlink raced ~link_to:"New.chatmd");
           let source name = Eio.Path.(root / name) in
           Eio.Path.mkdir ~perm:0o700 (source "folder.chatml");
           let entries = Files.list_entries files ~directory:None |> ok in
           let entry_kind filename =
             let member = member filename in
             List.find_exn entries ~f:(fun (entry : Files.Entry.t) ->
               Source.Portable_path.equal member entry.member)
             |> fun entry -> entry.Files.Entry.kind
           in
           (match
              ( entry_kind "folder.chatml"
              , entry_kind "New.chatmd"
              , entry_kind "link.chatmd" )
            with
            | Directory, File, Unsupported -> ()
            | _ -> failwith "Studio did not observe file, directory and link kinds");
           let project = "chatml.project.json" in
           save
             (source project)
             {|{"schema_version":1,"namespace":"studio","source_dirs":["."],"entries":{"main":{"source":"main.chatml","target":"one_off_v1"}}}|};
           save (source "main.chatml") "let main = 1";
           save (source "helper.chatml") "let helper = 2";
           let string_result = function
             | Ok result -> result
             | Error error -> failwith error
           in
           let project = Saved.read_project files (member project) |> string_result in
           printf
             "%B %B\n"
             (Result.is_ok (Saved.check_rename files (member "New.chatmd")))
             (Result.is_error (Saved.check_rename files (member "main.chatml")));
           let capture () =
             Saved.capture files project ~entry:(Some "main") ~environment:None
           in
           let first = capture () |> string_result in
           save (source "helper.chatml") "let helper = 3";
           let second = capture () |> string_result in
           printf
             "%s %B\n"
             (Saved.members second
              |> List.map ~f:(fun source ->
                Chatml_source.id source |> Chatml_source.Id.relative_path)
              |> String.concat ~sep:", ")
             (not
                (Chatml_source.Digest.equal
                   (Saved.fingerprint first)
                   (Saved.fingerprint second)));
           Eio.Path.unlink (source "main.chatml");
           printf "%B\n" (Result.is_error (capture ()));
           printf
             "%B %B\n"
             (Result.is_error (Files.Name.create "../../outside.chatmd"))
             (Result.is_error (Source.Portable_path.create "../outside.chatmd")))));
  [%expect
    {|
    640 true true true
    (Changed Unchanged)
    external
    (Unsupported_filesystem Unchanged)
    true true
    true true
    (Changed Commit_unverified)
    true "second writer's bytes" "candidate" false
    (Changed Commit_unverified)
    true "candidate" "candidate" false
    (Changed Commit_unverified)
    true "candidate" "later canonical write" true
    (Unavailable Commit_unverified)
    true "later canonical write" "candidate" true
    true
    (Exists Unchanged)
    (Exists Unchanged)
    true true
    (Unsupported_kind Unchanged)
    (Unsupported_kind Unchanged)
    (Unsupported_kind Unchanged)
    (Unsupported_kind Unchanged)
    (Unsupported_kind Unchanged)
    true true
    chatml.project.json, helper.chatml, main.chatml true
    true
    true true
    |}]
;;

let%expect_test "publish one complete working-copy directory and retain normal saves" =
  Eio_main.run (fun env ->
    let folder =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-studio-copy-XXXXXX")
    in
    let fixture = Eio.Path.(env#fs / folder) in
    Fun.protect
      ~finally:(fun () -> Eio.Path.rmtree fixture)
      (fun () ->
         Eio.Switch.run (fun sw ->
           let root = Eio.Path.open_dir ~sw fixture in
           let files = Files.create root ~max_bytes:1024 |> ok in
           let materialize ?(still_current = Fn.const true) name members =
             let name = Files.Copy_name.create name |> Or_error.ok_exn in
             let members =
               List.map members ~f:(fun (path, contents) ->
                 { Files.path = member path; contents })
             in
             Files.materialize
               files
               ~sw
               ~name
               ~members
               ~still_current
               ~authorize_publish:(Fn.const true)
           in
           let members =
             [ "review.project.json", "{}"; "src/entry.chatml", "original" ]
           in
           Eio.Path.symlink Eio.Path.(root / "Linked") ~link_to:"absent";
           show_error (materialize "Linked" members);
           print_endline (Eio.Path.read_link Eio.Path.(root / "Linked"));
           show_error (materialize "Collision" [ "A/x", "1"; "a/y", "2" ]);
           show_error (materialize "Collision" [ "src", "1"; "src/nested", "2" ]);
           let checks = ref 0 in
           show_error
             (materialize "Retired" members ~still_current:(fun () ->
                incr checks;
                Int.equal !checks 1));
           let ready, signal = Eio.Promise.create () in
           Eio.Fiber.first
             (fun () ->
                ignore
                  (materialize "Cancelled" members ~still_current:(fun () ->
                     Eio.Promise.resolve signal ();
                     true)
                   : (Files.t, Files.Error.t) result))
             (fun () -> Eio.Promise.await ready);
           print_s
             [%sexp
               (List.sort (Eio.Path.read_dir root) ~compare:String.compare : string list)];
           let workspace = materialize "Review" members |> ok in
           let entry = member "src/entry.chatml" in
           let before = Files.observe workspace entry |> ok in
           printf "%S\n" (Observed.contents before);
           ignore
             (Files.replace workspace ~expected:before ~contents:"edited π\r\n" |> ok
              : Observed.t);
           show_error (materialize "Review" members);
           printf "%S\n" (Eio.Path.load Eio.Path.(root / "Review/src/entry.chatml")))));
  [%expect
    {|
    (Exists Unchanged)
    absent
    (Invalid_member Unchanged)
    (Invalid_member Unchanged)
    (Denied Unchanged)
    (Linked)
    "original"
    (Exists Unchanged)
    "edited \207\128\r\n"
    |}]
;;
