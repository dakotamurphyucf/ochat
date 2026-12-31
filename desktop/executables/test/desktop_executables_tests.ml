open! Core
module X = Ochat_desktop_executables
module Choice = X.Choice
module Role = X.Role

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp "Unexpected resolver failure", (error : X.Error.t)]
;;

let expect_error expected = function
  | Error actual when X.Error.equal expected actual -> ()
  | Error actual -> raise_s [%sexp (expected : X.Error.t), (actual : X.Error.t)]
  | Ok _ -> failwith "Expected resolver failure"
;;

let with_home f =
  Eio_main.run (fun env ->
    let temp = Sys.getenv "TMPDIR" |> Option.value ~default:"/tmp" in
    let home =
      Eio.Process.parse_out
        env#process_mgr
        Eio.Buf_read.take_all
        [ "/usr/bin/mktemp"; "-d"; Filename.concat temp "ochat-executable.XXXXXXXX" ]
      |> String.rstrip
    in
    let directory = Eio.Path.(env#fs / home) in
    let reopen () = X.create ~env ~home:(Some home) |> ok |> X.For_testing.isolated in
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree directory)
      ~f:(fun () -> f env directory reopen))
;;

let path = Eio.Path.native_exn
let explicit file = Choice.explicit (path file) |> ok
let automatic = Choice.automatic
let accept ~role:_ ~executable:_ = Ok ()
let unexpected ~role:_ ~executable:_ = failwith "unexpected probe"

let install directory name tag =
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 directory;
  let file = Eio.Path.(directory / name) in
  Eio.Path.save
    ~create:(`Exclusive 0o700)
    file
    (sprintf "#!/bin/sh\nprintf '%%s\\n' '%s' \"$@\"\n" tag);
  file
;;

let verify t role choice = X.verify t ~role ~choice ~probe:accept |> ok |> fst

let save t role choice =
  let expected = X.load t ~role |> ok in
  let verified = verify t role choice in
  X.save t ~expected verified |> ok;
  verified
;;

let run env ~executable ~argv () =
  Eio.Process.parse_out env#process_mgr Eio.Buf_read.take_all ~env:[||] ~executable argv
;;

let never ~executable:_ ~argv:_ _ = failwith "unexpected launch"

let%expect_test "pure path drafts, file checks and ambiguity do not run probes" =
  with_home (fun env home reopen ->
    let t = reopen () in
    let role = Role.Stdio in
    List.iter [ None; Some ""; Some "." ] ~f:(fun home ->
      X.create ~env ~home |> expect_error Invalid_home);
    List.iter
      [ ""; "client"; "~/client"; "./client"; "/bad\000suffix"; "/\255" ]
      ~f:(fun text -> Choice.explicit text |> expect_error Invalid_path);
    let check choice error =
      X.verify t ~role ~choice ~probe:unexpected |> expect_error error
    in
    let name = Role.installed_name role in
    let _ignored = install Eio.Path.(home / ".opam/dev/bin") name "ignored" in
    check automatic Not_installed;
    check (explicit home) (Not_regular (path home));
    let file = Eio.Path.(home / "text") in
    Eio.Path.save ~create:(`Exclusive 0o600) file "not executable";
    check (explicit file) (Not_executable (path file));
    let loop = Eio.Path.(home / "loop") in
    Eio.Path.symlink ~link_to:(path loop) loop;
    check (explicit loop) (Inaccessible (path loop));
    let bin = Eio.Path.(home / ".local/bin") in
    let opam = Eio.Path.(home / ".opam/default/bin") in
    let a = install bin name "one" in
    Eio.Path.mkdirs ~perm:0o700 opam;
    let b = Eio.Path.(opam / name) in
    Eio.Path.symlink ~link_to:(path a) b;
    assert (String.equal (X.locate t ~role ~choice:automatic |> ok) (path a));
    Eio.Path.unlink b;
    let _second = install opam name "two" in
    check automatic (Ambiguous [ path a; path b ]);
    print_endline (X.Error.message (Ambiguous [ path a; path b ]));
    X.locate t ~role:Server ~choice:automatic |> expect_error Not_installed);
  [%expect {| More than one installation was found. Choose which file to use. |}]
;;

let%expect_test
    "independent persisted choices dispatch exact files and literal argv concurrently"
  =
  with_home (fun env home reopen ->
    let t = reopen () in
    let stdio =
      install Eio.Path.(home / "Agent builds") "new 夢; $(false) " "custom stdio"
    in
    let server = install Eio.Path.(home / "Other") "managed daemon" "custom server" in
    let _stock = install Eio.Path.(home / ".local/bin") "ochat-agent-stdio" "stock" in
    let _sibling =
      install Eio.Path.(home / "Agent builds") "ochat-agent-server" "wrong"
    in
    let pending = verify t Stdio (explicit stdio) in
    assert (Choice.equal (X.load (reopen ()) ~role:Stdio |> ok) automatic);
    X.save t ~expected:automatic pending |> ok;
    let verified = save t Server (explicit server) in
    let approved =
      X.Verified.identity verified
      |> X.Identity.to_string
      |> X.Identity.of_string
      |> Option.value_exn
    in
    let reopened = reopen () in
    assert (Choice.equal (X.load reopened ~role:Stdio |> ok) (explicit stdio));
    assert (Choice.equal (X.load reopened ~role:Server |> ok) (explicit server));
    let launch target args =
      X.launch reopened ~target ~probe:accept ~args ~run:(run env) |> ok
    in
    let local, daemon =
      Eio.Fiber.pair
        (fun () -> launch Local_stdio [ "--local"; "one argument"; "$(false)" ])
        (fun () -> launch (Managed_server approved) [ "-config"; "my config" ])
    in
    print_string local;
    print_string daemon;
    let moved = Eio.Path.(home / "moved") in
    Eio.Path.rename stdio moved;
    X.launch reopened ~target:Local_stdio ~probe:unexpected ~args:[] ~run:never
    |> expect_error (Missing (path stdio));
    X.reset reopened ~role:Stdio ~expected:automatic |> expect_error Preference_changed;
    X.reset reopened ~role:Stdio ~expected:(explicit stdio) |> ok;
    print_string (launch Local_stdio [ "--local" ]);
    assert (Choice.equal (X.load (reopen ()) ~role:Server |> ok) (explicit server)));
  [%expect
    {|
    custom stdio
    --local
    one argument
    $(false)
    custom server
    -config
    my config
    stock
    --local
    |}]
;;

let%expect_test
    "no retries against a valid automatic install after explicit probe failures"
  =
  with_home (fun _ home reopen ->
    let t = reopen () in
    let _stock = install Eio.Path.(home / ".local/bin") "ochat-agent-stdio" "stock" in
    let file = install home "renamed" "chosen" in
    let _verified = save t Stdio (explicit file) in
    List.iter
      X.Rejection.[ Cannot_execute; Wrong_role; Incompatible; Probe_failed ]
      ~f:(fun reason ->
        let probe ~role ~executable =
          assert (Role.equal role Stdio && String.equal executable (path file));
          Error reason
        in
        X.launch t ~target:Local_stdio ~args:[] ~probe ~run:never
        |> expect_error (Rejected (path file, reason));
        print_s [%sexp (reason : X.Rejection.t)]);
    let probe ~role ~executable:_ =
      X.reset (reopen ()) ~role ~expected:(explicit file) |> ok;
      Ok ()
    in
    X.launch t ~target:Local_stdio ~args:[] ~probe ~run:never
    |> expect_error Preference_changed);
  [%expect
    {|
    Cannot_execute
    Wrong_role
    Incompatible
    Probe_failed
    |}]
;;

let%expect_test "replacement and changed managed choices require fresh validation" =
  with_home (fun env home reopen ->
    let t = reopen () in
    let server = install home "service" "old" in
    let replacement = install home "replacement" "new" in
    let old = save t Server (explicit server) in
    let launch verified probe run =
      X.launch
        t
        ~target:(Managed_server (X.Verified.identity verified))
        ~args:[ "start" ]
        ~probe
        ~run
    in
    let swap ~role:_ ~executable:_ =
      Eio.Path.rename replacement server;
      Ok ()
    in
    launch old swap never |> expect_error File_changed;
    X.save t ~expected:(explicit server) old |> expect_error File_changed;
    launch old unexpected never |> expect_error Revalidation_required;
    let fresh = verify (reopen ()) Server (explicit server) in
    print_string (launch fresh accept (run env) |> ok);
    let other = install home "other" "other" in
    let next = save (reopen ()) Server (explicit other) in
    launch fresh unexpected never |> expect_error Revalidation_required;
    print_string (launch next accept (run env) |> ok));
  [%expect
    {|
    new
    start
    other
    start
    |}]
;;

let%expect_test "invalid preference documents and symlinks never trigger discovery" =
  with_home (fun _ home reopen ->
    let t = reopen () in
    let _stock = install Eio.Path.(home / ".local/bin") "ochat-agent-stdio" "stock" in
    let file = install home "tool" "chosen" in
    let _server = save t Server (explicit file) in
    let _stdio = save t Stdio (explicit file) in
    let settings = Eio.Path.(home / ".ochat/desktop") in
    let stdio = Eio.Path.(settings / "executable-stdio.json") in
    let server = Eio.Path.(settings / "executable-server.json") in
    let malformed =
      String.substr_replace_all
        (Eio.Path.load stdio)
        ~pattern:(path file)
        ~with_:"relative"
    in
    List.iter
      [ malformed; Eio.Path.load server; "{}" ]
      ~f:(fun bytes ->
        Eio.Path.save ~create:(`Or_truncate 0o600) stdio bytes;
        X.launch (reopen ()) ~target:Local_stdio ~args:[] ~probe:unexpected ~run:never
        |> expect_error Settings_invalid);
    Eio.Path.unlink stdio;
    Eio.Path.symlink ~link_to:(path server) stdio;
    assert (Result.is_error (X.load t ~role:Stdio));
    assert (Choice.equal (X.load t ~role:Server |> ok) (explicit file)));
  [%expect {| |}]
;;

let%expect_test "a saved change leaves the live child under its original owner" =
  with_home (fun env home reopen ->
    let t = reopen () in
    let old = Eio.Path.(home / "old") in
    Eio.Path.save
      ~create:(`Exclusive 0o700)
      old
      "#!/bin/sh\necho ready\nread message\necho old \"$message\"\n";
    let next = install home "next" "new" in
    let _old = save t Stdio (explicit old) in
    let launch run =
      X.launch t ~target:Local_stdio ~probe:accept ~args:[ "--local" ] ~run |> ok
    in
    Eio.Time.with_timeout_exn env#clock 10. (fun () ->
      Eio.Switch.run (fun sw ->
        let mgr = env#process_mgr in
        let stdin, send = Eio.Process.pipe ~sw mgr in
        let receive, stdout = Eio.Process.pipe ~sw mgr in
        let child =
          launch (fun ~executable ~argv () ->
            Eio.Process.spawn ~sw mgr ~stdin ~stdout ~env:[||] ~executable argv)
        in
        Eio.Flow.close stdin;
        Eio.Flow.close stdout;
        let reader = Eio.Buf_read.of_flow ~max_size:128 receive in
        print_endline (Eio.Buf_read.line reader);
        let _next = save (reopen ()) Stdio (explicit next) in
        print_string (launch (run env));
        Eio.Flow.copy_string "still running\n" send;
        print_endline (Eio.Buf_read.line reader);
        Eio.Process.await_exn child)));
  [%expect
    {|
    ready
    new
    --local
    old still running
    |}]
;;
