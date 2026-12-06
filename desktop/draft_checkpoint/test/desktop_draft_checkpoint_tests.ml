open! Core
module C = Desktop_draft_checkpoint

let ok = function
  | Ok value -> value
  | Error e -> raise_s [%sexp "unexpected checkpoint failure", (e : C.error)]
;;

let with_home_env f =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run (fun env ->
    let home =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-draft-test-XXXXXX")
    in
    let directory = Eio.Path.(Eio.Stdenv.fs env / home) in
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree directory)
      ~f:(fun () -> f env (fun () -> C.create ~env ~home:(Some home)) directory))
;;

let with_home f = with_home_env (fun _ reopen directory -> f reopen directory)

let%test_unit "atomic mixed drafts, exact reads, stale decisions and durable discard" =
  with_home (fun reopen directory ->
    let a = C.Key.conversation ~identity:"same"
    and b = C.Key.studio ~identity:"same" in
    let store = reopen () in
    let apply changes =
      C.apply ~review:(ok (C.review store)) store changes ~still_current:(fun () -> true)
    in
    let version key = C.observe (reopen ()) key |> ok |> Option.value_exn in
    let read key rev = C.read (reopen ()) key rev in
    let unchanged key rev contents =
      assert (String.equal (read key rev |> ok) contents)
    in
    ok
      (apply
         [ Keep { key = a; previous = None; contents = "unsent" }
         ; Keep { key = b; previous = None; contents = "unsaved" }
         ]);
    let ra = version a
    and rb = version b in
    unchanged a ra "unsent";
    unchanged b rb "unsaved";
    assert (Result.is_error (read b ra));
    let obsolete = ref false in
    let still_current () =
      if !obsolete
      then false
      else (
        obsolete := true;
        true)
    in
    let replace key previous contents =
      C.Keep { key; previous = Some previous; contents }
    in
    (match
       C.apply
         ~review:(ok (C.review store))
         store
         [ replace a ra "must never appear" ]
         ~still_current
     with
     | Error Changed -> ()
     | _ -> assert false);
    unchanged a ra "unsent";
    let disk = Eio.Path.(directory / ".ochat" / "desktop" / "private-drafts") in
    assert (
      List.for_all (Eio.Path.read_dir disk) ~f:(fun f ->
        not
          (String.is_substring
             (Eio.Path.load Eio.Path.(disk / f))
             ~substring:"must never appear")));
    ok (apply [ replace a ra "revised" ]);
    let next = version a in
    assert (not (C.equal_revision next ra));
    (match apply [ Discard { key = b; previous = Some rb }; replace a ra "stale" ] with
     | Error Changed -> ()
     | _ -> assert false);
    unchanged a next "revised";
    unchanged b rb "unsaved";
    ok
      (apply
         [ Discard { key = a; previous = Some next }
         ; Discard { key = b; previous = Some rb }
         ]);
    ok (apply [ Discard { key = a; previous = Some next } ]);
    assert (Option.is_none (C.observe (reopen ()) a |> ok));
    assert (Option.is_none (C.observe (reopen ()) b |> ok));
    assert (
      not (List.exists (Eio.Path.read_dir disk) ~f:(String.is_prefix ~prefix:"body-"))))
;;

let%test_unit "a publication fault recovers only a durable whole batch" =
  with_home (fun reopen _ ->
    let key = C.Key.conversation ~identity:"fixture" in
    let change = [ C.Keep { key; previous = None; contents = "fixture" } ] in
    let attempt fault =
      C.For_testing.apply_with_publication_fault
        ~review:(ok (C.review (reopen ())))
        (reopen ())
        change
        ~still_current:(fun () -> true)
        ~fault
    in
    assert (Result.is_error (attempt Before_publication));
    assert (Option.is_none (C.observe (reopen ()) key |> ok));
    ok (attempt Before_directory_sync);
    let rev = C.observe (reopen ()) key |> ok |> Option.value_exn in
    assert (String.equal (C.read (reopen ()) key rev |> ok) "fixture"))
;;

let%test_unit "a superseded Quit cannot bring back a discarded draft" =
  with_home (fun reopen _ ->
    let store = reopen () in
    let review = ok (C.review store) in
    let key = C.Key.conversation ~identity:"delayed Quit" in
    let keep = [ C.Keep { key; previous = None; contents = "private fixture" } ] in
    let still_current () = true in
    ok (C.apply ~review store keep ~still_current);
    let previous = ok (C.observe store key) in
    ok (C.apply (reopen ()) [ Discard { key; previous } ] ~still_current);
    List.iter [ []; keep ] ~f:(fun delayed ->
      match C.apply ~review store delayed ~still_current with
      | Error Changed -> ()
      | _ -> assert false);
    assert (Option.is_none (ok (C.observe store key))))
;;

let%test_unit "a terminated writer leaves only one reusable staging name" =
  with_home_env (fun env reopen directory ->
    let store = reopen () in
    let stable = C.Key.conversation ~identity:"original revision"
    and abandoned = C.Key.studio ~identity:"abandoned revision" in
    let apply changes =
      C.apply ~review:(ok (C.review store)) store changes ~still_current:(fun () -> true)
      |> ok
    in
    let keep key previous contents = C.Keep { key; previous; contents } in
    let version key = C.observe (reopen ()) key |> ok in
    let disk = Eio.Path.(directory / ".ochat" / "desktop" / "private-drafts") in
    let staged = Eio.Path.(disk / "staged-write") in
    apply [ keep stable None "original fixture" ];
    let original = version stable |> Option.value_exn in
    List.iter [ "body"; "head" ] ~f:(fun target ->
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. (fun () ->
        Eio.Switch.run (fun sw ->
          let child =
            Eio.Process.spawn
              ~sw
              (Eio.Stdenv.process_mgr env)
              [ "./abandon_staging.exe"; Eio.Path.native_exn directory; target ]
          in
          match Eio.Process.await child with
          | `Exited 86 -> ()
          | _ -> failwith "The checkpoint child did not hit its staging fault"));
      assert (String.equal (ok (C.read (reopen ()) stable original)) "original fixture");
      assert (Option.is_none (version abandoned));
      assert (
        not
          (List.exists
             (Eio.Path.read_dir disk)
             ~f:(String.is_prefix ~prefix:".ochat-private-")));
      let contents = Eio.Path.load staged in
      if String.equal target "body"
      then assert (String.equal contents "interrupted fixture")
      else assert (String.length contents = 66);
      apply [ keep abandoned None "new fixture" ];
      assert (not (List.mem (Eio.Path.read_dir disk) "staged-write" ~equal:String.equal));
      let revision = version abandoned in
      assert (
        String.equal
          (ok (C.read (reopen ()) abandoned (Option.value_exn revision)))
          "new fixture");
      apply [ Discard { key = abandoned; previous = revision } ];
      assert (Option.is_none (version abandoned));
      assert (String.equal (ok (C.read (reopen ()) stable original)) "original fixture")))
;;
