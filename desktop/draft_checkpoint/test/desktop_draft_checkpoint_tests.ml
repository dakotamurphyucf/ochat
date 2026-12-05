open! Core
module C = Desktop_draft_checkpoint

let ok = function
  | Ok value -> value
  | Error e -> raise_s [%sexp "unexpected checkpoint failure", (e : C.error)]
;;

let with_home f =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run (fun env ->
    let home =
      Eio_unix.run_in_systhread (fun () ->
        Core_unix.mkdtemp "/tmp/ochat-draft-test-XXXXXX")
    in
    let directory = Eio.Path.(Eio.Stdenv.fs env / home) in
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree directory)
      ~f:(fun () -> f (fun () -> C.create ~env ~home:(Some home)) directory))
;;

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
