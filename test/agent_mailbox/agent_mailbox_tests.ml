open! Core
module M = Agent_mailbox

let drain_closed q =
  let rec loop acc =
    match M.pop q with
    | Some value -> loop (value :: acc)
    | None -> List.rev acc
  in
  loop []
;;

let%expect_test "two command slots, two transient slots, drain on close" =
  Eio_main.run (fun _ ->
    let q = M.create ~capacity:2 in
    let send priority value =
      match M.push q ~priority value with
      | Ok () -> ()
      | Error { code; retryable; _ } ->
        print_s [%sexp (code : Agent_protocol.Error.code), (retryable : bool)]
    in
    send Transient 3;
    send Transient 4;
    send Transient 5;
    send Normal 2;
    send Priority 1;
    send Priority 6;
    print_s [%sexp (M.length q : int)];
    M.close q;
    M.close q;
    send Normal 7;
    print_s [%sexp (drain_closed q : int list)]);
  [%expect
    {|
    (Command_queue_full true)
    (Command_queue_full true)
    4
    (Server_shutting_down true)
    (1 2 3 4)
    |}]
;;

let%expect_test "closing wakes readers even when the queue is empty" =
  Eio_main.run (fun env ->
    let q = M.create ~capacity:1 in
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 2. (fun () ->
      Eio.Switch.run (fun sw ->
        let reader () = Eio.Fiber.fork_promise ~sw (fun () -> M.pop q) in
        let a = reader () in
        let b = reader () in
        Eio.Fiber.yield ();
        M.close q;
        let results = List.map [ a; b ] ~f:Eio.Promise.await_exn in
        print_s [%sexp (results : int option list)])));
  [%expect {| (() ()) |}]
;;

let%expect_test "cancelled consumer leaves both queues usable" =
  Eio_main.run (fun env ->
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 2. (fun () ->
      let q = M.create ~capacity:1 in
      Eio.Fiber.first
        (fun () ->
           ignore (M.pop q : int option);
           failwith "empty queue returned before cancellation")
        (fun () -> Eio.Fiber.yield ());
      let post priority item = M.try_push q ~priority item in
      let transient = post Transient 1 in
      let full = post Transient 2 in
      let command = post Normal 3 in
      M.close q;
      let drained = drain_closed q in
      print_s
        [%sexp { transient : bool; full : bool; command : bool; drained : int list }]));
  [%expect {| ((transient true) (full false) (command true) (drained (3 1))) |}]
;;
