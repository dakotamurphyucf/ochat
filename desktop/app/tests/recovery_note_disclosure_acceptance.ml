open! Core
module Notes = Desktop_recovery_note_disclosure
module Share = Agent_protocol.Recovery_note_share_control

type 'a pending =
  { current : unit -> bool
  ; deliver : ('a, Agent_protocol.Error.t) result -> unit
  }

let selected id =
  Notes.Owned (Share.Selection.create ~id ~revision:1L |> Result.ok |> Option.value_exn)
;;

let () =
  let notes = Notes.create () in
  let seconds = ref 0 in
  let authorized = ref true in
  let pending_read = Queue.create () in
  let pending_check = Queue.create () in
  let timers = Queue.create () in
  let access_lost = ref 0 in
  let schedule queue _ ~still_selected ~apply =
    Queue.enqueue queue { current = still_selected; deliver = apply }
  in
  let access : Notes.access =
    { current = (fun () -> !authorized)
    ; allowed = (fun _ -> true)
    ; read = schedule pending_read
    ; verify = schedule pending_check
    ; now = (fun () -> Mtime.of_uint64_ns Int64.(of_int !seconds * 1_000_000_000L))
    ; after =
        (fun delay fire ->
          assert (Float.equal delay 1.);
          Queue.enqueue timers fire)
    ; changed = ignore
    ; read_failed = (fun () -> failwith "unexpected private read failure")
    ; access_lost = (fun () -> Int.incr access_lost)
    }
  in
  let current () = Notes.present notes access in
  let expect_closed () =
    match current () with
    | Closed -> ()
    | Opening _ | Open _ -> failwith "private disclosure remained visible"
  in
  let advance () =
    Int.incr seconds;
    Queue.dequeue_exn timers ()
  in
  let original = selected 1L in
  let replacement = selected 2L in
  Notes.read notes access original;
  let held_read = Queue.dequeue_exn pending_read in
  Notes.close notes;
  Notes.read notes access replacement;
  assert (not (held_read.current ()));
  held_read.deliver (Ok "discarded body");
  (match current () with
   | Opening selection -> assert (Notes.equal_selection replacement selection)
   | _ -> failwith "an old reply replaced an explicit request");
  (Queue.dequeue_exn pending_read).deliver (Ok "verified body");
  advance ();
  assert (Queue.length pending_check = 1);
  advance ();
  assert (Queue.length pending_check = 1);
  (* The third independent timer retires the private bytes even though the
     first verification never replied. Its later successful reply is stale. *)
  advance ();
  expect_closed ();
  assert (!access_lost = 1);
  let held_check = Queue.dequeue_exn pending_check in
  assert (not (held_check.current ()));
  Notes.read notes access replacement;
  (Queue.dequeue_exn pending_read).deliver (Ok "reopened explicitly");
  held_check.deliver (Ok true);
  (match current () with
   | Open (_, "reopened explicitly") -> ()
   | _ -> failwith "old verification affected the new disclosure");
  authorized := false;
  expect_closed ();
  advance ();
  assert (!access_lost = 2);
  assert (Queue.is_empty pending_check && Queue.is_empty timers);
  print_endline
    "one held verification, independent lease, close/reopen and authority fencing"
;;
