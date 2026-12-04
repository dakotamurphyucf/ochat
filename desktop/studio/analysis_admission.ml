open! Core
module P = Agent_protocol

type kind =
  | Interactive
  | Diagnostics

type waiter =
  { kind : kind
  ; mutable can_yield : bool
  ; mutable yielded : bool
  }

type lane =
  { changed : Eio.Condition.t
  ; mutable waiting : waiter list
  ; mutable active : waiter option
  ; mutable interactive_turns : int
  }

type t = { mutable lanes : (P.Id.Server.t * lane) list }

let create () = { lanes = [] }
let interactive_burst = 3

let lane_for t host =
  match List.Assoc.find t.lanes host ~equal:P.Id.Server.equal with
  | Some lane -> lane
  | None ->
    let lane =
      { changed = Eio.Condition.create ()
      ; waiting = []
      ; active = None
      ; interactive_turns = 0
      }
    in
    t.lanes <- (host, lane) :: t.lanes;
    lane
;;

let wake_waiters t =
  List.iter t.lanes ~f:(fun (_, lane) -> Eio.Condition.broadcast lane.changed)
;;

let first_waiter lane =
  let first kind =
    List.find lane.waiting ~f:(fun waiter ->
      match kind, waiter.kind with
      | Interactive, Interactive | Diagnostics, Diagnostics -> true
      | Interactive, Diagnostics | Diagnostics, Interactive -> false)
  in
  if lane.interactive_turns >= interactive_burst
  then Option.first_some (first Diagnostics) (first Interactive)
  else Option.first_some (first Interactive) (first Diagnostics)
;;

let interrupted () =
  Error
    (P.Error.create
       Interrupted
       ~message:"The Studio analysis observation changed."
       ~retryable:false
       ())
;;

let with_turn t ~host ~kind ~current ~f =
  let rec attempt ~can_yield =
    let deferred = ref false in
    let lane = lane_for t host in
    let waiter = { kind; can_yield; yielded = false } in
    let remove_waiter () =
      lane.waiting
      <- List.filter lane.waiting ~f:(fun other -> not (phys_equal waiter other))
    in
    let rec await () =
      if not (current ())
      then interrupted ()
      else if
        Option.is_none lane.active
        && Option.exists (first_waiter lane) ~f:(phys_equal waiter)
      then (
        remove_waiter ();
        lane.active <- Some waiter;
        waiter.can_yield <- waiter.can_yield && lane.interactive_turns < interactive_burst;
        lane.interactive_turns
        <- (match kind with
            | Interactive -> Int.min interactive_burst (lane.interactive_turns + 1)
            | Diagnostics -> 0);
        f ~current:(fun () ->
          if waiter.yielded
          then (
            deferred := true;
            false)
          else current ()))
      else (
        Eio.Condition.await_no_mutex lane.changed;
        await ())
    in
    let result =
      Exn.protect
        ~f:(fun () ->
          lane.waiting <- lane.waiting @ [ waiter ];
          (match kind, lane.active with
           | Interactive, Some active when active.can_yield && current () ->
             active.yielded <- true
           | _ -> ());
          await ())
        ~finally:(fun () ->
          remove_waiter ();
          if Option.exists lane.active ~f:(phys_equal waiter) then lane.active <- None;
          if List.is_empty lane.waiting && Option.is_none lane.active
          then
            t.lanes
            <- List.filter t.lanes ~f:(fun (_, other) -> not (phys_equal lane other));
          Eio.Condition.broadcast lane.changed)
    in
    match result with
    | Error { P.Error.code = Interrupted; _ } when !deferred && current () ->
      attempt ~can_yield:false
    | result -> result
  in
  attempt
    ~can_yield:
      (match kind with
       | Diagnostics -> true
       | Interactive -> false)
;;
