open! Core
module Origin = Desktop_session_pool.Origin

type reservation =
  { origin : Origin.t
  ; current : unit -> bool
  }

type 'a entry =
  | Active of reservation
  | Retained of reservation * 'a

type 'a t =
  { capacity : int
  ; mutable entries : (Origin.t * 'a entry) list
  }

let create ~capacity =
  if capacity <= 0 then invalid_arg "creation receipt capacity must be positive";
  { capacity; entries = [] }
;;

let lookup t origin = List.Assoc.find t.entries origin ~equal:Origin.equal

let reserve t ~origin ~current =
  if List.length t.entries >= t.capacity || Option.is_some (lookup t origin)
  then None
  else (
    let reservation = { origin; current } in
    t.entries <- (origin, Active reservation) :: t.entries;
    Some reservation)
;;

let owns_active t reservation =
  match lookup t reservation.origin with
  | Some (Active actual) -> phys_equal actual reservation
  | Some (Retained _) | None -> false
;;

let retain t reservation receipt =
  if owns_active t reservation && reservation.current ()
  then (
    t.entries
    <- List.Assoc.add
         t.entries
         reservation.origin
         (Retained (reservation, receipt))
         ~equal:Origin.equal;
    true)
  else false
;;

let remove t ~origin = t.entries <- List.Assoc.remove t.entries origin ~equal:Origin.equal

let release t reservation =
  if owns_active t reservation then remove t ~origin:reservation.origin
;;

let find t ~origin =
  match lookup t origin with
  | Some (Retained (reservation, receipt)) when reservation.current () -> Some receipt
  | Some (Active _ | Retained _) | None -> None
;;

let has_custody t =
  List.exists t.entries ~f:(fun (_, (Active reservation | Retained (reservation, _))) ->
    reservation.current ())
;;

let%test_unit "retired approvals release their slots and reject late completion" =
  let t = create ~capacity:8 in
  let current () = true in
  let first_eight =
    List.init 8 ~f:(fun index ->
      let origin = Origin.named_approval () in
      let reservation = Option.value_exn (reserve t ~origin ~current) in
      assert (has_custody t);
      assert (retain t reservation index);
      release t reservation;
      origin, index)
  in
  let ninth = Origin.named_approval () in
  assert (Option.is_none (reserve t ~origin:ninth ~current));
  (* Losing a physical connection does not retire the logical approval. Its
     original receipt remains readable, and still occupies a slot. *)
  List.iter first_eight ~f:(fun (origin, index) ->
    assert (Option.equal Int.equal (find t ~origin) (Some index)));
  List.iter first_eight ~f:(fun (origin, _) -> remove t ~origin);
  assert (not (has_custody t));
  let reservation = Option.value_exn (reserve t ~origin:ninth ~current) in
  assert (retain t reservation 8);
  release t reservation;
  let origin = Origin.named_approval () in
  let late = Option.value_exn (reserve t ~origin ~current) in
  remove t ~origin;
  assert (not (retain t late 9));
  release t late;
  assert (Option.is_none (find t ~origin));
  assert (Option.equal Int.equal (find t ~origin:ninth) (Some 8))
;;

let%test_unit "a fresh approval binding cannot adopt an old outstanding receipt" =
  let t = create ~capacity:1 in
  let before = Origin.named_approval () in
  let current = ref true in
  let old = Option.value_exn (reserve t ~origin:before ~current:(fun () -> !current)) in
  assert (has_custody t);
  assert (Option.is_none (find t ~origin:before));
  assert (
    Option.is_none
      (reserve t ~origin:(Origin.named_approval ()) ~current:(fun () -> true)));
  current := false;
  assert (not (retain t old 1));
  assert (not (has_custody t));
  remove t ~origin:before;
  let after = Origin.named_approval () in
  let next = Option.value_exn (reserve t ~origin:after ~current:(fun () -> true)) in
  assert (not (retain t old 1));
  release t old;
  assert (retain t next 2);
  assert (Option.equal Int.equal (find t ~origin:after) (Some 2))
;;
