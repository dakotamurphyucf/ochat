open! Core
module P = Agent_protocol

module Key = struct
  type t =
    { principal : P.Id.Principal.t
    ; reference : P.Session_ref.t
    }
  [@@deriving equal]
end

type 'a t =
  { capacity : int
  ; mutable recent : (Key.t * 'a) list
  }

type 'a reservation =
  | Place of 'a option
  | Full

let create ~capacity =
  if capacity <= 0 then invalid_arg "session owner capacity must be positive";
  { capacity; recent = [] }
;;

let find t ~principal reference =
  let key = Key.{ principal; reference } in
  List.find_map t.recent ~f:(fun (current, owner) ->
    Option.some_if (Key.equal current key) owner)
;;

let exists t ~f = List.exists t.recent ~f:(fun (_, owner) -> f owner)
let clear t = t.recent <- []

let add t ~principal reference owner =
  let key = Key.{ principal; reference } in
  let rest = List.filter t.recent ~f:(fun (current, _) -> not (Key.equal key current)) in
  if List.length rest >= t.capacity then failwith "session owner slot was not reserved";
  t.recent <- (key, owner) :: rest
;;

let reserve t ~is_busy =
  if List.length t.recent < t.capacity
  then Place None
  else (
    match List.find (List.rev t.recent) ~f:(fun (_, owner) -> not (is_busy owner)) with
    | None -> Full
    | Some (victim, owner) ->
      t.recent <- List.filter t.recent ~f:(fun (key, _) -> not (Key.equal victim key));
      Place (Some owner))
;;

module Selection = struct
  type stamp = unit ref
  type t = { mutable stamp : stamp }

  let create () = { stamp = ref () }
  let capture t = t.stamp
  let invalidate t = t.stamp <- ref ()
  let is_current t stamp = phys_equal t.stamp stamp

  let finish t stamp ~current ~superseded =
    if is_current t stamp then current () else superseded ()
  ;;

  let%expect_test "a deferred selection completes the latest route after renewal" =
    let selection = create () in
    let route = ref "session A" in
    let stamp = capture selection in
    let settled outcome =
      finish
        selection
        stamp
        ~current:(fun () -> print_endline ("A " ^ outcome))
        ~superseded:(fun () -> print_endline ("select " ^ !route))
    in
    (* The first attachment is held while the user chooses B. That route has
       no controller yet. Complete its selection after A releases the lane. *)
    route := "session B";
    invalidate selection;
    settled "renewed";
    settled "failed";
    [%expect
      {|
      select session B
      select session B
      |}]
  ;;
end

let%expect_test "return to a busy owner, reclaim idle, never drop unresolved work" =
  let module State = struct
    type t =
      | Running
      | Unresolved
      | Idle
  end
  in
  let pool = create ~capacity:2 in
  let to_option result = Result.ok result |> Option.value_exn in
  let server_id = P.Id.Server.of_string "srv_owner_pool" |> to_option in
  let principal = P.Id.Principal.of_string "pri_owner_pool" |> to_option in
  let other = P.Id.Principal.of_string "pri_other_pool" |> to_option in
  let reference name =
    let session_id = P.Id.Session.of_string name |> to_option in
    P.Session_ref.create ~server_id ~session_id
  in
  let a = reference "ses_running"
  and b = reference "ses_receipt"
  and c = reference "ses_visit" in
  let is_busy = function
    | State.Running | Unresolved -> true
    | Idle -> false
  in
  let reserve () = reserve pool ~is_busy in
  add pool ~principal a State.Running;
  add pool ~principal b State.Unresolved;
  assert (Option.is_none (find pool ~principal:other a));
  (match find pool ~principal a, reserve () with
   | Some Running, Full ->
     print_endline "running and uncertain entries remain accessible at capacity"
   | _ -> assert false);
  add pool ~principal a State.Idle;
  (match reserve () with
   | Place (Some Idle) ->
     add pool ~principal c State.Idle;
     assert (Option.is_none (find pool ~principal a));
     assert (Option.is_some (find pool ~principal b));
     print_endline "a terminal owner makes space and leaves the original receipt"
   | _ -> assert false);
  [%expect
    {|
    running and uncertain entries remain accessible at capacity
    a terminal owner makes space and leaves the original receipt
    |}]
;;
