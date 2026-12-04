open! Core
module P = Agent_protocol

module Origin = struct
  type t =
    | Embedded
    | Named_approval of unit ref

  let embedded = Embedded
  let named_approval () = Named_approval (ref ())

  let equal t other =
    match t, other with
    | Embedded, Embedded -> true
    | Named_approval left, Named_approval right -> phys_equal left right
    | Embedded, Named_approval _ | Named_approval _, Embedded -> false
  ;;
end

module Key = struct
  type t =
    { origin : Origin.t
    ; principal : P.Id.Principal.t
    ; reference : P.Session_ref.t
    }
  [@@deriving equal]

  let create ~origin ~principal ~reference = { origin; principal; reference }
end

type slot =
  { origin : Origin.t
  ; principal : P.Id.Principal.t
  ; reference : P.Session_ref.t option
  }

type 'a t =
  { capacity : int
  ; mutable recent : (Key.t * 'a) list
  ; mutable held : slot list
  }

type 'a reservation =
  | Place of
      { slot : slot
      ; reclaim : 'a option
      }
  | Full

type commit_error =
  | Reservation_retired
  | Reference_changed
  | Existing_owner

let create ~capacity =
  if capacity <= 0 then invalid_arg "session owner capacity must be positive";
  { capacity; recent = []; held = [] }
;;

let find t ~origin ~principal reference =
  let key = Key.create ~origin ~principal ~reference in
  List.find_map t.recent ~f:(fun (current, owner) ->
    Option.some_if (Key.equal current key) owner)
;;

let take t ~origin ~principal reference =
  let key = Key.create ~origin ~principal ~reference in
  let found, rest =
    List.partition_tf t.recent ~f:(fun (stored, _) -> Key.equal stored key)
  in
  t.recent <- rest;
  Option.map (List.hd found) ~f:snd
;;

let filter_map t ~origin ~principal ~f =
  List.filter_map t.recent ~f:(fun (key, owner) ->
    if Origin.equal key.origin origin && P.Id.Principal.equal key.principal principal
    then f key.reference owner
    else None)
;;

let exists t ~origin ~f =
  List.exists t.recent ~f:(fun (key, owner) -> Origin.equal key.origin origin && f owner)
;;

let exists_any t ~f = List.exists t.recent ~f:(fun (_, owner) -> f owner)

let retire_origin t ~origin ~retain =
  t.held <- List.filter t.held ~f:(fun slot -> not (Origin.equal slot.origin origin));
  t.recent
  <- List.filter t.recent ~f:(fun (key, owner) ->
       (not (Origin.equal key.origin origin)) || retain owner)
;;

let clear t =
  t.held <- [];
  t.recent <- []
;;

let touch t ~origin ~principal reference owner =
  let key = Key.create ~origin ~principal ~reference in
  match List.Assoc.find t.recent key ~equal:Key.equal with
  | Some indexed when phys_equal indexed owner ->
    t.recent <- (key, owner) :: List.Assoc.remove t.recent key ~equal:Key.equal;
    true
  | Some _ | None -> false
;;

let has_room t = List.length t.recent + List.length t.held < t.capacity

let can_reserve t ~is_busy =
  has_room t || List.exists t.recent ~f:(fun (_, owner) -> not (is_busy owner))
;;

let reserve t ~origin ~principal ~reference ~is_busy =
  let occupied reference =
    Option.is_some (find t ~origin ~principal reference)
    || List.exists t.held ~f:(fun slot ->
      Origin.equal slot.origin origin
      && P.Id.Principal.equal slot.principal principal
      && Option.exists slot.reference ~f:(P.Session_ref.equal reference))
  in
  let hold reclaim =
    let slot = { origin; principal; reference } in
    t.held <- slot :: t.held;
    Place { slot; reclaim }
  in
  if Option.exists reference ~f:occupied
  then Full
  else if has_room t
  then hold None
  else (
    match List.find (List.rev t.recent) ~f:(fun (_, owner) -> not (is_busy owner)) with
    | None -> Full
    | Some (victim, owner) ->
      t.recent <- List.Assoc.remove t.recent victim ~equal:Key.equal;
      hold (Some owner))
;;

let release t slot =
  t.held <- List.filter t.held ~f:(fun held -> not (phys_equal held slot))
;;

let commit t slot reference owner =
  if not (List.mem t.held slot ~equal:phys_equal)
  then Error Reservation_retired
  else if
    Option.exists slot.reference ~f:(fun expected ->
      not (P.Session_ref.equal expected reference))
  then Error Reference_changed
  else (
    let { origin; principal; _ } = slot in
    let key = Key.create ~origin ~principal ~reference in
    if List.Assoc.mem t.recent key ~equal:Key.equal
    then Error Existing_owner
    else (
      release t slot;
      t.recent <- (key, owner) :: t.recent;
      Ok ()))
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
  let origin = Origin.embedded in
  let reserve reference =
    reserve pool ~origin ~principal ~reference:(Some reference) ~is_busy
  in
  let add reference owner =
    match reserve reference with
    | Place { slot; reclaim = None } ->
      assert (Result.is_ok (commit pool slot reference owner))
    | Place _ | Full -> assert false
  in
  let running = State.Running in
  add a running;
  add b State.Unresolved;
  let separate_approval = Origin.named_approval () in
  assert (Option.is_none (find pool ~origin:separate_approval ~principal a));
  assert (not (exists pool ~origin:separate_approval ~f:is_busy));
  assert (Option.is_none (find pool ~origin ~principal:other a));
  let outstanding ~origin ~principal =
    filter_map pool ~origin ~principal ~f:(fun reference state ->
      match state with
      | State.Unresolved -> Some reference
      | Running | Idle -> None)
  in
  assert (List.equal P.Session_ref.equal (outstanding ~origin ~principal) [ b ]);
  assert (List.is_empty (outstanding ~origin:separate_approval ~principal));
  assert (List.is_empty (outstanding ~origin ~principal:other));
  (match find pool ~origin ~principal a, reserve c with
   | Some Running, Full ->
     print_endline "running and uncertain entries remain accessible at capacity"
   | _ -> assert false);
  ignore (take pool ~origin ~principal a : State.t option);
  add a State.Idle;
  (match reserve c with
   | Place { slot; reclaim = Some Idle } ->
     assert (Result.is_ok (commit pool slot c State.Idle));
     assert (Option.is_none (find pool ~origin ~principal a));
     assert (Option.is_some (find pool ~origin ~principal b));
     print_endline "a terminal owner makes space and leaves the original receipt"
   | _ -> assert false);
  [%expect
    {|
    running and uncertain entries remain accessible at capacity
    a terminal owner makes space and leaves the original receipt
    |}]
;;

let%expect_test "a held shell place remains owned through Create uncertainty" =
  let value result = Result.ok result |> Option.value_exn in
  let server_id = value (P.Id.Server.of_string "srv_pool_interleave") in
  let principal = value (P.Id.Principal.of_string "pri_pool_interleave") in
  let reference index =
    let session_id = value (P.Id.Session.of_string (sprintf "ses_pool_%d" index)) in
    P.Session_ref.create ~server_id ~session_id
  in
  let origin = Origin.embedded in
  let named = Origin.named_approval () in
  let pool = create ~capacity:8 in
  let reserve origin reference =
    reserve pool ~origin ~principal ~reference ~is_busy:(fun _ -> true)
  in
  let claim origin reference =
    match reserve origin reference with
    | Place { slot; reclaim = None } -> slot
    | Place _ | Full -> assert false
  in
  for index = 0 to 6 do
    let reference = reference index in
    let slot = claim origin (Some reference) in
    assert (Result.is_ok (commit pool slot reference (ref index)))
  done;
  let attach = claim origin (Some (reference 7)) in
  assert (not (can_reserve pool ~is_busy:(fun _ -> true)));
  let blocked origin reference =
    match reserve origin (Some reference) with
    | Full -> ()
    | Place _ -> assert false
  in
  blocked origin (reference 8);
  blocked named (reference 8);
  let original = ref 7 in
  assert (Result.is_ok (commit pool attach (reference 7) original));
  assert (touch pool ~origin ~principal (reference 7) original);
  assert (not (touch pool ~origin ~principal (reference 7) (ref 7)));
  ignore (take pool ~origin ~principal (reference 7) : int ref option);
  print_endline "only the original shell attachment can use the last place";
  let management = claim named (Some (reference 8)) in
  blocked origin (reference 7);
  let original_receipt = ref 8 in
  assert (Result.is_ok (commit pool management (reference 8) original_receipt));
  assert (
    Option.exists
      (find pool ~origin:named ~principal (reference 8))
      ~f:(phys_equal original_receipt));
  ignore (take pool ~origin:named ~principal (reference 8) : int ref option);
  print_endline
    "a management attachment can retain its original receipt before shell admission";
  let pending = claim named None in
  blocked origin (reference 8);
  let previous_origin = Origin.named_approval () in
  retire_origin pool ~origin:previous_origin ~retain:(fun _ -> false);
  blocked origin (reference 8);
  let recovered = ref 8 in
  assert (Result.is_ok (commit pool pending (reference 8) recovered));
  assert (touch pool ~origin:named ~principal (reference 8) recovered);
  (match commit pool pending (reference 8) (ref 8) with
   | Error Reservation_retired -> ()
   | Error (Reference_changed | Existing_owner) | Ok () -> assert false);
  print_endline "Create keeps its place while unconfirmed and converts it once";
  ignore (take pool ~origin:named ~principal (reference 8) : int ref option);
  let retired = claim named None in
  retire_origin pool ~origin:named ~retain:(fun _ -> false);
  let next = claim origin (Some (reference 9)) in
  (match commit pool retired (reference 8) recovered with
   | Error Reservation_retired -> ()
   | Error (Reference_changed | Existing_owner) | Ok () -> assert false);
  release pool retired;
  blocked origin (reference 8);
  (match commit pool next (reference 8) recovered with
   | Error Reference_changed -> ()
   | Error (Reservation_retired | Existing_owner) | Ok () -> assert false);
  release pool next;
  let replacement = claim origin (Some (reference 8)) in
  assert (Result.is_ok (commit pool replacement (reference 8) recovered));
  print_endline "retired and rejected admissions cannot consume a successor's place";
  [%expect
    {|
    only the original shell attachment can use the last place
    a management attachment can retain its original receipt before shell admission
    Create keeps its place while unconfirmed and converts it once
    retired and rejected admissions cannot consume a successor's place
    |}]
;;

let%test_unit "a mount-dependent admission preserves the sole idle owner" =
  let value result = Result.ok result |> Option.value_exn in
  let server_id = value (P.Id.Server.of_string "srv_pool_switch") in
  let principal = value (P.Id.Principal.of_string "pri_pool_switch") in
  let reference name =
    let session_id = value (P.Id.Session.of_string name) in
    P.Session_ref.create ~server_id ~session_id
  in
  let origin = Origin.embedded in
  let current = reference "ses_mounted" in
  let other = reference "ses_switch" in
  let pool = create ~capacity:1 in
  let reserve reference ~is_busy = reserve pool ~origin ~principal ~reference ~is_busy in
  let mounted = ref () in
  (match reserve (Some current) ~is_busy:(fun _ -> true) with
   | Place { slot; reclaim = None } ->
     assert (Result.is_ok (commit pool slot current mounted))
   | Place _ | Full -> assert false);
  (match reserve None ~is_busy:(phys_equal mounted) with
   | Full -> ()
   | Place _ -> assert false);
  assert (Option.exists (find pool ~origin ~principal current) ~f:(phys_equal mounted));
  match reserve (Some other) ~is_busy:(fun _ -> false) with
  | Place { slot; reclaim = Some retired } ->
    assert (phys_equal mounted retired);
    release pool slot
  | Place _ | Full -> assert false
;;
