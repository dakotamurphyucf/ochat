open! Core
module P = Agent_protocol

type position =
  { number : int
  ; cursor : P.Page.Cursor.t option
  ; previous : P.Page.Cursor.t option list
  }

type request = { position : position }

type direction =
  | First
  | Refresh
  | Previous
  | Next

type 'a state =
  | Unloaded
  | Loading of 'a P.Page.t option
  | Ready of 'a P.Page.t
  | Failed of
      { error : P.Error.t
      ; last_authorized : 'a P.Page.t option
      }

type 'a t =
  { mutable position : position
  ; mutable pending : request option
  ; mutable state : 'a state
  }

let first = { number = 1; cursor = None; previous = [] }
let create ?(position = first) () = { position; pending = None; state = Unloaded }
let position t = t.position
let state t = t.state
let number t = t.position.number
let cursor (t : request) = t.position.cursor

let current_page = function
  | Unloaded -> None
  | Loading page | Failed { last_authorized = page; _ } -> page
  | Ready page -> Some page
;;

let next_cursor t =
  match t.state with
  | Ready page -> page.next_cursor
  | Unloaded | Loading _ | Failed _ -> None
;;

let can_previous t = Option.is_none t.pending && not (List.is_empty t.position.previous)

let can_restart t =
  Option.is_none t.pending && t.position.number > 1 && List.is_empty t.position.previous
;;

let can_next t = Option.is_none t.pending && Option.is_some (next_cursor t)
let maximum_previous = 32

let position_for t direction =
  match direction with
  | First -> Some first
  | Refresh -> Some t.position
  | Previous ->
    (match t.position.previous with
     | cursor :: previous -> Some { number = t.position.number - 1; cursor; previous }
     | [] -> None)
  | Next ->
    Option.map (next_cursor t) ~f:(fun next ->
      { number = t.position.number + 1
      ; cursor = Some next
      ; previous = List.take (t.position.cursor :: t.position.previous) maximum_previous
      })
;;

let open_page t direction =
  if
    Option.is_some t.pending
    && not
         (match direction with
          | First -> true
          | _ -> false)
  then None
  else
    Option.map (position_for t direction) ~f:(fun position ->
      let request = { position } in
      let prior =
        match direction with
        | First -> None
        | Refresh | Previous | Next -> current_page t.state
      in
      t.pending <- Some request;
      t.state <- Loading prior;
      request)
;;

let fence t error =
  t.pending <- None;
  t.position <- first;
  t.state <- Failed { error; last_authorized = None }
;;

let finish t request result =
  if not (Option.exists t.pending ~f:(phys_equal request))
  then false
  else (
    t.pending <- None;
    (match result with
     | Ok page ->
       t.position <- request.position;
       t.state <- Ready page
     | Error ({ P.Error.code = Permission_denied | Unauthenticated; _ } as error) ->
       fence t error
     | Error error -> t.state <- Failed { error; last_authorized = current_page t.state });
    true)
;;

let retire t =
  t.pending <- None;
  match t.state with
  | Loading page ->
    t.state <- Option.value_map page ~default:Unloaded ~f:(fun page -> Ready page)
  | Unloaded | Ready _ | Failed _ -> ()
;;

let remove_committed t ~matches =
  retire t;
  let remove (page : _ P.Page.t) =
    { page with items = List.filter page.items ~f:(fun row -> not (matches row)) }
  in
  t.state
  <- (match t.state with
      | Ready page -> Ready (remove page)
      | Failed failure ->
        Failed
          { failure with last_authorized = Option.map failure.last_authorized ~f:remove }
      | Unloaded | Loading _ -> Unloaded)
;;

let%expect_test "bound the cursor trail without conflating Previous and First" =
  let t = create () in
  let next number =
    P.Page.Cursor.of_string (Int.to_string (number + 1)) |> Result.ok |> Option.value_exn
  in
  let show direction number =
    let pending = open_page t direction |> Option.value_exn in
    assert (
      Option.equal
        P.Page.Cursor.equal
        (cursor pending)
        (Option.some_if (number > 1) (next (number - 1))));
    assert (
      finish
        t
        pending
        (Ok { P.Page.items = [ number; 99 ]; next_cursor = Some (next number) }));
    assert (Int.equal (number : int) (t.position.number : int))
  in
  show First 1;
  for position = 2 to 41 do
    show Next position
  done;
  for position = 40 downto 9 do
    assert (can_previous t);
    show Previous position
  done;
  assert (not (can_previous t));
  assert (Option.is_none (open_page t Previous));
  assert (can_restart t);
  let obsolete = open_page t Next |> Option.value_exn in
  let restored = create ~position:(position t) () in
  assert (Int.equal 9 (number restored));
  assert (Option.is_none (current_page (state restored)));
  let reopening = open_page restored Refresh |> Option.value_exn in
  assert (Option.equal P.Page.Cursor.equal (cursor reopening) (Some (next 8)));
  assert (not (finish restored obsolete (Ok { items = [ 10 ]; next_cursor = None })));
  let expired = P.Error.create Cursor_expired ~message:"expired" ~retryable:false () in
  assert (finish restored reopening (Error expired));
  assert (Option.is_none (current_page (state restored)));
  let first = open_page restored First |> Option.value_exn in
  assert (Option.is_none (cursor first));
  assert (finish restored first (Ok { items = [ 1 ]; next_cursor = None }));
  assert (Int.equal 1 (number restored));
  remove_committed t ~matches:(Int.equal 9);
  let refresh = open_page t Refresh |> Option.value_exn in
  let stale = { P.Page.items = [ 9; 10 ]; next_cursor = None } in
  assert (not (finish t obsolete (Ok stale)));
  let unavailable =
    P.Error.create Interrupted ~message:"unavailable" ~retryable:true ()
  in
  assert (finish t refresh (Error unavailable));
  assert (
    Option.exists
      (current_page (state t))
      ~f:(fun page -> List.equal Int.equal page.items [ 99 ]));
  show First 1;
  assert (not (finish t obsolete (Ok { P.Page.items = [ 10 ]; next_cursor = None })));
  assert (Int.equal 1 (number t));
  print_endline "bounded Previous, explicit First, obsolete reply retired";
  [%expect {| bounded Previous, explicit First, obsolete reply retired |}]
;;
