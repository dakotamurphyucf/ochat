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
let create () = { position = first; pending = None; state = Unloaded }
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

let can_previous t = Option.is_none t.pending && t.position.number > 1
let can_next t = Option.is_none t.pending && Option.is_some (next_cursor t)
let maximum_previous = 32

let position_for t direction =
  match direction with
  | First -> Some first
  | Refresh -> Some t.position
  | Previous ->
    (match t.position.previous with
     | cursor :: previous -> Some { number = t.position.number - 1; cursor; previous }
     | [] -> Option.some_if (t.position.number > 1) first)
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
