open! Core
open Gpuio
module Var = Bonsai.Cont.Expert.Var
module Effect = Bonsai.Effect

module Timeline = struct
  type t =
    | Latest
    | Earlier of Key.t
    | Find
end

type bookmark =
  | Tail
  | Row of Key.t * float

type placement =
  | Live_tail
  | Paged_history

type request =
  { serial : int64
  ; latest : bookmark option
  ; earlier : (Key.t * bookmark) option
  ; reveal : (placement * Key.t * float option) option
  }

type t =
  { expanded : string list Var.t
  ; request : request Var.t
  ; on_change : unit -> unit
  ; mutable canonical : bookmark option
  ; mutable older : (Key.t * bookmark) option
  ; mutable finding : bool
  }

type presentation =
  { owner : t
  ; expanded : string list
  ; request : request
  }

let create ?(on_change = fun () -> ()) () =
  { expanded = Var.create []
  ; request =
      Var.create { serial = 1L; latest = Some Tail; earlier = None; reveal = None }
  ; on_change
  ; canonical = None
  ; older = None
  ; finding = false
  }
;;

let observe (t : t) =
  Bonsai.Cont.map2
    (Var.value t.expanded)
    (Var.value t.request)
    ~f:(fun expanded request -> { owner = t; expanded; request })
;;

let current (t : t) =
  { owner = t; expanded = Var.get t.expanded; request = Var.get t.request }
;;

let issue (t : t) ~latest ~earlier ~reveal =
  Var.update t.request ~f:(fun t ->
    { serial = Int64.succ t.serial; latest; earlier; reveal });
  t.on_change ()
;;

let restore t = issue t ~latest:t.canonical ~earlier:t.older ~reveal:None
let begin_find t = t.finding <- true

let end_find t =
  if t.finding
  then (
    t.finding <- false;
    restore t)
;;

let latest t =
  t.canonical <- Some Tail;
  issue t ~latest:t.canonical ~earlier:None ~reveal:None
;;

let bookmark t ~earlier =
  let active = if earlier then Option.map t.older ~f:snd else t.canonical in
  Option.bind active ~f:(function
    | Row (row, offset) -> Some (row, offset)
    | Tail -> None)
;;

let position_unchanged t =
  let latest = t.canonical in
  let earlier = t.older in
  let same a b =
    match a, b with
    | Tail, Tail -> true
    | Row (a, x), Row (b, y) -> Key.equal a b && Float.equal x y
    | Tail, Row _ | Row _, Tail -> false
  in
  fun () ->
    Option.equal same latest t.canonical
    && Option.equal (fun (a, x) (b, y) -> Key.equal a b && same x y) earlier t.older
;;

let reveal_in_page t ?offset id =
  let row = Key.of_string_exn (Transcript_view.history_key id) in
  (* Older page identity is determined when its matching row mounts. *)
  issue t ~latest:None ~earlier:None ~reveal:(Some (Paged_history, row, offset))
;;

let reveal t id = reveal_in_page t id
let reveal_at_offset t id ~offset = reveal_in_page t ~offset id

let reveal_latest t row =
  issue t ~latest:None ~earlier:None ~reveal:(Some (Live_tail, row, None))
;;

let restore_latest t id ~offset =
  let row = Key.of_string_exn (Transcript_view.history_key id) in
  issue t ~latest:None ~earlier:None ~reveal:(Some (Live_tail, row, Some offset))
;;

let is_open t row = List.mem t.expanded row ~equal:String.equal

let toggle t row =
  Effect.of_thunk (fun () ->
    Var.update t.owner.expanded ~f:(fun expanded ->
      if List.mem expanded row ~equal:String.equal
      then List.filter expanded ~f:(fun value -> not (String.equal row value))
      else row :: List.take expanded 23);
    t.owner.on_change ())
;;

let scroll t ~(timeline : Timeline.t) ~contains =
  let { serial; latest; earlier; reveal } = t.request in
  match timeline, reveal with
  | (Earlier _ | Find), Some (Paged_history, row, offset)
  | Latest, Some (Live_tail, row, offset)
    when contains row ->
    (match offset with
     | None -> Virtual_list.Scroll_request.reveal ~serial row
     | Some offset -> Virtual_list.Scroll_request.to_row ~serial ~offset row)
    |> Or_error.ok
  | _ ->
    let anchor =
      match timeline with
      | Latest -> latest
      | Find -> None
      | Earlier page ->
        Option.bind earlier ~f:(fun (window, bookmark) ->
          Option.some_if (Key.equal page window) bookmark)
    in
    Option.bind anchor ~f:(function
      | Row (row, offset) when contains row ->
        Virtual_list.Scroll_request.to_row ~serial ~offset row |> Or_error.ok
      | Tail | Row _ ->
        (match timeline with
         | Latest -> Virtual_list.Scroll_request.to_end ~serial () |> Or_error.ok
         | Earlier _ | Find -> None))
;;

let on_viewport t ~(timeline : Timeline.t) (view : Virtual_list.Viewport.t) =
  Effect.of_thunk (fun () ->
    let current = Var.get t.owner.request in
    if (not t.owner.finding) && Int64.equal t.request.serial current.serial
    then (
      let anchor = Option.map view.anchor ~f:(fun (row, offset) -> Row (row, offset)) in
      match timeline with
      | Latest -> t.owner.canonical <- (if view.at_end then Some Tail else anchor)
      | Earlier page -> t.owner.older <- Option.map anchor ~f:(fun anchor -> page, anchor)
      | Find -> ()))
;;
