open! Core
open Ochat_desktop_ui
module Visit = Workbench.Visit

type 'a t =
  { mutable current : Visit.t option
  ; mutable snapshots : (Visit.Id.t * 'a) list
  ; mutable pending : (Visit.Id.t * (unit -> unit)) option
  }

type 'a transition =
  | Open
  | Restore of 'a option
  | Change_scope of (unit -> unit)

let create () = { current = None; snapshots = []; pending = None }
let current t = Option.map t.current ~f:(fun entry -> entry.id)
let is_current t id = Option.exists t.current ~f:(fun entry -> Visit.Id.equal entry.id id)

let clear t =
  t.current <- None;
  t.snapshots <- [];
  t.pending <- None
;;

let visit t (arrival : Visit.t) ~capture =
  let departing = t.current in
  Option.iter departing ~f:(fun entry ->
    if Workbench.Route.equal entry.route Library
    then
      Option.iter (capture ()) ~f:(fun snapshot ->
        t.snapshots <- List.Assoc.add t.snapshots entry.id snapshot ~equal:Visit.Id.equal));
  t.snapshots
  <- List.filter t.snapshots ~f:(fun (id, _) ->
       List.mem arrival.retained id ~equal:Visit.Id.equal);
  t.current <- Some arrival;
  let pending = t.pending in
  t.pending <- None;
  match arrival.kind, Workbench.Route.equal arrival.route Library with
  | Revisited, true ->
    Restore (List.Assoc.find t.snapshots arrival.id ~equal:Visit.Id.equal)
  | Library_scope, true ->
    (match pending, departing with
     | Some (from, apply), Some old when Visit.Id.equal from old.id -> Change_scope apply
     | _, _ -> Open)
  | _, _ -> Open
;;

let change_scope t ~enter apply =
  Option.iter t.current ~f:(fun entry ->
    if Workbench.Route.equal entry.route Library
    then (
      t.pending <- Some (entry.id, apply);
      Bonsai.Effect.Expert.handle (enter ())))
;;
