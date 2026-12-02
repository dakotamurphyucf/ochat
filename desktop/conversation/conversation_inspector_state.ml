open! Core
open Gpuio

module Section = struct
  type t =
    | Details
    | Runs
    | Goals
    | Schedules
    | Skills
    | Recovery
  [@@deriving enumerate, equal]

  let label = function
    | Details -> "Details"
    | Runs -> "Runs"
    | Goals -> "Goals"
    | Schedules -> "Schedules"
    | Skills -> "Skills"
    | Recovery -> "Recovery"
  ;;

  (* The six tabs wrap in both directions between the two three-column rows. *)
  let move_row = function
    | Details -> Schedules
    | Runs -> Skills
    | Goals -> Recovery
    | Schedules -> Details
    | Skills -> Runs
    | Recovery -> Goals
  ;;
end

type t =
  { mutable visibility : bool option
  ; mutable selected : Section.t
  ; mutable focus_pane : bool
  ; mutable opener_focus : int option
  ; mutable tab_focus : int
  ; mutable pane_version : int
  ; mutable anchors : (Section.t * (Key.t * float)) list
  ; mutable restore : (Key.t * float) option
  }

let create () =
  { visibility = None
  ; selected = Details
  ; focus_pane = false
  ; opener_focus = None
  ; tab_focus = 0
  ; pane_version = 0
  ; anchors = []
  ; restore = None
  }
;;

let restore t = t.restore <- List.Assoc.find t.anchors t.selected ~equal:Section.equal

let remount t =
  t.focus_pane <- false;
  t.opener_focus <- None;
  t.tab_focus <- 0;
  t.pane_version <- t.pane_version + 1;
  restore t
;;

let is_open t ~width =
  match t.visibility with
  | Some visible -> visible
  | None ->
    let visible = Float.(width >= 1020.) in
    t.visibility <- Some visible;
    visible
;;

let selected t = t.selected
let focus_pane t = t.focus_pane
let opener_focus t = t.opener_focus
let tab_focus t = t.tab_focus
let pane_version t = t.pane_version

let close t =
  t.visibility <- Some false;
  t.focus_pane <- false;
  t.tab_focus <- 0;
  t.pane_version <- t.pane_version + 1;
  t.opener_focus <- Some t.pane_version
;;

let toggle t ~width =
  if is_open t ~width
  then close t
  else (
    t.visibility <- Some true;
    t.focus_pane <- true;
    restore t)
;;

let select t section =
  if not (Section.equal t.selected section)
  then (
    t.selected <- section;
    t.pane_version <- t.pane_version + 1;
    restore t)
;;

let move_row t =
  select t (Section.move_row t.selected);
  t.tab_focus <- t.tab_focus + 1
;;

let scroll t ~contains =
  let open Option.Let_syntax in
  let%bind row, offset = t.restore in
  if contains row
  then Virtual_list.Scroll_request.to_row ~serial:1L ~offset row |> Or_error.ok
  else None
;;

let remember t section (viewport : Virtual_list.Viewport.t) =
  let anchors = List.Assoc.remove t.anchors section ~equal:Section.equal in
  t.anchors
  <- (match viewport.anchor with
      | Some anchor when not viewport.at_start -> (section, anchor) :: anchors
      | _ -> anchors)
;;
