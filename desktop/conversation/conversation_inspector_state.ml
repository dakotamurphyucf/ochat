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

type opener =
  | Header
  | Model
  | Composer

type t =
  { mutable visibility : bool option
  ; mutable selected : Section.t
  ; mutable focus_pane : bool
  ; mutable opener : opener
  ; mutable opener_focus : (opener * int) option
  ; mutable model_target : Key.t option
  ; mutable tab_focus : int
  ; mutable pane_version : int
  ; mutable anchors : (Section.t * (Key.t * float)) list
  ; mutable restore : (Key.t * float) option
  }

let create () =
  { visibility = None
  ; selected = Details
  ; focus_pane = false
  ; opener = Header
  ; opener_focus = None
  ; model_target = None
  ; tab_focus = 0
  ; pane_version = 0
  ; anchors = []
  ; restore = None
  }
;;

let restore t = t.restore <- List.Assoc.find t.anchors t.selected ~equal:Section.equal

let remount t =
  t.focus_pane <- false;
  t.opener <- Header;
  t.opener_focus <- None;
  t.model_target <- None;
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

let section_visible t section =
  Option.value t.visibility ~default:false && Section.equal t.selected section
;;

let details_visible t = section_visible t Details

let opener_focus ?(model_available = false) t =
  Option.bind t.opener_focus ~f:(function
    | Header, generation -> Some generation
    | Model, generation -> Option.some_if (not model_available) generation
    | Composer, _ -> None)
;;

let model_opener_focus t =
  Option.bind t.opener_focus ~f:(function
    | Model, g -> Some g
    | (Header | Composer), _ -> None)
;;

let composer_focus t =
  Option.exists t.opener_focus ~f:(function
    | Composer, _ -> true
    | _ -> false)
;;

let clear_composer_focus t = if composer_focus t then t.opener_focus <- None
let model_target t = t.model_target
let tab_focus t = t.tab_focus
let pane_version t = t.pane_version

let close ?(restore_opener = true) t =
  t.visibility <- Some false;
  t.focus_pane <- false;
  t.tab_focus <- 0;
  t.pane_version <- t.pane_version + 1;
  t.opener_focus <- Option.some_if restore_opener (t.opener, t.pane_version);
  t.model_target <- None
;;

let toggle t ~width =
  if is_open t ~width
  then close t
  else (
    t.visibility <- Some true;
    t.focus_pane <- true;
    t.opener <- Header;
    t.opener_focus <- None;
    restore t)
;;

let select t section =
  if not (Section.equal t.selected section)
  then (
    t.selected <- section;
    t.model_target <- None;
    t.pane_version <- t.pane_version + 1;
    restore t)
;;

let open_section t section ~from_draft =
  let same_tab = Section.equal t.selected section in
  t.visibility <- Some true;
  t.focus_pane <- true;
  t.opener <- (if from_draft then Composer else Header);
  t.opener_focus <- None;
  t.model_target <- None;
  select t section;
  if same_tab then t.pane_version <- t.pane_version + 1;
  t.tab_focus <- t.tab_focus + 1
;;

let open_model t ~row =
  t.visibility <- Some true;
  t.selected <- Details;
  t.opener <- Model;
  t.opener_focus <- None;
  t.focus_pane <- false;
  t.model_target <- Some row;
  t.pane_version <- t.pane_version + 1;
  t.restore <- Some (row, 0.)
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
