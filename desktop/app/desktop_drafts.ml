open! Core
module P = Agent_protocol
module Checkpoint = Desktop_draft_checkpoint
module Input = Gpuio.Text_input
module Reading = Ochat_desktop_conversation.Conversation_view.Reading
module Inspector = Ochat_desktop_conversation.Conversation_inspector_state

module Stamp = struct
  type t =
    { window : Gpuio_protocol.Window_id.t
    ; node : Gpuio_protocol.Node_id.t
    ; revision : Input.Revision.t
    }
  [@@deriving equal]

  let same_editor t other =
    Gpuio_protocol.Window_id.equal t.window other.window
    && Gpuio_protocol.Node_id.equal t.node other.node
  ;;

  let of_snapshot snapshot =
    { window = Input.Expert.window snapshot
    ; node = Input.Expert.node snapshot
    ; revision = Input.Snapshot.revision snapshot
    }
  ;;
end

module Entry = struct
  type edit = unit ref

  type bookmark =
    { anchor : P.History.Window_request.anchor
    ; offset : float
    ; trailing : P.History.Window_request.anchor option
    }

  type authority =
    { key : Checkpoint.Key.t
    ; current : unit -> bool
    ; check : unit -> bool
    ; unsent : unit -> bool
    }

  type checkpoint =
    | Pending
    | Unavailable
    | Known of Checkpoint.revision option

  type restoration =
    | Unrestored
    | Restored
    | Edited_after_restore
  [@@deriving equal]

  type t =
    { mutable text : string
    ; mutable edit : edit
    ; mutable selection : Input.Selection.t option
    ; mutable stamp : Stamp.t option
    ; mutable preedit : bool
    ; mutable authority : authority option
    ; mutable checkpoint : checkpoint
    ; mutable restoration : restoration
    ; mutable bookmark : bookmark option
    ; reading : Reading.t
    ; inspector : Inspector.t
    ; mutable timing : P.Pending_input.Timing.t
    ; mutable history_edit : Desktop_history_review.t option
    ; mutable pending_edit : Desktop_pending_review.t option
    }

  let create ~on_change =
    { text = ""
    ; edit = ref ()
    ; selection = None
    ; stamp = None
    ; preedit = false
    ; authority = None
    ; checkpoint = Pending
    ; restoration = Unrestored
    ; bookmark = None
    ; reading = Reading.create ~on_change ()
    ; inspector = Inspector.create ()
    ; timing = After_current_operation
    ; history_edit = None
    ; pending_edit = None
    }
  ;;

  let text t = t.text
  let edit t = t.edit
  let matches_edit t edit = phys_equal t.edit edit

  let set_text t text =
    if not (String.equal t.text text)
    then (
      t.text <- text;
      t.edit <- ref ();
      if equal_restoration t.restoration Restored
      then t.restoration <- Edited_after_restore)
  ;;

  let selection t = t.selection
  let stamp t = t.stamp
  let reading t = t.reading
  let inspector t = t.inspector
  let timing t = t.timing
  let set_timing t timing = t.timing <- timing
  let history_edit t = t.history_edit
  let set_history_edit t value = t.history_edit <- value
  let pending_edit t = t.pending_edit
  let set_pending_edit t value = t.pending_edit <- value

  let update t snapshot =
    t.preedit <- Option.is_some (Input.Snapshot.composition snapshot);
    if not t.preedit
    then (
      set_text t (Input.Snapshot.text snapshot);
      t.selection <- Some (Input.Snapshot.selection snapshot);
      t.stamp <- Some (Stamp.of_snapshot snapshot))
  ;;

  let preedit t = t.preedit
  let finish_editor t = t.preedit <- false
  let authority t = t.authority
  let checkpoint t = t.checkpoint

  let set_checkpoint t checkpoint =
    t.checkpoint <- checkpoint;
    match checkpoint with
    | Known None -> t.restoration <- Unrestored
    | Pending | Unavailable | Known (Some _) -> ()
  ;;

  let restored t = equal_restoration t.restoration Restored

  let restored_revision t =
    match t.checkpoint, t.restoration with
    | Known revision, (Restored | Edited_after_restore) -> revision
    | (Pending | Unavailable), _ | Known _, Unrestored -> None
  ;;

  let has_cleared_restored_draft t =
    String.is_empty t.text
    && equal_restoration t.restoration Edited_after_restore
    && Option.is_some (restored_revision t)
  ;;

  let bookmark t = t.bookmark
  let set_bookmark t bookmark = t.bookmark <- bookmark

  let bind t authority =
    let same_key =
      Option.exists t.authority ~f:(fun prior ->
        Checkpoint.Key.equal prior.key authority.key)
    in
    if Option.is_some t.authority && not same_key
    then (
      set_text t "";
      t.selection <- None;
      t.stamp <- None;
      t.preedit <- false;
      t.checkpoint <- Pending;
      t.restoration <- Unrestored;
      t.bookmark <- None;
      t.history_edit <- None;
      t.pending_edit <- None;
      Reading.latest t.reading);
    t.authority <- Some authority
  ;;

  let restore t ~text ~selection ~bookmark =
    set_text t text;
    t.selection <- Some selection;
    t.bookmark <- bookmark;
    t.restoration <- Restored
  ;;

  let same_anchor
        (left : P.History.Window_request.anchor)
        (right : P.History.Window_request.anchor)
    =
    P.History.Id.equal left.id right.id
    && P.History.Content_revision.equal left.content_revision right.content_revision
    && Int.equal left.generation right.generation
  ;;

  let same_bookmark left right =
    same_anchor left.anchor right.anchor
    && Float.equal left.offset right.offset
    && Option.equal same_anchor left.trailing right.trailing
  ;;

  let has_unkept_edit t =
    Option.exists t.history_edit ~f:(fun form ->
      not (String.equal form.text (Desktop_history_review.Offer.original form.offer)))
    || Option.exists t.pending_edit ~f:Desktop_pending_review.has_edit
  ;;

  let editor_unchanged t =
    let { edit
        ; stamp
        ; selection
        ; preedit
        ; authority
        ; checkpoint
        ; restoration
        ; bookmark
        ; _
        }
      =
      t
    in
    let history () = Option.map t.history_edit ~f:(fun form -> form, form.text) in
    let pending () =
      Option.map t.pending_edit ~f:(fun form -> form, Desktop_pending_review.text form)
    in
    let history_edit = history () in
    let pending_edit = pending () in
    fun () ->
      matches_edit t edit
      && Option.equal Stamp.equal stamp t.stamp
      && Option.equal Input.Selection.equal selection t.selection
      && Bool.equal preedit t.preedit
      && Option.equal phys_equal authority t.authority
      && phys_equal checkpoint t.checkpoint
      && equal_restoration restoration t.restoration
      && Option.equal same_bookmark bookmark t.bookmark
      && Option.equal
           (fun (original, text) (current, updated) ->
              phys_equal original current && String.equal text updated)
           history_edit
           (history ())
      && Option.equal
           (fun (original, text) (current, updated) ->
              phys_equal original current && Option.equal String.equal text updated)
           pending_edit
           (pending ())
  ;;

  let unchanged t =
    let editor = editor_unchanged t in
    let reading = Reading.position_unchanged t.reading in
    fun () -> editor () && reading ()
  ;;

  let clear_if_unchanged t expected =
    if Option.exists t.stamp ~f:(Stamp.equal expected)
    then (
      set_text t "";
      t.selection <- None)
  ;;
end

module Key = Desktop_session_pool.Key

type t = { mutable recent : (Key.t * Entry.t) list }

let capacity = 8
let create () = { recent = [] }

let is_evictable entry =
  String.is_empty (Entry.text entry)
  && (not (Entry.has_cleared_restored_draft entry))
  && Option.is_none (Entry.pending_edit entry)
  && Option.is_none (Entry.history_edit entry)
;;

let entries t = List.map t.recent ~f:snd

let requires_quit_review t =
  List.exists t.recent ~f:(fun (_, entry) -> not (is_evictable entry))
;;

let forget t ~origin ~principal reference =
  let key = Key.create ~origin ~principal ~reference in
  t.recent <- List.filter t.recent ~f:(fun (stored, _) -> not (Key.equal key stored))
;;

let can_open t ~origin ~principal ~reference =
  List.length t.recent < capacity
  || List.exists t.recent ~f:(fun (key, entry) ->
    is_evictable entry
    || Option.exists reference ~f:(fun reference ->
      Key.equal key (Key.create ~origin ~principal ~reference)))
;;

let open_entry t ~origin ~principal ~reference ~on_change =
  let key = Key.create ~origin ~principal ~reference in
  let matches (stored, _) = Key.equal stored key in
  let keep entry rest =
    t.recent <- (key, entry) :: rest;
    Some entry
  in
  match List.find t.recent ~f:matches with
  | Some (_, entry) ->
    Reading.restore (Entry.reading entry);
    keep entry (List.filter t.recent ~f:(Fn.non matches))
  | None when List.length t.recent < capacity -> keep (Entry.create ~on_change) t.recent
  | None ->
    (match List.find (List.rev t.recent) ~f:(fun (_, entry) -> is_evictable entry) with
     | Some (evicted, _) ->
       keep
         (Entry.create ~on_change)
         (List.filter t.recent ~f:(fun (key, _) -> not (Key.equal key evicted)))
     | None -> None)
;;

let%expect_test "draft pressure preserves edits and keys exact principal ownership" =
  let t = create () in
  let principal =
    P.Id.Principal.of_string "pri_draft_owner" |> Result.ok |> Option.value_exn
  in
  let other =
    P.Id.Principal.of_string "pri_other_owner" |> Result.ok |> Option.value_exn
  in
  let server_id =
    P.Id.Server.of_string "srv_draft_test" |> Result.ok |> Option.value_exn
  in
  let make_reference index =
    let session_id =
      P.Id.Session.of_string (sprintf "ses_draft_%d" index)
      |> Result.ok
      |> Option.value_exn
    in
    P.Session_ref.create ~server_id ~session_id
  in
  let references = List.init capacity ~f:make_reference in
  let window =
    Gpuio_protocol.Window_id.create ~slot:1L ~generation:1L |> Or_error.ok_exn
  in
  let node = Gpuio_protocol.Node_id.create ~slot:1L ~generation:1L |> Or_error.ok_exn in
  let snapshot revision text =
    let revision = Input.Revision.of_int64 revision |> Or_error.ok_exn in
    let size = String.length text in
    let selection = Input.Selection.create ~anchor:size ~head:size |> Or_error.ok_exn in
    Input.Expert.snapshot
      ~window
      ~node
      ~revision
      ~text
      ~selection
      ~composition:None
      ~focused:true
    |> Or_error.ok_exn
  in
  let origin = Desktop_session_pool.Origin.embedded in
  let open_local reference principal =
    open_entry t ~origin ~reference ~principal ~on_change:ignore
  in
  List.iter references ~f:(fun reference ->
    let entry = open_local reference principal |> Option.value_exn in
    Entry.update entry (snapshot 1L "unsent α"));
  let first = List.hd_exn references in
  let fresh = make_reference capacity in
  assert (can_open t ~origin ~principal ~reference:(Some first));
  let another_approval = Desktop_session_pool.Origin.named_approval () in
  assert (not (can_open t ~origin:another_approval ~principal ~reference:(Some first)));
  assert (not (can_open t ~origin ~principal ~reference:None));
  assert (Option.is_none (open_local fresh principal));
  assert (Option.is_none (open_local first other));
  let exact = open_local first principal |> Option.value_exn in
  let original = Entry.stamp exact |> Option.value_exn in
  let edited = snapshot 2L "still unsent β" in
  Entry.update exact edited;
  Entry.clear_if_unchanged exact original;
  print_endline (Entry.text exact);
  [%expect {| still unsent β |}];
  let submitted_edit = Entry.edit exact in
  Entry.update exact (snapshot 3L "still unsent β");
  assert (Entry.matches_edit exact submitted_edit);
  Entry.update exact (snapshot 4L "a changed draft");
  Entry.update exact (snapshot 5L "still unsent β");
  assert (not (Entry.matches_edit exact submitted_edit));
  let last = List.last_exn references in
  let empty = open_local last principal |> Option.value_exn in
  Entry.clear_if_unchanged empty (Entry.stamp empty |> Option.value_exn);
  let isolated = open_local first other |> Option.value_exn in
  assert (String.is_empty (Entry.text isolated));
  assert (String.equal "still unsent β" (Entry.text exact));
  Entry.update isolated (snapshot 3L (String.make (256 * 1024) 'x'));
  assert (not (can_open t ~origin ~principal ~reference:None));
  let named = create () in
  let open_named origin =
    open_entry named ~origin ~principal ~reference:first ~on_change:ignore
    |> Option.value_exn
  in
  let approval = Desktop_session_pool.Origin.named_approval () in
  let reapproval = Desktop_session_pool.Origin.named_approval () in
  Entry.update (open_named approval) (snapshot 1L "private to the first pairing");
  assert (String.is_empty (Entry.text (open_named reapproval)));
  assert (String.equal (Entry.text (open_named approval)) "private to the first pairing");
  print_endline "another verified principal receives an empty editor";
  [%expect {| another verified principal receives an empty editor |}]
;;
