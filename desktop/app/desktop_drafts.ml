open! Core
module P = Agent_protocol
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

  type t =
    { mutable text : string
    ; mutable edit : edit
    ; mutable selection : Input.Selection.t option
    ; mutable stamp : Stamp.t option
    ; reading : Reading.t
    ; inspector : Inspector.t
    }

  let create ~on_change =
    { text = ""
    ; edit = ref ()
    ; selection = None
    ; stamp = None
    ; reading = Reading.create ~on_change ()
    ; inspector = Inspector.create ()
    }
  ;;

  let text t = t.text
  let edit t = t.edit
  let matches_edit t edit = phys_equal t.edit edit

  let set_text t text =
    if not (String.equal t.text text)
    then (
      t.text <- text;
      t.edit <- ref ())
  ;;

  let selection t = t.selection
  let stamp t = t.stamp
  let reading t = t.reading
  let inspector t = t.inspector

  let update t snapshot =
    if Option.is_none (Input.Snapshot.composition snapshot)
    then (
      set_text t (Input.Snapshot.text snapshot);
      t.selection <- Some (Input.Snapshot.selection snapshot);
      t.stamp <- Some (Stamp.of_snapshot snapshot))
  ;;

  let clear_if_unchanged t expected =
    if Option.exists t.stamp ~f:(Stamp.equal expected)
    then (
      set_text t "";
      t.selection <- None)
  ;;
end

module Key = struct
  type t =
    { principal : P.Id.Principal.t
    ; reference : P.Session_ref.t
    }
  [@@deriving equal]
end

type t = { mutable recent : (Key.t * Entry.t) list }

let capacity = 8
let create () = { recent = [] }
let is_empty entry = String.is_empty (Entry.text entry)
let has_unsent t = List.exists t.recent ~f:(fun (_, entry) -> not (is_empty entry))

let can_open t ~principal ~reference =
  List.length t.recent < capacity
  || List.exists t.recent ~f:(fun (key, entry) ->
    is_empty entry
    || Option.exists reference ~f:(fun reference ->
      Key.equal key { principal; reference }))
;;

let open_entry t ~principal ~reference ~on_change =
  let key = Key.{ principal; reference } in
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
    (match List.find (List.rev t.recent) ~f:(fun (_, entry) -> is_empty entry) with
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
  let open_entry reference principal =
    open_entry t ~reference ~principal ~on_change:ignore
  in
  List.iter references ~f:(fun reference ->
    let entry = open_entry reference principal |> Option.value_exn in
    Entry.update entry (snapshot 1L "unsent α"));
  let first = List.hd_exn references in
  let fresh = make_reference capacity in
  assert (can_open t ~principal ~reference:(Some first));
  assert (not (can_open t ~principal ~reference:None));
  assert (Option.is_none (open_entry fresh principal));
  assert (Option.is_none (open_entry first other));
  let exact = open_entry first principal |> Option.value_exn in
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
  let empty = open_entry last principal |> Option.value_exn in
  Entry.clear_if_unchanged empty (Entry.stamp empty |> Option.value_exn);
  let isolated = open_entry first other |> Option.value_exn in
  assert (String.is_empty (Entry.text isolated));
  assert (String.equal "still unsent β" (Entry.text exact));
  Entry.update isolated (snapshot 3L (String.make (256 * 1024) 'x'));
  assert (not (can_open t ~principal ~reference:None));
  print_endline "another verified principal receives an empty editor";
  [%expect {| another verified principal receives an empty editor |}]
;;
