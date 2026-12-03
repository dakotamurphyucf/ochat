open! Core
module P = Agent_protocol

type t =
  { session_id : P.Id.Session.t
  ; generation : int
  ; revision : int64
  ; original : P.History_edit.t
  ; later_entries : int option
  }

let session_id t = t.session_id
let generation t = t.generation
let revision t = t.revision
let id t = P.History_edit.history_id t.original
let content_revision t = P.History_edit.expected_content_revision t.original
let intent t = t.original
let original t = P.History_edit.text t.original
let later_entries t = t.later_entries

let edit t ~text =
  P.History_edit.create
    ~history_id:(id t)
    ~expected_content_revision:(P.History_edit.expected_content_revision t.original)
    ~text
    ~mode:Save_only
;;

let for_window (window : P.Public.History.Window.t) ~session_id ~generation ~revision =
  let tail = List.length window.entries - 1 in
  List.filter_mapi window.entries ~f:(fun index entry ->
    let open Option.Let_syntax in
    let%bind payload = P.Public.History.full_payload entry in
    let%bind parts =
      P.History_edit.plain_user_parts payload ~provenance:entry.provenance
    in
    let text = String.concat parts in
    let%bind () = Gpuio.Text_input.validate_text ~mode:Multiline text |> Result.ok in
    let%map original =
      P.History_edit.create
        ~history_id:entry.id
        ~expected_content_revision:entry.content_revision
        ~text
        ~mode:Save_only
      |> Result.ok
    in
    { session_id
    ; generation
    ; revision
    ; original
    ; later_entries = Option.some_if window.reached_end (tail - index)
    })
;;
