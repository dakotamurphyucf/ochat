open! Core
module Protocol = Agent_protocol
module Public = Protocol.Public.History
module Payload = History_entry.Payload
module Semantic = Payload.Semantic
module View = Ochat_desktop_conversation.Transcript_view

let ok result =
  Result.map_error result ~f:(fun (error : Protocol.Error.t) -> error.message)
  |> Result.ok_or_failwith
;;

let id sequence =
  History_entry.Id.create ~namespace:"native reading" ~sequence |> Result.ok_or_failwith
;;

let semantics view =
  Semantic.create
    view
    ~metadata:{ Payload.Metadata.empty with call_id = Value "repeated-provider-id" }
  |> Result.ok_or_failwith
;;

let history ?content_revision sequence view =
  let payload = semantics view |> Payload.authored in
  let entry = History_entry.create_with_id ~id:(id sequence) payload in
  Public.full ?content_revision entry ~provenance:Canonical |> ok
;;

let call sequence input_bytes =
  history
    sequence
    (Call
       { kind = Function
       ; name = "read_file"
       ; namespace = Absent
       ; input_bytes
       ; async = Absent
       })
;;

let result sequence relation output =
  history sequence (Result { kind = Function; relation; output })
;;

let window entries : Public.Window.t =
  { entries
  ; previous_cursor = None
  ; next_cursor = None
  ; reached_start = true
  ; reached_end = true
  ; structurally_complete = true
  }
;;

let%expect_test "only an exact bound host call receives its result" =
  let entries =
    [ call 0 "first.json"
    ; call 1 "second.json"
    ; result 2 (Bound (id 1)) (Text "second result")
    ; result 3 Unresolved (Text "unresolved result")
    ; result 4 (Bound (id 0)) (Content [])
    ]
  in
  let rows = View.rows (window entries) ~live:None in
  List.iter rows ~f:(fun (row : View.row) ->
    match row.content with
    | Tool tool ->
      printf
        "%s %s %s\n"
        tool.name
        (Option.value tool.arguments ~default:"(standalone)")
        (match tool.status, tool.results with
         | Result_received, [] -> "empty result received"
         | Result_received, [ Text value ] -> value
         | _ -> "unexpected result")
    | Message _ | Notice _ -> failwith "Expected a tool row");
  [%expect
    {|
    read_file first.json empty result received
    read_file second.json second result
    Tool result (standalone) unresolved result
    |}]
;;

let%expect_test "visible and redacted body selection retains exact admitted UTF-8" =
  let text = "Keep \twhitespace and café 你\n\n```ocaml\n  let x = Some 42\n```\n" in
  let source =
    semantics
      (Message
         { form = Output
         ; role = Assistant
         ; content =
             [ Text { text; annotations = []; logprobs = Absent }
             ; Unknown { kind = "private-extension"; raw = `String "raw content" }
             ]
         ; phase = Absent
         })
  in
  let visible = Public.Visible.of_semantic source |> Option.value_exn in
  let content_revision = Protocol.History.Content_revision.of_int64 1L |> ok in
  let projected =
    Public.visible ~content_revision (id 0) ~provenance:Canonical visible |> ok
  in
  let redacted =
    Public.redacted
      (id 1)
      ~provenance:Canonical
      (Public.Redaction.create ~disclosed_header:None)
    |> ok
  in
  let oversized =
    Public.oversized (call 2 "withheld-argument") ~encoded_bytes:2048 |> ok
  in
  match View.rows (window [ projected; redacted; oversized ]) ~live:None with
  | [ { content =
          Message
            { author = Assistant
            ; edited = true
            ; incomplete = false
            ; parts = [ Text actual; Unavailable _ ]
            }
      ; _
      }
    ; { content = Notice withheld; _ }
    ; { content = Notice bounded; _ }
    ] ->
    printf
      "exact visible bytes = %b\n%s\n%s\n"
      (String.equal text actual)
      withheld
      bounded;
    [%expect
      {|
      exact visible bytes = true
      Entry withheld by the host
      Entry exceeds the current history window (2048 bytes).
      |}]
  | _ -> failwith "Incorrect public history presentation"
;;

let%expect_test "reusing a saved user turn requires complete readable text" =
  let plain text = Payload.Content.Text { text; annotations = []; logprobs = Absent } in
  let user content =
    Semantic.Message { form = Input; role = User; content; phase = Absent }
  in
  let visible sequence content =
    let projected =
      Public.Visible.of_semantic (semantics (user content)) |> Option.value_exn
    in
    Public.visible (id sequence) ~provenance:Canonical projected |> ok
  in
  let parts = [ plain "café 🧪\n"; plain "  keep the indentation\n" ] in
  let complete = history 0 (user parts) in
  let incomplete =
    visible
      2
      (parts @ [ Unknown { kind = "private-extension"; raw = `String "withheld" } ])
  in
  let redacted =
    Public.redacted
      (id 3)
      ~provenance:Canonical
      (Public.Redaction.create ~disclosed_header:None)
    |> ok
  in
  let oversized = Public.oversized complete ~encoded_bytes:300_000 |> ok in
  let text = Some "café 🧪\n  keep the indentation\n" in
  List.iter
    [ "full", complete, text
    ; "visible", visible 1 parts, text
    ; "redacted part", incomplete, None
    ; "redacted turn", redacted, None
    ; "oversized", oversized, None
    ; "empty", history 4 (user [ plain "" ]), None
    ]
    ~f:(fun (label, entry, expected) ->
      printf
        "%s: %b\n"
        label
        (Option.equal String.equal (View.saved_user_text entry) expected));
  [%expect
    {|
    full: true
    visible: true
    redacted part: true
    redacted turn: true
    oversized: true
    empty: true
    |}]
;;

let%expect_test "Conversation placement and fresh inspector visibility use content width" =
  let module Inspector = Ochat_desktop_conversation.Conversation_inspector in
  let module State = Ochat_desktop_conversation.Conversation_inspector_state in
  List.iter [ 540.; 541.; 760.; 761.; 1019.; 1020. ] ~f:(fun width ->
    let state = State.create () in
    printf
      "%.0f %s %b\n"
      width
      (Sexp.to_string (Inspector.sexp_of_placement (Inspector.placement ~width)))
      (State.is_open state ~width));
  let state = State.create () in
  assert (State.is_open state ~width:1020.);
  State.select state Recovery;
  assert (State.is_open state ~width:390.);
  State.close state;
  State.remount state;
  assert (not (State.is_open state ~width:1208.));
  assert (State.Section.equal (State.selected state) Recovery);
  assert (Option.is_none (State.opener_focus state));
  State.toggle state ~width:1208.;
  assert (State.is_open state ~width:1208. && State.focus_pane state);
  State.move_row state;
  assert (State.Section.equal (State.selected state) Goals);
  [%expect
    {|
    540 Full_track false
    541 Overlay false
    760 Overlay false
    761 Docked false
    1019 Docked false
    1020 Docked true
    |}]
;;

let%test_unit
    "saved edit offers require complete canonical text and a known tail for counts"
  =
  let module Offer = Ochat_desktop_conversation.History_edit_offer in
  let user text =
    Semantic.Message
      { form = Input
      ; role = User
      ; content = [ Text { text; annotations = []; logprobs = Absent } ]
      ; phase = Absent
      }
  in
  let first = history 0 (user "Keep the original café 🧪.") in
  let visible =
    Public.Visible.of_semantic (semantics (user "projected")) |> Option.value_exn
  in
  let entries =
    [ first
    ; Public.visible (id 1) ~provenance:Canonical visible |> ok
    ; Public.redacted
        (id 2)
        ~provenance:Canonical
        (Public.Redaction.create ~disclosed_header:None)
      |> ok
    ; Public.oversized (history 3 (user "withheld")) ~encoded_bytes:8192 |> ok
    ; history 4 (user "not\000native input")
    ; call 5 "argument"
    ]
  in
  let source = window entries in
  let offers reached_end =
    Offer.for_window
      { source with reached_end }
      ~session_id:(Protocol.Id.Session.of_string "ses_edit_offer" |> ok)
      ~generation:1
      ~revision:4L
  in
  List.iter [ true; false ] ~f:(fun complete ->
    let offered = List.hd_exn (offers complete) in
    assert (List.length (offers complete) = 1);
    assert (Protocol.History.Id.equal first.id (Offer.id offered));
    assert (String.equal (Offer.original offered) "Keep the original café 🧪.");
    assert (
      Option.equal Int.equal (Offer.later_entries offered) (Option.some_if complete 5));
    let replacement = Offer.edit offered ~text:"" |> ok in
    assert (
      Protocol.History_edit.Mode.equal (Protocol.History_edit.mode replacement) Save_only))
;;
