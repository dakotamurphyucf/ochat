open! Core
open Public_durable_admission_test
module H = P.Public.History
module Projection = Agent_client.Projection

let source_entry n bytes =
  let id =
    History_entry.Id.create ~namespace:"bound-test" ~sequence:n |> Result.ok_or_failwith
  in
  let module Payload = History_entry.Payload in
  let semantic =
    Payload.Semantic.create
      (Message
         { form = Input
         ; role = User
         ; phase = Absent
         ; content =
             [ Text { text = String.make bytes 'x'; annotations = []; logprobs = Absent }
             ]
         })
      ~metadata:Payload.Metadata.empty
    |> Result.ok_or_failwith
  in
  let text = Payload.authored semantic in
  History_entry.create_with_id ~id text
;;

let entry n bytes = H.full (source_entry n bytes) ~provenance:Canonical |> ok

let durable ~sequence internal public =
  let source =
    P.Event.Durable.of_payload
      ~session_id
      ~sequence
      ~revision:sequence
      ~timestamp
      internal
  in
  D.of_internal_envelope
    source
    ~body:(Full public)
    ~extension_status:None
    ~instruction_status:None
    ~replacement_snapshot:None
  |> ok
  |> D.to_json
  |> D.of_json
  |> ok
;;

let%expect_test
    "bounded append cannot bridge an omitted predecessor and recovery re-admits the tail"
  =
  let budget = P.History_budget.create ~max_entries:3 ~max_bytes:1024 |> ok in
  let a, b, c, d = entry 1 15, entry 2 400, entry 3 20, entry 4 3000 in
  let placeholder, _ = P.Bounded_history.admit_entry budget d |> ok in
  assert (P.History.Id.equal d.id placeholder.id);
  assert (Option.is_none (H.full_payload placeholder));
  let original = P.Public.Snapshot.fields snapshot in
  let replace entries = { original.canonical_history with entries } in
  let snapshot =
    P.Public.Snapshot.create { original with canonical_history = replace [ a ] } |> ok
  in
  let bounded = Projection.install_bounded_snapshot budget snapshot |> ok in
  let event =
    durable
      ~sequence:2L
      (History_appended [])
      (Bounded_append
         { entries = [ c; placeholder ]; discard_previous = true; deferred_entries = [] })
  in
  let after = Projection.apply_event bounded event |> ok in
  let entries =
    (P.Public.Snapshot.fields (Projection.snapshot after)).canonical_history.entries
  in
  let recovered =
    P.Public.Snapshot.create { original with canonical_history = replace [ a; b; c; d ] }
    |> ok
  in
  let replacement =
    durable
      ~sequence:3L
      (History_replaced
         { entries = []
         ; previous_cursor = None
         ; next_cursor = None
         ; reached_start = true
         ; reached_end = true
         ; structurally_complete = true
         })
      (History_replaced (replace [ c ]))
  in
  let after_replacement = Projection.apply_event after replacement |> ok in
  let observed = P.Public.Snapshot.fields (Projection.snapshot after_replacement) in
  print_s
    [%sexp
      (List.equal H.equal entries [ c; placeholder ] : bool)
    , (List.equal H.equal observed.canonical_history.entries [ c ] : bool)
    , (observed.latest_event_sequence : int64)
    , (Result.is_error (Projection.apply_event after event) : bool)
    , (Result.is_error (Projection.install_bounded_snapshot budget recovered) : bool)
    , (Result.is_error
         (Projection.apply_event (Projection.install_snapshot snapshot) event)
       : bool)];
  [%expect {| (true true 3 true true true) |}]
;;

let%expect_test "oversized items roundtrip with their measured projected size" =
  let budget = P.History_budget.create ~max_entries:1 ~max_bytes:512 |> ok in
  let source = entry 7 4_000 in
  let placeholder, bytes = P.Bounded_history.admit_entry budget source |> ok in
  let restored = H.of_json (H.to_json placeholder) |> ok in
  let encoded_bytes =
    match restored.body with
    | Oversized { encoded_bytes } -> encoded_bytes
    | Full _ | Visible _ | Redacted _ -> 0
  in
  print_s
    [%sexp
      (encoded_bytes = P.Bounded_history.entry_bytes source : bool)
    , (bytes <= budget.max_bytes : bool)
    , (H.equal placeholder restored : bool)];
  [%expect {| (true true true) |}]
;;

let%expect_test
    "bounded projection measures a valid payload beyond the public wrapper byte limit"
  =
  let budget = P.History_budget.create ~max_entries:1 ~max_bytes:512 |> ok in
  let source = source_entry 9 ((16 * 1024 * 1024) - 310) in
  let bounded = H.full ~budget source ~provenance:Canonical |> ok in
  let legacy_over_limit = Result.is_error (H.full source ~provenance:Canonical) in
  let validated_marker =
    Result.is_ok (P.Bounded_history.validate_entries budget [ bounded ])
  in
  print_s
    [%sexp
      (legacy_over_limit : bool)
    , (validated_marker : bool)
    , (P.History.Id.equal bounded.id (History_entry.id source) : bool)];
  [%expect {| (true true true) |}]
;;
