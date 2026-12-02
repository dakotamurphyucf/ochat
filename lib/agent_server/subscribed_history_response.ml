open! Core
module P = Agent_protocol

type admitted_attach =
  { replay : P.Method_result.Attach.replay
  ; budget : P.History_budget.t
  ; deferred : Principal_projection.bounded_deferred
  }

let fits_envelope ~frame envelope =
  String.length (Jsonaf.to_string (P.Envelope.to_json envelope)) <= frame
;;

let frame_error () =
  P.Error.create
    Resource_limit
    ~message:"bounded session state cannot fit the negotiated frame"
    ~retryable:false
    ()
;;

let attach
      principal
      ~frame
      ~(requested : P.History_budget.t)
      attachment
      source
      ~reclaim_token
  =
  let module Attach = P.Public.Result.Attach in
  let open Result.Let_syntax in
  (* The dispatcher admits identifiers up to 256 encoded bytes. Leave room
     for that identifier and the remaining JSON-RPC envelope fields. *)
  let result_cap = frame - 512 in
  let rec fit max_bytes =
    let%bind budget =
      P.History_budget.create ~max_entries:requested.max_entries ~max_bytes
    in
    let%bind snapshot, deferred =
      Principal_projection.bounded_snapshot principal budget source
    in
    let replay = Attach.Bounded_snapshot { snapshot; budget } in
    let fields = P.Public.Snapshot.fields snapshot in
    let result =
      Attach.
        { attachment
        ; replay
        ; latest_event_sequence = fields.latest_event_sequence
        ; reclaim_token
        }
    in
    if String.length (Jsonaf.to_string (Attach.to_json result)) <= result_cap
    then
      Ok
        { replay = P.Method_result.Attach.Bounded_snapshot (Attach.replay_to_json replay)
        ; budget
        ; deferred
        }
    else if max_bytes > 512
    then fit (Int.max 512 (max_bytes / 2))
    else Error (frame_error ())
  in
  if frame < 2_048
  then Error (frame_error ())
  else fit (Int.min requested.max_bytes (result_cap / 3))
;;

let page pagination principal request snapshot =
  let%bind.Result window =
    Pagination.Subscribed_history.page pagination principal request snapshot
  in
  Principal_projection.page_snapshot principal snapshot window
;;
