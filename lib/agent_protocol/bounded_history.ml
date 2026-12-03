open! Core

let entry_bytes entry =
  1 + String.length (Jsonaf.to_string (Public_history.to_json entry))
;;

let limit_error () =
  Protocol_error.create
    Resource_limit
    ~message:"history item identity cannot fit the subscribed byte budget"
    ~retryable:false
    ()
;;

let admit_entry budget entry =
  let bytes = entry_bytes entry in
  if bytes <= budget.History_budget.max_bytes
  then Ok (entry, bytes)
  else (
    let%bind.Result placeholder = Public_history.oversized entry ~encoded_bytes:bytes in
    let bytes = entry_bytes placeholder in
    if bytes <= budget.max_bytes then Ok (placeholder, bytes) else Error (limit_error ()))
;;

let take_tail budget newest_first ~project =
  let open Result.Let_syntax in
  let rec take count left accumulated = function
    | [] -> Ok (accumulated, false)
    | _ :: _ when count = 0 -> Ok (accumulated, true)
    | next :: rest ->
      let%bind next = project next in
      let%bind next, bytes = admit_entry budget next in
      if bytes > left
      then Ok (accumulated, true)
      else take (count - 1) (left - bytes) (next :: accumulated) rest
  in
  take budget.History_budget.max_entries budget.max_bytes [] newest_first
;;

let validate_entries budget entries =
  let invalid () =
    Error (Protocol_error.invalid_request "subscribed history exceeds admission")
  in
  let rec validate remaining bytes = function
    | [] -> Ok ()
    | _ :: _ when remaining = 0 -> invalid ()
    | entry :: rest ->
      let size = entry_bytes entry in
      let invalid_marker =
        match entry.body with
        | Oversized { encoded_bytes } -> encoded_bytes <= budget.History_budget.max_bytes
        | Full _ | Visible _ | Redacted _ -> false
      in
      if invalid_marker || size > bytes
      then invalid ()
      else validate (remaining - 1) (bytes - size) rest
  in
  validate budget.History_budget.max_entries budget.max_bytes entries
;;

let append budget (window : Public_history.Window.t) entries ~discard_previous =
  let open Result.Let_syntax in
  let%bind () = validate_entries budget entries in
  let newest = List.rev entries in
  let newest = if discard_previous then newest else newest @ List.rev window.entries in
  let%map entries, clipped = take_tail budget newest ~project:Result.return in
  let reached_start = window.reached_start && not (discard_previous || clipped) in
  { window with
    entries
  ; previous_cursor = None
  ; next_cursor = None
  ; reached_start
  ; structurally_complete =
      reached_start && window.reached_end && window.structurally_complete
  }
;;

let validate_snapshot budget snapshot =
  let open Result.Let_syntax in
  let fields = Public_snapshot.fields snapshot in
  let%bind () = validate_entries budget fields.canonical_history.entries in
  let%bind () = validate_entries budget fields.deferred_entries in
  match fields.effective_history with
  | None -> Ok ()
  | Some window -> validate_entries budget window.entries
;;

let advance_deferred budget deferred (event : Public_durable_event.t) =
  match event.body with
  | Full (History_message_deferred entry) | Filtered (History_message_deferred entry) ->
    let open Result.Let_syntax in
    let%bind () = validate_entries budget [ entry ] in
    let%map entries, _ =
      take_tail budget (entry :: List.rev deferred) ~project:Result.return
    in
    entries
  | Full (Bounded_append { deferred_entries; _ })
  | Filtered (Bounded_append { deferred_entries; _ }) ->
    let%map.Result () = validate_entries budget deferred_entries in
    deferred_entries
  | Full (History_appended _ | History_replaced _ | Moderator_overlay_changed _ | Shared _)
  | Filtered
      (History_appended _ | History_replaced _ | Moderator_overlay_changed _ | Shared _)
  | Hidden -> Ok deferred
;;
