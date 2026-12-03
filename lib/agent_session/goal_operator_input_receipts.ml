open! Core
module P = Agent_protocol
module I = P.Goal_operator_input

module Key = struct
  module T = struct
    type t = P.Id.Principal.t * P.Idempotency_key.t [@@deriving compare, sexp]
  end

  include T
  include Comparator.Make (T)
end

module Checkpoint = struct
  include P.Id.Moderator_execution
  include Comparator.Make (P.Id.Moderator_execution)
end

type t =
  { receipts : I.Receipt.t Map.M(Key).t
  ; checkpoints : Set.M(Checkpoint).t
  }

let field = "goal_operator_input_receipts"

let empty =
  { receipts = Map.empty (module Key); checkpoints = Set.empty (module Checkpoint) }
;;

let equal t other = Map.equal I.Receipt.equal t.receipts other.receipts
let entries t = Map.data t.receipts
let invalid message = Error (P.Error.invalid_request message)

let find t ~principal_id ~(query : I.Receipt_query.t) =
  match Map.find t.receipts (principal_id, query.key) with
  | None -> Ok None
  | Some receipt when I.Receipt.matches_query receipt query -> Ok (Some receipt)
  | Some _ ->
    Error
      (P.Error.create
         Idempotency_conflict
         ~message:"Goal input key belongs to another original intent"
         ~retryable:false
         ())
;;

let add t (receipt : I.Receipt.t) =
  let open Result.Let_syntax in
  let%bind () = P.Run_limits.check_count (Map.length t.receipts + 1) in
  let checkpoint = receipt.selection.checkpoint in
  if Set.mem t.checkpoints checkpoint
  then invalid "Goal input checkpoint already has an admission receipt"
  else (
    match Map.add t.receipts ~key:(receipt.principal_id, receipt.key) ~data:receipt with
    | `Duplicate -> invalid "duplicate Goal input receipt key"
    | `Ok receipts -> Ok { receipts; checkpoints = Set.add t.checkpoints checkpoint })
;;

let validate_transition ~previous t ~validate_new =
  Map.symmetric_diff previous.receipts t.receipts ~data_equal:I.Receipt.equal
  |> Sequence.fold ~init:(Ok ()) ~f:(fun accumulated (_, change) ->
    let%bind.Result () = accumulated in
    match change with
    | `Right receipt -> validate_new receipt
    | `Left _ | `Unequal _ ->
      invalid "immutable Goal input receipt changed or disappeared")
;;

let fields t =
  if Map.is_empty t.receipts
  then []
  else [ field, Persistence_codec.list_json I.Receipt.to_json (entries t) ]
;;

let of_field = function
  | None -> Ok empty
  | Some json ->
    let%bind.Result rows = P.Run_limits.list I.Receipt.of_json json in
    List.fold_result rows ~init:empty ~f:add
;;

let shape =
  let open Persistence_codec in
  let scalar = Document_schema.Shape.value in
  let selection =
    shape_exn
      [ "session", fields_shape [ "server_id"; "session_id" ]
      ; "goal_id", scalar
      ; "run_id", scalar
      ; ( "source"
        , fields_shape
            [ "script_id"; "source_sha256"; "generation"; "installation_epoch" ] )
      ; "checkpoint", scalar
      ; "event_sequence", scalar
      ; "configuration_revision", scalar
      ; "catalog_revision", scalar
      ; "goal_revision", scalar
      ; "run_revision", scalar
      ]
  in
  shape_exn
    [ "selection", selection
    ; "principal_id", scalar
    ; "key", scalar
    ; "request_sha256", scalar
    ; "history_id", scalar
    ; "operation_id", scalar
    ; "session_revision", scalar
    ]
  |> array_shape_exn
;;
