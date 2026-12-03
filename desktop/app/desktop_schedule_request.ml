open! Core
module P = Agent_protocol
module Control = P.Recurrence_control

type progress =
  | In_flight of { previously_unconfirmed : bool }
  | Awaiting_recheck
  | Settled

type original =
  { intent : Control.Intent.t
  ; mutable progress : progress
  }

type t = { mutable active : original option }

type status =
  | Clear
  | Sending
  | Unconfirmed

let create () = { active = None }
let intent original = original.intent

let unconfirmed original =
  match original.progress with
  | Awaiting_recheck | In_flight { previously_unconfirmed = true } -> true
  | Settled | In_flight { previously_unconfirmed = false } -> false
;;

let status t =
  match t.active with
  | Some { progress = In_flight _; _ } -> Sending
  | Some { progress = Awaiting_recheck; _ } -> Unconfirmed
  | None | Some { progress = Settled; _ } -> Clear
;;

let begin_request t (basis : P.Recurrence_query.Basis.t) action =
  let open Result.Let_syntax in
  match t.active with
  | Some _ ->
    Error
      (P.Error.create
         Conflict
         ~message:"An original schedule request is already pending."
         ~retryable:false
         ())
  | None ->
    let%bind key =
      P.Id.Transaction.(create () |> to_string) |> P.Idempotency_key.of_string
    in
    let%map intent =
      Control.Intent.create
        ~generation:basis.generation
        ~expected_catalog_revision:basis.catalog_revision
        ~key
        action
    in
    let original = { intent; progress = In_flight { previously_unconfirmed = false } } in
    t.active <- Some original;
    original
;;

let begin_recheck t =
  match t.active with
  | Some ({ progress = Awaiting_recheck; _ } as original) ->
    original.progress <- In_flight { previously_unconfirmed = true };
    Some original
  | Some { progress = In_flight _ | Settled; _ } | None -> None
;;

let ambiguous (error : P.Error.t) =
  Control.Acknowledgement.is_unavailable error
  ||
  match error.code with
  | Interrupted | Persistence_error | Internal_error | Server_shutting_down -> true
  | _ -> false
;;

let record t original result =
  match original.progress with
  | In_flight { previously_unconfirmed } ->
    (match result with
     | Error error when previously_unconfirmed || ambiguous error ->
       original.progress <- Awaiting_recheck
     | Ok _ | Error _ ->
       original.progress <- Settled;
       t.active <- None)
  | Awaiting_recheck | Settled -> ()
;;
