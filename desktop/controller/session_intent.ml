open! Core
module P = Agent_protocol
module C = Agent_client

module Mutation = struct
  type t =
    | Create
    | Attach
    | Start
    | Send
    | Cancel
    | Detach
  [@@deriving equal]

  let method_name = function
    | Create -> "session.create"
    | Attach -> "session.attach"
    | Start -> "session.start"
    | Send -> "session.send_message"
    | Cancel -> "session.cancel_operation"
    | Detach -> "session.detach"
  ;;
end

module Pending = struct
  type t =
    { mutation : Mutation.t
    ; command : C.Connection.pending_command
    }

  let identity t = C.Connection.pending_identity t.command
  let original t = t.command
end

module Outcome = struct
  type 'a t =
    | Accepted of 'a
    | Rejected of P.Error.t
    | Uncertain of Pending.t
end

type t = { mutable commands : Pending.t list }

let create () = { commands = [] }
let all t = t.commands
let clear t = t.commands <- []
let contains t token = List.mem t.commands token ~equal:phys_equal

let retain_pending t mutation command =
  let token = { Pending.mutation; command } in
  t.commands <- token :: t.commands;
  token
;;

let has_mutation t mutation =
  List.exists t.commands ~f:(fun token -> Mutation.equal token.mutation mutation)
;;

let settle t mutation ?key ~before ~pending = function
  | Ok value -> Outcome.Accepted value
  | Error failure ->
    let originals =
      List.filter (pending ()) ~f:(fun command ->
        let identity = C.Connection.pending_identity command in
        String.equal identity.method_name (Mutation.method_name mutation)
        && Option.for_all key ~f:(fun key ->
          Option.equal P.Idempotency_key.equal identity.idempotency_key (Some key))
        && not (List.mem before command ~equal:phys_equal))
    in
    (match originals with
     | [] -> Rejected failure
     | [ command ] ->
       let token = retain_pending t mutation command in
       Uncertain token
     | commands ->
       List.iter commands ~f:(fun command ->
         ignore (retain_pending t mutation command : Pending.t));
       Rejected
         (P.Error.create
            Conflict
            ~message:"multiple original commands require receipt verification"
            ~retryable:false
            ()))
;;

type settlement =
  | Unresolved
  | Settled
  | Failed of Mutation.t * P.Error.t
  | Recovered_create of P.Id.Session.t
  | Recovered_attach
  | Recovered_detach

let accept t (token : Pending.t) ~reference (receipt : P.Command_receipt.t) =
  let retire settlement =
    t.commands
    <- List.filter t.commands ~f:(fun retained -> not (phys_equal token retained));
    Ok settlement
  in
  let for_session session_id settlement =
    if
      Option.exists reference ~f:(fun target ->
        P.Id.Session.equal (P.Session_ref.session_id target) session_id)
    then retire settlement
    else Error (P.Error.invalid_request "receipt identifies a different session")
  in
  match token.mutation, receipt with
  | _, (Missing | Unavailable | Pending _) -> Ok Unresolved
  | mutation, Failed failure -> retire (Failed (mutation, failure))
  | Create, Committed (Created_session session_id) -> retire (Recovered_create session_id)
  | Attach, Committed (Attached_session session_id) ->
    for_session session_id Recovered_attach
  | Detach, Committed (Session_mutation { session_id; _ }) ->
    for_session session_id Recovered_detach
  | (Start | Cancel), Committed (Session_mutation { session_id; _ })
  | Send, Committed (Sent_message { session_id; _ }) -> for_session session_id Settled
  | _, Committed _ ->
    Error (P.Error.invalid_request "unexpected committed command receipt")
;;
