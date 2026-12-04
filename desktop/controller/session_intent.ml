open! Core
module P = Agent_protocol
module C = Agent_client

module Prompt_upgrade = struct
  type t =
    { generation : int
    ; revision : int64
    ; prompt_id : P.Id.Prompt_definition.t
    ; target : P.Id.Prompt_revision.t
    }
  [@@deriving equal]
end

module Mutation = struct
  type t =
    | Create
    | Attach
    | Guarded_attach
    | Start
    | Stop
    | Send
    | Cancel
    | Delete of P.Session.Delete_request.policy
    | Detach
    | Cancel_pending
    | Replace_pending
    | Edit_history of
        { id : P.History.Id.t
        ; expected_content_revision : P.History.Content_revision.t
        ; mode : P.History_edit.Mode.t
        }
    | Continue_history
    | Update_configuration of { expected_revision : int64 }
    | Upgrade_prompt of Prompt_upgrade.t
    | Update_metadata
    | Update_organization
    | Respond_permission of P.Id.Permission.t
    | Start_run
  [@@deriving equal]

  let method_name = function
    | Create -> "session.create"
    | Attach -> "session.attach"
    | Guarded_attach -> "session.attach_observed"
    | Start -> "session.start"
    | Stop -> "session.stop"
    | Send -> "session.send_message"
    | Cancel -> "session.cancel_operation"
    | Delete _ -> "session.delete"
    | Detach -> "session.detach"
    | Cancel_pending -> "session.cancel_pending_input"
    | Replace_pending -> "session.replace_pending_input"
    | Edit_history _ -> "session.edit_history"
    | Continue_history -> "session.continue_history"
    | Update_configuration _ -> "session.configuration_update"
    | Upgrade_prompt _ -> "session.upgrade_prompt"
    | Update_metadata -> "session.update_metadata"
    | Update_organization -> "session.update_organization"
    | Respond_permission _ -> "permission.respond"
    | Start_run -> "session.run.start"
  ;;
end

module Pending = struct
  type t =
    { mutation : Mutation.t
    ; command : C.Connection.pending_command
    }

  let identity t = C.Connection.pending_identity t.command
  let original t = t.command
  let is_send t = Mutation.equal t.mutation Send

  let is_attachment t =
    Mutation.equal t.mutation Attach || Mutation.equal t.mutation Guarded_attach
  ;;

  let is_start_run t = Mutation.equal t.mutation Start_run
  let is_delete t ~policy = Mutation.equal t.mutation (Delete policy)

  let is_configuration_update t =
    match t.mutation with
    | Update_configuration _ -> true
    | _ -> false
  ;;

  let is_permission_response t ~id = Mutation.equal t.mutation (Respond_permission id)

  let prompt_upgrade t =
    match t.mutation with
    | Upgrade_prompt target -> Some target
    | _ -> None
  ;;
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

let transfer t ~from =
  t.commands <- from.commands;
  clear from
;;

let retain_pending t mutation command =
  let token = { Pending.mutation; command } in
  t.commands <- token :: t.commands;
  token
;;

let has_mutation t (mutation : Mutation.t) =
  List.exists t.commands ~f:(fun token ->
    match token.mutation, mutation with
    | Upgrade_prompt _, Upgrade_prompt _ -> true
    | _ -> Mutation.equal token.mutation mutation)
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
  | (Attach | Guarded_attach), Committed (Attached_session session_id) ->
    for_session session_id Recovered_attach
  | Delete _, Committed (Deleted_session session_id)
  | Detach, Committed (Session_mutation { session_id; _ }) ->
    for_session session_id Recovered_detach
  | ( ( Start
      | Stop
      | Cancel
      | Cancel_pending
      | Replace_pending
      | Update_metadata
      | Update_organization )
    , Committed (Session_mutation { session_id; _ }) )
  | Send, Committed (Sent_message { session_id; _ })
  | Continue_history, Committed (Continued_history { session_id; _ }) ->
    for_session session_id Settled
  | ( Update_configuration { expected_revision }
    , Committed (Configuration_updated { session_id; revision }) )
    when Int64.(expected_revision < max_value && equal (succ expected_revision) revision)
    -> for_session session_id Settled
  | Upgrade_prompt { revision; _ }, Committed (Session_mutation { session_id; mutation })
    when Int64.(mutation.revision > revision) -> for_session session_id Settled
  | ( Edit_history { id; expected_content_revision; mode }
    , Committed
        (Edited_history { session_id; history_id; content_revision; continuation; _ }) )
    when P.History.Id.equal id history_id
         && (match mode, continuation with
             | Save_only, Not_requested | Edit_and_continue, (Started _ | Not_started _)
               -> true
             | _ -> false)
         && Option.exists
              (P.History.Content_revision.succ expected_content_revision |> Result.ok)
              ~f:(P.History.Content_revision.equal content_revision) ->
    for_session session_id Settled
  | Respond_permission expected, Committed (Permission_response (id, _))
    when P.Id.Permission.equal expected id -> retire Settled
  | Start_run, Committed (Accepted_run { session_id; receipt })
    when P.Run_receipt.Kind.equal receipt.kind Admission
         && Option.equal
              P.Idempotency_key.equal
              (Pending.identity token).idempotency_key
              (Some receipt.key) -> for_session session_id Settled
  | _, Committed _ ->
    Error (P.Error.invalid_request "unexpected committed command receipt")
;;
