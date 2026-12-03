open! Core
module P = Agent_protocol
module C = Agent_client
module Authority = Library_service.Scope
module Retained_delete = P.Session_lifecycle.Retained_delete

type group_kind =
  | Project
  | Collection

type group =
  | Project_row of P.Organization_group.Project.t
  | Collection_row of P.Organization_group.Collection.t

type request =
  | Create_group of group_kind * P.Organization_group.Name.t
  | Rename_group of group * P.Organization_group.Name.t
  | Delete_group of group
  | Archive of P.Session_catalog.t
  | Restore of P.Session_catalog.t
  | Resume of P.Session_catalog.t

type archive_path =
  | Attached
  | Retained

let archive_path (row : P.Session_catalog.t) =
  match row.session.observed_state, row.session.active_operation, row.admission with
  | Stopped, None, Explicit_resume_required -> Some Retained
  | Stopped, None, Automatic when row.archived -> Some Retained
  | Stopped, None, Automatic -> Some Attached
  | _ -> None
;;

let key () =
  P.Id.Transaction.create () |> P.Id.Transaction.to_string |> P.Idempotency_key.of_string
;;

let changed message = P.Error.create Conflict ~message ~retryable:true ()

let expected scope row =
  P.Session_catalog.lifecycle_expected row ~server_id:(Authority.server_id scope)
;;

let lifecycle_request scope row idempotency_key =
  Result.map (expected scope row) ~f:(fun expected ->
    P.Session_lifecycle.Request.create ~expected ~idempotency_key)
;;

let dispatch_admin scope command =
  Authority.write scope ~method_name:(P.Command.method_name command) (fun connection ->
    C.Connection.request_without_history connection command |> Result.map ~f:ignore)
;;

let delete_retained scope expected ~policy =
  Authority.write scope ~method_name:Retained_delete.method_name (fun connection ->
    let open Result.Let_syntax in
    let%bind initialized_as =
      Result.of_option
        (C.Connection.initialization connection)
        ~error:(P.Error.invalid_request "The connection has no verified authority.")
    in
    let%bind idempotency_key = key () in
    let%bind request =
      Retained_delete.create
        ~expected
        ~policy
        ~confirmation:
          (P.Session_lifecycle.Expected.reference expected
           |> P.Session_ref.session_id
           |> P.Id.Session.to_string)
        ~idempotency_key
    in
    let%bind () = Authority.check scope in
    C.Admin.delete_retained_session connection ~initialized_as request
    |> Result.map ~f:ignore)
;;

let execute scope request =
  let host_id = Authority.server_id scope in
  let admin command =
    match Result.bind (key ()) ~f:command with
    | Ok command -> dispatch_admin scope command
    | Error error -> Authority.Settled (Error error)
  in
  match request with
  | Create_group (kind, name) ->
    admin (fun idempotency_key ->
      let request = P.Organization_request.Create.{ host_id; name; idempotency_key } in
      Ok
        (match kind with
         | Project -> P.Command.Project_create request
         | Collection -> Collection_create request))
  | Rename_group (Project_row row, name) ->
    admin (fun idempotency_key ->
      Ok
        (Project_update
           { host_id
           ; id = row.id
           ; expected_revision = row.revision
           ; name
           ; idempotency_key
           }))
  | Rename_group (Collection_row row, name) ->
    admin (fun idempotency_key ->
      Ok
        (Collection_update
           { host_id
           ; id = row.id
           ; expected_revision = row.revision
           ; name
           ; idempotency_key
           }))
  | Delete_group (Project_row row) ->
    admin (fun idempotency_key ->
      Ok
        (Project_delete
           { host_id; id = row.id; expected_revision = row.revision; idempotency_key }))
  | Delete_group (Collection_row row) ->
    admin (fun idempotency_key ->
      Ok
        (Collection_delete
           { host_id; id = row.id; expected_revision = row.revision; idempotency_key }))
  | Archive row ->
    (match archive_path row with
     | Some Retained ->
       (match expected scope row with
        | Ok expected -> delete_retained scope expected ~policy:Archive
        | Error error -> Settled (Error error))
     | Some Attached | None ->
       Settled
         (Error (changed "This session requires an existing management attachment.")))
  | Restore row ->
    admin (fun idempotency_key ->
      Result.map (lifecycle_request scope row idempotency_key) ~f:(fun request ->
        P.Command.Session_restore request))
  | Resume row ->
    Authority.write scope ~method_name:"session.resume" (fun connection ->
      let open Result.Let_syntax in
      let%bind idempotency_key = key () in
      let%bind request = lifecycle_request scope row idempotency_key in
      C.Admin.resume_session connection request |> Result.map ~f:ignore)
;;
