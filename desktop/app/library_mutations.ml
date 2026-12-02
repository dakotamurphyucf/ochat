open! Core
module P = Agent_protocol
module C = Agent_client
module Authority = Library_service.Scope
module H = C.Session_handle
module Selected = H.Selected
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
  | Rename_and_tag of P.Session_catalog.t * P.Session_metadata.Patch.t
  | Membership of P.Session_catalog.t * P.Session_organization.Patch.t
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
let history_budget = lazy (P.History_budget.create ~max_entries:1 ~max_bytes:8192)

let expected scope (row : P.Session_catalog.t) =
  let reference =
    P.Session_ref.create ~server_id:(Authority.server_id scope) ~session_id:row.session.id
  in
  P.Session_lifecycle.Expected.create
    ~reference
    ~generation:row.session.generation
    ~session_revision:row.session.revision
    ~lifecycle_revision:row.lifecycle_revision
;;

let with_attachment scope ~clock connection (row : P.Session_catalog.t) f =
  let open Result.Let_syntax in
  let%bind initialized_as =
    Result.of_option
      (C.Connection.initialization connection)
      ~error:(P.Error.invalid_request "The connection has no verified authority.")
  in
  let%bind history_budget = Lazy.force history_budget in
  let%bind expected = expected scope row in
  let%bind idempotency_key = key () in
  let request =
    P.Session_lifecycle.Observed_attach.create
      ~expected
      ~mode:Read_write
      ~history_budget
      ~idempotency_key
  in
  let%bind () = Authority.check scope in
  Eio.Switch.run
  @@ fun sw ->
  let%bind handle =
    H.attach_observed ~sw ~clock ~connection ~initialized_as ~request ()
  in
  Exn.protect
    ~finally:(fun () -> Eio.Cancel.protect (fun () -> H.close handle))
    ~f:(fun () ->
      let fields =
        P.Public.Snapshot.fields (C.Projection.snapshot (H.projection handle))
      in
      let%bind () =
        if
          Int.equal row.session.generation fields.session.generation
          && Int64.equal row.session.metadata_revision fields.session.metadata_revision
        then Ok ()
        else
          Error (changed "This session changed. Refresh and review the current values.")
      in
      f handle fields.session)
;;

let selected_write scope handle request =
  let open Result.Let_syntax in
  let%bind () = Authority.check scope in
  let%bind selected =
    Selected.create handle ~still_selected:(fun () -> Authority.is_current scope)
  in
  let%bind prepared = Selected.prepare selected request in
  Selected.execute prepared |> Result.map ~f:ignore
;;

let lifecycle_request scope row idempotency_key =
  Result.map (expected scope row) ~f:(fun expected ->
    P.Session_lifecycle.Request.create ~expected ~idempotency_key)
;;

let dispatch_admin scope command =
  Authority.write scope ~method_name:(P.Command.method_name command) (fun connection ->
    C.Connection.request_without_history connection command |> Result.map ~f:ignore)
;;

let archive_retained scope row =
  Authority.write scope ~method_name:Retained_delete.method_name (fun connection ->
    let open Result.Let_syntax in
    let%bind initialized_as =
      Result.of_option
        (C.Connection.initialization connection)
        ~error:(P.Error.invalid_request "The connection has no verified authority.")
    in
    let%bind expected = expected scope row in
    let%bind idempotency_key = key () in
    let%bind request =
      Retained_delete.create
        ~expected
        ~policy:Archive
        ~confirmation:(P.Id.Session.to_string row.session.id)
        ~idempotency_key
    in
    let%bind () = Authority.check scope in
    C.Admin.delete_retained_session connection ~initialized_as request
    |> Result.map ~f:ignore)
;;

let archive_attached scope (row : P.Session_catalog.t) handle (session : P.Session.t) =
  let open Result.Let_syntax in
  let%bind () = Authority.check scope in
  let reviewed = row.session.revision in
  (* The new attachment accounts for exactly one durable revision. Any
     other change requires a new confirmation against the current state. *)
  if not Int64.(reviewed < max_value && equal session.revision (succ reviewed))
  then Error (changed "This session changed. Refresh and review before archiving.")
  else (
    match session.observed_state, session.active_operation with
    | Stopped, None ->
      H.delete
        handle
        ~expected_revision:session.revision
        ~policy:Archive
        ~confirmation:(P.Id.Session.to_string row.session.id)
      |> Result.map ~f:ignore
    | _ -> Error (changed "Stop this session before archiving."))
;;

let execute scope ~clock request =
  let host_id = Authority.server_id scope in
  let scoped ~method_name row f =
    Authority.write scope ~method_name (fun connection ->
      with_attachment scope ~clock connection row f)
  in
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
  | Rename_and_tag (row, patch) ->
    scoped ~method_name:"session.update_metadata" row (fun handle session ->
      selected_write
        scope
        handle
        (Update_metadata { metadata_revision = session.metadata_revision; patch }))
  | Membership (row, patch) ->
    scoped ~method_name:"session.update_organization" row (fun handle session ->
      selected_write
        scope
        handle
        (Update_organization { metadata_revision = session.metadata_revision; patch }))
  | Archive row ->
    (match archive_path row with
     | Some Attached ->
       scoped ~method_name:"session.delete" row (archive_attached scope row)
     | Some Retained -> archive_retained scope row
     | None -> Settled (Error (changed "Stop this session before archiving.")))
  | (Restore row | Resume row) as action ->
    admin (fun idempotency_key ->
      let open Result.Let_syntax in
      let%map request = lifecycle_request scope row idempotency_key in
      match action with
      | Restore _ -> P.Command.Session_restore request
      | _ -> Session_resume request)
;;
