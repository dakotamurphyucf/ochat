open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module C = Agent_client
module L = P.Session_lifecycle
module Authority = Library_service.Scope
module Owners = Desktop_manage_owners
module Controller = Desktop_session.Controller
module Selected = Controller.Selected
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
open Library_manage_status

type readback =
  | Status
  | Review_fields
  | Reconciled_details

type t =
  { owners : Owners.t
  ; scope : Scope.t
  ; authority : Authority.t
  ; identity : Authority.identity
  ; reference : P.Session_ref.t
  ; generation : int
  ; current : unit -> bool
  ; changed : unit -> unit
  ; refresh : unit -> unit
  ; mutable observed : P.Session_catalog.t
  ; mutable reviewed : P.Session_catalog.t
  ; mutable review_epoch : int
  ; mutable focus_reviewed_name : bool
  ; mutable saved : bool
  ; mutable binding : (Desktop_session.t * Controller.Binding.t) option
  ; mutable checking : bool
  ; mutable disconnected : bool
  ; mutable unavailable : bool
  ; mutable busy : bool
  ; mutable retired : bool
  ; mutable error : P.Error.t option
  }

let create
      ~owners
      ~scope
      ~authority
      ~(row : P.Session_catalog.t)
      ~current
      ~changed
      ~refresh
  =
  let identity = Authority.identity authority in
  { owners
  ; scope
  ; authority
  ; identity
  ; reference =
      P.Session_ref.create ~server_id:identity.server_id ~session_id:row.session.id
  ; generation = row.session.generation
  ; current
  ; changed
  ; refresh
  ; observed = row
  ; reviewed = row
  ; review_epoch = 0
  ; focus_reviewed_name = false
  ; saved = false
  ; binding = None
  ; checking = true
  ; disconnected = false
  ; unavailable = false
  ; busy = false
  ; retired = false
  ; error = None
  }
;;

let failure code ~retryable message = P.Error.create code ~message ~retryable ()

let retired () =
  failure Interrupted ~retryable:false "Session settings are no longer open."
;;

let changed_session () =
  failure
    Conflict
    ~retryable:true
    "The session changed. Review its current values before continuing."
;;

let unknown () =
  failure
    Interrupted
    ~retryable:true
    "The result is unconfirmed. Check the original receipt."
;;

let reviewed t = t.reviewed
let review_epoch t = t.review_epoch
let focus_reviewed_name t = t.focus_reviewed_name
let enabled t scope = Authority.has_scope t.authority scope

let may_manage_organization t =
  enabled t View_organization && enabled t Manage_organization
;;

let is_visible t = (not t.retired) && t.current () && Authority.is_current t.authority
let authority t = Authority.restrict t.authority ~current:(fun () -> is_visible t)

let unavailable t error =
  t.checking <- false;
  t.busy <- false;
  t.unavailable <- true;
  t.error <- Some error;
  t.changed ()
;;

let owner t = Owners.find t.owners t.identity t.reference

let close_binding t =
  Option.iter t.binding ~f:(fun (_, binding) -> Controller.Binding.close binding);
  t.binding <- None
;;

let suspend = close_binding

let retire t =
  t.retired <- true;
  suspend t
;;

let same_generation t (session : P.Session.t) = Int.equal t.generation session.generation

let projected t local =
  let open Option.Let_syntax in
  let%bind state = Desktop_session.state local in
  match Controller.State.view state with
  | Ready { projection; mode } ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    Option.some_if (same_generation t fields.session) (fields.session, mode, state)
  | _ -> None
;;

let attached t =
  let open Option.Let_syntax in
  let%bind local = owner t in
  let%map session, mode, state = projected t local in
  local, session, mode, state
;;

let pending_types =
  [ "session.attach"
  ; "session.attach_observed"
  ; "session.detach"
  ; "session.start"
  ; "session.stop"
  ; "session.update_metadata"
  ; "session.update_organization"
  ; "session.delete"
  ]
;;

let pending t =
  let open Option.Let_syntax in
  let%bind local = owner t in
  let%bind state = Desktop_session.state local in
  let%map original =
    List.find (Controller.State.pending state) ~f:(fun pending ->
      List.mem
        pending_types
        (Controller.Pending.identity pending).method_name
        ~equal:String.equal)
  in
  local, original
;;

let presentation t =
  let live =
    Option.map (attached t) ~f:(fun (local, session, mode, state) ->
      { session
      ; mode
      ; pending = not (List.is_empty (Controller.State.pending state))
      ; fenced = Controller.State.fenced_command state
      ; owns_work = Desktop_session.may_own_work local
      })
  in
  let disconnected =
    t.disconnected
    ||
    match Option.bind (owner t) ~f:Desktop_session.state with
    | Some state ->
      (match Controller.State.view state with
       | Recovering _ | Access_fenced _ | Failed _ -> true
       | Opening | Unattached _ | Created_unattached _ | Ready _ | Detached -> false)
    | None -> false
  in
  Library_manage_status.show
    ~observed:t.observed
    ~live
    ~unavailable:(t.unavailable || not (is_visible t))
    ~checking:t.checking
    ~disconnected
    ~access:
      { edit = enabled t View_session_transcript && enabled t Send_messages
      ; organize = may_manage_organization t
      ; stop = enabled t Stop_sessions
      }
    ~pending:(Option.is_some (pending t))
    ~busy:t.busy
    ~saved:t.saved
    ~error:t.error
;;

let run t f ~deliver =
  let authority = authority t in
  let finish result =
    if is_visible t
    then (
      t.busy <- false;
      deliver result;
      t.changed ())
  in
  let closing () =
    unavailable t (failure Interrupted ~retryable:false "The app is closing.")
  in
  let on_result result =
    Effect.of_thunk (fun () ->
      if is_visible t
      then (
        match
          Scope.start
            t.scope
            ~f:(fun () ->
              match Authority.publish authority (fun () -> finish result) with
              | Ok () -> ()
              | Error error when is_visible t -> unavailable t error
              | Error _ -> ())
            ~on_result:(fun _ -> Effect.Ignore)
        with
        | Ok _ -> ()
        | Error _ -> closing ()))
  in
  match Scope.start t.scope ~f ~on_result with
  | Ok _ -> ()
  | Error _ -> closing ()
;;

let error_of_task result =
  Result.join
    (Result.map_error result ~f:(fun _ ->
       failure Interrupted ~retryable:true "The runtime request could not finish."))
;;

let observed_row t (session, lifecycle) =
  let expected = L.Observation.expected lifecycle in
  if not (same_generation t session)
  then Error (changed_session ())
  else
    Ok
      { t.observed with
        session
      ; archived = L.Result.Status.equal (L.Observation.status lifecycle) Archived
      ; lifecycle_revision = L.Expected.lifecycle_revision expected
      ; admission = L.Observation.admission lifecycle
      ; effective_organization = session.organization
      }
;;

let observe_current t readback =
  if is_visible t
  then (
    t.checking <- true;
    let authority = Authority.restrict t.authority ~current:(fun () -> is_visible t) in
    run
      t
      (fun () ->
         let%bind.Result result = Library_service.session_status authority t.reference in
         observed_row t result)
      ~deliver:(fun result ->
        t.checking <- false;
        match error_of_task result with
        | Ok row ->
          t.unavailable <- false;
          t.disconnected <- false;
          t.observed <- row;
          (match readback with
           | Status -> ()
           | Review_fields ->
             t.reviewed <- row;
             t.focus_reviewed_name <- (presentation t).editable;
             t.review_epoch <- t.review_epoch + 1
           | Reconciled_details -> t.reviewed <- row)
        | Error error ->
          t.error <- Some error;
          (match error.code with
           | Unauthenticated | Permission_denied | Session_not_found | Conflict ->
             t.unavailable <- true;
             close_binding t
           | _ -> t.disconnected <- true)))
;;

let binding t local =
  match t.binding with
  | Some (prior, binding) when phys_equal prior local -> Ok binding
  | Some _ | None ->
    close_binding t;
    let%map.Result binding = Controller.bind (Desktop_session.controller local) in
    t.binding <- Some (local, binding);
    let rec observe = function
      | None -> ()
      | Some state ->
        if is_visible t && Option.exists (owner t) ~f:(phys_equal local)
        then (
          t.changed ();
          observe
            (Controller.Binding.await_after binding (Controller.State.revision state)))
    in
    (match
       Scope.start
         t.scope
         ~f:(fun () -> observe (Controller.Binding.read binding))
         ~on_result:(fun _ -> Effect.Ignore)
     with
     | Ok _ -> ()
     | Error _ -> ());
    binding
;;

let resume t ~review =
  if is_visible t
  then
    Option.iter (owner t) ~f:(fun local ->
      ignore (binding t local : (Controller.Binding.t, P.Error.t) result));
  observe_current t (if review then Review_fields else Status)
;;

let observe t = resume t ~review:true

let acquire t local ~still_selected =
  let%bind.Result view = binding t local in
  Selected.acquire_current
    (Desktop_session.controller local)
    ~binding:view
    ~still_selected:(fun () ->
      is_visible t && Option.exists (owner t) ~f:(phys_equal local) && still_selected ())
;;

let await local request =
  let receipt_binding = Desktop_session.binding local in
  match Controller.Request.await request ~for_binding:receipt_binding with
  | Some (Controller.Outcome.Accepted value) -> Ok value
  | Some (Rejected error) -> Error error
  | Some (Uncertain _) | None -> Error (unknown ())
;;

let write t local ~still_selected ?on_accept command =
  let open Result.Let_syntax in
  let%bind selected = acquire t local ~still_selected in
  let%bind request =
    Selected.write
      selected
      ~receipt_binding:(Desktop_session.binding local)
      ?on_accept
      command
  in
  await local request
;;

let finish t readback result =
  match error_of_task result with
  | Ok () ->
    Option.iter (owner t) ~f:(fun local ->
      ignore (binding t local : (Controller.Binding.t, P.Error.t) result));
    t.refresh ();
    observe_current t readback
  | Error error -> t.error <- Some error
;;

let settled t ?(readback = Status) ?(saved = false) f =
  t.busy <- true;
  t.error <- None;
  t.saved <- false;
  run
    t
    (fun () -> Result.bind (Authority.check (authority t)) ~f:(fun () -> f ()))
    ~deliver:(fun result ->
      t.saved <- saved && Result.is_ok (error_of_task result);
      finish t readback result);
  t.changed ()
;;

let is_action t action =
  List.exists (presentation t).actions ~f:(fun offered ->
    match action, offered with
    | Attach, Attach
    | Detach, Detach
    | Start, Start
    | Stop, Stop
    | Check_receipt, Check_receipt
    | Reload, Reload -> true
    | _ -> false)
;;

let reconcile local original =
  let open Result.Let_syntax in
  let binding = Desktop_session.binding local in
  let%bind request =
    Controller.reconcile (Desktop_session.controller local) ~binding original
  in
  match Controller.Request.await request ~for_binding:binding with
  | Some (Ok (Committed _)) -> Ok ()
  | Some (Ok (Failed error) | Error error) -> Error error
  | Some (Ok (Missing | Unavailable | Pending _)) | None -> Error (unknown ())
;;

let archive t row ~current =
  let open Result.Let_syntax in
  let%bind () = Authority.check (authority t) in
  if not (current () && enabled t Delete_sessions)
  then Error (retired ())
  else (
    match pending t with
    | Some (local, original) when Controller.Pending.is_delete original ~policy:Archive ->
      reconcile local original
    | Some _ ->
      Error (failure Conflict ~retryable:true "Check the original session receipt first.")
    | None ->
      let%bind local, _, _, _ =
        Result.of_option
          (attached t)
          ~error:(failure Conflict ~retryable:true "Attach to archive this session.")
      in
      let still_selected () =
        current ()
        && Option.exists (projected t local) ~f:(fun (session, mode, state) ->
          writable mode
          && Int64.equal session.revision row.P.Session_catalog.session.revision
          && (match session.observed_state with
              | Stopped -> true
              | _ -> false)
          && (not (Desktop_session.may_own_work local))
          && List.is_empty (Controller.State.pending state))
      in
      if not (still_selected ())
      then Error (changed_session ())
      else (
        let%bind selected = acquire t local ~still_selected in
        let%bind request =
          Selected.delete
            selected
            ~receipt_binding:(Desktop_session.binding local)
            ~expected_revision:row.session.revision
            ~policy:Archive
        in
        let%map _ = await local request in
        ()))
;;

let archive_pending t =
  Option.exists (pending t) ~f:(fun (_, original) ->
    Controller.Pending.is_delete original ~policy:Archive)
;;

type writer =
  { local : Desktop_session.t
  ; attachment_id : P.Id.Attachment.t
  }

type removal =
  { row : P.Session_catalog.t
  ; expected : L.Expected.t
  ; writer : writer option
  ; mutable original : Controller.Pending.t option
  }

let removal_row review = review.row
let removal_expected review = review.expected
let removal_pending review = Option.is_some review.original

let available_remove t =
  let state = presentation t in
  let authority_ready =
    Authority.is_verified t.authority
    && enabled t Delete_sessions
    && enabled t View_session_transcript
    && (not state.busy)
    && Option.is_none (pending t)
  in
  if not authority_ready
  then None
  else (
    match Library_mutations.archive_path state.row, state.connection with
    | Some Retained, Detached
      when Authority.has_feature t.authority L.Retained_delete.feature ->
      Some (state.row, None)
    | Some Attached, Attached ->
      Option.bind (attached t) ~f:(fun (local, session, mode, controller) ->
        Option.some_if
          (writable mode
           && Option.is_none session.active_operation
           && (not (Desktop_session.may_own_work local))
           && (not (Controller.State.fenced_command controller))
           && List.is_empty (Controller.State.pending controller))
          (state.row, Some local))
    | _ -> None)
;;

let can_remove t = Option.is_some (available_remove t)

let stale_removal () =
  failure
    Conflict
    ~retryable:true
    "Session state or access changed. Refresh before trying again."
;;

let review_removal t =
  let open Result.Let_syntax in
  let%bind row, local = Result.of_option (available_remove t) ~error:(stale_removal ()) in
  let%bind expected =
    P.Session_catalog.lifecycle_expected row ~server_id:t.identity.server_id
  in
  let%map writer =
    Option.value_map local ~default:(Ok None) ~f:(fun local ->
      let%bind view = binding t local in
      let%map selected =
        Selected.acquire (Desktop_session.controller local) ~binding:view
      in
      Some { local; attachment_id = Selected.attachment_id selected })
  in
  { row; expected; writer; original = None }
;;

let removal_current t review =
  Option.exists (available_remove t) ~f:(fun (row, local) ->
    Option.equal
      phys_equal
      local
      (Option.map review.writer ~f:(fun writer -> writer.local))
    && Option.exists
         (P.Session_catalog.lifecycle_expected row ~server_id:t.identity.server_id
          |> Result.ok)
         ~f:(L.Expected.equal review.expected))
;;

let remove_loaded t review writer ~current =
  let open Result.Let_syntax in
  let local = writer.local in
  match review.original with
  | Some original ->
    let%bind () = Authority.check (Authority.restrict t.authority ~current) in
    (match
       Controller.reconcile_removal
         (Desktop_session.controller local)
         ~binding:(Desktop_session.binding local)
         original
     with
     | Ok (Committed _) ->
       review.original <- None;
       Ok ()
     | Ok (Failed error) ->
       review.original <- None;
       Error error
     | Ok (Missing | Unavailable | Pending _) -> Error (unknown ())
     | Error _ as failure -> failure)
  | None ->
    let still_selected () = current () && removal_current t review in
    let authority = Authority.restrict t.authority ~current:still_selected in
    let%bind session, observed = Library_service.session_status authority t.reference in
    let%bind () =
      if
        L.Expected.equal review.expected (L.Observation.expected observed)
        && Option.is_none session.active_operation
        &&
        match session.observed_state with
        | Stopped -> true
        | _ -> false
      then Ok ()
      else Error (stale_removal ())
    in
    let%bind selected = acquire t local ~still_selected in
    let%bind () =
      if P.Id.Attachment.equal writer.attachment_id (Selected.attachment_id selected)
      then Ok ()
      else Error (stale_removal ())
    in
    let receipt_binding = Desktop_session.binding local in
    let%bind request =
      Selected.delete
        selected
        ~receipt_binding
        ~expected_revision:(L.Expected.session_revision review.expected)
        ~policy:Remove
    in
    (match Selected.await_delete request ~for_binding:receipt_binding with
     | Some (Accepted _) -> Ok ()
     | Some (Rejected error) -> Error error
     | Some (Uncertain original) ->
       review.original <- Some original;
       Error (unknown ())
     | None -> Error (unknown ()))
;;

let remove t review ~current =
  if not (current () && (removal_pending review || removal_current t review))
  then Authority.Settled (Error (stale_removal ()))
  else (
    match review.writer with
    | Some writer -> Settled (remove_loaded t review writer ~current)
    | None ->
      let authority =
        Authority.restrict t.authority ~current:(fun () ->
          current () && removal_current t review)
      in
      Library_mutations.delete_retained authority review.expected ~policy:Remove)
;;

let retire_removed t review =
  Owners.remove_committed
    t.owners
    t.identity
    review.expected
    ~writer:(Option.map review.writer ~f:(fun writer -> writer.local))
;;

let act t action =
  Effect.of_thunk (fun () ->
    if (not t.busy) && is_action t action
    then (
      match action with
      | Reload ->
        t.error <- None;
        t.saved <- false;
        observe_current t Review_fields;
        t.changed ()
      | Attach ->
        let row = t.observed in
        settled t ~readback:Review_fields (fun () ->
          let%map.Result _ =
            Owners.attach t.owners t.authority row ~still_selected:(fun () ->
              is_visible t)
          in
          ())
      | Detach | Start | Stop ->
        Option.iter (attached t) ~f:(fun (local, session, _, _) ->
          let still_selected () =
            Option.exists (projected t local) ~f:(fun (current, mode, state) ->
              writable mode
              && List.is_empty (Controller.State.pending state)
              && (not (Controller.State.fenced_command state))
              &&
              match action with
              | Start | Stop ->
                idle current
                && (not (Desktop_session.may_own_work local))
                && Int64.equal current.revision session.revision
              | Detach -> true
              | Attach | Check_receipt | Reload -> false)
          in
          settled t (fun () ->
            let open Result.Let_syntax in
            match action with
            | Detach ->
              let%bind selected = acquire t local ~still_selected in
              let%bind request =
                Selected.detach selected ~receipt_binding:(Desktop_session.binding local)
              in
              (match await local request with
               | Error ({ code = Conflict; retryable = true; _ } as error)
                 when is_visible t ->
                 Error
                   { error with message = "Your attachment is still open. Retry detach." }
               | result -> result)
            | Start | Stop ->
              let result =
                if
                  match action with
                  | Start -> true
                  | _ -> false
                then
                  write
                    t
                    local
                    ~still_selected
                    ~on_accept:(Desktop_session.note_session local)
                    (C.Reconnect.Selected.Start { queue_if_limited = false })
                else
                  write
                    t
                    local
                    ~still_selected
                    ~on_accept:(Desktop_session.note_session local)
                    (C.Reconnect.Selected.Stop_gracefully
                       { generation = session.generation })
              in
              Result.map result ~f:ignore
            | Attach | Check_receipt | Reload -> assert false))
      | Check_receipt ->
        Option.iter (pending t) ~f:(fun (local, original) ->
          let readback =
            match (Controller.Pending.identity original).method_name with
            | "session.update_metadata" | "session.update_organization" ->
              Reconciled_details
            | _ -> Status
          in
          settled t ~readback (fun () -> reconcile local original))))
;;

let save t ~name ~tags ~project ~collections =
  Effect.of_thunk (fun () ->
    if (not t.busy) && (presentation t).editable
    then
      Option.iter (attached t) ~f:(fun (local, session, _, _) ->
        let basis = t.reviewed in
        let edits =
          let open Result.Let_syntax in
          let%bind metadata = Library_session_edits.metadata basis.session ~name ~tags in
          let%map organization =
            if may_manage_organization t
            then
              Library_session_edits.organization
                basis.effective_organization
                ~project
                ~collections
            else Ok None
          in
          metadata, organization
        in
        match edits with
        | Error error ->
          t.error <- Some error;
          t.changed ()
        | Ok (None, None) -> ()
        | Ok (metadata, organization) ->
          if not (Int64.equal session.metadata_revision basis.session.metadata_revision)
          then (
            t.error <- Some (changed_session ());
            t.changed ())
          else (
            let current_revision revision () =
              Option.exists (projected t local) ~f:(fun (current, _, _) ->
                Int64.(current.metadata_revision <= revision))
            in
            let saved_metadata = ref false in
            let save () =
              let open Result.Let_syntax in
              let%bind session =
                match metadata with
                | None -> Ok session
                | Some patch ->
                  let revision = session.metadata_revision in
                  write
                    t
                    local
                    ~still_selected:(current_revision revision)
                    ~on_accept:(Desktop_session.note_session local)
                    (C.Reconnect.Selected.Update_metadata
                       { metadata_revision = revision; patch })
              in
              saved_metadata := Option.is_some metadata;
              t.reviewed <- { t.reviewed with session };
              match organization with
              | None -> Ok ()
              | Some patch ->
                let%bind effective_organization =
                  P.Session_organization.Patch.apply
                    patch
                    ~previous:basis.effective_organization
                in
                let revision = session.metadata_revision in
                let%map saved =
                  write
                    t
                    local
                    ~still_selected:(current_revision revision)
                    ~on_accept:(Desktop_session.note_session local)
                    (C.Reconnect.Selected.Update_organization
                       { metadata_revision = revision; patch })
                in
                t.reviewed <- { t.reviewed with session = saved; effective_organization }
            in
            settled t ~saved:true (fun () ->
              Result.map_error (save ()) ~f:(fun error ->
                if !saved_metadata
                then
                  { error with
                    message =
                      "Name and tags were saved. Membership needs attention. "
                      ^ error.message
                  }
                else error)))))
;;
