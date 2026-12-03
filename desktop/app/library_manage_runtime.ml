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

type connection =
  | Checking
  | Attached
  | Read_only
  | Detached
  | Disconnected
  | Unavailable

type action =
  | Attach
  | Detach
  | Start
  | Stop
  | Check_receipt
  | Reload

type presentation =
  { row : P.Session_catalog.t
  ; connection : connection
  ; busy : bool
  ; editable : bool
  ; can_organize : bool
  ; browse_only : bool
  ; saved : bool
  ; actions : action list
  ; error : P.Error.t option
  }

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

let writable = function
  | P.Session.Read_write | Owner_read_write -> true
  | Read_only -> false
;;

let actionable (row : P.Session_catalog.t) =
  (not row.archived) && L.Result.Admission.equal row.admission Automatic
;;

let idle (session : P.Session.t) =
  Option.is_none session.active_operation
  &&
  match session.observed_state with
  | Idle | Stopped -> true
  | _ -> false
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
  let live = attached t in
  let row =
    Option.value_map live ~default:t.observed ~f:(fun (_, session, _, _) ->
      if Int64.(session.revision >= t.observed.session.revision)
      then { t.observed with session }
      else t.observed)
  in
  let access = enabled t P.Scope.View_session_transcript && enabled t Send_messages in
  let connection =
    if (not (is_visible t)) || t.unavailable
    then Unavailable
    else if t.checking
    then Checking
    else if t.disconnected
    then Disconnected
    else (
      match live with
      | Some (_, _, mode, _) -> if writable mode then Attached else Read_only
      | None ->
        (match
           Option.bind (owner t) ~f:Desktop_session.state
           |> Option.map ~f:Controller.State.view
         with
         | Some (Recovering _ | Access_fenced _ | Failed _) -> Disconnected
         | Some (Opening | Unattached _ | Created_unattached _ | Ready _ | Detached)
         | None -> Detached))
  in
  let editable =
    (not (t.checking || t.unavailable || t.disconnected))
    && access
    && actionable row
    && Option.exists live ~f:(fun (_, _, mode, state) ->
      writable mode
      && List.is_empty (Controller.State.pending state)
      && not (Controller.State.fenced_command state))
  in
  let actions =
    if t.checking || t.unavailable || not (is_visible t)
    then []
    else if Option.is_some (pending t)
    then [ Check_receipt ]
    else (
      match connection, live with
      | Attached, Some (local, session, _, _) when editable ->
        let available = idle session && not (Desktop_session.may_own_work local) in
        let lifecycle =
          match session.observed_state, session.desired_state with
          | Stopped, Stopped when available -> [ Start ]
          | Idle, Running when available && enabled t Stop_sessions -> [ Stop ]
          | _ -> []
        in
        Detach :: lifecycle
      | Detached, None when access && actionable row -> [ Attach ]
      | Disconnected, _ -> [ Reload ]
      | Unavailable, _ | Checking, _ | Read_only, _ | Detached, _ | Attached, _ -> [])
  in
  { row
  ; connection
  ; busy = t.busy || t.checking
  ; editable
  ; can_organize = editable && enabled t Manage_organization
  ; browse_only =
      ((not access)
       ||
       match connection with
       | Read_only -> true
       | _ -> false)
  ; saved = t.saved
  ; actions =
      (match t.error with
       | Some { code = Conflict; _ } when editable -> List.append actions [ Reload ]
       | _ -> actions)
  ; error = t.error
  }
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
    | Some (local, original)
      when String.equal
             (Controller.Pending.identity original).method_name
             "session.delete" -> reconcile local original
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
          Selected.archive
            selected
            ~receipt_binding:(Desktop_session.binding local)
            ~expected_revision:row.session.revision
        in
        let%map _ = await local request in
        ()))
;;

let archive_pending t =
  Option.exists (pending t) ~f:(fun (_, original) ->
    String.equal (Controller.Pending.identity original).method_name "session.delete")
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
            if enabled t Manage_organization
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
