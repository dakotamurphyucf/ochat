open! Core
module P = Agent_protocol
module Q = P.Recurrence_query
module Control = P.Recurrence_control
module Client = Agent_client.Recurrence_controls
module Occurrences = Desktop_schedule_occurrences
module Request = Desktop_schedule_request

type selection =
  { generation : int
  ; attachment : P.Id.Attachment.t
  ; control : bool
  }
[@@deriving equal]

type access =
  { selection : unit -> selection option
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; changed : unit -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (Client.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> Control.Intent.t
      -> record:((Control.Receipt.t, P.Error.t) result -> unit)
      -> apply:((Control.Receipt.t, P.Error.t) result -> unit)
      -> unit
  }

module Review = Desktop_schedule_review

type catalog =
  | Checking
  | Unavailable of string
  | Verified of Q.Definition.t list Q.Result.view

type details =
  | No_definition
  | Reading
  | Failed of string
  | Observed of Q.Status.t * Q.History.t

type owner =
  { reference : P.Session_ref.t
  ; request : Request.t
  }

type t =
  { owner : owner
  ; mutable epoch : int
  ; mutable scope : selection option
  ; mutable catalog : catalog
  ; mutable selected : P.Id.Recurrence.t option
  ; mutable details : details
  ; mutable review : (selection * Review.t) option
  ; occurrences : Occurrences.t
  ; mutable notice : string option
  }

type presentation =
  { catalog : catalog
  ; selected : P.Id.Recurrence.t option
  ; details : details
  ; can_write : bool
  ; can_check_original : bool
  ; checking_original : bool
  ; notice : string option
  }

let own ~reference = { reference; request = Request.create () }

let has_receipt t =
  match Request.status t.request with
  | Clear -> false
  | Sending | Unconfirmed -> true
;;

let mount owner =
  { owner
  ; epoch = 0
  ; scope = None
  ; catalog = Checking
  ; selected = None
  ; details = No_definition
  ; review = None
  ; occurrences = Occurrences.create ()
  ; notice = None
  }
;;

let hide t =
  t.epoch <- t.epoch + 1;
  t.scope <- None;
  t.catalog <- Checking;
  t.selected <- None;
  t.details <- No_definition;
  t.review <- None;
  Occurrences.clear t.occurrences;
  t.notice <- None
;;

let selection access = if access.visible () then access.selection () else None
let current t access = Option.equal equal_selection t.scope (selection access)

let entry id rows =
  List.find rows ~f:(fun (row : Q.Definition.t) -> P.Id.Recurrence.equal id row.id)
;;

let allows (row : Q.Definition.t) verb =
  List.mem row.actions verb ~equal:Control.Verb.equal
;;

let scope_checked t access scope =
  Option.exists (selection access) ~f:(equal_selection scope)
  && Option.exists t.scope ~f:(equal_selection scope)
;;

let observed_attempts (t : t) id =
  match t.details with
  | Observed (status, history) ->
    List.find_map
      (Occurrences.rows status history)
      ~f:(fun ((nominal : Q.Nominal.t), attempts) ->
        Option.some_if (Q.Occurrence_id.equal id nominal.occurrence) attempts)
  | No_definition | Reading | Failed _ -> None
;;

let row_expanded t access row = current t access && Occurrences.expanded t.occurrences row

let toggle_row (t : t) access row =
  match t.details with
  | Observed (status, history)
    when current t access && Occurrences.contains status history row ->
    Occurrences.toggle t.occurrences row;
    access.changed ()
  | No_definition | Reading | Failed _ | Observed _ -> ()
;;

let run_evidence t access id ~attempt =
  if current t access
  then Occurrences.run_evidence t.occurrences id ~attempt
  else Occurrences.Not_requested
;;

let inspect_run t access id ~attempt =
  let target =
    let open Option.Let_syntax in
    let%bind attempts = observed_attempts t id in
    let%map item =
      List.find attempts ~f:(fun (item : Q.Attempt.t) -> Int.equal item.number attempt)
    in
    item.target
  in
  match t.scope, target with
  | Some scope, Some (Visible { run = Some _; _ } as target)
    when scope_checked t access scope ->
    let reading = Occurrences.begin_read t.occurrences id ~attempt in
    access.changed ();
    Option.iter reading ~f:(fun reading ->
      let still_selected () =
        scope_checked t access scope && Occurrences.is_reading t.occurrences reading
      in
      access.read
        ~still_selected
        (fun client -> Client.occurrence_run client id ~attempt ~target)
        ~apply:(fun result ->
          if still_selected ()
          then (
            Occurrences.finish_read t.occurrences reading result;
            access.changed ())))
  | _ -> ()
;;

let write_scope t access =
  Option.filter t.scope ~f:(fun scope ->
    scope.control && scope_checked t access scope && access.writer ())
;;

let writable t access = Option.is_some (write_scope t access) && not (has_receipt t.owner)

let present t access =
  let authorized = Option.is_some t.scope && current t access in
  let can_write = authorized && writable t access in
  let status = Request.status t.owner.request in
  let checking_original =
    authorized
    &&
    match status with
    | Sending -> true
    | Clear | Unconfirmed -> false
  in
  let can_check_original =
    authorized
    && Option.is_some (write_scope t access)
    &&
    match status with
    | Unconfirmed -> true
    | Clear | Sending -> false
  in
  if authorized
  then (
    let notice =
      match status with
      | Unconfirmed ->
        Some "The original schedule change is unconfirmed. Check the original request."
      | Clear | Sending -> t.notice
    in
    { catalog = t.catalog
    ; selected = t.selected
    ; details = t.details
    ; can_write
    ; can_check_original
    ; checking_original
    ; notice
    })
  else
    { catalog = Unavailable "Reconnect to this selected session to inspect its schedules."
    ; selected = None
    ; details = No_definition
    ; can_write
    ; can_check_original
    ; checking_original
    ; notice = None
    }
;;

let read_problem (error : P.Error.t) =
  match error.code with
  | Incompatible_protocol | Method_not_found ->
    "This host does not offer schedule inspection."
  | Permission_denied | Session_not_found | Lease_stale ->
    "Schedules are unavailable with the current session access."
  | _ -> "Schedules could not be verified. Refresh to try again."
;;

let consistent_status_history
      (status : Q.Status.t Q.Result.view)
      (history : Q.History.t Q.Result.view)
  =
  Int64.equal status.basis.catalog_revision history.basis.catalog_revision
  && Int64.equal status.value.entry.control_revision history.value.entry.control_revision
  && Int64.equal
       status.value.entry.definition_revision
       history.value.entry.definition_revision
;;

let read_details t access ~scope id =
  let epoch = t.epoch in
  let still_selected () =
    Int.equal epoch t.epoch
    && Option.exists t.selected ~f:(P.Id.Recurrence.equal id)
    && scope_checked t access scope
  in
  t.details <- Reading;
  access.read
    ~still_selected
    (fun client ->
       let open Result.Let_syntax in
       let%bind status = Client.status client id in
       if not (still_selected ())
       then Ok No_definition
       else (
         let%map history = Client.history client id in
         match status, history with
         | Q.Result.Available status, Available history
           when consistent_status_history status history ->
           Observed (status.value, history.value)
         | Available _, Available _ ->
           Failed "The schedule changed. Refresh to see its current occurrences."
         | Unavailable _, _ | _, Unavailable _ -> Failed "This schedule is unavailable."))
    ~apply:(fun result ->
      if still_selected ()
      then (
        (match result with
         | Ok details -> t.details <- details
         | Error
             ({ code = Permission_denied | Session_not_found | Lease_stale; _ } as error)
           ->
           t.catalog <- Unavailable (read_problem error);
           t.selected <- None;
           t.details <- No_definition;
           t.review <- None
         | Error error -> t.details <- Failed (read_problem error));
        access.changed ()))
;;

let read_catalog t access scope ~settled =
  t.epoch <- t.epoch + 1;
  let epoch = t.epoch in
  let still_selected () = Int.equal epoch t.epoch && scope_checked t access scope in
  t.catalog <- Checking;
  t.details <- No_definition;
  Occurrences.clear t.occurrences;
  access.read ~still_selected Client.list ~apply:(fun result ->
    if still_selected ()
    then (
      t.catalog
      <- (match result with
          | Ok (Q.Result.Available view) -> Verified view
          | Ok (Unavailable _) -> Unavailable "This session’s schedules are unavailable."
          | Error error -> Unavailable (read_problem error));
      (match t.catalog with
       | Checking | Unavailable _ -> t.selected <- None
       | Verified view ->
         let first =
           List.hd view.value |> Option.map ~f:(fun (row : Q.Definition.t) -> row.id)
         in
         t.selected
         <- (match t.selected with
             | Some id when Option.is_some (entry id view.value) -> Some id
             | _ -> first);
         Option.iter t.selected ~f:(read_details t access ~scope));
      settled ();
      access.changed ()))
;;

let observe t access =
  let next = selection access in
  if not (Option.equal equal_selection t.scope next)
  then (
    hide t;
    t.scope <- next;
    Option.iter next ~f:(fun scope -> read_catalog t access scope ~settled:ignore))
;;

let refresh t access =
  if current t access
  then Option.iter t.scope ~f:(fun scope -> read_catalog t access scope ~settled:ignore)
  else observe t access
;;

let inspect t access id =
  match t.scope, t.catalog with
  | Some scope, Verified view when scope_checked t access scope ->
    if Option.is_some (entry id view.value)
    then (
      t.epoch <- t.epoch + 1;
      t.selected <- Some id;
      Occurrences.clear t.occurrences;
      read_details t access ~scope id;
      access.changed ())
  | _ -> ()
;;

let command_error (error : P.Error.t) =
  match error.code with
  | Conflict | Idempotency_conflict ->
    "The schedule or its source changed. Refresh the current definition before saving."
  | Permission_denied | Lease_stale ->
    "The host refused this action. Check the current writer, target, and execution grant."
  | Invalid_state ->
    "The controller or target is unavailable for this action. Review the current host \
     state."
  | _ -> "The host could not accept this schedule action."
;;

let invoke t access scope original ~accepted ~rejected =
  let still_selected () = scope_checked t access scope in
  access.write
    ~still_selected
    (Request.intent original)
    ~record:(Request.record t.owner.request original)
    ~apply:(fun result ->
      if still_selected ()
      then (
        (match result with
         | Ok receipt ->
           t.selected <- Some receipt.recurrence_id;
           let summary =
             match receipt.verb with
             | Create | Edit -> "Schedule saved paused."
             | Enable -> "Future occurrences enabled."
             | Pause -> "Future occurrences paused."
             | Retire -> "Schedule retired."
           in
           t.notice
           <- Some
                (sprintf
                   "%s Verified receipt · definition %Ld · control %Ld."
                   summary
                   receipt.definition_revision
                   receipt.control_revision);
           accepted ()
         | Error _ when Request.unconfirmed original ->
           t.review <- None;
           t.notice
           <- Some "The schedule change is unconfirmed. Check the original request."
         | Error error -> rejected error);
        read_catalog t access scope ~settled:ignore))
;;

let send t access basis action ~accepted ~rejected =
  match write_scope t access with
  | None ->
    rejected
      (P.Error.create
         Permission_denied
         ~message:"The selected schedule writer is unavailable."
         ~retryable:false
         ())
  | Some scope when not (has_receipt t.owner) ->
    (match Request.begin_request t.owner.request basis action with
     | Ok original -> invoke t access scope original ~accepted ~rejected
     | Error error -> rejected error)
  | Some _ -> ()
;;

let check_original t access =
  Option.iter (write_scope t access) ~f:(fun scope ->
    Option.iter (Request.begin_recheck t.owner.request) ~f:(fun original ->
      invoke t access scope original ~accepted:ignore ~rejected:(fun error ->
        t.notice <- Some (command_error error))))
;;

let source (basis : Q.Basis.t) =
  Option.map basis.source ~f:(fun source ->
    Control.Source_basis.
      { source; expected_lifecycle_revision = basis.lifecycle_revision })
;;

let control t access id verb =
  if writable t access
  then (
    match t.catalog with
    | Verified { basis; value; _ } ->
      Option.iter (entry id value) ~f:(fun row ->
        if allows row verb
        then (
          let expected_control_revision = row.control_revision in
          let action =
            match (verb : Control.Verb.t), row.control with
            | Pause, Enabled ->
              Some (Control.Action.Pause { id; expected_control_revision })
            | Enable, Paused _ ->
              Option.map (source basis) ~f:(fun basis ->
                Control.Action.Enable { id; expected_control_revision; basis })
            | _ -> None
          in
          Option.iter action ~f:(fun action ->
            send t access basis action ~accepted:ignore ~rejected:(fun error ->
              t.notice <- Some (command_error error)))))
    | Checking | Unavailable _ -> ())
;;

let pause t access id = control t access id Pause
let resume t access id = control t access id Enable

let review t access =
  Option.bind t.review ~f:(fun (lifetime, review) ->
    Option.some_if (scope_checked t access lifetime) review)
;;

let is_review t access form =
  Option.exists (review t access) ~f:(fun current ->
    Review.Id.equal (Review.id current) (Review.id form))
;;

let show t access id =
  match write_scope t access, t.catalog with
  | Some lifetime, Verified view when not (has_receipt t.owner) ->
    let begin_review definition =
      t.review <- Some (lifetime, Review.create ~basis:view.basis definition);
      access.changed ()
    in
    (match id with
     | None when view.can_create -> begin_review None
     | Some id ->
       Option.iter
         (Option.filter (entry id view.value) ~f:Review.can_edit)
         ~f:(fun row -> begin_review (Some row))
     | None -> ())
  | _ -> ()
;;

type save_availability =
  { enabled : bool
  ; issues : Desktop_schedule_form.Validation.error list
  }

let save_availability t access form =
  let module Form = Desktop_schedule_form in
  let draft = Review.draft form in
  let current = is_review t access form in
  if not current
  then { enabled = false; issues = [] }
  else (
    match Form.capture draft ~reference:t.owner.reference with
    | Ok _ -> { enabled = writable t access && Review.can_submit form; issues = [] }
    | Error issues ->
      { enabled = false; issues = List.filter issues ~f:(Form.show_error draft) })
;;

let create t access = show t access None
let edit t access id = show t access (Some id)

let dismiss t access form =
  if is_review t access form && not (Review.busy form)
  then (
    t.review <- None;
    access.changed ())
;;

let update t access form f =
  if is_review t access form && not (Review.busy form)
  then (
    Review.update form f;
    access.changed ())
;;

let mark_composing t access form =
  if is_review t access form then Review.mark_composing form
;;

let begin_save t access form ~expected =
  if is_review t access form && writable t access
  then (
    let collection = Review.begin_collection form ~expected in
    if Option.is_some collection then access.changed ();
    collection)
  else None
;;

let save t access form collection latest =
  if is_review t access form
  then (
    let latest =
      if writable t access
      then latest
      else Error "The selected schedule writer is unavailable."
    in
    match Review.capture form collection ~reference:t.owner.reference latest with
    | Error Stale_collection -> ()
    | Error Invalid_draft -> access.changed ()
    | Error (Review_unavailable error) ->
      Review.form_error form error;
      access.changed ()
    | Ok (basis, action) ->
      Review.start form;
      send
        t
        access
        basis
        action
        ~accepted:(fun () -> if is_review t access form then t.review <- None)
        ~rejected:(fun error -> Review.reject form error ~message:(command_error error));
      access.changed ())
;;

let refresh_review t access form =
  if is_review t access form && Review.can_refresh form
  then
    Option.iter t.scope ~f:(fun scope ->
      Review.start form;
      access.changed ();
      read_catalog t access scope ~settled:(fun () ->
        let observation =
          match t.catalog with
          | Verified view -> Some view
          | Checking | Unavailable _ -> None
        in
        Review.refresh form observation))
;;
