open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module Effect = Bonsai.Effect
module Fresh = Desktop_fresh_runs

type access =
  { input : Desktop_conversation_input.access
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; authored : Fresh.access
  ; attachment : unit -> P.Id.Attachment.t option
  ; pending : unit -> Controller.Pending.t option
  ; read :
      still_selected:(unit -> bool)
      -> P.Run_query.Request.t
      -> apply:((P.Run_query.View.t P.Page.t, P.Error.t) result -> unit)
      -> unit
  ; lookup :
      still_selected:(unit -> bool)
      -> P.Run_query.Lookup_request.t
      -> apply:((P.Run_query.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> P.Run_receipt.t C.Reconnect.Selected.write
      -> on_accept:(P.Run_receipt.t -> unit)
      -> apply:((P.Run_receipt.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; note_admission : P.Run_receipt.t -> unit
  ; cancellation_pending : generation:int -> P.Id.Operation.t -> bool
  ; cancel : generation:int -> P.Id.Operation.t -> (unit -> unit Effect.t) option
  ; reveal_approval : compact:bool -> P.Id.Permission.t -> unit
  }

type basis =
  { attachment : P.Id.Attachment.t
  ; lineage : C.Projection.history_basis
  ; generation : int
  ; revision : int64
  }

module Form = struct
  module Id = Unique_id.Int ()

  type target =
    | Existing
    | Fresh of P.Fresh_run.Offer.t
  [@@deriving equal]

  type t =
    { id : Id.t
    ; mutable basis : basis
    ; mutable target : target
    ; mutable mode : P.Run.Mode.t
    ; mutable text : string
    ; mutable submitting : bool
    ; mutable issue : string option
    }

  let id t = t.id
  let target t = t.target
  let mode t = t.mode
  let text t = t.text
  let submitting t = t.submitting
  let issue t = t.issue
end

type owner =
  { reference : P.Session_ref.t
  ; mutable manual : P.Id.Run.t list
  ; mutable reconciling : bool
  ; fresh : Fresh.owner
  }

type read_error =
  | Linked_run_unavailable
  | Host_error of P.Error.t

type observation =
  { basis : basis
  ; result : (P.Run_query.View.t P.Page.t, read_error) result
  }

type link_origin =
  | Goal_episode
  | Fresh_session

type t =
  { owner : owner
  ; fresh : Fresh.t
  ; mutable page : observation option
  ; mutable linked : (P.Id.Run.t * link_origin) option
  ; mutable cursor : P.Page.Cursor.t option
  ; mutable reading : bool
  ; mutable epoch : int
  ; mutable expanded : P.Id.Run.t option
  ; mutable form : Form.t option
  ; mutable issue : string option
  }

type action =
  | Approval of P.Id.Permission.t
  | Cancel_work of P.Id.Operation.t
[@@deriving equal]

type card =
  { view : P.Run_query.View.t
  ; manual : bool
  ; expanded : bool
  ; link_origin : link_origin option
  ; cancellation_requested : bool
  ; actions : action list
  }

type page =
  | Checking
  | Unavailable of string
  | Rows of
      { cards : card list
      ; has_older : bool
      ; has_latest : bool
      }

type presentation =
  { page : page
  ; can_start : bool
  ; start_block : string option
  ; check_original : bool
  ; reconciling : bool
  ; issue : string option
  }

let own ~reference = { reference; manual = []; reconciling = false; fresh = Fresh.own () }
let has_fresh_receipt_custody (owner : owner) = Fresh.has_receipt_custody owner.fresh

let mount owner =
  { owner
  ; fresh = Fresh.mount owner.fresh
  ; page = None
  ; linked = None
  ; cursor = None
  ; reading = false
  ; epoch = 0
  ; expanded = None
  ; form = None
  ; issue = None
  }
;;

let reset_page t =
  t.epoch <- t.epoch + 1;
  t.page <- None;
  t.linked <- None;
  t.cursor <- None;
  t.expanded <- None
;;

let hide t =
  reset_page t;
  Fresh.hide t.fresh;
  t.form <- None;
  t.issue <- None
;;

let snapshot t access =
  let open Option.Let_syntax in
  let%bind () = Option.some_if (access.visible ()) () in
  let%bind projection = access.input.projection () in
  let%bind attachment = access.attachment () in
  match C.Projection.synchronization projection with
  | Snapshot_required _ -> None
  | Current ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    Option.some_if
      (P.Id.Session.equal fields.session.id (P.Session_ref.session_id t.owner.reference))
      ( projection
      , fields
      , { attachment
        ; lineage = C.Projection.history_basis projection
        ; generation = fields.session.generation
        ; revision = fields.revision
        } )
;;

let same_basis (projection, _, current) earlier =
  P.Id.Attachment.equal earlier.attachment current.attachment
  && Int.equal earlier.generation current.generation
  && C.Projection.same_history_basis projection earlier.lineage
;;

let current_page (t : t) scope =
  Option.filter t.page ~f:(fun observation -> same_basis scope observation.basis)
;;

let rec observe t access =
  Fresh.observe t.fresh access.authored;
  match snapshot t access with
  | None -> hide t
  | Some scope ->
    let _, _, basis = scope in
    if
      (not (access.input.can_show_draft ()))
      || Option.exists t.form ~f:(fun (form : Form.t) ->
        not (same_basis scope form.basis))
    then t.form <- None;
    if Option.exists t.page ~f:(fun old -> not (same_basis scope old.basis))
    then reset_page t;
    if
      (not t.reading)
      && not
           (Option.exists t.page ~f:(fun observed ->
              Int64.equal observed.basis.revision basis.revision))
    then (
      t.reading <- true;
      let epoch = t.epoch in
      let still_selected () =
        Int.equal t.epoch epoch
        && Option.exists (snapshot t access) ~f:(fun current -> same_basis current basis)
      in
      let apply result =
        t.reading <- false;
        if still_selected ()
        then (
          t.page <- Some { basis; result };
          access.input.changed ());
        observe t access
      in
      match t.linked with
      | Some (run_id, _) ->
        let apply result =
          apply
            (match result with
             | Ok (P.Run_query.Outcome.Available view) ->
               Ok { P.Page.items = [ view ]; next_cursor = None }
             | Ok (Unavailable _) -> Error Linked_run_unavailable
             | Error error -> Error (Host_error error))
        in
        access.lookup ~still_selected { session = t.owner.reference; run_id } ~apply
      | None ->
        let page = { P.Page.Request.limit = 24; cursor = t.cursor } in
        let apply result =
          apply (Result.map_error result ~f:(fun error -> Host_error error))
        in
        (match P.Run_query.Request.create ~session:t.owner.reference ~page with
         | Error failure -> apply (Error failure)
         | Ok query -> access.read ~still_selected query ~apply))
;;

let page_value t scope =
  Option.bind (current_page t scope) ~f:(fun observation -> Result.ok observation.result)
;;

let change_page t access cursor =
  reset_page t;
  t.cursor <- cursor;
  observe t access;
  access.input.changed ()
;;

let refresh t access =
  Fresh.hide t.fresh;
  change_page t access None
;;

let latest t access = change_page t access None

let reveal t access ~origin id =
  reset_page t;
  t.linked <- Some (id, origin);
  t.expanded <- Some id;
  observe t access;
  access.input.changed ()
;;

let older t access =
  Option.iter
    (Option.bind (snapshot t access) ~f:(fun scope ->
       Option.bind (page_value t scope) ~f:(fun page -> page.next_cursor)))
    ~f:(fun cursor -> change_page t access (Some cursor))
;;

let current_run t scope id =
  Option.bind (page_value t scope) ~f:(fun page ->
    List.find page.items ~f:(fun view -> P.Id.Run.equal view.run.id id))
;;

let start_block t access scope =
  let _, (fields : P.Public.Snapshot.Fields.t), _ = scope in
  if Option.is_some (access.pending ())
  then Some "Check the original Run receipt before starting another run."
  else (
    match fields.session.desired_state, fields.session.observed_state with
    | Stopped, Stopped -> Some "Start this session before starting a managed run."
    | Running, Idle when Option.is_none fields.session.active_operation ->
      if not (access.writer ())
      then Some "Starting a run requires a ready write attachment."
      else if Option.is_none (page_value t scope)
      then Some "Managed run inspection is unavailable."
      else None
    | _ -> Some "Wait until this session is idle before starting a managed run.")
;;

let can_begin t access scope = Option.is_none (start_block t access scope)
let fresh_offers t access = Fresh.offers t.fresh access.authored
let fresh_offers_unavailable t access = Fresh.offers_unavailable t.fresh access.authored
let can_begin_fresh t access offer = Fresh.can_start t.fresh access.authored offer
let fresh_receipt t access = Fresh.receipt t.fresh access.authored
let check_fresh_receipt t access = Fresh.check_receipt t.fresh access.authored

let can_open_fresh_receipt t access receipt =
  Fresh.can_open t.fresh access.authored receipt
;;

let owns (run : P.Run.t) ~generation key =
  List.exists run.owned_work ~f:(fun work ->
    Int.equal work.generation generation && P.Run_work.Key.equal work.key key)
;;

let approval_owner : P.Permission.owner -> P.Run_work.Key.t = function
  | Operation id -> Operation id
  | Invocation id -> Retained (Invocation id)
;;

let owned_operation (_, fields, basis) run =
  Option.filter
    fields.P.Public.Snapshot.Fields.session.active_operation
    ~f:(fun operation ->
      Int.equal operation.generation basis.generation
      && owns run ~generation:basis.generation (Operation operation.id))
;;

let cancellation_requested access ((_, _, basis) as scope) run =
  Option.exists (owned_operation scope run) ~f:(fun operation ->
    match operation.state with
    | Cancelling -> true
    | Starting | Running ->
      access.cancellation_pending ~generation:basis.generation operation.id
    | Completed | Failed _ | Cancelled | Interrupted _ -> false)
;;

let allowed_actions
      access
      ((_, (fields : P.Public.Snapshot.Fields.t), basis) as scope)
      (view : P.Run_query.View.t)
  =
  let run = view.run in
  if
    (not (Int.equal run.source.generation basis.generation))
    || not
         (match run.lifecycle with
          | Admitted | Active | Waiting _ -> true
          | Terminal _ -> false)
  then []
  else (
    let approval =
      match fields.session.observed_state with
      | Waiting_for_permission id ->
        List.find_map fields.permissions ~f:(fun permission ->
          Option.some_if
            (P.Id.Permission.equal permission.id id
             && P.Permission.equal_state permission.state Pending
             && Int.equal permission.generation basis.generation
             && (Option.exists view.current_permission ~f:(P.Id.Permission.equal id)
                 || owns
                      run
                      ~generation:basis.generation
                      (approval_owner permission.owner)))
            (Approval id))
      | _ -> None
    in
    let operation =
      Option.bind (owned_operation scope run) ~f:(fun operation ->
        match operation.state with
        | Starting | Running ->
          Option.map
            (access.cancel ~generation:basis.generation operation.id)
            ~f:(fun _ -> Cancel_work operation.id)
        | Cancelling | Completed | Failed _ | Cancelled | Interrupted _ -> None)
    in
    List.filter_opt [ approval; operation ])
;;

let page_issue (error : P.Error.t) =
  match error.code with
  | Cursor_expired -> "This page changed. Return to the latest runs."
  | Permission_denied | Unauthenticated -> "This account cannot inspect managed runs."
  | Method_not_found | Incompatible_protocol ->
    "This runtime does not support managed run inspection."
  | _ -> "The runtime could not read managed runs. Try again."
;;

let present t access =
  let page, start_block, check_original =
    match snapshot t access with
    | None ->
      ( Unavailable "Verify the runtime before viewing managed runs."
      , Some "A verified session is required."
      , false )
    | Some scope ->
      let page =
        match current_page t scope with
        | None -> Checking
        | Some { result = Error Linked_run_unavailable; _ } ->
          Unavailable "The linked Run is unavailable."
        | Some { result = Error (Host_error error); _ } -> Unavailable (page_issue error)
        | Some { result = Ok page; _ } ->
          let cards =
            List.map page.items ~f:(fun view ->
              { view
              ; manual = List.mem t.owner.manual view.run.id ~equal:P.Id.Run.equal
              ; expanded = Option.exists t.expanded ~f:(P.Id.Run.equal view.run.id)
              ; link_origin =
                  Option.bind t.linked ~f:(fun (id, origin) ->
                    Option.some_if (P.Id.Run.equal view.run.id id) origin)
              ; cancellation_requested = cancellation_requested access scope view.run
              ; actions = allowed_actions access scope view
              })
          in
          Rows
            { cards
            ; has_older = Option.is_some page.next_cursor
            ; has_latest = Option.is_some t.cursor || Option.is_some t.linked
            }
      in
      page, start_block t access scope, Option.is_some (access.pending ())
  in
  { page
  ; can_start =
      Option.is_none start_block
      || List.exists (fresh_offers t access) ~f:(can_begin_fresh t access)
  ; start_block
  ; check_original
  ; reconciling = t.owner.reconciling
  ; issue = t.issue
  }
;;

let toggle_receipt t access id =
  if
    Option.exists (snapshot t access) ~f:(fun scope ->
      Option.is_some (current_run t scope id))
  then (
    t.expanded
    <- (if Option.exists t.expanded ~f:(P.Id.Run.equal id) then None else Some id);
    access.input.changed ())
;;

let act t access ~compact id action =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match snapshot t access with
       | None -> Effect.Ignore
       | Some ((_, _, basis) as scope) ->
         (match current_run t scope id with
          | Some view
            when List.mem (allowed_actions access scope view) action ~equal:equal_action
            ->
            (match action with
             | Approval permission ->
               access.reveal_approval ~compact permission;
               Effect.Ignore
             | Cancel_work operation ->
               Option.value_map
                 (access.cancel ~generation:basis.generation operation)
                 ~default:Effect.Ignore
                 ~f:(fun cancel -> cancel ()))
          | _ -> Effect.Ignore)))
    ~f:Fn.id
;;

let form t access =
  if access.input.can_show_draft ()
  then
    Option.bind (snapshot t access) ~f:(fun scope ->
      Option.filter t.form ~f:(fun (form : Form.t) -> same_basis scope form.basis))
  else None
;;

let current t access candidate = Option.exists (form t access) ~f:(phys_equal candidate)

let show t access =
  match snapshot t access with
  | Some ((_, _, basis) as scope) when Option.is_none t.form ->
    let target =
      if can_begin t access scope
      then Some Form.Existing
      else
        List.find (fresh_offers t access) ~f:(can_begin_fresh t access)
        |> Option.map ~f:(fun offer -> Form.Fresh offer)
    in
    Option.iter target ~f:(fun target ->
      t.form
      <- Some
           { Form.id = Form.Id.create ()
           ; basis
           ; target
           ; mode = Single_turn
           ; text = ""
           ; submitting = false
           ; issue = None
           };
      access.input.changed ())
  | _ -> ()
;;

let edit t access form text =
  if current t access form && not form.submitting
  then (
    form.text <- text;
    access.input.changed ())
;;

let choose_mode t access form mode =
  if current t access form && not form.submitting
  then (
    (match form.target with
     | Existing -> form.mode <- mode
     | Fresh selected ->
       List.find (fresh_offers t access) ~f:(fun offer ->
         String.equal offer.worker selected.worker && P.Run.Mode.equal mode offer.mode)
       |> Option.iter ~f:(fun offer -> form.target <- Fresh offer));
    form.issue <- None;
    access.input.changed ())
;;

let choose_target t access form target =
  let offered =
    match target with
    | Form.Existing -> true
    | Fresh offer -> List.mem (fresh_offers t access) offer ~equal:P.Fresh_run.Offer.equal
  in
  if current t access form && (not form.submitting) && offered
  then (
    form.target <- target;
    form.issue <- None;
    access.input.changed ())
;;

let existing_block t access = Option.bind (snapshot t access) ~f:(start_block t access)

let dismiss t access form =
  if current t access form && not form.submitting
  then (
    t.form <- None;
    access.input.changed ())
;;

let can_submit t access (form : Form.t) =
  current t access form
  && (not form.submitting)
  &&
  match form.target with
  | Existing ->
    (not (String.is_empty (String.strip form.text)))
    && Option.exists (snapshot t access) ~f:(can_begin t access)
  | Fresh offer -> can_begin_fresh t access offer
;;

let remember (owner : owner) (receipt : P.Run_receipt.t) =
  owner.manual
  <- receipt.run_id
     :: List.filter owner.manual ~f:(Fn.non (P.Id.Run.equal receipt.run_id))
     |> Fn.flip List.take 48
;;

let refresh_after t access run =
  reset_page t;
  t.expanded <- run;
  observe t access;
  access.input.changed ()
;;

let admission_issue (error : P.Error.t) =
  match error.code with
  | Conflict | Resource_limit ->
    "The runtime could not admit this run. Review the current target and try again."
  | Invalid_state ->
    "The current session cannot start managed work. It needs a ready compiled source."
  | Unauthenticated | Permission_denied | Lease_stale ->
    "The runtime did not authorize this Run request."
  | Interrupted | Server_shutting_down ->
    "The connection changed while starting this run. Check the original receipt if \
     offered."
  | _ -> "The runtime did not start this run."
;;

let conclude t access form result =
  if current t access form
  then (
    (match result with
     | Ok (Controller.Outcome.Accepted (receipt : P.Run_receipt.t)) ->
       t.form <- None;
       refresh_after t access (Some receipt.run_id)
     | Ok (Uncertain _) ->
       t.form <- None;
       t.issue <- Some "Check the original Run receipt before starting another run."
     | Ok (Rejected error) | Error error ->
       form.submitting <- false;
       Option.iter (snapshot t access) ~f:(fun (_, _, basis) -> form.basis <- basis);
       form.issue <- Some (admission_issue error);
       refresh t access);
    access.input.changed ())
;;

let submit t access (form : Form.t) text =
  if
    Form.equal_target form.target Existing
    && can_submit t access form
    && not (String.is_empty (String.strip text))
  then
    Option.iter (snapshot t access) ~f:(fun (_, _, basis) ->
      if not (Int64.equal form.basis.revision basis.revision)
      then (
        form.basis <- basis;
        form.issue
        <- Some "The session changed. Review this target before starting again.";
        access.input.changed ())
      else (
        let input : P.Run_input.t =
          User_submission { kind = Plain_text; text; attachments = [] }
        in
        let command =
          C.Reconnect.Selected.Start_run
            { generation = basis.generation
            ; revision = basis.revision
            ; mode = form.mode
            ; input
            }
        in
        match P.Run_input.validate input with
        | Error failure ->
          form.issue <- Some failure.message;
          access.input.changed ()
        | Ok () when access.input.can_write command ->
          form.text <- text;
          form.submitting <- true;
          form.issue <- None;
          access.input.changed ();
          let still_selected () =
            current t access form
            && Option.exists (snapshot t access) ~f:(fun (_, _, now) ->
              Int64.equal now.revision basis.revision)
          in
          access.write
            ~still_selected
            command
            ~on_accept:(fun receipt ->
              access.note_admission receipt;
              remember t.owner receipt)
            ~apply:(conclude t access form)
        | Ok () -> ()))
;;

let submit_fresh t access (form : Form.t) =
  match form.target with
  | Fresh offer when can_submit t access form ->
    form.submitting <- true;
    form.issue <- None;
    Fresh.start
      t.fresh
      access.authored
      offer
      ~still_confirmed:(fun () -> current t access form)
      ~finished:(fun issue ->
        if current t access form
        then (
          match issue with
          | None -> t.form <- None
          | Some _ ->
            form.submitting <- false;
            form.issue <- issue))
  | _ -> ()
;;

let check_receipt t access =
  match snapshot t access, access.pending () with
  | Some _, Some original when not t.owner.reconciling ->
    t.owner.reconciling <- true;
    t.issue <- None;
    access.input.changed ();
    access.input.reconcile
      original
      ~record:(fun result ->
        t.owner.reconciling <- false;
        match result with
        | Ok (Committed (Accepted_run { session_id; receipt }))
          when P.Id.Session.equal session_id (P.Session_ref.session_id t.owner.reference)
          ->
          access.note_admission receipt;
          remember t.owner receipt
        | _ -> ())
      ~apply:(fun result ->
        if Option.is_some (snapshot t access)
        then (
          (match result with
           | Ok (Committed (Accepted_run { receipt; _ })) ->
             refresh_after t access (Some receipt.run_id)
           | Ok (Failed error) -> t.issue <- Some (admission_issue error)
           | _ -> t.issue <- Some "The original Run outcome is still unconfirmed.");
          access.input.changed ()))
  | _ -> ()
;;
