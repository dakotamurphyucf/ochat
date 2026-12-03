open! Core
module P = Agent_protocol
module C = Agent_client
module Q = P.Goal_query
module Intent = Desktop_goal_intent

type basis =
  { attachment : P.Id.Attachment.t
  ; lineage : C.Projection.history_basis
  ; generation : int
  ; revision : int64
  }

module Form = struct
  module Id = Unique_id.Int ()

  type fields =
    | Create of
        { objective : string
        ; criteria : string
        ; turns : string
        }
    | Start of { input : string }
    | Resume
    | Input of
        { text : string
        ; reason : P.Goal.Reason.t
        }

  type field =
    | Objective
    | Criteria
    | Turns
    | Work_input

  type decision =
    | Create_goal
    | Start_goal of Q.View.row
    | Resume_goal of Q.View.row
    | Supply_input of Q.View.row * P.Goal_operator_input.Offer.t

  type t =
    { id : Id.t
    ; basis : basis
    ; view : Q.View.t
    ; decision : decision
    ; mutable fields : fields
    ; mutable submitting : bool
    ; mutable issue : string option
    }

  let id t = t.id
  let fields t = t.fields
  let submitting t = t.submitting
  let issue t = t.issue

  let subject t =
    ( t.view
    , match t.decision with
      | Create_goal -> None
      | Start_goal row | Resume_goal row | Supply_input (row, _) -> Some row )
  ;;
end

type access =
  { projection : unit -> C.Projection.t option
  ; attachment : unit -> P.Id.Attachment.t option
  ; visible : unit -> bool
  ; writer : unit -> bool
  ; can_review_original : unit -> bool
  ; changed : unit -> unit
  ; reveal_run : P.Id.Run.t -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (C.Goal_controls.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> (C.Goal_controls.t -> Intent.outcome)
      -> apply:(publish:bool -> Intent.outcome -> unit)
      -> unit
  }

type action =
  | Hold
  | Start
  | Resume
  | Supply_input
[@@deriving equal]

type card =
  { row : Q.View.row
  ; view : Q.View.t
  ; actions : action list
  ; offer : P.Goal_operator_input.Offer.t option
  }

type page =
  | Checking
  | Unavailable of string
  | Goals of
      { cards : card list
      ; can_create : bool
      ; create_block : string option
      }

type pending =
  | Idle
  | Submitting
  | Original of
      { receipt_only : bool
      ; action : string
      ; original_text : string option
      }

type presentation =
  { page : page
  ; pending : pending
  ; issue : string option
  }

type original =
  { intent : Intent.t
  ; mutable issuing : bool
  }

type owner =
  { reference : P.Session_ref.t
  ; mutable original : original option
  }

type observation =
  { view : Q.View.t
  ; offer : P.Goal_operator_input.Offer.t option
  ; controls : bool
  }

type t =
  { owner : owner
  ; mutable observed : (basis * (observation, P.Error.t) result) option
  ; mutable reading : bool
  ; mutable epoch : int
  ; mutable form : Form.t option
  ; mutable issue : string option
  }

let own ~reference = { reference; original = None }

let mount owner =
  { owner; observed = None; reading = false; epoch = 0; form = None; issue = None }
;;

let hide t =
  if
    Option.is_some t.observed
    || Option.is_some t.form
    || t.reading
    || Option.is_some t.issue
  then (
    t.epoch <- t.epoch + 1;
    t.observed <- None;
    t.reading <- false;
    t.form <- None;
    t.issue <- None)
;;

let snapshot t access =
  let open Option.Let_syntax in
  let%bind () = Option.some_if (access.visible ()) () in
  let%bind projection = access.projection () in
  let%bind attachment = access.attachment () in
  match C.Projection.synchronization projection with
  | Snapshot_required _ -> None
  | Current ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    Option.some_if
      (P.Id.Session.equal fields.session.id (P.Session_ref.session_id t.owner.reference))
      ( projection
      , { attachment
        ; lineage = C.Projection.history_basis projection
        ; generation = fields.session.generation
        ; revision = fields.revision
        } )
;;

let same_placement (projection, (now : basis)) (old : basis) =
  P.Id.Attachment.equal old.attachment now.attachment
  && Int.equal old.generation now.generation
  && C.Projection.same_history_basis projection old.lineage
;;

let observed t scope =
  Option.filter t.observed ~f:(fun (basis, _) -> same_placement scope basis)
;;

let conflict message = P.Error.create Conflict ~message ~retryable:false ()

let matches_offer
      (view : Q.View.t)
      (row : Q.View.row)
      (offer : P.Goal_operator_input.Offer.t)
  =
  let selection = offer.selection in
  P.Session_ref.equal selection.session view.session
  && P.Id.Goal.equal selection.goal_id row.goal.id
  && P.Run_source.equal selection.source row.goal.source
  && Int64.equal selection.catalog_revision view.catalog_revision
  && Int64.equal selection.goal_revision row.goal.revision
  &&
  match row.run with
  | Observed { run_id; revision; status = Waiting | Retained } ->
    P.Id.Run.equal selection.run_id run_id && Int64.equal selection.run_revision revision
  | No_episode | Unavailable | Observed _ -> false
;;

let waiting_enabled (row : Q.View.row) =
  match row.goal.state, row.run with
  | Open Enabled, Observed { status = Waiting | Retained; _ } -> true
  | _ -> false
;;

let read_observation (basis : basis) controls =
  let open Result.Let_syntax in
  let%bind outcome = C.Goal_controls.list controls in
  match outcome with
  | Unavailable _ -> Error (conflict "Goals are unavailable for this session.")
  | Available view ->
    if
      (not (Int.equal view.generation basis.generation))
      || Int64.(view.session_revision < basis.revision)
    then Error (conflict "The Goal observation predates the selected session.")
    else (
      let%map offer =
        match List.find view.goals ~f:waiting_enabled with
        | Some row when C.Goal_controls.supports_operator_input controls ->
          (match C.Goal_controls.operator_input_offer controls row.goal.id with
           | Ok offer -> Ok (Option.filter offer ~f:(matches_offer view row))
           | Error
               { code = Permission_denied | Method_not_found | Incompatible_protocol; _ }
             -> Ok None
           | Error _ as error -> error)
        | Some _ | None -> Ok None
      in
      { view; offer; controls = C.Goal_controls.supports_control controls })
;;

let rec observe t access =
  match snapshot t access with
  | None -> hide t
  | Some ((_, basis) as scope) ->
    if Option.is_some t.observed && Option.is_none (observed t scope) then hide t;
    if
      (not t.reading)
      && not
           (Option.exists t.observed ~f:(fun ((old : basis), _) ->
              Int64.equal old.revision basis.revision))
    then (
      t.reading <- true;
      let epoch = t.epoch in
      let still_selected () =
        Int.equal t.epoch epoch
        && Option.exists (snapshot t access) ~f:(fun now -> same_placement now basis)
      in
      let apply result =
        if Int.equal t.epoch epoch
        then (
          t.reading <- false;
          if still_selected ()
          then (
            t.observed <- Some (basis, result);
            access.changed ());
          observe t access)
      in
      access.read ~still_selected (read_observation basis) ~apply)
;;

let refresh t access =
  t.epoch <- t.epoch + 1;
  t.observed <- None;
  t.reading <- false;
  observe t access;
  access.changed ()
;;

let goal_actions ~controls ~mutating (row : Q.View.row) offer =
  if not mutating
  then []
  else (
    let can action = List.mem row.actions action ~equal:Q.Action.equal in
    let hold =
      match row.goal.state with
      | Open (Held Operator_pause) -> false
      | _ -> controls && can Hold
    in
    List.filter_opt
      [ Option.some_if hold Hold
      ; Option.some_if (controls && can Start) Start
      ; Option.some_if (controls && can Resume) Resume
      ; Option.some_if (Option.is_some offer) Supply_input
      ])
;;

let current_observation t access =
  Option.bind (snapshot t access) ~f:(fun ((_, now) as scope) ->
    Option.bind (observed t scope) ~f:(fun (basis, result) ->
      Option.map (Result.ok result) ~f:(fun value ->
        let fresh =
          Int64.(
            now.revision <= value.view.session_revision && basis.revision <= now.revision)
        in
        scope, value, fresh)))
;;

let can_mutate t access = Option.is_none t.owner.original && access.writer ()

let error_text (failure : P.Error.t) =
  match failure.code with
  | Permission_denied | Unauthenticated -> "This account cannot inspect session Goals."
  | Incompatible_protocol | Method_not_found ->
    "This runtime does not support session Goals."
  | _ -> "Could not read Goals. Refresh from the original runtime."
;;

let choose_offer observation (row : Q.View.row) =
  Option.filter observation.offer ~f:(matches_offer observation.view row)
;;

let present t access =
  let pending =
    match t.owner.original with
    | _ when not (access.can_review_original ()) -> Idle
    | None -> Idle
    | Some { issuing = true; _ } -> Submitting
    | Some { intent; issuing = false } ->
      let action, original_text = Intent.describe intent in
      Original
        { receipt_only =
            (match intent with
             | Input _ -> true
             | _ -> false)
        ; action
        ; original_text
        }
  in
  match snapshot t access with
  | None ->
    { page = Unavailable "Verify this session before viewing Goals."
    ; pending = Idle
    ; issue = None
    }
  | Some ((_, now) as scope) ->
    let page =
      match observed t scope with
      | None -> Checking
      | Some (_, Error failure) -> Unavailable (error_text failure)
      | Some (_, Ok observation) ->
        let mutating =
          can_mutate t access && Int64.(now.revision <= observation.view.session_revision)
        in
        let can_create =
          mutating && observation.controls && observation.view.can_create
        in
        let create_block =
          if can_create || not (List.is_empty observation.view.goals)
          then None
          else if (not observation.controls) || not (access.writer ())
          then Some "This connection cannot change Goals."
          else if Option.is_none observation.view.source
          then Some "A pinned, compiled source is required to create a Goal."
          else Some "The runtime is not offering Goal creation on this session."
        in
        Goals
          { cards =
              List.map observation.view.goals ~f:(fun row ->
                let offer = choose_offer observation row in
                { row
                ; view = observation.view
                ; actions =
                    goal_actions ~controls:observation.controls ~mutating row offer
                ; offer
                })
          ; can_create
          ; create_block
          }
    in
    { page; pending; issue = t.issue }
;;

let form t access =
  Option.bind (snapshot t access) ~f:(fun scope ->
    Option.filter t.form ~f:(fun (form : Form.t) -> same_placement scope form.basis))
;;

let current_form t access (candidate : Form.t) =
  Option.exists (form t access) ~f:(phys_equal candidate)
;;

let open_form t access ~basis ~view decision fields =
  if Option.is_none t.form
  then (
    t.form
    <- Some
         { Form.id = Form.Id.create ()
         ; basis
         ; view
         ; decision
         ; fields
         ; submitting = false
         ; issue = None
         };
    access.changed ())
;;

let create_goal t access =
  match current_observation t access with
  | Some ((_, basis), observed, true)
    when observed.view.can_create && observed.controls && can_mutate t access ->
    open_form
      t
      access
      ~basis
      ~view:observed.view
      Create_goal
      (Create { objective = ""; criteria = ""; turns = "3" })
  | _ -> ()
;;

let find_row observation id =
  List.find observation.view.goals ~f:(fun row -> P.Id.Goal.equal row.goal.id id)
;;

let same_row (old : Q.View.row) (now : Q.View.row) =
  P.Id.Goal.equal old.goal.id now.goal.id
  && Int64.equal old.goal.revision now.goal.revision
  && P.Run_source.equal old.goal.source now.goal.source
  &&
  match old.run, now.run with
  | No_episode, No_episode | Unavailable, Unavailable -> true
  | Observed before, Observed after ->
    P.Id.Run.equal before.run_id after.run_id
    && Int64.equal before.revision after.revision
    && Q.Run_observation.equal_status before.status after.status
  | _ -> false
;;

let same_view (old : Q.View.t) (now : Q.View.t) =
  Int.equal old.generation now.generation
  && Int64.equal old.catalog_revision now.catalog_revision
  && Option.equal P.Run_source.equal old.source now.source
;;

let error_action (failure : P.Error.t) =
  match failure.code with
  | Permission_denied | Unauthenticated | Lease_stale ->
    "The runtime did not authorize this action."
  | Conflict | Invalid_state ->
    "The session, Goal or Run changed. Review its current state."
  | _ -> failure.message
;;

let issue t access ?form ~still_selected intent ~replaying =
  let original =
    match t.owner.original with
    | Some old -> old
    | None -> { intent; issuing = false }
  in
  t.owner.original <- Some original;
  original.issuing <- true;
  t.issue <- None;
  Option.iter form ~f:(fun (item : Form.t) ->
    item.submitting <- true;
    item.issue <- None);
  access.changed ();
  let visible_at_issue = t.epoch in
  let apply ~publish result =
    let result =
      match result with
      | Intent.Refused _ when replaying ->
        Intent.Uncertain "The original request could not be verified. Keep its receipt."
      | _ -> result
    in
    original.issuing <- false;
    (match result with
     | Intent.Committed _ | Refused _ -> t.owner.original <- None
     | Uncertain _ -> ());
    if publish && Int.equal visible_at_issue t.epoch && Option.is_some (snapshot t access)
    then (
      Option.iter form ~f:(fun (item : Form.t) -> item.submitting <- false);
      (match result with
       | Committed { run; notice } ->
         t.form <- None;
         t.issue <- notice;
         Option.iter run ~f:access.reveal_run
       | Refused failure ->
         let message = error_action failure in
         (match form with
          | Some item when current_form t access item -> item.issue <- Some message
          | _ -> t.issue <- Some message)
       | Uncertain message ->
         t.form <- None;
         t.issue <- Some message);
      if access.visible () then refresh t access);
    access.changed ()
  in
  access.write
    ~still_selected
    (if replaying
     then Intent.reconcile original.intent
     else Intent.execute original.intent)
    ~apply
;;

let reveal_run t access (card : card) =
  let expected = card.row in
  Option.iter (current_observation t access) ~f:(fun (_, observed, _) ->
    match find_row observed expected.goal.id with
    | Some row when same_view card.view observed.view && same_row expected row ->
      (match row.run with
       | Observed { run_id; _ } -> access.reveal_run run_id
       | No_episode | Unavailable -> ())
    | _ -> ())
;;

let act t access (card : card) action =
  let eligible () =
    let open Option.Let_syntax in
    let%bind (_, basis), observed, fresh = current_observation t access in
    let%bind row = find_row observed card.row.goal.id in
    let offer = choose_offer observed row in
    let%map () =
      Option.some_if
        (fresh
         && same_view card.view observed.view
         && same_row row card.row
         && Option.equal P.Goal_operator_input.Offer.equal card.offer offer
         && List.mem
              (goal_actions ~controls:observed.controls ~mutating:true row offer)
              action
              ~equal:equal_action)
        ()
    in
    basis, observed.view, row, offer
  in
  if can_mutate t access
  then
    Option.iter (eligible ()) ~f:(fun (basis, view, row, offer) ->
      match action, offer with
      | Start, _ ->
        open_form
          t
          access
          ~basis
          ~view
          (Start_goal row)
          (Start { input = P.Goal.Objective.to_string row.goal.objective })
      | Resume, _ -> open_form t access ~basis ~view (Resume_goal row) Resume
      | Supply_input, Some offer ->
        open_form
          t
          access
          ~basis
          ~view
          (Supply_input (row, offer))
          (Input { text = ""; reason = offer.reason })
      | Supply_input, None -> ()
      | Hold, _ ->
        (match Intent.hold view row with
         | Ok intent ->
           issue
             t
             access
             ~still_selected:(fun () ->
               Option.exists (eligible ()) ~f:(fun (_, current, _, _) ->
                 same_view view current))
             intent
             ~replaying:false
         | Error failure ->
           t.issue <- Some (error_action failure);
           access.changed ()))
;;

let edit t access (item : Form.t) (field : Form.field) text =
  if current_form t access item && not item.submitting
  then (
    let fields =
      match item.fields, field with
      | Create value, Objective -> Form.Create { value with objective = text }
      | Create value, Criteria -> Create { value with criteria = text }
      | Create value, Turns -> Create { value with turns = text }
      | Start _, Work_input -> Start { input = text }
      | Input value, Work_input -> Input { value with text }
      | fields, _ -> fields
    in
    item.fields <- fields;
    item.issue <- None;
    access.changed ())
;;

let dismiss t access (item : Form.t) =
  if current_form t access item && not item.submitting
  then (
    t.form <- None;
    access.changed ())
;;

let form_basis_current t access (item : Form.t) =
  current_form t access item
  && Option.exists (current_observation t access) ~f:(fun (_, observed, fresh) ->
    fresh
    && same_view item.view observed.view
    &&
    let current_row expected action =
      Option.exists (find_row observed expected.Q.View.goal.id) ~f:(fun row ->
        same_row expected row && List.mem row.actions action ~equal:Q.Action.equal)
    in
    match item.decision with
    | Create_goal -> observed.controls && observed.view.can_create
    | Start_goal row ->
      observed.controls
      && Int64.equal item.view.session_revision observed.view.session_revision
      && current_row row Start
    | Resume_goal row -> observed.controls && current_row row Resume
    | Supply_input (row, offer) ->
      Option.exists
        (choose_offer observed row)
        ~f:(P.Goal_operator_input.Offer.equal offer))
;;

let current_basis = form_basis_current

let can_submit t access (item : Form.t) =
  let supplied text = not (String.is_empty (String.strip text)) in
  let fields_ready =
    match item.fields with
    | Create { objective; criteria; turns } ->
      supplied objective && supplied criteria && supplied turns
    | Start { input } -> supplied input
    | Resume -> true
    | Input { text; _ } -> supplied text
  in
  (not item.submitting)
  && fields_ready
  && can_mutate t access
  && form_basis_current t access item
;;

let submit t access (item : Form.t) =
  if can_submit t access item
  then (
    let intent =
      match item.decision, item.fields with
      | Create_goal, Create { objective; criteria; turns } ->
        Intent.create item.view ~objective ~criteria ~turns
      | Start_goal row, Start { input } -> Intent.start item.view row ~input
      | Resume_goal row, Resume -> Intent.resume item.view row
      | Supply_input (_, offer), Input { text; _ } -> Intent.input offer text
      | _ -> Error (P.Error.invalid_request "The Goal form changed.")
    in
    match intent with
    | Error failure ->
      item.issue <- Some failure.message;
      access.changed ()
    | Ok intent ->
      issue
        t
        access
        ~form:item
        ~still_selected:(fun () -> form_basis_current t access item)
        intent
        ~replaying:false)
;;

let reconcile t access =
  match t.owner.original, snapshot t access with
  | Some { intent; issuing = false }, Some (_, basis) when access.writer () ->
    let epoch = t.epoch in
    let still_selected () =
      Int.equal epoch t.epoch
      && Option.exists (snapshot t access) ~f:(fun scope -> same_placement scope basis)
    in
    issue t access ~still_selected intent ~replaying:true
  | _ -> ()
;;
