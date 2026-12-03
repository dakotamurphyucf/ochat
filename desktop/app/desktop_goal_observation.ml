open! Core
module P = Agent_protocol
module C = Agent_client
module Q = P.Goal_query

type basis =
  { attachment : P.Id.Attachment.t
  ; lineage : C.Projection.history_basis
  ; generation : int
  ; revision : int64
  }

type t =
  { view : Q.View.t
  ; offer : P.Goal_operator_input.Offer.t option
  ; controls : bool
  }

let snapshot ~reference ~projection ~attachment =
  let open Option.Let_syntax in
  match C.Projection.synchronization projection with
  | Snapshot_required _ -> None
  | Current ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    Option.some_if
      (P.Id.Session.equal fields.session.id (P.Session_ref.session_id reference))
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

let read (basis : basis) controls =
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
        (* The canonical catalog permits one enabled foreground Goal. *)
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

let offer_for observation (row : Q.View.row) =
  Option.filter observation.offer ~f:(matches_offer observation.view row)
;;
