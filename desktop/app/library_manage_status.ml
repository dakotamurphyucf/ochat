open! Core
module P = Agent_protocol
module L = P.Session_lifecycle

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

type live =
  { session : P.Session.t
  ; mode : P.Session.attachment_mode
  ; pending : bool
  ; fenced : bool
  ; owns_work : bool
  }

type access =
  { edit : bool
  ; organize : bool
  ; stop : bool
  }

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

let show
      ~(observed : P.Session_catalog.t)
      ~live
      ~unavailable
      ~checking
      ~disconnected
      ~access
      ~pending
      ~busy
      ~saved
      ~(error : P.Error.t option)
  =
  let row =
    Option.value_map live ~default:observed ~f:(fun live ->
      if Int64.(live.session.revision >= observed.session.revision)
      then { observed with session = live.session }
      else observed)
  in
  let connection =
    if unavailable
    then Unavailable
    else if checking
    then Checking
    else if disconnected
    then Disconnected
    else (
      match live with
      | Some live -> if writable live.mode then Attached else Read_only
      | None -> Detached)
  in
  let editable =
    access.edit
    && actionable row
    &&
    match connection, live with
    | Attached, Some live -> not (live.pending || live.fenced)
    | _ -> false
  in
  let actions =
    if checking || unavailable
    then []
    else if pending
    then [ Check_receipt ]
    else (
      match connection, live with
      | Attached, Some live when editable ->
        let available = idle live.session && not live.owns_work in
        let lifecycle =
          match live.session.observed_state, live.session.desired_state with
          | Stopped, Stopped when available -> [ Start ]
          | Idle, Running when available && access.stop -> [ Stop ]
          | _ -> []
        in
        Detach :: lifecycle
      | Detached, None when access.edit && actionable row -> [ Attach ]
      | Disconnected, _ -> [ Reload ]
      | Unavailable, _ | Checking, _ | Read_only, _ | Detached, _ | Attached, _ -> [])
  in
  { row
  ; connection
  ; busy = busy || checking
  ; editable
  ; can_organize = editable && access.organize
  ; browse_only =
      ((not access.edit)
       ||
       match connection with
       | Read_only -> true
       | _ -> false)
  ; saved
  ; actions =
      (match error with
       | Some { code = Conflict; _ } when editable -> List.append actions [ Reload ]
       | _ -> actions)
  ; error
  }
;;
