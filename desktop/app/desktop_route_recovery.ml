open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Checkpoint = Desktop_route_checkpoint
module Route = Workbench.Route
module Reading = Ochat_desktop_conversation.Conversation_view.Reading

let local_route target =
  Route.Selected_conversation
    { reference = Checkpoint.Session.reference target
    ; generation = Checkpoint.Session.generation target
    ; approval = None
    }
;;

type saved_view =
  { target : Checkpoint.Session.t
  ; projection : Agent_client.Projection.t
  ; reading : Reading.t
  }

type t =
  { mutable saved : saved_view option
  ; mutable previous : Checkpoint.Session.t option
  ; mutable studio_origin : Checkpoint.Session.t option
  ; mutable returning_to_origin : bool
  ; mutable reading_local : bool
  ; mutable failed : bool
  }

let create restoration =
  let route, saved, previous, studio_origin =
    match restoration with
    | Desktop_route_store.Sessions_route -> Route.Library, None, None, None
    | Runtime_hosts_route -> Runtime_hosts, None, None, None
    | Studio_route origin -> Studio { origin = None }, None, None, origin
    | Recover_session target -> Library, None, Some target, None
    | Saved_history (target, projection) ->
      let saved = { target; projection; reading = Reading.create () } in
      local_route target, Some saved, None, None
  in
  let t =
    { saved
    ; previous
    ; studio_origin
    ; returning_to_origin = false
    ; reading_local = false
    ; failed = false
    }
  in
  t, route
;;

let saved t ~route reference =
  Option.filter t.saved ~f:(fun view ->
    Route.equal route (local_route view.target)
    && P.Session_ref.equal reference (Checkpoint.Session.reference view.target))
;;

let previous t = t.previous
let is_previous t target = Option.exists t.previous ~f:(Checkpoint.Session.equal target)

let local_target t ~route =
  match route with
  | Route.Library -> t.previous
  | Selected_conversation { reference; approval = None; _ } ->
    Option.map (saved t ~route reference) ~f:(fun view -> view.target)
  | _ -> None
;;

let matches_local_target t ~route target =
  Option.exists (local_target t ~route) ~f:(Checkpoint.Session.equal target)
;;

let busy t = t.reading_local
let start_local t = t.reading_local <- true
let finish_local t = t.reading_local <- false
let fail t = t.failed <- true
let mounted t = t.saved <- None
let close_window t = t.reading_local <- false

let dismiss t target =
  if is_previous t target
  then (
    t.previous <- None;
    t.reading_local <- false;
    t.failed <- false;
    true)
  else false
;;

let detail t ~checking ~has_action =
  if t.failed
  then "The previous conversation is unavailable under the current connection."
  else if checking
  then "Checking the previous conversation."
  else if has_action
  then "Connect to the original runtime to open the previous conversation."
  else
    "Select a session in Library, or reconnect the original approved runtime when it is \
     available."
;;

let studio_origin t = t.studio_origin

let return_to_origin t target =
  if Option.exists t.studio_origin ~f:(Checkpoint.Session.equal target)
  then (
    t.returning_to_origin <- true;
    true)
  else false
;;

let visit t route ~selection =
  let previous =
    if t.returning_to_origin && Route.equal route Library then t.studio_origin else None
  in
  t.returning_to_origin <- false;
  t.previous <- previous;
  t.failed <- false;
  t.reading_local <- false;
  match route with
  | Library ->
    Some
      (Option.value_map previous ~default:Checkpoint.Sessions ~f:(fun target ->
         Conversation target))
  | Runtime_hosts -> Some Runtime_hosts
  | Studio { origin } ->
    let origin = Option.bind origin ~f:selection in
    t.studio_origin <- origin;
    Some (Studio origin)
  | Selected_conversation selected ->
    Option.map (selection selected) ~f:(fun target -> Checkpoint.Conversation target)
  | Conversation _ -> None
;;

let admit target authority =
  let open Result.Let_syntax in
  let%bind selection =
    Library_service.Selection.for_retained authority (Checkpoint.Session.reference target)
  in
  let%bind admission = Library_service.Selection.admission selection in
  match admission.subject with
  | Retained { expected; session }
    when Int.equal
           (P.Session_lifecycle.Expected.generation expected)
           (Checkpoint.Session.generation target)
         && P.Session.equal_desired_state session.desired_state Running -> Ok admission
  | Retained _ | New_session _ ->
    Error (P.Error.invalid_request "The previous conversation has changed.")
;;
