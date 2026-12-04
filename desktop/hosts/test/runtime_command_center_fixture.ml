open! Core
module P = Agent_protocol
module Registry = Agent_server.Session_registry
module State = Agent_session.Session_state
module Events = Agent_session.Durable_event_log
module Event = P.Event.Durable

type t =
  { root : Eio.Fs.dir_ty Eio.Path.t
  ; mutable issued : bool
  ; mutable registry : Registry.t option
  }

let create ~root = { root; issued = false; registry = None }
let marker = "command-center-denied.txt"

let profile : Agent_server.Config.Permission_profile.t =
  { id = "native-command-center.permission"
  ; tool_default = Ask
  ; approval_timeout_ms = Some 45_000
  ; approval_fallback = Deny
  ; manifest_authorization = Assume_authorized
  }
;;

let prompt_source =
  {|<developer>Qualify the isolated command-center session.</developer>
<tool name="append_to_file"><write path="${workspace}"/></tool>|}
;;

let history_receipts operation =
  if Int.equal operation 1
  then
    List.init 33 ~f:(fun index ->
      sprintf "Command center history receipt %02d." (index + 1))
  else []
;;

let hold = Int.equal 2

let tool_approval t input =
  if (not t.issued) && String.is_substring input ~substring:"Review one exact tool offer."
  then (
    t.issued <- true;
    Some marker)
  else None
;;

let observe t daemon = t.registry <- Some (Agent_server.Daemon.registry daemon)
let entries t = Registry.entries (Option.value_exn t.registry)

let actor_state (entry : Registry.entry) =
  Agent_session.Session_actor.state entry.actor |> Agent_server_test_support.protocol_ok
;;

let write_report t ~name document =
  let staging = Eio.Path.(t.root / (name ^ ".next")) in
  Eio.Path.save ~create:(`Or_truncate 0o600) staging (Jsonaf.to_string document);
  Eio.Path.rename staging Eio.Path.(t.root / name)
;;

let read_offer t =
  let matches =
    List.concat_map (entries t) ~f:(fun entry ->
      let state = actor_state entry in
      List.filter_map state.permissions ~f:(fun permission ->
        match permission.state with
        | Pending when String.equal permission.call_id "permission-call-3" ->
          let operation = Option.value_exn state.active_operation in
          Some
            (`Object
                [ "session", P.Session.to_json (State.summary state)
                ; "operation", P.Operation.to_json operation
                ; "permission", P.Permission.to_json permission
                ])
        | _ -> None))
  in
  match matches with
  | [ offer ] -> write_report t ~name:"offer.json" offer
  | _ -> failwith "Expected exactly one pending command-center tool offer"
;;

let terminal_row (entry : Registry.entry) summary =
  let log = entry.durable_events in
  let events =
    match Events.latest_sequence log with
    | None -> []
    | Some through_sequence ->
      (match Events.replay log ~after_sequence:0L ~through_sequence with
       | Available events -> events
       | Snapshot_required -> failwith "Command-center replay window was truncated")
  in
  let receipt =
    List.filter_map events ~f:(fun (event : Event.t) ->
      match event.kind with
      | Operation_started
      | Operation_cancelled
      | Operation_completed
      | Operation_failed
      | Operation_interrupted
      | Permission_requested
      | Permission_resolved -> Some (Event.to_json event)
      | _ -> None)
  in
  `Object [ "session", P.Session.to_json summary; "events", `Array receipt ]
;;

let write_authoring_terminal t ~display_name =
  let matches =
    List.filter_map (entries t) ~f:(fun entry ->
      let summary = State.summary (actor_state entry) in
      if Option.equal String.equal summary.spec.display_name (Some display_name)
      then Some (terminal_row entry summary)
      else None)
  in
  match matches with
  | [ row ] -> write_report t ~name:"authoring-terminal.json" row
  | _ -> failwith "Expected one exact authoring fixture session"
;;

let control t = function
  | "read-offer" -> read_offer t
  | "read-terminal" ->
    let rows =
      List.map (entries t) ~f:(fun entry ->
        terminal_row entry (State.summary (actor_state entry)))
    in
    let denied_tool_executed = Eio.Path.is_file Eio.Path.(t.root / marker) in
    write_report
      t
      ~name:"terminal.json"
      (`Object
          [ "sessions", `Array rows
          ; ("deniedToolExecuted", if denied_tool_executed then `True else `False)
          ])
  | _ -> failwith "Invalid command-center witness request"
;;
