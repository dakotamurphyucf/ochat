open! Core
module P = Agent_protocol
module Registry = Agent_server.Session_registry
module State = Agent_session.Session_state
module Events = Agent_session.Durable_event_log
module Event = P.Event.Durable
module Support = Agent_server_test_support

type t =
  { root : Eio.Fs.dir_ty Eio.Path.t
  ; mutable issued : bool
  ; mutable daemon : Agent_server.Daemon.t option
  }

let create ~root = { root; issued = false; daemon = None }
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

let observe t daemon = t.daemon <- Some daemon
let daemon t = Option.value_exn t.daemon
let entries t = Registry.entries (Agent_server.Daemon.registry (daemon t))

let actor_state (entry : Registry.entry) =
  Agent_session.Session_actor.state entry.actor |> Agent_server_test_support.protocol_ok
;;

let write_report t ~name document =
  let staging = Eio.Path.(t.root / (name ^ ".next")) in
  Eio.Path.save ~create:(`Or_truncate 0o600) staging (Jsonaf.to_string document);
  Eio.Path.rename staging Eio.Path.(t.root / name)
;;

let pending_offers t =
  List.concat_map (entries t) ~f:(fun entry ->
    let state = actor_state entry in
    List.filter_map state.permissions ~f:(fun permission ->
      match permission.state with
      | Pending when String.equal permission.tool_name "append_to_file" ->
        let operation = Option.value_exn state.active_operation in
        Some
          (`Object
              [ "session", P.Session.to_json (State.summary state)
              ; "operation", P.Operation.to_json operation
              ; "permission", P.Permission.to_json permission
              ])
      | _ -> None))
;;

let read_offer t =
  match pending_offers t with
  | [ offer ] -> write_report t ~name:"offer.json" offer
  | _ -> failwith "Expected exactly one pending command-center tool offer"
;;

let await_offer t ~clock =
  let rec wait () =
    match pending_offers t with
    | [] ->
      Eio.Time.sleep clock 0.020;
      wait ()
    | [ offer ] -> write_report t ~name:"offer.json" offer
    | _ -> failwith "Expected one pending offer on the isolated host"
  in
  Eio.Time.with_timeout_exn clock 10. wait
;;

let seed_attention_frontier t =
  let connection =
    Support.connection (daemon t) (Support.principal_with_id "pri_named_fixture")
  in
  Exn.protect
    ~finally:(fun () -> Agent_client.Connection.close connection)
    ~f:(fun () ->
      Support.initialize connection;
      let created =
        List.init 21 ~f:(fun index ->
          let key = sprintf "library-attention-frontier-%02d" (index + 1) in
          let request = Support.create_request ~key () in
          let request =
            { request with
              requested_mode = None
            ; spec = { request.spec with display_name = Some key }
            }
          in
          match
            Agent_client.Connection.request connection (Session_create request)
            |> Support.protocol_ok
          with
          | Session_create result -> result.session.id
          | _ -> failwith "Expected one catalog frontier session")
      in
      let query : P.Session.List_request.t =
        { page = { limit = 10; cursor = None }
        ; desired_state = None
        ; prompt_id = None
        ; workspace_id = None
        ; owner_principal_id = None
        ; organization = P.Session_organization.Query.default
        ; labels = []
        ; sort = { field = Updated_at; direction = Descending }
        ; archive = Active
        ; creator_principal_id = None
        ; active_owner_principal_id = None
        }
      in
      let page cursor =
        Agent_client.Admin.list_sessions_page
          connection
          { query with page = { query.page with cursor } }
        |> Support.protocol_ok
      in
      let first = page None in
      let second = page first.next_cursor in
      let third = page second.next_cursor in
      let row_id (row : P.Session_catalog.t) = row.session.id in
      let pending =
        List.filter_map third.items ~f:(fun row ->
          match row.session.observed_state with
          | Waiting_for_permission id -> Some (row_id row, id)
          | _ -> None)
      in
      let session, permission =
        match pending with
        | [ pending ] -> pending
        | _ -> failwith "Expected the one genuine offer beyond two catalog pages"
      in
      let ids values = `Array (List.map values ~f:P.Id.Session.to_json) in
      write_report
        t
        ~name:"attention-frontier.json"
        (`Object
            [ "created", ids created
            ; "first", ids (List.map first.items ~f:row_id)
            ; "second", ids (List.map second.items ~f:row_id)
            ; "pending_session", P.Id.Session.to_json session
            ; "pending_permission", P.Id.Permission.to_json permission
            ]))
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

let library_control t ~clock = function
  | "await-offer" -> await_offer t ~clock
  | "seed-attention-frontier" -> seed_attention_frontier t
  | command -> control t command
;;
