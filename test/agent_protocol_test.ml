open Core
open Agent_protocol

let print_result result ~ok =
  match result with
  | Ok value -> print_s [%sexp (ok value : string)]
  | Error (error : Error.t) -> print_s [%sexp (Error.code_to_string error.code : string)]
;;

let ok_or_fail = function
  | Ok value -> value
  | Error (error : Error.t) -> failwith error.message
;;

let deterministic_generator () =
  Id.Generator.create ~bytes:(fun length -> String.make length '\000')
;;

let%expect_test "opaque identifiers are typed and deterministic generators are injectable"
  =
  let generator = deterministic_generator () in
  let session = Id.Session.create_with generator in
  print_endline (Id.Session.to_string session);
  print_result
    (Id.Session.of_string (Id.Session.to_string session))
    ~ok:Id.Session.to_string;
  print_result
    (Id.Operation.of_string (Id.Session.to_string session))
    ~ok:Id.Operation.to_string;
  [%expect
    {|
    ses_AAAAAAAAAAAAAAAAAAAAAAAA
    ses_AAAAAAAAAAAAAAAAAAAAAAAA
    invalid_request |}]
;;

let%test_unit "context facts bind the committed cutoff and hide expired anchors" =
  let module W = Recovery_context_facts in
  let module R = Recovery_rollover_control in
  let module Scope = Recovery_window.Scope in
  let module Citation = Recovery_window.Citation in
  let generator = deterministic_generator () in
  let session =
    Session_ref.create
      ~server_id:(Id.Server.create_with generator)
      ~session_id:(Id.Session.create_with generator)
  in
  let scope name =
    Scope.create
      ~session
      ~generation:1
      ~window:(Id.Context_window.of_string name |> ok_or_fail)
    |> ok_or_fail
  in
  let previous = scope "win_previous" in
  let successor = scope "win_successor" in
  let request = W.create session ~generation:1 |> ok_or_fail in
  let expected = R.Basis.create previous ~revision:2L |> ok_or_fail in
  let basis = R.Basis.create successor ~revision:4L |> ok_or_fail in
  let receipt =
    R.Receipt.create
      expected
      (Committed { successor; cut_revision = 3L; quality = Checkpointed })
    |> ok_or_fail
  in
  let citation =
    Citation.create
      previous
      ~occurrence:(History.Id.of_string "4:test:1" |> ok_or_fail)
      ~version:(Recovery_item_version.canonical History.Content_revision.zero)
    |> ok_or_fail
  in
  let target = W.Target.create citation ~ordinal:0 ~excerpt:None |> ok_or_fail in
  let view ~expired ~count ~target =
    W.Reply.Available
      { current = { basis; message_count = Some 0 }
      ; previous = Some { scope = previous; expired; message_count = count }
      ; commit = Some { receipt; target }
      }
  in
  let valid =
    W.Reply.create request (view ~expired:false ~count:(Some 1) ~target:(Some target))
    |> ok_or_fail
  in
  let roundtrip = W.Reply.of_json (W.Reply.to_json valid) |> ok_or_fail in
  assert (Result.is_ok (W.Reply.validate roundtrip ~request));
  assert (
    Result.is_error
      (W.Reply.create request (view ~expired:true ~count:None ~target:(Some target))));
  assert (
    Result.is_error
      (W.Reply.create request (view ~expired:true ~count:(Some 1) ~target:None)));
  let foreign = W.create session ~generation:2 |> ok_or_fail in
  assert (Result.is_error (W.Reply.validate roundtrip ~request:foreign))
;;

let%test_unit "retained lifecycle validates exact confirmation at every command ingress" =
  let module L = Session_lifecycle in
  let module D = L.Retained_delete in
  let server_id = Id.Server.of_string "srv_retained_fixture" |> ok_or_fail in
  let session_id = Id.Session.of_string "ses_retained_fixture" |> ok_or_fail in
  let expected =
    L.Expected.create
      ~reference:(Session_ref.create ~server_id ~session_id)
      ~generation:1
      ~session_revision:10L
      ~lifecycle_revision:L.Revision.one
    |> ok_or_fail
  in
  let create confirmation idempotency_key =
    D.create ~expected ~policy:Remove ~confirmation ~idempotency_key
  in
  let confirmation = Id.Session.to_string session_id in
  let key = Idempotency_key.of_string "retain-delete-test" |> ok_or_fail in
  let wrong = "ses_another_session" in
  assert (Result.is_error (create wrong key));
  assert (Result.is_error (create confirmation (Idempotency_key.t_of_sexp (Atom ""))));
  let request = create confirmation key |> ok_or_fail in
  let json = D.to_json request in
  assert (Jsonaf.exactly_equal json (D.of_json json |> ok_or_fail |> D.to_json));
  let wrong_json =
    match json with
    | `Object fields ->
      `Object
        (List.map fields ~f:(function
           | "confirmation", _ -> "confirmation", `String wrong
           | field -> field))
    | _ -> assert false
  in
  assert (
    Result.is_error
      (Command.of_method_and_params ~method_:D.method_name ~params:wrong_json));
  let sexp = D.sexp_of_t request in
  assert (Jsonaf.exactly_equal json (D.t_of_sexp sexp |> D.to_json));
  let wrong_sexp =
    match sexp with
    | List fields ->
      Sexp.List
        (List.map fields ~f:(function
           | Sexp.List [ Atom "confirmation"; _ ] ->
             Sexp.List [ Atom "confirmation"; Atom wrong ]
           | field -> field))
    | Atom _ -> assert false
  in
  assert (
    Result.is_error
      (Result.try_with (fun () ->
         Command.t_of_sexp (List [ Atom "Session_retained_delete"; wrong_sexp ]))))
;;

let%expect_test "version negotiation selects the highest compatible minor" =
  let version major minor =
    match Version.create ~major ~minor with
    | Ok version -> version
    | Error error -> failwith error.message
  in
  let result =
    Version.negotiate
      ~client_min:(version 1 0)
      ~client_max:(version 1 3)
      ~supported:[ version 1 0; version 1 2; version 2 0 ]
  in
  (match result with
   | Ok version -> print_s [%sexp (version : Version.t)]
   | Error error -> print_endline (Error.code_to_string error.code));
  print_result
    (Version.negotiate
       ~client_min:(version 2 0)
       ~client_max:(version 2 1)
       ~supported:[ version 1 0 ])
    ~ok:(fun version -> Sexp.to_string ([%sexp_of: Version.t] version));
  [%expect
    {|
    ((major 1) (minor 2))
    incompatible_protocol |}]
;;

let%expect_test "strict JSON helpers reject duplicates and canonicalize object order" =
  let duplicate = `Object [ "name", `String "first"; "name", `String "second" ] in
  print_result (Json_codec.fields duplicate) ~ok:(fun _ -> "accepted");
  let json =
    `Object [ "z", `Number "1"; "a", `Object [ "d", `True; "b", `Array [ `String "x" ] ] ]
  in
  (match Json_codec.canonical_string json with
   | Ok encoded -> print_endline encoded
   | Error error -> print_endline (Error.code_to_string error.code));
  List.iter [ "1"; "1.0"; "1e0" ] ~f:(fun encoded_number ->
    match Json_codec.canonical_string (`Number encoded_number) with
    | Ok encoded -> print_endline encoded
    | Error error -> print_endline (Error.code_to_string error.code));
  [%expect
    {|
    invalid_request
    {"a":{"b":["x"],"d":true},"z":1}
    1
    1.0
    1e0 |}]
;;

let request_id value =
  match Envelope.Request_id.of_json value with
  | Ok id -> id
  | Error error -> failwith error.message
;;

let%expect_test "request and error response envelopes round trip" =
  let request =
    Envelope.request
      ~id:(request_id (`String "cmd-42"))
      ~method_:"session.send_message"
      ~params:(`Object [ "text", `String "Run the tests" ])
      ()
  in
  let encoded = Envelope.to_json request in
  print_endline (Jsonaf.to_string encoded);
  let decoded =
    match Envelope.of_json encoded with
    | Ok decoded -> decoded
    | Error error -> failwith error.message
  in
  print_endline (Jsonaf.to_string (Envelope.to_json decoded));
  let error = Error.invalid_request "bad input" in
  let response = Envelope.failure ~id:(request_id (`Number "7")) error in
  print_endline (Jsonaf.to_string (Envelope.to_json response));
  [%expect
    {|
    {"jsonrpc":"2.0","id":"cmd-42","method":"session.send_message","params":{"text":"Run the tests"}}
    {"jsonrpc":"2.0","id":"cmd-42","method":"session.send_message","params":{"text":"Run the tests"}}
    {"jsonrpc":"2.0","id":7,"error":{"code":"invalid_request","message":"bad input","retryable":false,"data":{}}} |}]
;;

let%expect_test "envelope decoding rejects ambiguous responses" =
  let json =
    `Object
      [ "jsonrpc", `String "2.0"
      ; "id", `String "cmd-1"
      ; "result", `Object []
      ; "error", Error.to_json (Error.invalid_request "bad")
      ]
  in
  print_result (Envelope.of_json json) ~ok:(fun _ -> "accepted");
  [%expect {| invalid_request |}]
;;

let%expect_test "timestamps use RFC 3339 UTC and reject offsets" =
  let epoch = Timestamp.of_time_ns Time_ns.epoch in
  print_endline (Timestamp.to_string epoch);
  print_result
    (Timestamp.of_string "2026-08-15T12:34:56.123456789Z")
    ~ok:Timestamp.to_string;
  print_result (Timestamp.of_string "2026-08-15T12:34:56-05:00") ~ok:Timestamp.to_string;
  [%expect
    {|
    1970-01-01T00:00:00.000000000Z
    2026-08-15T12:34:56.123456789Z
    invalid_request |}]
;;

let%expect_test "principal scopes and attributes have stable strict codecs" =
  let generator = deterministic_generator () in
  let principal =
    Principal.create
      ~id:(Id.Principal.create_with generator)
      ~authentication_kind:"local.peer"
      ~scopes:(Scope.Set.of_list [ Scope.Send_messages; Scope.View_session_transcript ])
      ~attributes:[ "uid", "501"; "display_name", "Dakota" ]
    |> ok_or_fail
  in
  let encoded = Principal.to_json principal in
  print_endline (Jsonaf.to_string encoded);
  let decoded = Principal.of_json encoded |> ok_or_fail in
  print_s
    [%sexp
      { can_send = (Principal.has_scope decoded Scope.Send_messages : bool)
      ; can_delete = (Principal.has_scope decoded Scope.Delete_sessions : bool)
      }];
  let duplicate_scopes =
    `Array [ Scope.to_json Scope.Send_messages; Scope.to_json Scope.Send_messages ]
  in
  print_result (Scope.set_of_json duplicate_scopes) ~ok:(fun _ -> "accepted");
  [%expect
    {|
    {"id":"pri_AAAAAAAAAAAAAAAAAAAAAAAA","authentication_kind":"local.peer","scopes":["session.transcript.read","session.message.send"],"attributes":{"display_name":"Dakota","uid":"501"}}
    ((can_send true) (can_delete false))
    invalid_request |}]
;;

let%expect_test "page requests validate limits and page responses round trip" =
  let cursor = Page.Cursor.of_string "cursor.v1_abc" |> ok_or_fail in
  let request = Page.Request.create ~limit:25 ~cursor () |> ok_or_fail in
  print_endline (Jsonaf.to_string (Page.Request.to_json request));
  print_result (Page.Request.create ~limit:0 ()) ~ok:(fun _ -> "accepted");
  print_result
    (Page.Cursor.of_string (String.of_char_list [ Char.of_int_exn 0xC3 ]))
    ~ok:Page.Cursor.to_string;
  let page : string Page.t = { items = [ "a"; "b" ]; next_cursor = Some cursor } in
  let encoded = Page.to_json (fun value -> `String value) page in
  print_endline (Jsonaf.to_string encoded);
  let decoded = Page.of_json Json_codec.string encoded |> ok_or_fail in
  print_s [%sexp (decoded : string Page.t)];
  [%expect
    {|
    {"limit":25,"cursor":"cursor.v1_abc"}
    invalid_request
    invalid_request
    {"items":["a","b"],"next_cursor":"cursor.v1_abc"}
    ((items (a b)) (next_cursor (cursor.v1_abc))) |}]
;;

let%expect_test
    "prompt summaries redact paths and list requests ignore optional additions"
  =
  let generator = deterministic_generator () in
  let prompt : Prompt.t =
    { id = Id.Prompt_definition.create_with generator
    ; name = "coding-agent"
    ; description = Some "Repository coding agent"
    ; enabled = true
    ; availability = Available
    ; current_revision = Some (Id.Prompt_revision.create_with generator)
    ; allowed_workspaces = [ Id.Workspace_definition.create_with generator ]
    ; permission_profile = "interactive"
    ; runtime_policy = None
    }
  in
  let encoded = Prompt.to_json prompt in
  print_endline (Jsonaf.to_string encoded);
  ignore (Prompt.of_json encoded |> ok_or_fail : Prompt.t);
  let request_json =
    `Object
      [ "limit", `Number "10"; "enabled", `True; "future_filter", `String "ignored" ]
  in
  let request = Prompt.List_request.of_json request_json |> ok_or_fail in
  print_endline (Jsonaf.to_string (Prompt.List_request.to_json request));
  [%expect
    {|
    {"id":"prd_AAAAAAAAAAAAAAAAAAAAAAAA","name":"coding-agent","description":"Repository coding agent","enabled":true,"current_revision":"prv_AAAAAAAAAAAAAAAAAAAAAAAA","allowed_workspaces":["wsd_AAAAAAAAAAAAAAAAAAAAAAAA"],"permission_profile":"interactive","availability":"available"}
    {"limit":10,"enabled":true} |}]
;;

let%expect_test "workspace summaries expose policy without native roots" =
  let generator = deterministic_generator () in
  let prompt_id = Id.Prompt_definition.create_with generator in
  let workspace : Workspace.t =
    { id = Id.Workspace_definition.create_with generator
    ; name = "scratch"
    ; kind = Temporary
    ; temporary_location = Some Session_dir
    ; cleanup = Some On_session_delete
    ; access = Exclusive
    ; conflict_domain = Some "scratch-agents"
    ; prompt_limits = [ { prompt_id; max_root_agents = 8; overflow = Reject } ]
    ; availability = Available
    }
  in
  let encoded = Workspace.to_json workspace in
  print_endline (Jsonaf.to_string encoded);
  ignore (Workspace.of_json encoded |> ok_or_fail : Workspace.t);
  let invalid =
    `Object
      [ "id", Id.Workspace_definition.to_json workspace.id
      ; "name", `String "scratch"
      ; "kind", `String "physical"
      ; "temporary_location", `String "session_dir"
      ; "cleanup", `String "retain"
      ; "access", `String "shared_write"
      ; "prompt_limits", `Array []
      ; "availability", `String "available"
      ]
  in
  print_result (Workspace.of_json invalid) ~ok:(fun _ -> "accepted");
  [%expect
    {|
    {"id":"wsd_AAAAAAAAAAAAAAAAAAAAAAAA","name":"scratch","kind":"temporary","temporary_location":"session_dir","cleanup":"on_session_delete","access":"exclusive","conflict_domain":"scratch-agents","prompt_limits":[{"prompt_id":"prd_AAAAAAAAAAAAAAAAAAAAAAAA","max_root_agents":8,"overflow":"reject"}],"availability":"available"}
    invalid_request |}]
;;

let%expect_test "operation summaries preserve reason, state, and generation" =
  let generator = deterministic_generator () in
  let operation : Operation.t =
    { id = Id.Operation.create_with generator
    ; generation = 3
    ; kind = Turn Recovery_retry
    ; state = Interrupted { reason = "daemon restarted"; retryable = true }
    ; started_at = Timestamp.of_time_ns Time_ns.epoch
    ; updated_at = Timestamp.of_time_ns Time_ns.epoch
    }
  in
  let encoded = Operation.to_json operation in
  print_endline (Jsonaf.to_string encoded);
  ignore (Operation.of_json encoded |> ok_or_fail : Operation.t);
  [%expect
    {|
    {"id":"op_AAAAAAAAAAAAAAAAAAAAAAAA","generation":3,"kind":{"type":"turn","reason":"recovery_retry"},"state":{"type":"interrupted","reason":"daemon restarted","retryable":true},"started_at":"1970-01-01T00:00:00.000000000Z","updated_at":"1970-01-01T00:00:00.000000000Z"} |}]
;;

let daemon_spec () =
  let generator = deterministic_generator () in
  Session.Spec.create
    ~execution_host:Daemon
    ~prompt:(Catalog (Id.Prompt_definition.create_with generator))
    ~workspace:(Configured (Id.Workspace_definition.create_with generator))
    ~liveness:Detached
    ~persistence:Durable
    ~permission_profile:"interactive"
    ~start_immediately:true
    ~display_name:"repository agent"
    ~labels:[ "team", "compiler"; "environment", "test" ]
    ()
  |> ok_or_fail
;;

let session_summary () : Session.t =
  let generator = deterministic_generator () in
  let timestamp = Timestamp.of_time_ns Time_ns.epoch in
  { id = Id.Session.create_with generator
  ; creator = Some (Id.Principal.create_with generator)
  ; created_at = timestamp
  ; updated_at = timestamp
  ; generation = 0
  ; spec = daemon_spec ()
  ; desired_state = Running
  ; observed_state = Idle
  ; prompt_revision = Some (Id.Prompt_revision.create_with generator)
  ; workspace_instance = Some (Id.Workspace_instance.create_with generator)
  ; active_operation = None
  ; revision = 4L
  ; metadata_revision = 0L
  ; organization = Agent_protocol.Session_organization.Values.empty
  ; latest_event_sequence = 9L
  ; inference_summary = History_entry.Payload.Presence.Absent
  }
;;

let%expect_test "session specifications separate host, liveness, and persistence" =
  let spec = daemon_spec () in
  let encoded = Session.Spec.to_json spec in
  print_endline (Jsonaf.to_string encoded);
  ignore (Session.Spec.of_json encoded |> ok_or_fail : Session.Spec.t);
  let generator = deterministic_generator () in
  print_result
    (Session.Spec.create
       ~execution_host:Daemon
       ~prompt:(Catalog (Id.Prompt_definition.create_with generator))
       ~workspace:Current
       ~liveness:Detached
       ~persistence:Transient
       ~start_immediately:false
       ~labels:[]
       ())
    ~ok:(fun _ -> "accepted");
  [%expect
    {|
    {"execution_host":"daemon","prompt":{"type":"catalog","prompt_id":"prd_AAAAAAAAAAAAAAAAAAAAAAAA"},"workspace":{"type":"configured","workspace_id":"wsd_AAAAAAAAAAAAAAAAAAAAAAAA"},"liveness":{"type":"detached"},"persistence":"durable","permission_profile":"interactive","start_immediately":true,"display_name":"repository agent","labels":{"environment":"test","team":"compiler"}}
    invalid_request |}]
;;

let%expect_test "owner leases belong only to owner attachments" =
  let generator = deterministic_generator () in
  let lease : Session.Owner_lease.t =
    { generation = 7L
    ; expires_at = Timestamp.of_time_ns Time_ns.epoch
    ; disconnect_grace_until = None
    ; principal_id = None
    ; reclaim_token_sha256 = None
    }
  in
  let owner : Session.Attachment.t =
    { id = Id.Attachment.create_with generator
    ; session_id = Id.Session.create_with generator
    ; mode = Owner_read_write
    ; owner_lease = Some lease
    }
  in
  let encoded = Session.Attachment.to_json owner in
  print_endline (Jsonaf.to_string encoded);
  ignore (Session.Attachment.of_json encoded |> ok_or_fail : Session.Attachment.t);
  let invalid =
    `Object
      [ "id", Id.Attachment.to_json owner.id
      ; "session_id", Id.Session.to_json owner.session_id
      ; "mode", `String "read_only"
      ; "owner_lease", Session.Owner_lease.to_json lease
      ]
  in
  print_result (Session.Attachment.of_json invalid) ~ok:(fun _ -> "accepted");
  [%expect
    {|
    {"id":"att_AAAAAAAAAAAAAAAAAAAAAAAA","session_id":"ses_AAAAAAAAAAAAAAAAAAAAAAAA","mode":"owner_read_write","owner_lease":{"generation":7,"expires_at":"1970-01-01T00:00:00.000000000Z"}}
    invalid_request |}]
;;

let%expect_test "owner lease state decodes records written before reclaim tokens" =
  let lease : Session.Owner_lease.t =
    { generation = 7L
    ; expires_at = Timestamp.of_time_ns Time_ns.epoch
    ; disconnect_grace_until = None
    ; principal_id = None
    ; reclaim_token_sha256 = None
    }
  in
  let legacy =
    match Session.Owner_lease.sexp_of_t lease with
    | Sexp.List fields ->
      Sexp.List
        (List.filter fields ~f:(function
           | Sexp.List (Sexp.Atom name :: _) ->
             not
               (List.mem
                  [ "principal_id"; "reclaim_token_sha256" ]
                  name
                  ~equal:String.equal)
           | Sexp.Atom _ | Sexp.List [] | Sexp.List (Sexp.List _ :: _) -> true))
    | Sexp.Atom _ -> assert false
  in
  let decoded = Session.Owner_lease.t_of_sexp legacy in
  print_s
    [%sexp
      { generation = (decoded.generation : int64)
      ; principal_id_present = (Option.is_some decoded.principal_id : bool)
      ; reclaim_digest_present = (Option.is_some decoded.reclaim_token_sha256 : bool)
      }];
  [%expect
    {|
    ((generation 7) (principal_id_present false) (reclaim_digest_present false))
    |}]
;;

let%expect_test "session message commands accept legacy text and dispatch once" =
  let generator = deterministic_generator () in
  let params =
    `Object
      [ "session_id", Id.Session.to_json (Id.Session.create_with generator)
      ; "attachment_id", Id.Attachment.to_json (Id.Attachment.create_with generator)
      ; "text", `String "Run the tests"
      ; "idempotency_key", `String "client-a:938"
      ; "future_option", `True
      ]
  in
  let command =
    Command.of_method_and_params ~method_:"session.send_message" ~params |> ok_or_fail
  in
  print_endline (Command.method_name command);
  print_endline (Jsonaf.to_string (Command.params command));
  let empty =
    match params with
    | `Object fields ->
      `Object (List.Assoc.add fields ~equal:String.equal "text" (`String " "))
    | _ -> assert false
  in
  print_result
    (Command.of_method_and_params ~method_:"session.send_message" ~params:empty)
    ~ok:(fun _ -> "accepted");
  print_result
    (Command.of_method_and_params ~method_:"session.future" ~params:(`Object []))
    ~ok:(fun _ -> "accepted");
  [%expect
    {|
    session.send_message
    {"session_id":"ses_AAAAAAAAAAAAAAAAAAAAAAAA","attachment_id":"att_AAAAAAAAAAAAAAAAAAAAAAAA","idempotency_key":"client-a:938","content":{"kind":"plain_text","text":"Run the tests","attachments":[]}}
    invalid_request
    method_not_found |}]
;;

let%expect_test "durable and recoverable events use independent ordering" =
  let generator = deterministic_generator () in
  let session_id = Id.Session.create_with generator in
  let timestamp = Timestamp.of_time_ns Time_ns.epoch in
  let durable : Event.Durable.t =
    { session_id
    ; sequence = 184L
    ; revision = 27L
    ; timestamp
    ; kind = History_appended
    ; visibility = Hidden
    ; payload = `Object []
    }
  in
  let source = Transcript.Source_id.of_string "source" |> Result.ok_or_failwith in
  let attempt = Transcript.Attempt_id.of_string "attempt" |> Result.ok_or_failwith in
  let key =
    Activity.Key.create ~scope:{ source; attempt } ~call_alias:"call" ~parent:None
    |> ok_or_fail
  in
  let live =
    Event.Recoverable.create
      ~session_id
      ~operation_id:(Id.Operation.create_with generator)
      ~operation_sequence:9L
      ~anchor_sequence:184L
      ~timestamp
      ~invocation_id:None
      ~parent_invocation_id:None
      (Tool_activity
         (Activity.Tool.Progress
            { key; progress = { channel = Activity; update = Append "building" } }))
    |> ok_or_fail
  in
  print_endline
    (Jsonaf.to_string (Envelope.to_json (Event.Durable.to_notification durable)));
  print_endline
    (Jsonaf.to_string (Envelope.to_json (Event.Recoverable.to_notification live)));
  ignore
    (Event.Durable.of_json (Event.Durable.to_json durable) |> ok_or_fail
     : Event.Durable.t);
  ignore
    (Event.Recoverable.of_json (Event.Recoverable.to_json live) |> ok_or_fail
     : Event.Recoverable.t);
  [%expect
    {|
    {"jsonrpc":"2.0","method":"session.event","params":{"session_id":"ses_AAAAAAAAAAAAAAAAAAAAAAAA","sequence":184,"revision":27,"timestamp":"1970-01-01T00:00:00.000000000Z","kind":"history.appended","payload":{},"visibility":"hidden"}}
    {"jsonrpc":"2.0","method":"session.live_event","params":{"session_id":"ses_AAAAAAAAAAAAAAAAAAAAAAAA","operation_id":"op_AAAAAAAAAAAAAAAAAAAAAAAA","operation_sequence":9,"anchor_sequence":184,"timestamp":"1970-01-01T00:00:00.000000000Z","kind":"tool.activity","payload":{"type":"progress","key":{"source":"source","attempt":"attempt","call_alias":"call"},"progress":{"channel":"activity","update":"append","text":"building"}}}} |}]
;;

let%expect_test "protocol initialization canonicalizes features and dispatches" =
  let implementation =
    Initialize.Implementation.create ~name:"ochat-test" ~version:"1.2.3" |> ok_or_fail
  in
  let request =
    Initialize.Request.create
      ~implementation
      ~protocol_min:Version.initial
      ~protocol_max:Version.initial
      ~features:[ "session.replay"; "event.live" ]
      ~event_encodings:[ Json; Ndjson ]
      ~max_inbound_event_bytes:65536
      ~client_instance_id:"test-client"
      ()
    |> ok_or_fail
  in
  let command =
    Command.of_method_and_params
      ~method_:"protocol.initialize"
      ~params:(Initialize.Request.to_json request)
    |> ok_or_fail
  in
  print_endline (Command.method_name command);
  print_endline (Jsonaf.to_string (Command.params command));
  [%expect
    {|
    protocol.initialize
    {"implementation":{"name":"ochat-test","version":"1.2.3"},"protocol_min":{"major":1,"minor":0},"protocol_max":{"major":1,"minor":0},"features":["event.live","session.replay"],"event_encodings":["json","ndjson"],"max_inbound_event_bytes":65536,"client_instance_id":"test-client"} |}]
;;

let%expect_test "history windows use canonical occurrence IDs" =
  let id = History.Id.of_string "4:test:7" |> ok_or_fail in
  let request : History.Window_request.t =
    { position = After id; limit = 50; effective = true }
  in
  let encoded = History.Window_request.to_json request in
  print_endline (Jsonaf.to_string encoded);
  ignore (History.Window_request.of_json encoded |> ok_or_fail : History.Window_request.t);
  print_result (History.Id.of_string "test:7") ~ok:History.Id.to_string;
  [%expect
    {|
    {"position":"after","history_id":"4:test:7","limit":50,"effective":true}
    invalid_request |}]
;;

let%expect_test "permission codecs preserve legacy owners and reject ambiguous ownership" =
  let generator = deterministic_generator () in
  let timestamp = Timestamp.of_time_ns Time_ns.epoch in
  let permission : Permission.t =
    { id = Id.Permission.create_with generator
    ; session_id = Id.Session.create_with generator
    ; generation = 0
    ; owner = Operation (Id.Operation.create_with generator)
    ; call_id = "call-1"
    ; tool_name = "shell"
    ; runtime_identity = Some "runtime-1"
    ; invocation_display = "dune runtest"
    ; rationale = None
    ; effects = [ "process.execute" ]
    ; choices = [ Approve_once; Deny ]
    ; created_at = timestamp
    ; expires_at = None
    ; state = Pending
    ; resolution = None
    }
  in
  let encoded = Permission.to_json permission in
  ignore (Permission.of_json encoded |> ok_or_fail : Permission.t);
  let legacy =
    match Permission.sexp_of_t permission with
    | Sexp.List fields ->
      Sexp.List
        (List.map fields ~f:(function
           | Sexp.List [ Atom "owner"; List [ Atom "Operation"; id ] ] ->
             Sexp.List [ Atom "operation_id"; id ]
           | field -> field))
    | _ -> assert false
  in
  assert (Jsonaf.exactly_equal encoded (Permission.to_json (Permission.t_of_sexp legacy)));
  let invocation =
    { permission with owner = Invocation (Id.Invocation.create_with generator) }
  in
  let invocation_json = Permission.to_json invocation in
  assert (
    Permission.equal_owner
      invocation.owner
      (Permission.of_json invocation_json |> ok_or_fail).owner);
  (match invocation_json with
   | `Object fields ->
     let operation_id =
       match permission.owner with
       | Operation id -> id
       | Invocation _ -> assert false
     in
     assert (
       Result.is_error
         (Permission.of_json
            (`Object (("operation_id", Id.Operation.to_json operation_id) :: fields))));
     assert (
       Result.is_error
         (Permission.of_json
            (`Object (List.Assoc.remove fields "invocation_id" ~equal:String.equal))));
     assert (
       Result.is_error
         (Permission.of_json
            (`Object (List.Assoc.add fields "invocation_id" `Null ~equal:String.equal))))
   | _ -> assert false);
  let invalid =
    match encoded with
    | `Object fields ->
      `Object
        (fields
         @ [ ( "resolution"
             , Permission.Resolution.to_json
                 { choice = Deny
                 ; principal_id = None
                 ; resolved_at = timestamp
                 ; reason = None
                 } )
           ])
    | _ -> assert false
  in
  print_result (Permission.of_json invalid) ~ok:(fun _ -> "accepted");
  [%expect {| invalid_request |}]
;;

(* Codec inventory includes authoring core DTOs before host handlers are
   installed; initialize feature selection is tested separately. *)
let architecture_methods =
  [ "command.receipt"
  ; "provider.setup"
  ; "provider.status"
  ; "provider.login.begin"
  ; "provider.login.challenge"
  ; "provider.login.cancel"
  ; "provider.logout"
  ; "provider.select"
  ; "provider.configure_environment"
  ; "protocol.initialize"
  ; "protocol.ping"
  ; "server.info"
  ; "server.health"
  ; "prompt.list"
  ; "prompt.get"
  ; "prompt.dependencies.status"
  ; "prompt.dependencies.update"
  ; "workspace.list"
  ; "workspace.get"
  ; "project.create"
  ; "project.get"
  ; "project.list"
  ; "project.update"
  ; "project.delete"
  ; "collection.create"
  ; "collection.get"
  ; "collection.list"
  ; "collection.update"
  ; "collection.delete"
  ; "blob.read"
  ; "session.create"
  ; "session.list"
  ; "activity.list"
  ; "session.work"
  ; "session.search"
  ; "session.search.navigate"
  ; "session.get"
  ; "session.inference_summary"
  ; "session.inference_observations"
  ; "session.attach"
  ; "session.attach_observed"
  ; "session.detach"
  ; "session.renew_owner"
  ; "session.start"
  ; "session.update_metadata"
  ; "session.update_organization"
  ; "session.configuration_get"
  ; "session.configuration_options"
  ; "session.configuration_update"
  ; "session.instructions_get"
  ; "session.instructions_refresh"
  ; "session.instructions_capture"
  ; "session.instructions_preview"
  ; "session.instructions_activate"
  ; "session.instructions_remove"
  ; "session.stop"
  ; "session.cancel_operation"
  ; "session.run.start"
  ; "session.run.fresh_query"
  ; "session.run.start_fresh"
  ; "session.runs"
  ; "session.run"
  ; "session.recovery.context_facts"
  ; "session.recovery.enable"
  ; "session.recovery.followup"
  ; "session.recovery.notes.inspect"
  ; "session.recovery.notes.list_owned"
  ; "session.recovery.notes.read_owned"
  ; "session.recovery.notes.read_shared"
  ; "session.recovery.notes.observe_recipient"
  ; "session.recovery.notes.share_and_deliver"
  ; "session.recovery.notes.list_issued"
  ; "session.recovery.notes.list_received"
  ; "session.recovery.notes.revoke_share"
  ; "session.recovery.notes.share"
  ; "session.recovery.query"
  ; "session.recovery.read_asset"
  ; "session.recovery.read_text"
  ; "session.recovery.rollover"
  ; "session.recovery.checkpoint_and_rollover"
  ; "session.recovery.status"
  ; "session.recovery.windows"
  ; "session.goals"
  ; "session.goal"
  ; "session.goal.command"
  ; "session.goal.start"
  ; "session.goal.resume"
  ; "session.goal.input_query"
  ; "session.goal.submit_input"
  ; "session.recurrences"
  ; "session.recurrence"
  ; "session.recurrence.status"
  ; "session.recurrence.history"
  ; "session.recurrence.command"
  ; "session.send_message"
  ; "session.pending_inputs"
  ; "session.pending_input"
  ; "session.cancel_pending_input"
  ; "session.replace_pending_input"
  ; "session.compact"
  ; "session.edit_history"
  ; "session.continue_history"
  ; "session.delete_history"
  ; "session.export"
  ; "session.reset"
  ; "session.rebuild"
  ; "session.seed"
  ; "session.upgrade_prompt"
  ; "session.delete"
  ; "session.retained_delete"
  ; "session.restore"
  ; "session.resume"
  ; "permission.list"
  ; "permission.respond"
  ; "grant.list"
  ; "grant.revoke"
  ; "audit.read"
  ; "job.list"
  ; "job.get"
  ; "job.cancel"
  ; "schedule.list"
  ; "schedule.get"
  ; "schedule.create"
  ; "schedule.cancel"
  ; "ingress.submit"
  ; "authoring.capabilities"
  ; "authoring.roots"
  ; "authoring.root.recovery"
  ; "authoring.host.list"
  ; "authoring.host.read"
  ; "authoring.context.open"
  ; "authoring.context.refresh"
  ; "authoring.context.close"
  ; "authoring.source.list"
  ; "authoring.source.read"
  ; "authoring.document.version"
  ; "authoring.document.replace"
  ; "authoring.document.close"
  ; "authoring.bundle.begin"
  ; "authoring.bundle.read_begin"
  ; "authoring.bundle.chunk"
  ; "authoring.bundle.commit"
  ; "authoring.bundle.status"
  ; "authoring.analysis"
  ; "authoring.prefix"
  ; "authoring.query"
  ; "authoring.lexical"
  ; "authoring.assistance"
  ]
;;

let%expect_test "every architecture method has request and result dispatch" =
  assert (not (List.contains_dup architecture_methods ~compare:String.compare));
  let expected = String.Set.of_list architecture_methods in
  let check dispatch methods =
    let actual = String.Set.of_list methods in
    let missing = Set.diff expected actual in
    let extra = Set.diff actual expected in
    let duplicate = List.find_a_dup methods ~compare:String.compare in
    if not (Set.is_empty missing && Set.is_empty extra && Option.is_none duplicate)
    then
      print_s
        [%sexp
          { dispatch : string
          ; missing : String.Set.t
          ; extra : String.Set.t
          ; duplicate : string option
          }]
  in
  check "requests" Command.supported_methods;
  check "results" Method_result.supported_methods;
  print_s [%sexp { method_count = (Set.length expected : int) }];
  [%expect {| ((method_count 148)) |}]
;;

let%test_unit
    "fresh Run requires explicit authored input and binds reserved child evidence"
  =
  let module F = Fresh_run in
  let generator = deterministic_generator () in
  let server_id = Id.Server.create_with generator in
  let session name =
    Session_ref.create ~server_id ~session_id:(Id.Session.of_string name |> ok_or_fail)
  in
  let parent =
    F.Parent.create ~session:(session "ses_fresh_parent") ~generation:2 |> ok_or_fail
  in
  let offer mode =
    let revision = Id.Prompt_revision.create_with generator in
    F.Offer.create
      ~parent
      ~parent_revision:revision
      ~worker:"researcher"
      ~capture_revision:revision
      ~capture_sha256:(String.make 64 'a')
      ~mode
    |> ok_or_fail
  in
  let key = Idempotency_key.of_string "fresh-client-key" |> ok_or_fail in
  let intent mode = F.Intent.create ~offer:(offer mode) ~key |> ok_or_fail in
  let original = intent Workflow in
  let request = F.Intent.to_json original in
  assert (F.Intent.equal original (F.Intent.of_json request |> ok_or_fail));
  let data =
    match request with
    | `Object fields -> fields
    | _ -> assert false
  in
  let missing_input = `Object (List.Assoc.remove data ~equal:String.equal "input") in
  assert (Result.is_error (F.Intent.of_json missing_input));
  let changed = intent Single_turn in
  assert (not (String.equal (F.Intent.digest original) (F.Intent.digest changed)));
  let original = F.Receipt_query.of_intent original in
  let reserved ~child = F.Receipt.create ~original ~child ~phase:Reserved in
  let child = session "ses_fresh_child" in
  let receipt = reserved ~child |> ok_or_fail in
  assert (
    F.Receipt.equal receipt (F.Receipt.of_json (F.Receipt.to_json receipt) |> ok_or_fail));
  assert (Result.is_error (reserved ~child:parent.session));
  assert (Result.is_error (F.Outcome.of_json (F.Outcome.to_json (Admitted receipt))));
  let another = session "ses_fresh_other" in
  assert (
    not
      (String.equal
         (F.Receipt_query.child_run_digest original ~child)
         (F.Receipt_query.child_run_digest original ~child:another)))
;;

let%test_unit "checkpoint rollover accepts only the exact ordinary cut" =
  let module W = Recovery_rollover_control in
  let module Scope = Recovery_window.Scope in
  let generator = deterministic_generator () in
  let session =
    Session_ref.create
      ~server_id:(Id.Server.create_with generator)
      ~session_id:(Id.Session.create_with generator)
  in
  let window = Id.Context_window.create_with generator in
  let scope = Scope.create ~session ~generation:0 ~window |> ok_or_fail in
  let expected = W.Basis.create scope ~revision:4L |> ok_or_fail in
  let request : W.Checkpoint_request.t =
    { expected
    ; attachment_id = Id.Attachment.create_with generator
    ; key = Idempotency_key.of_string "checkpoint-ordinary" |> ok_or_fail
    }
  in
  let encoded = W.Checkpoint_request.to_json request in
  assert (Result.is_ok (W.Checkpoint_request.of_json encoded));
  (match encoded with
   | `Object fields ->
     assert (
       Result.is_error
         (W.Checkpoint_request.of_json (`Object (("force", `True) :: fields))))
   | _ -> assert false);
  let next_generator =
    Id.Generator.create ~bytes:(fun length -> String.make length 'n')
  in
  let successor =
    Scope.create
      ~session
      ~generation:0
      ~window:(Id.Context_window.create_with next_generator)
    |> ok_or_fail
  in
  let validate ~cut_revision quality =
    let receipt =
      W.Receipt.create expected (Committed { successor; cut_revision; quality })
      |> ok_or_fail
    in
    W.Receipt.validate_checkpoint receipt ~request
  in
  assert (Result.is_ok (validate ~cut_revision:5L Checkpointed));
  assert (Result.is_error (validate ~cut_revision:6L Checkpointed));
  assert (Result.is_error (validate ~cut_revision:5L Archive_only_missing_checkpoint))
;;

let%expect_test "note share management binds a closed receipt to its exact request" =
  let module W = Recovery_note_share_control in
  let generator = deterministic_generator () in
  let server_id = Id.Server.create_with generator in
  let session_id = Id.Session.create_with generator in
  let session = Session_ref.create ~server_id ~session_id in
  let attachment_id = Id.Attachment.create_with generator in
  let source =
    W.Source.create session ~attachment_id ~expected_generation:0 |> ok_or_fail
  in
  let path = W.Path.of_string "handoff/known" |> ok_or_fail in
  let request = W.Request.Inspect { source; path = Some path } in
  let method_ = W.Request.method_name request in
  let fields =
    match W.Request.to_json request with
    | `Object fields -> fields
    | _ -> assert false
  in
  let accepts_request json =
    W.Request.of_method_and_params ~method_ json |> Result.is_ok
  in
  assert (accepts_request (`Object fields));
  assert (not (accepts_request (`Object (("content", `Null) :: fields))));
  let nested name replacement =
    `Object (List.Assoc.add fields name replacement ~equal:String.equal)
  in
  assert (not (accepts_request (nested "path" (`String "../private"))));
  assert (
    not
      (accepts_request
         (nested
            "source"
            (`Object
                [ "server_id", Id.Server.to_json server_id
                ; "session_id", Id.Session.to_json session_id
                ; "extra", `Null
                ]))));
  let nonce = Id.Session_incarnation.create_with generator in
  let reference = W.Reference.create session ~nonce ~id:2L |> ok_or_fail in
  let request =
    W.Request.Revoke
      { source
      ; expected_share_revision = 3L
      ; reference
      ; key = Idempotency_key.of_string "exact-revoke" |> ok_or_fail
      }
  in
  let response grant_id share_revision =
    let reference = W.Reference.create session ~nonce ~id:grant_id |> ok_or_fail in
    W.Response.Revoked (W.Receipt.create reference ~share_revision |> ok_or_fail)
  in
  let valid = response 2L 4L in
  let decoded =
    W.Response.of_method_and_json
      ~method_:(W.Response.method_name valid)
      (W.Response.to_json valid)
    |> ok_or_fail
  in
  assert (Result.is_ok (W.Response.validate decoded ~request));
  assert (Result.is_error (W.Response.validate (response 1L 4L) ~request));
  assert (Result.is_error (W.Response.validate (response 2L 5L) ~request));
  [%expect {| |}]
;;

let%expect_test "shared note read preserves exact UTF-8 and rejects changed selection" =
  let module W = Recovery_note_shared_read in
  let generator = deterministic_generator () in
  let session_id = Id.Session.create_with generator in
  let server_id = Id.Server.create_with generator in
  let session = Session_ref.create ~server_id ~session_id in
  let attachment_id = Id.Attachment.create_with generator in
  let recipient generation =
    W.Share.Source.create session ~attachment_id ~expected_generation:generation
    |> ok_or_fail
  in
  let source =
    Session_ref.create ~server_id ~session_id:(Id.Session.create_with generator)
  in
  let nonce = Id.Session_incarnation.create_with generator in
  let reference = W.Share.Reference.create source ~nonce ~id:2L |> ok_or_fail in
  let request = W.Request.{ recipient = recipient 3; reference } in
  let text = "Handoff β\r\nCombining x́ and 👨‍👩‍👧‍👦" in
  let reply = W.Reply.create request text |> ok_or_fail in
  let decoded = W.Reply.of_json (W.Reply.to_json reply) |> ok_or_fail in
  [%test_eq: string] text decoded.text;
  assert (Result.is_ok (W.Reply.validate decoded ~request));
  assert (
    Result.is_error
      (W.Reply.validate decoded ~request:{ request with recipient = recipient 4 }));
  assert (Result.is_error (W.Reply.create request "\xff"));
  assert (
    Result.is_error
      (W.Reply.create request (String.make (Recovery_note_read.max_note_bytes + 1) 'a')));
  [%expect {| |}]
;;

let%expect_test "history deletion requires stable ID, revision and idempotency" =
  let generator = deterministic_generator () in
  let request : Session.Delete_history_request.t =
    { session_id = Id.Session.create_with generator
    ; attachment_id = Id.Attachment.create_with generator
    ; history_id =
        History_entry.Id.create ~namespace:"wire" ~sequence:0 |> Result.ok_or_failwith
    ; expected_revision = 7L
    ; idempotency_key = Idempotency_key.of_string "delete:test" |> ok_or_fail
    }
  in
  let json = Session.Delete_history_request.to_json request in
  print_result
    (Command.of_method_and_params ~method_:"session.delete_history" ~params:json)
    ~ok:Command.method_name;
  let fields =
    match json with
    | `Object fields -> fields
    | _ -> assert false
  in
  List.iter [ "history_id"; "expected_revision"; "idempotency_key" ] ~f:(fun key ->
    print_result
      (Session.Delete_history_request.of_json
         (`Object (List.filter fields ~f:(fun (name, _) -> not (String.equal key name)))))
      ~ok:(fun _ -> "accepted"));
  print_result
    (Session.Delete_history_request.of_json
       (Session.Delete_history_request.to_json { request with expected_revision = -1L }))
    ~ok:(fun _ -> "accepted");
  [%expect
    {|
    session.delete_history
    invalid_request
    invalid_request
    invalid_request
    invalid_request
    |}]
;;

let%expect_test "blob reads are bounded and chunks validate exact cursors" =
  let generator = deterministic_generator () in
  let request : Blob.Read_request.t =
    { session_id = Id.Session.create_with generator
    ; attachment_id = Some (Id.Attachment.create_with generator)
    ; blob_id = Id.Blob.create_with generator
    ; offset = 4L
    ; max_bytes = 32
    }
  in
  let decoded = Blob.Read_request.of_json (Blob.Read_request.to_json request) in
  let invalid_request =
    Blob.Read_request.of_json
      (`Object
          [ "session_id", Id.Session.to_json request.session_id
          ; ( "attachment_id"
            , Id.Attachment.to_json (Option.value_exn request.attachment_id) )
          ; "blob_id", Id.Blob.to_json request.blob_id
          ; "offset", `Number "0"
          ; "max_bytes", `Number "0"
          ])
  in
  let data = "chunk" in
  let blob =
    Blob.Metadata.create
      ~id:request.blob_id
      ~kind:File
      ~media_type:"text/plain"
      ~byte_length:(Int64.of_int (String.length data))
      ~digest:(Digestif.SHA256.digest_string data |> Digestif.SHA256.to_hex)
      ()
    |> ok_or_fail
  in
  let chunk : Blob.Chunk.t =
    { blob
    ; offset = 0L
    ; next_offset = Int64.of_int (String.length data)
    ; data_base64 = Base64.encode_exn data
    ; eof = true
    }
  in
  let decoded_chunk = Blob.Chunk.of_json (Blob.Chunk.to_json chunk) in
  print_s
    [%sexp
      { request_valid = (Result.is_ok decoded : bool)
      ; zero_chunk_rejected = (Result.is_error invalid_request : bool)
      ; chunk_valid = (Result.is_ok decoded_chunk : bool)
      }];
  [%expect
    {|
    ((request_valid true) (zero_chunk_rejected true) (chunk_valid true))
    |}]
;;

let%test_unit "recovery asset chunks bind exact ordinary coordinates and bounded bytes" =
  let module Wire = Recovery_asset_read in
  let module Reply = Wire.Reply in
  let session =
    Session_ref.create
      ~server_id:(Id.Server.of_string "srv_recovery" |> ok_or_fail)
      ~session_id:(Id.Session.of_string "ses_recovery" |> ok_or_fail)
  in
  let scope =
    Recovery_window.Scope.create
      ~session
      ~generation:1
      ~window:(Id.Context_window.of_string "win_recovery" |> ok_or_fail)
    |> ok_or_fail
  in
  let citation version =
    Recovery_window.Citation.create
      scope
      ~occurrence:(History.Id.of_string "4:test:7" |> ok_or_fail)
      ~version
    |> ok_or_fail
  in
  let revision = History.Content_revision.zero in
  let original = "\000\255binary\n" in
  let sha256 = Digestif.SHA256.(digest_string original |> to_hex) in
  let citation = citation (Recovery_item_version.canonical revision) in
  let request = Wire.create citation ~part:1 ~offset:0 ~max_bytes:3 () |> ok_or_fail in
  let rewritten json ~name value =
    match json with
    | `Object fields ->
      `Object ((name, value) :: List.Assoc.remove fields ~equal:String.equal name)
    | _ -> assert false
  in
  assert (Result.is_error (Wire.create citation ~part:1 ~offset:3 ()));
  assert (
    Result.is_error
      (Wire.create citation ~part:1 ~offset:0 ~max_bytes:(Wire.max_chunk_bytes + 1) ()));
  assert (
    Result.is_error
      (Wire.create citation ~part:1 ~offset:(Wire.max_original_bytes + 1) ()));
  assert (
    Result.is_error
      (Wire.of_json (rewritten (Wire.to_json request) ~name:"blob_id" `Null)));
  let project request =
    Reply.of_verified_original
      request
      ~kind:Document
      ~media_type:"application/pdf"
      ~sha256
      original
    |> ok_or_fail
  in
  let first = project request in
  let first_json = Reply.to_json first in
  let first = Reply.of_json first_json |> ok_or_fail in
  Reply.validate first ~request |> ok_or_fail;
  assert (
    String.equal first.bytes "\000\255b"
    && Option.equal Int.equal first.next_offset (Some 3));
  List.iter
    [ "data_base64", `String "AA"
    ; "data_base64", `String (String.make (Wire.max_envelope_bytes + 1) 'A')
    ; "next_offset", `Number "5"
    ; "media_type", `String "application/pdf; x=1"
    ; "blob_id", `String "private"
    ]
    ~f:(fun (name, value) ->
      assert (Result.is_error (Reply.of_json (rewritten first_json ~name value))));
  let wrong_part =
    Reply.of_json (rewritten first_json ~name:"part" (`Number "2")) |> ok_or_fail
  in
  assert (Result.is_error (Reply.validate wrong_part ~request));
  let continuation =
    Wire.create citation ~part:1 ~offset:3 ~expected_sha256:sha256 () |> ok_or_fail
  in
  let last = project continuation in
  Reply.validate last ~request:continuation |> ok_or_fail;
  assert (
    String.equal (first.bytes ^ last.bytes) original && Option.is_none last.next_offset);
  let different =
    Wire.create citation ~part:1 ~offset:3 ~expected_sha256:(String.make 64 'f') ()
    |> ok_or_fail
  in
  assert (Result.is_error (Reply.validate last ~request:different));
  let whole = Wire.create citation ~part:1 ~offset:0 () |> ok_or_fail in
  let changed =
    rewritten
      (Reply.to_json (project whole))
      ~name:"data_base64"
      (`String (Base64.encode_exn (String.map original ~f:(fun _ -> 'x'))))
    |> Reply.of_json
    |> ok_or_fail
  in
  assert (Result.is_error (Reply.validate changed ~request:whole));
  let maximum = String.make Wire.max_original_bytes '\255' in
  let digest = Digestif.SHA256.(digest_string maximum |> to_hex) in
  let max_request =
    Wire.create citation ~part:1 ~offset:0 ~max_bytes:Wire.max_chunk_bytes ()
    |> ok_or_fail
  in
  let project_max =
    Reply.of_verified_original
      max_request
      ~kind:Document
      ~media_type:"application/pdf"
      ~sha256:digest
  in
  let largest = project_max maximum |> ok_or_fail in
  let largest_json = Reply.to_json largest in
  assert (String.length (Jsonaf.to_string largest_json) < Wire.max_envelope_bytes);
  Reply.validate (Reply.of_json largest_json |> ok_or_fail) ~request:max_request
  |> ok_or_fail;
  assert (Result.is_error (project_max (maximum ^ "x")))
;;

let%expect_test "typed durable payload derives and validates its event kind" =
  let generator = deterministic_generator () in
  let timestamp = Timestamp.of_time_ns Time_ns.epoch in
  let operation : Operation.t =
    { id = Id.Operation.create_with generator
    ; generation = 1
    ; kind = Compaction
    ; state = Completed
    ; started_at = timestamp
    ; updated_at = timestamp
    }
  in
  let payload = Event.Durable.Payload.Operation_completed operation in
  let event =
    Event.Durable.of_payload
      ~session_id:(Id.Session.create_with generator)
      ~sequence:2L
      ~revision:3L
      ~timestamp
      payload
  in
  let decoded =
    Event.Durable.Payload.of_json ~kind:event.kind (Event.Durable.Payload.to_json payload)
    |> ok_or_fail
  in
  print_s
    [%sexp
      { kind_matches =
          (Event.Durable.equal_kind event.kind (Event.Durable.Payload.kind decoded)
           : bool)
      ; wire_kind =
          ((match Event.Durable.to_json event with
            | `Object fields ->
              List.Assoc.find_exn fields "kind" ~equal:String.equal |> Jsonaf.to_string
            | _ -> assert false)
           : string)
      }];
  [%expect {| ((kind_matches true) (wire_kind "\"operation.completed\"")) |}]
;;

let%expect_test "job retry and one-shot schedule requests round trip" =
  let generator = deterministic_generator () in
  let schedule : Schedule.Create_request.t =
    { session_id = Id.Session.create_with generator
    ; attachment_id = Id.Attachment.create_with generator
    ; payload = `Object [ "event", `String "wake" ]
    ; due = After_ms 250
    ; misfire = Deliver_once_immediately
    ; idempotency_key = Idempotency_key.of_string "schedule:test:1" |> ok_or_fail
    }
  in
  let encoded = Schedule.Create_request.to_json schedule in
  print_endline (Jsonaf.to_string encoded);
  ignore
    (Schedule.Create_request.of_json encoded |> ok_or_fail : Schedule.Create_request.t);
  let retry : Job.retry_policy =
    Idempotent
      { key = Idempotency_key.of_string "job:test:1" |> ok_or_fail
      ; max_attempts = 3
      ; backoff_ms = 1000
      }
  in
  print_s [%sexp (retry : Job.retry_policy)];
  [%expect
    {|
    {"session_id":"ses_AAAAAAAAAAAAAAAAAAAAAAAA","attachment_id":"att_AAAAAAAAAAAAAAAAAAAAAAAA","payload":{"event":"wake"},"due":{"type":"after_ms","delay_ms":250},"misfire":"deliver_once_immediately","idempotency_key":"schedule:test:1"}
    (Idempotent (key job:test:1) (max_attempts 3) (backoff_ms 1000))
    |}]
;;

let empty_history_window : History.Window.t =
  { entries = []
  ; previous_cursor = None
  ; next_cursor = None
  ; reached_start = true
  ; reached_end = true
  ; structurally_complete = true
  }
;;

let%expect_test "client snapshots and typed method results round trip" =
  let session = session_summary () in
  let snapshot : Snapshot.t =
    { session
    ; lifecycle = None
    ; canonical_history = empty_history_window
    ; archived_revisions = []
    ; effective_history = None
    ; deferred_entries = []
    ; permissions = []
    ; grants = []
    ; jobs = []
    ; instruction_status = None
    ; extension_status = []
    ; schedules = []
    ; goals = []
    ; active_tool_calls = []
    ; active_agent_calls = []
    ; halted = false
    ; halt_reason = None
    ; failure = None
    ; revision = session.revision
    ; latest_event_sequence = session.latest_event_sequence
    }
  in
  let result = Method_result.Session_get snapshot in
  let encoded = Method_result.to_json result in
  let decoded = Method_result.of_json ~method_:"session.get" encoded |> ok_or_fail in
  print_s
    [%sexp
      { method_ = (Method_result.method_name decoded : string)
      ; revision =
          ((match decoded with
            | Session_get snapshot -> snapshot.revision
            | _ -> assert false)
           : int64)
      }];
  [%expect {| ((method_ session.get) (revision 4)) |}]
;;

let%expect_test "typed inline attachments validate their declared length" =
  let attachment : Blob.Input.t =
    { kind = File
    ; media_type = "text/plain"
    ; byte_length = 2L
    ; digest = "sha256:placeholder"
    ; display_name = Some "note.txt"
    ; source = Inline_base64 "SGk="
    }
  in
  let encoded = Blob.Input.to_json attachment in
  ignore (Blob.Input.of_json encoded |> ok_or_fail : Blob.Input.t);
  let invalid =
    match encoded with
    | `Object fields ->
      `Object (List.Assoc.add fields ~equal:String.equal "byte_length" (`Number "3"))
    | _ -> assert false
  in
  print_result (Blob.Input.of_json invalid) ~ok:(fun _ -> "accepted");
  [%expect {| invalid_request |}]
;;

let%expect_test
    "command receipt create and attach disclose identity without stale attachment"
  =
  let module R = Agent_protocol.Command_receipt in
  let session_id =
    Agent_protocol.Id.Session.of_string "ses_00000000000000000000000000000001"
    |> ok_or_fail
  in
  let check receipt =
    let json = R.to_json receipt in
    assert (Result.is_ok (R.of_json json));
    let text = Jsonaf.to_string json in
    assert (not (String.is_substring text ~substring:"reclaim"));
    assert (not (String.is_substring text ~substring:"owner_lease"));
    print_endline text
  in
  check (Committed (Created_session session_id));
  check (Committed (Attached_session session_id));
  [%expect
    {|
    {"status":"committed","summary":{"kind":"created_session","session_id":"ses_00000000000000000000000000000001"}}
    {"status":"committed","summary":{"kind":"attached_session","session_id":"ses_00000000000000000000000000000001","recovery":"reattach_required"}}
    |}]
;;

let%expect_test "receipt wrapper preserves admitted original parameter depth" =
  let rec nested depth =
    if Int.equal depth 0 then `Null else `Array [ nested (depth - 1) ]
  in
  let params = nested 128 in
  assert (
    Result.is_ok
      (Agent_protocol.Json_codec.validate_limits
         ~max_depth:256
         ~max_bytes:(16 * 1024 * 1024)
         params));
  let request : Agent_protocol.Command_receipt.Request.t =
    { method_name = "session.create"; original_params = params }
  in
  let decoded =
    Agent_protocol.Command_receipt.Request.of_json
      (Agent_protocol.Command_receipt.Request.to_json request)
    |> ok_or_fail
  in
  assert (Jsonaf.exactly_equal params decoded.original_params);
  print_endline "deep admitted parameters survive receipt wrapper";
  [%expect {| deep admitted parameters survive receipt wrapper |}]
;;

let%expect_test "receipt nullable fields roundtrip without optional values" =
  let module R = Agent_protocol.Command_receipt in
  let receipts =
    [ R.Pending { accepted_sequence = None; expires_at = None }
    ; R.Committed
        (Sent_message
           { session_id = Id.Session.of_string "ses_receipt_nullable" |> ok_or_fail
           ; history_id = History.Id.of_string "4:test:7" |> ok_or_fail
           ; operation_id = None
           ; mutation = { revision = 1L; latest_event_sequence = 2L }
           })
    ]
  in
  List.iter receipts ~f:(fun receipt ->
    let encoded = R.to_json receipt in
    let decoded = R.of_json encoded |> ok_or_fail in
    assert (Jsonaf.exactly_equal encoded (R.to_json decoded)));
  print_endline "pending and sent-message null fields roundtrip";
  [%expect {| pending and sent-message null fields roundtrip |}]
;;

let%expect_test
    "provider private challenge has one authorized wire path and redacted reflection"
  =
  let module DTO = Provider_operator in
  let secret = "PRIVATE-OWNER-CODE" in
  let challenge =
    DTO.Private_challenge.device
      ~verification_uri:(Uri.of_string "https://issuer.example.test/verify")
      ~user_code:secret
    |> ok_or_fail
  in
  let public = Public.Result.Private_provider_challenge challenge in
  let encoded = Public.Result.to_json public in
  let decoded =
    Public.Result.of_json ~method_:"provider.login.challenge" encoded |> ok_or_fail
  in
  assert (Jsonaf.exactly_equal encoded (Public.Result.to_json decoded));
  let internal = Method_result.Provider_login_challenge challenge in
  assert (Result.is_error (Public.Result.Non_history.of_internal internal));
  assert (
    Result.is_error (Method_result.of_json ~method_:"provider.login.challenge" encoded));
  assert (Exn.does_raise (fun () -> ignore (Method_result.to_json internal : Jsonaf.t)));
  assert (
    Exn.does_raise (fun () ->
      ignore
        (DTO.Private_challenge.t_of_sexp (Sexp.Atom secret) : DTO.Private_challenge.t)));
  let reflected = Sexp.to_string_hum (Public.Result.sexp_of_t public) in
  assert (not (String.is_substring reflected ~substring:secret));
  assert (
    not
      (String.is_substring
         (Sexp.to_string_hum (Method_result.sexp_of_t internal))
         ~substring:secret));
  List.iter
    [ {|{"kind":"device","verification_uri":"file:///private","user_code":"secret"}|}
    ; {|{"kind":"browser","authorization_uri":"https://user:secret@issuer.example.test/authorize"}|}
    ; {|{"kind":"device","verification_uri":"https://issuer.example.test/verify","user_code":"x","authorization_uri":"https://issuer.example.test/authorize"}|}
    ]
    ~f:(fun json ->
      let result =
        DTO.Private_challenge.Authorized_transport.of_json (Jsonaf.of_string json)
      in
      assert (Result.is_error result));
  print_endline
    "authorized private wire roundtrips; generic codecs and reflection refuse disclosure";
  [%expect
    {| authorized private wire roundtrips; generic codecs and reflection refuse disclosure |}]
;;

let%expect_test
    "provider login receipt and bounded nonsecret status preserve nullable fields"
  =
  let module DTO = Provider_operator in
  let profile = DTO.Profile_id.of_string "operator-profile" |> ok_or_fail in
  let revision = DTO.Revision.of_string "selection-1" |> ok_or_fail in
  let server_id = Id.Server.of_string "srv_operator" |> ok_or_fail in
  let flow : DTO.Flow_ref.t =
    { server_id
    ; profile
    ; flow_id = DTO.Flow_id.of_string "flow-1" |> ok_or_fail
    ; expires_at = Timestamp.of_string "2026-10-08T12:00:00Z" |> ok_or_fail
    }
  in
  let receipt = Command_receipt.Committed (Provider_login flow) in
  let encoded = Command_receipt.to_json receipt in
  let decoded = Command_receipt.of_json encoded |> ok_or_fail in
  assert (Jsonaf.exactly_equal encoded (Command_receipt.to_json decoded));
  assert (not (String.is_substring (Jsonaf.to_string encoded) ~substring:"uri"));
  let status : DTO.Status_result.t =
    { server_id
    ; setup_required = false
    ; profiles =
        [ { profile
          ; account = None
          ; availability = Missing
          ; last_failure = None
          ; auth_epoch = None
          ; credential_revision = None
          ; access = None
          }
        ]
    ; flows = []
    ; selection = Some { profile; revision }
    }
  in
  let encoded = DTO.Status_result.to_json status in
  let decoded = DTO.Status_result.of_json encoded |> ok_or_fail in
  assert (Jsonaf.exactly_equal encoded (DTO.Status_result.to_json decoded));
  let duplicate = { status with profiles = status.profiles @ status.profiles } in
  assert (
    Result.is_error (DTO.Status_result.of_json (DTO.Status_result.to_json duplicate)));
  List.iter
    [ ""; "path/to/profile"; "nul\000id"; String.make 257 'x' ]
    ~f:(fun id ->
      assert (Result.is_error (DTO.Profile_id.of_string id));
      assert (
        Exn.does_raise (fun () ->
          ignore (DTO.Profile_id.t_of_sexp (Sexp.Atom id) : DTO.Profile_id.t))));
  let key = Idempotency_key.of_string "login-original" |> ok_or_fail in
  let command =
    Command.Provider_login_begin { profile; mode = Device; idempotency_key = key }
  in
  let decoded =
    Command.of_method_and_params
      ~method_:(Command.method_name command)
      ~params:(Command.params command)
    |> ok_or_fail
  in
  assert (Jsonaf.exactly_equal (Command.params command) (Command.params decoded));
  let binding_revision =
    DTO.Binding_revision.of_string (String.make 64 'a') |> ok_or_fail
  in
  let observation =
    DTO.Observation.create
      ~server_id
      ~profile
      ~binding_revision
      ~auth_epoch:None
      ~credential_revision:None
    |> ok_or_fail
  in
  let observed =
    DTO.Observed_request.login observation ~mode:Device ~idempotency_key:key |> ok_or_fail
  in
  let observed = Command.Provider_observed observed in
  let of_params = Command.of_method_and_params ~method_:(Command.method_name observed) in
  let params = Command.params observed in
  let decoded = of_params ~params |> ok_or_fail in
  assert (Jsonaf.exactly_equal params (Command.params decoded));
  let invalid =
    match params with
    | `Object members ->
      `Object
        (List.map members ~f:(function
           | "observed", `Object fields ->
             ( "observed"
             , `Object
                 (List.Assoc.add
                    fields
                    "credential_revision"
                    (`String "unexpected")
                    ~equal:String.equal) )
           | field -> field))
    | _ -> assert false
  in
  assert (Result.is_error (of_params ~params:invalid));
  let malformed =
    match DTO.Observation.sexp_of_t observation with
    | Sexp.List fields ->
      Sexp.List
        (List.map fields ~f:(function
           | Sexp.List [ Atom "auth_epoch"; _ ] ->
             Sexp.List [ Atom "auth_epoch"; List [ Atom "-1" ] ]
           | field -> field))
    | _ -> assert false
  in
  assert (
    Exn.does_raise (fun () ->
      ignore (DTO.Observation.t_of_sexp malformed : DTO.Observation.t)));
  print_endline
    "login receipts contain references only; status and validated identifiers roundtrip";
  [%expect
    {| login receipts contain references only; status and validated identifiers roundtrip |}]
;;

let%expect_test "metadata patches validate ambiguity and preserve named operations" =
  let module M = Session_metadata in
  let status = function
    | Ok _ -> "ok"
    | Error (e : Error.t) -> Error.code_to_string e.code
  in
  print_endline
    (status
       (M.Patch.create ~name:Keep ~set_labels:[ "tag", "new" ] ~remove_labels:[ "tag" ]));
  print_endline
    (status
       (M.Patch.of_json
          (`Object [ "set_labels", `Object [ "tag", `String "a"; "tag", `String "b" ] ])));
  print_endline (status (M.Patch.create ~name:(Set "") ~set_labels:[] ~remove_labels:[]));
  let previous =
    M.Values.create ~display_name:(Some "before") ~labels:[ "keep", "yes"; "drop", "yes" ]
    |> ok_or_fail
  in
  let patch =
    M.Patch.create
      ~name:(Set "after")
      ~set_labels:[ "new", "yes" ]
      ~remove_labels:[ "drop" ]
    |> ok_or_fail
  in
  print_s [%sexp (M.Patch.apply patch previous : (M.Values.t, Error.t) Result.t)];
  [%expect
    {|
    invalid_request
    invalid_request
    invalid_request
    (Ok ((display_name (after)) (labels ((keep yes) (new yes))))) |}]
;;

let%expect_test "catalog legacy absence never implies creator ownership" =
  let session = session_summary () in
  let entry = Session_catalog.of_json (Session.to_json session) |> ok_or_fail in
  print_s
    [%sexp
      { archived = (entry.archived : bool)
      ; active_owner = (entry.active_owner_principal_id : Id.Principal.t option)
      ; metadata_revision = (entry.session.metadata_revision : int64)
      }];
  [%expect {| ((archived false) (active_owner ()) (metadata_revision 0)) |}]
;;

let%expect_test "catalog independent wire fixtures roundtrip absent and present owners" =
  let session = session_summary () in
  List.iter [ None; session.creator ] ~f:(fun owner ->
    let wire =
      match Session.to_json session with
      | `Object fields ->
        `Object
          (fields
           @ [ "archived", `True ]
           @ Option.value_map owner ~default:[] ~f:(fun id ->
             [ "active_owner_principal_id", Id.Principal.to_json id ]))
      | _ -> failwith "session object"
    in
    let decoded = Session_catalog.of_json wire |> ok_or_fail in
    let replayed =
      Session_catalog.of_json (Session_catalog.to_json decoded) |> ok_or_fail
    in
    print_s
      [%sexp
        (replayed.archived
         && Option.equal Id.Principal.equal owner replayed.active_owner_principal_id
         : bool)]);
  [%expect
    {|
    true
    true |}]
;;

let%expect_test
    "lifecycle protocol validates owned anchors and makes restore and resume explicit"
  =
  let module L = Session_lifecycle in
  let session = session_summary () in
  let reference =
    Session_ref.create
      ~server_id:(Id.Server.of_string "srv_lifecycle" |> ok_or_fail)
      ~session_id:session.id
  in
  let revision = L.Revision.of_int64 1L |> ok_or_fail in
  let expected =
    L.Expected.create
      ~reference
      ~generation:session.generation
      ~session_revision:session.revision
      ~lifecycle_revision:revision
    |> ok_or_fail
  in
  let request =
    L.Request.create
      ~expected
      ~idempotency_key:(Idempotency_key.of_string "restore-original" |> ok_or_fail)
  in
  let restore = Command.Session_restore request in
  let resume = Command.Session_resume request in
  let restore_roundtrip =
    Command.of_method_and_params
      ~method_:(Command.method_name restore)
      ~params:(Command.params restore)
    |> ok_or_fail
  in
  let valid_observation =
    L.Observation.create ~expected ~status:Active ~admission:Explicit_resume_required
    |> ok_or_fail
  in
  let malformed_expected =
    match L.Expected.to_json expected with
    | `Object fields ->
      `Object
        (List.map fields ~f:(fun (name, value) ->
           if String.equal name "generation" then name, `Number "-1" else name, value))
    | _ -> failwith "expected object"
  in
  let invalid_outcome =
    L.Result.create
      ~reference
      ~generation:session.generation
      ~session_revision:session.revision
      ~latest_event_sequence:session.latest_event_sequence
      ~lifecycle_revision:revision
      ~status:Active
      ~admission:Automatic
      ~action:Restore
      ~disposition:Applied
      ~completed_at:(Timestamp.of_time_ns Time_ns.epoch)
  in
  print_s
    [%sexp
      (( Command.method_name restore_roundtrip
       , Command.method_name resume
       , Result.is_error (L.Expected.of_json malformed_expected)
       , Result.is_error invalid_outcome
       , L.Observation.matches_session valid_observation session )
       : string * string * bool * bool * bool)];
  [%expect {| (session.restore session.resume true true true) |}]
;;

let%expect_test
    "catalog lifecycle defaults are presentation only and partial gate observations \
     reject"
  =
  let session = session_summary () in
  let legacy = Session_catalog.of_json (Session.to_json session) |> ok_or_fail in
  let only_gate =
    match Session.to_json session with
    | `Object fields ->
      `Object (fields @ [ "admission", `String "explicit_resume_required" ])
    | _ -> failwith "session object"
  in
  print_s
    [%sexp
      (( Session_lifecycle.Revision.to_int64 legacy.lifecycle_revision
       , legacy.admission
       , Result.is_error (Session_catalog.of_json only_gate) )
       : int64 * Session_lifecycle.Result.Admission.t * bool)];
  [%expect {| (0 Automatic true) |}]
;;

let%expect_test "retained artifact access omits absent attachments and rejects null" =
  let generator = deterministic_generator () in
  let session_id = Id.Session.create_with generator in
  let export : Session.Export_request.t =
    { session_id; attachment_id = None; format = Json; revision = None; history = None }
  in
  let read : Blob.Read_request.t =
    { session_id
    ; attachment_id = None
    ; blob_id = Id.Blob.create_with generator
    ; offset = 0L
    ; max_bytes = 32
    }
  in
  let absent json =
    match json with
    | `Object fields -> not (List.Assoc.mem fields "attachment_id" ~equal:String.equal)
    | _ -> false
  in
  let with_null json =
    match json with
    | `Object fields -> `Object (("attachment_id", `Null) :: fields)
    | _ -> failwith "request object"
  in
  let export_json = Session.Export_request.to_json export in
  let read_json = Blob.Read_request.to_json read in
  print_s
    [%sexp
      (( absent export_json
       , absent read_json
       , Result.is_ok (Session.Export_request.of_json export_json)
       , Result.is_ok (Blob.Read_request.of_json read_json)
       , Result.is_error (Session.Export_request.of_json (with_null export_json))
       , Result.is_error (Blob.Read_request.of_json (with_null read_json)) )
       : bool * bool * bool * bool * bool * bool)];
  [%expect {| (true true true true true true) |}]
;;

let%expect_test "Schedule original provenance is immutable and wire-versioned" =
  let generator = deterministic_generator () in
  let timestamp = Timestamp.of_time_ns Time_ns.epoch in
  let source =
    Run_source.create
      ~observer:{ script_id = "legacy-schedule"; source_sha256 = String.make 64 'a' }
      ~generation:0
      ~installation_epoch:1L
    |> ok_or_fail
  in
  let provenance =
    Schedule_provenance.create ~source ~origin:(Some Unbound) |> ok_or_fail
  in
  let historical : Schedule.t =
    { id = Id.Schedule.create_with generator
    ; session_id = Id.Session.create_with generator
    ; generation = 0
    ; payload = `String "wake"
    ; created_at = timestamp
    ; next_due_at = timestamp
    ; misfire = Deliver_once_immediately
    ; status = Scheduled
    ; delivery_count = 0
    ; last_delivery_at = None
    ; ownership = None
    ; inference_provenance = None
    ; delivery_cancellation = None
    }
  in
  let positive = { historical with inference_provenance = Some provenance } in
  let field json name =
    match json with
    | `Object fields -> List.Assoc.find fields name ~equal:String.equal
    | _ -> None
  in
  let remove json name =
    match json with
    | `Object fields ->
      `Object (List.filter fields ~f:(fun (key, _) -> not (String.equal key name)))
    | _ -> assert false
  in
  let replace json name value =
    match json with
    | `Object fields ->
      `Object
        ((name, value)
         :: List.filter fields ~f:(fun (key, _) -> not (String.equal key name)))
    | _ -> assert false
  in
  let wire = Schedule.to_json positive in
  assert (
    Option.equal Jsonaf.exactly_equal (field wire "schema_version") (Some (`Number "4")));
  assert (Option.is_none (field (Schedule.to_json historical) "schema_version"));
  List.iter [ historical; positive ] ~f:(fun value ->
    let decoded = Schedule.of_json (Schedule.to_json value) |> ok_or_fail in
    assert (
      Option.equal
        Schedule_provenance.equal
        value.inference_provenance
        decoded.inference_provenance));
  List.iter
    [ remove wire "inference_provenance"; replace wire "inference_provenance" `Null ]
    ~f:(fun malformed -> assert (Result.is_error (Schedule.of_json malformed)));
  let storage = Schedule.Storage.to_json historical in
  List.iter
    [ storage; remove storage "inference_provenance" ]
    ~f:(fun raw ->
      assert (
        Option.is_none (Schedule.Storage.of_json raw |> ok_or_fail).inference_provenance));
  let child = Schedule_provenance.to_json provenance in
  assert (Result.is_error (Schedule_provenance.of_json (remove child "origin")));
  assert (
    Result.is_error (Schedule.validate_transition ~previous:(Some historical) positive));
  assert (
    Result.is_error (Schedule.validate_transition ~previous:(Some positive) historical));
  let forged = { positive with id = Id.Schedule.t_of_sexp (Atom "invalid") } in
  assert (Result.is_error (Schedule.validate forged));
  print_endline "legacy absence, positive v4, strict current child and immutable origin";
  [%expect {| legacy absence, positive v4, strict current child and immutable origin |}]
;;

let%test_unit "recovery pages have a cursor exactly when another page can be examined" =
  let module R = Recovery_history_page in
  let token =
    Page.Cursor.of_string "opaque-test-cursor" |> ok_or_fail |> Page.Cursor.to_json
  in
  List.iter
    [ "complete", false
    ; "source_unavailable", false
    ; "row_limit", true
    ; "position_limit", true
    ; "work_limit", true
    ; "reply_limit", true
    ]
    ~f:(fun (coverage, needs_cursor) ->
      List.iter [ true; false ] ~f:(fun has_cursor ->
        let json =
          `Object
            [ "rows", `Array []
            ; ("next", if has_cursor then token else `Null)
            ; "coverage", `String coverage
            ]
        in
        match R.of_json json with
        | Ok page ->
          assert (Bool.equal needs_cursor has_cursor);
          assert (Document_schema.Json.equal json (R.to_json page))
        | Error e ->
          assert (not (Bool.equal needs_cursor has_cursor));
          assert (Error.equal_code e.code Invalid_request)))
;;
