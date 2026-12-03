open! Core
module F = Fixture
module P = Agent_protocol
module DTO = P.Provider_operator

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let internal = function
  | P.Public.Result.Non_history value -> P.Public.Result.Non_history.value value
  | _ -> failwith "expected nonprivate result"
;;

let no_challenge json =
  let encoded = Jsonaf.to_string json in
  assert (not (String.is_substring encoded ~substring:"ROUTE-PRIVATE-CODE"));
  assert (not (String.is_substring encoded ~substring:"route-device"));
  assert (not (String.is_substring encoded ~substring:"synthetic-route-code"))
;;

let denied = function
  | Error { P.Error.code = Permission_denied; _ } -> ()
  | Error error -> raise_s [%sexp (error : P.Error.t)]
  | Ok _ -> failwith "unauthorized provider operation admitted"
;;

let request client command = F.Client.request client command

let setup client =
  request client (Provider_setup { idempotency_key = F.key "route-setup" })
  |> ok
  |> internal
  |> function
  | P.Method_result.Provider_setup _ -> ()
  | _ -> failwith "wrong setup response"
;;

let begin_request =
  P.Command.Provider_login_begin
    { DTO.Login_request.profile = F.profile
    ; mode = Device
    ; idempotency_key = F.key "original-route-login"
    }
;;

let begin_flow client =
  request client begin_request
  |> ok
  |> internal
  |> function
  | P.Method_result.Provider_login_begin flow -> flow
  | _ -> failwith "wrong login response"
;;

let status client =
  let result = request client (Provider_status { profile = None }) |> ok in
  no_challenge (P.Public.Result.to_json result);
  match internal result with
  | P.Method_result.Provider_status value -> value
  | _ -> failwith "wrong status"
;;

let receipt client =
  let result =
    request
      client
      (Command_receipt
         { method_name = P.Command.method_name begin_request
         ; original_params = P.Command.params begin_request
         })
    |> ok
  in
  no_challenge (P.Public.Result.to_json result);
  match internal result with
  | P.Method_result.Command_receipt value -> value
  | _ -> failwith "wrong receipt"
;;

let same_flow expected actual =
  assert (P.Id.Server.equal expected.DTO.Flow_ref.server_id actual.DTO.Flow_ref.server_id);
  assert (DTO.Flow_id.equal expected.flow_id actual.flow_id)
;;

let cancel client flow =
  request
    client
    (Provider_login_cancel { flow; idempotency_key = F.key "original-route-cancel" })
  |> ok
  |> internal
  |> function
  | P.Method_result.Provider_login_cancel value -> value
  | _ -> failwith "wrong cancel result"
;;

let private_challenge client flow =
  let result = request client (Provider_login_challenge { flow }) |> ok in
  match result with
  | P.Public.Result.Private_provider_challenge value ->
    assert (
      Option.value_exn
        (DTO.Private_challenge.with_device_prompt
           value
           ~f:(fun ~verification_uri:_ ~user_code ->
             String.equal user_code "ROUTE-PRIVATE-CODE")));
    no_challenge (`String (Sexp.to_string_hum (DTO.Private_challenge.sexp_of_t value)))
  | _ -> failwith "owner private challenge missing"
;;

let lifecycle route =
  F.with_fixture route (fun fixture ->
    let owner = F.connect fixture Owner in
    let viewer = F.connect fixture Viewer in
    let foreign = F.connect fixture Foreign in
    setup owner;
    F.assert_inference_unavailable fixture;
    denied (request viewer begin_request);
    let missing =
      P.Command.Provider_login_begin
        { DTO.Login_request.profile = DTO.Profile_id.of_string "not-declared" |> ok
        ; mode = Device
        ; idempotency_key = F.key "denied-missing-profile"
        }
    in
    denied (request viewer missing);
    assert (F.login_starts fixture = 0);
    let flow = begin_flow owner in
    F.await_poll fixture;
    assert (F.login_starts fixture = 1);
    private_challenge owner flow;
    denied (request viewer (Provider_login_challenge { flow }));
    denied (request foreign (Provider_login_challenge { flow }));
    denied
      (request
         foreign
         (Provider_login_cancel { flow; idempotency_key = F.key "foreign-cancel" }));
    assert (F.poll_exits fixture = 0 && F.exchanges fixture = 0);
    ignore (status viewer : DTO.Status_result.t);
    (match receipt owner with
     | P.Command_receipt.Committed (Provider_login actual) -> same_flow flow actual
     | _ -> failwith "original login receipt missing");
    F.Client.close owner;
    let reconnected = F.connect fixture Owner in
    let state = status reconnected in
    assert (
      List.exists state.flows ~f:(fun value ->
        DTO.Flow_id.equal value.DTO.Flow_result.flow.flow_id flow.flow_id
        && DTO.Flow_result.equal_phase value.phase Pending));
    assert (F.poll_exits fixture = 0);
    private_challenge reconnected flow;
    let cancelled = cancel reconnected flow in
    same_flow flow cancelled.flow;
    assert (DTO.Flow_result.equal_phase cancelled.phase Cancelled);
    assert (F.poll_exits fixture = 1 && F.exchanges fixture = 0);
    let original = begin_flow reconnected in
    same_flow flow original;
    assert (F.login_starts fixture = 1);
    (match receipt reconnected with
     | P.Command_receipt.Committed (Provider_login actual) -> same_flow flow actual
     | _ -> failwith "original receipt changed");
    F.Client.close reconnected;
    F.Client.close viewer;
    F.Client.close foreign);
  print_s [%sexp (route : F.route)];
  print_endline
    "owner-only challenge; redacted receipt/status; host flow survives disconnect; \
     cancel joins; original key stays original"
;;

let%expect_test "actual HTTP socket and stdio operator routes share lifecycle authority" =
  List.iter [ F.Http; Socket; Stdio ] ~f:lifecycle;
  [%expect
    {|
    Http
    owner-only challenge; redacted receipt/status; host flow survives disconnect; cancel joins; original key stays original
    Socket
    owner-only challenge; redacted receipt/status; host flow survives disconnect; cancel joins; original key stays original
    Stdio
    owner-only challenge; redacted receipt/status; host flow survives disconnect; cancel joins; original key stays original |}]
;;

let expired_actor route =
  F.with_fixture route (fun fixture ->
    let owner = F.connect fixture Owner in
    setup owner;
    let flow = begin_flow owner in
    F.await_poll fixture;
    F.expire_owner fixture;
    let renewed = F.connect fixture Renewed_owner in
    assert (F.login_starts fixture = 1 && F.poll_exits fixture = 0);
    F.release_poll fixture;
    let terminal = F.wait_terminal fixture renewed flow in
    assert (DTO.Flow_result.equal_phase terminal.phase (Failed Denied));
    assert (F.exchanges fixture = 1 && F.poll_exits fixture = 1);
    let state = status renewed in
    let selected =
      List.find_exn state.profiles ~f:(fun value ->
        DTO.Profile_id.equal value.DTO.Status_result.profile F.profile)
    in
    assert (Option.is_none selected.credential_revision);
    same_flow flow (begin_flow renewed);
    assert (F.login_starts fixture = 1);
    F.Client.close owner;
    F.Client.close renewed);
  print_s [%sexp (route : F.route)];
  print_endline
    "new same-principal authentication cannot authorize original expired flow publication"
;;

let%expect_test
    "actual route login publication retains original actor after token replacement"
  =
  List.iter [ F.Http; Socket; Stdio ] ~f:expired_actor;
  [%expect
    {|
    Http
    new same-principal authentication cannot authorize original expired flow publication
    Socket
    new same-principal authentication cannot authorize original expired flow publication
    Stdio
    new same-principal authentication cannot authorize original expired flow publication |}]
;;

let expired_flow route =
  F.with_fixture ~flow_seconds:1 route (fun fixture ->
    let owner = F.connect fixture Owner in
    setup owner;
    let flow = begin_flow owner in
    F.await_poll fixture;
    F.expire_flow fixture;
    (match request owner (Provider_login_challenge { flow }) with
     | Error { code = Invalid_state; _ } -> ()
     | _ -> failwith "expired flow challenge remained available");
    F.release_poll fixture;
    let terminal = F.wait_terminal fixture owner flow in
    assert (DTO.Flow_result.equal_phase terminal.phase Expired);
    assert (F.exchanges fixture = 1 && F.poll_exits fixture = 1);
    let selected =
      List.find_exn (status owner).profiles ~f:(fun value ->
        DTO.Profile_id.equal value.DTO.Status_result.profile F.profile)
    in
    assert (Option.is_none selected.credential_revision);
    same_flow flow (begin_flow owner);
    assert (F.login_starts fixture = 1);
    F.Client.close owner);
  print_s [%sexp (route : F.route)];
  print_endline
    "expired public flow rejects challenge and publication while original actor remains \
     current"
;;

let%expect_test "actual host flow expiry binds OAuth publication on every route" =
  List.iter [ F.Http; Socket; Stdio ] ~f:expired_flow;
  [%expect
    {|
    Http
    expired public flow rejects challenge and publication while original actor remains current
    Socket
    expired public flow rejects challenge and publication while original actor remains current
    Stdio
    expired public flow rejects challenge and publication while original actor remains current |}]
;;

let completed_login route =
  F.with_fixture route (fun fixture ->
    let owner = F.connect fixture Owner in
    setup owner;
    let flow = begin_flow owner in
    F.await_poll fixture;
    F.release_poll fixture;
    let terminal = F.wait_terminal fixture owner flow in
    if not (DTO.Flow_result.equal_phase terminal.phase Completed)
    then raise_s [%sexp "Unexpected login terminal", (terminal : DTO.Flow_result.t)];
    let selected =
      List.find_exn (status owner).profiles ~f:(fun value ->
        DTO.Profile_id.equal value.DTO.Status_result.profile F.profile)
    in
    assert (DTO.Status_result.equal_availability selected.availability Configured);
    assert (Option.value_exn selected.account |> String.equal "route-account");
    assert (Option.is_some selected.credential_revision);
    let epoch = Option.value_exn selected.auth_epoch in
    let result =
      request
        owner
        (Provider_logout
           { profile = F.profile; idempotency_key = F.key "original-route-logout" })
      |> ok
      |> internal
    in
    (match result with
     | P.Method_result.Provider_logout value ->
       assert (Int64.(value.auth_epoch > epoch));
       assert (not value.cleanup_pending)
     | _ -> failwith "wrong logout response");
    let after =
      List.find_exn (status owner).profiles ~f:(fun value ->
        DTO.Profile_id.equal value.DTO.Status_result.profile F.profile)
    in
    assert (DTO.Status_result.equal_availability after.availability Disabled);
    assert (F.login_starts fixture = 1 && F.exchanges fixture = 1);
    same_flow flow (begin_flow owner);
    assert (F.login_starts fixture = 1);
    F.Client.close owner);
  print_s [%sexp (route : F.route)];
  print_endline
    "verified exact account published; logout advances epoch and disables; original \
     login never replays"
;;

let%expect_test "actual route completion publishes exact identity and logout fences it" =
  List.iter [ F.Http; Socket; Stdio ] ~f:completed_login;
  [%expect
    {|
    Http
    verified exact account published; logout advances epoch and disables; original login never replays
    Socket
    verified exact account published; logout advances epoch and disables; original login never replays
    Stdio
    verified exact account published; logout advances epoch and disables; original login never replays |}]
;;

let completion_contention route =
  F.with_fixture route (fun fixture ->
    let owner = F.connect fixture Owner in
    setup owner;
    let flow = begin_flow owner in
    F.await_poll fixture;
    let lease = F.hold_owner_records fixture in
    F.release_poll fixture;
    (* Hold through terminal admission exhaustion and worker release. The
       status projection must use the exact original result/receipt, never
       presume Pending is still live or perform another exchange. *)
    F.await_worker_finished fixture flow;
    Private_storage.Lock.release lease;
    let terminal = F.wait_terminal fixture owner flow in
    assert (DTO.Flow_result.equal_phase terminal.phase Completed);
    assert (F.login_starts fixture = 1 && F.exchanges fixture = 1);
    same_flow flow (begin_flow owner);
    assert (F.exchanges fixture = 1);
    F.Client.close owner);
  print_s [%sexp (route : F.route)];
  print_endline
    "terminal owner-lock contention reports original completion without exchange replay"
;;

let%expect_test "ended login remains truthful after terminal metadata admission exhausts" =
  List.iter [ F.Http; Socket; Stdio ] ~f:completion_contention;
  [%expect
    {|
    Http
    terminal owner-lock contention reports original completion without exchange replay
    Socket
    terminal owner-lock contention reports original completion without exchange replay
    Stdio
    terminal owner-lock contention reports original completion without exchange replay |}]
;;

module C = Agent_client.Connection
module Observed = Agent_client.Provider_login.Observed

let observed_connection ?lose_reply ?substitute_flow_profile raw =
  let transport =
    Agent_client.Transport.create
      ~request:(fun command ->
        let result = request raw command in
        match command, result, lose_reply with
        | ( P.Command.Provider_observed
              (Login { idempotency_key; _ } | Logout { idempotency_key; _ })
          , Ok _
          , Some key )
          when P.Idempotency_key.equal key idempotency_key ->
          Error
            (P.Error.create
               Interrupted
               ~message:"synthetic lost reply"
               ~retryable:false
               ())
        | Provider_observed (Status _), Ok response, _
          when Option.is_some substitute_flow_profile ->
          let profile = Option.value_exn substitute_flow_profile in
          (match internal response with
           | Provider_status status ->
             let flows =
               List.map status.flows ~f:(fun row ->
                 { row with flow = { row.flow with profile } })
             in
             let open Result.Let_syntax in
             let%map value =
               P.Public.Result.Non_history.of_internal
                 (Provider_status { status with flows })
             in
             P.Public.Result.Non_history value
           | _ -> result)
        | _ -> result)
      ~next_notification:(fun () -> None)
      ~close:(fun () -> F.Client.close raw)
  in
  let connection = C.create transport in
  let request = F.initialization ~features:[ DTO.observed_feature ] in
  ignore (C.request connection (Protocol_initialize request) |> ok : P.Public.Result.t);
  let proof = C.initialization connection |> Option.value_exn in
  connection, proof
;;

let observed_status (connection, initialized_as) =
  Observed.status connection ~initialized_as { profile = Some F.profile } |> ok
;;

let observed_login (connection, initialized_as) observation idempotency_key =
  Observed.begin_login
    connection
    ~initialized_as
    observation
    ~mode:Device
    ~idempotency_key
;;

let observed_logout (connection, initialized_as) observation idempotency_key =
  Observed.logout connection ~initialized_as observation ~idempotency_key
;;

let observed_row status =
  let row =
    List.find_exn status.DTO.Status_result.profiles ~f:(fun row ->
      DTO.Profile_id.equal row.profile F.profile)
  in
  let observation =
    DTO.Status_result.observation status ~profile:F.profile |> Option.value_exn
  in
  row, observation
;;

let stale = function
  | Error error when Observed.observation_changed error -> ()
  | Error error -> raise_s [%sexp (error : P.Error.t)]
  | Ok _ -> failwith "stale provider observation was admitted"
;;

let completed fixture raw flow =
  let result = F.wait_terminal fixture raw flow in
  assert (DTO.Flow_result.equal_phase result.phase Completed);
  F.await_worker_finished fixture flow
;;

let%expect_test
    "guarded provider mutations reject replaced observations on the real HTTP route"
  =
  let replacement_account = "replacement-route-account" in
  F.with_fixture ~replacement_account F.Http (fun fixture ->
    let legacy = F.connect fixture Owner in
    setup legacy;
    let legacy_status = status legacy in
    assert (List.for_all legacy_status.profiles ~f:(fun row -> Option.is_none row.access));
    assert (
      Option.is_none (DTO.Status_result.observation legacy_status ~profile:F.profile));
    let status_request = DTO.Observed_request.status { profile = Some F.profile } in
    (match request legacy (Provider_observed status_request) with
     | Error { code = Incompatible_protocol; _ } -> ()
     | _ -> failwith "unnegotiated provider observation admitted");
    let login_key = F.key "guarded-original-login" in
    let owner_raw = F.connect fixture Owner in
    let owner = observed_connection ~lose_reply:login_key owner_raw in
    let viewer = observed_connection (F.connect fixture Viewer) in
    let before, absent = observed_row (observed_status owner) in
    assert (Option.is_none absent.auth_epoch && Option.is_none absent.credential_revision);
    assert (DTO.Status_result.equal_availability before.availability Missing);
    let access = Option.value_exn before.access in
    assert (List.equal DTO.Login_mode.equal access.login_modes [ Device ]);
    assert (access.challenge && access.cancel && access.logout && access.select);
    let limited, _ = observed_row (observed_status viewer) in
    let limited = Option.value_exn limited.access in
    assert (List.is_empty limited.login_modes);
    assert (not (limited.challenge || limited.cancel || limited.logout || limited.select));
    denied (observed_login viewer absent (F.key "lower-scope-login"));
    let wrong_binding =
      DTO.Observation.create
        ~server_id:absent.server_id
        ~profile:absent.profile
        ~binding_revision:(DTO.Binding_revision.of_string (String.make 64 '0') |> ok)
        ~auth_epoch:None
        ~credential_revision:None
      |> ok
    in
    stale (observed_login owner wrong_binding (F.key "other-binding-login"));
    assert (F.login_starts fixture = 0);
    (match observed_login owner absent login_key with
     | Error { code = Interrupted; _ } -> ()
     | _ -> failwith "the original successful login response was not dropped");
    F.await_poll fixture;
    let original = C.pending_commands (fst owner) in
    let pending = List.hd_exn original in
    assert (List.length original = 1);
    C.close (fst owner);
    let other_raw = F.connect fixture Foreign in
    let other = observed_connection other_raw in
    denied (C.adopt_pending (fst other) original);
    let returned_raw = F.connect fixture Renewed_owner in
    let returned = observed_connection returned_raw in
    C.adopt_pending (fst returned) original |> ok;
    let original_flow =
      match C.reconcile (fst returned) pending |> ok with
      | P.Command_receipt.Committed (Provider_login flow) -> flow
      | _ -> failwith "original login receipt missing after a lost reply"
    in
    assert (List.is_empty (C.pending_commands (fst returned)));
    private_challenge returned_raw original_flow;
    let substituted =
      observed_connection
        ~substitute_flow_profile:(DTO.Profile_id.of_string "different-profile" |> ok)
        (F.connect fixture Renewed_owner)
    in
    (match
       Observed.status
         (fst substituted)
         ~initialized_as:(snd substituted)
         { profile = Some F.profile }
     with
     | Error { code = Interrupted; _ } -> ()
     | _ -> failwith "filtered status accepted a flow for a different profile");
    C.close (fst substituted);
    assert (F.login_starts fixture = 1);
    F.release_poll fixture;
    completed fixture returned_raw original_flow;
    let _, first = observed_row (observed_status returned) in
    assert (Option.is_some first.credential_revision);
    let first_row, observed_by_other = observed_row (observed_status other) in
    assert (Option.equal String.equal first_row.account (Some "route-account"));
    let replacement =
      observed_login other observed_by_other (F.key "guarded-replacement") |> ok
    in
    completed fixture other_raw replacement;
    let current_row, current = observed_row (observed_status returned) in
    assert (Option.equal String.equal current_row.account (Some replacement_account));
    assert (not (Option.equal Int64.equal first.auth_epoch current.auth_epoch));
    assert (
      not
        (Option.equal
           DTO.Revision.equal
           first.credential_revision
           current.credential_revision));
    let stale_key = F.key "stale-login" in
    stale (observed_login returned first stale_key);
    stale (observed_login returned first stale_key);
    let stale_login =
      DTO.Observed_request.login first ~mode:Device ~idempotency_key:stale_key |> ok
    in
    let stale_login = P.Command.Provider_observed stale_login in
    let rejected =
      request
        returned_raw
        (Command_receipt
           { method_name = P.Command.method_name stale_login
           ; original_params = P.Command.params stale_login
           })
      |> ok
    in
    no_challenge (P.Public.Result.to_json rejected);
    (match internal rejected with
     | P.Method_result.Command_receipt (Failed error)
       when Observed.observation_changed error -> ()
     | _ -> failwith "unadmitted login reported a successful receipt");
    stale (observed_logout returned first (F.key "stale-logout"));
    assert (F.login_starts fixture = 2 && F.exchanges fixture = 2);
    let after_stale, after = observed_row (observed_status returned) in
    assert (Option.equal String.equal after_stale.account (Some replacement_account));
    assert (Option.equal Int64.equal after.auth_epoch current.auth_epoch);
    assert (
      Option.equal
        DTO.Revision.equal
        after.credential_revision
        current.credential_revision);
    same_flow original_flow (observed_login returned absent login_key |> ok);
    assert (F.login_starts fixture = 2);
    let logout_key = F.key "current-logout" in
    let departing =
      observed_connection ~lose_reply:logout_key (F.connect fixture Renewed_owner)
    in
    let drain_lock = F.hold_logout_drain fixture in
    let release_poll = F.hold_next_poll fixture in
    let outcome, succeeding =
      Exn.protect
        ~finally:(fun () -> Private_storage.Lock.release drain_lock)
        ~f:(fun () ->
          Eio.Fiber.pair
            (fun () -> observed_logout departing current logout_key)
            (fun () ->
               let rec wait_for_tombstone () =
                 let row, observation = observed_row (observed_status other) in
                 if DTO.Status_result.equal_availability row.availability Disabled
                 then observation
                 else (
                   Eio.Fiber.yield ();
                   wait_for_tombstone ())
               in
               let disabled = wait_for_tombstone () in
               let successor =
                 observed_login other disabled (F.key "after-tombstone") |> ok
               in
               Private_storage.Lock.release drain_lock;
               successor))
    in
    (match outcome with
     | Error { code = Interrupted; _ } -> ()
     | _ -> failwith "the original successful logout response was not dropped");
    let original = C.pending_commands (fst departing) in
    let pending = List.hd_exn original in
    assert (List.length original = 1);
    C.close (fst departing);
    C.adopt_pending (fst returned) original |> ok;
    let disabled =
      match C.reconcile (fst returned) pending |> ok with
      | P.Command_receipt.Committed (Provider_logout disabled) -> disabled
      | _ -> failwith "original logout receipt missing after a lost reply"
    in
    assert (List.is_empty (C.pending_commands (fst returned)));
    let replay = observed_logout returned current logout_key |> ok in
    assert (
      Int64.equal disabled.auth_epoch (Int64.succ (Option.value_exn current.auth_epoch)));
    assert (Int64.equal replay.auth_epoch disabled.auth_epoch);
    assert (DTO.Logout_result.equal_drain replay.drain Drained);
    assert (not replay.cleanup_pending);
    let row, _ = observed_row (observed_status returned) in
    assert (DTO.Status_result.equal_availability row.availability Disabled);
    private_challenge other_raw succeeding;
    assert (F.login_starts fixture = 3 && F.exchanges fixture = 2);
    release_poll ();
    completed fixture other_raw succeeding;
    let row, _ = observed_row (observed_status other) in
    assert (DTO.Status_result.equal_availability row.availability Configured);
    no_challenge (DTO.Status_result.to_json (observed_status returned)));
  let summary =
    String.concat
      ~sep:" "
      [ "Legacy status is unchanged."
      ; "HTTP replacement rejects stale mutations."
      ; "Both lost replies retain original results."
      ; "A login admitted during prior logout drain survives."
      ]
  in
  print_endline summary;
  [%expect
    {|
    Legacy status is unchanged. HTTP replacement rejects stale mutations. Both lost replies retain original results. A login admitted during prior logout drain survives.
    |}]
;;
