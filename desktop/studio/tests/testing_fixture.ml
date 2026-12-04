open! Core
open Studio_testing
module P = Agent_protocol
module D = P.Developer_common
module W = P.Developer_wire
module A = P.Authoring
module C = Agent_client
module S = Agent_server
module Service = Testing_service
module Model = Testing_model

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let require condition message = if not condition then failwith message

let project =
  {|{"schema_version":1,"namespace":"testing","source_dirs":["src"],"default_environment":"default","environments":{"default":{"modules":{}}},"entries":{"main":{"source":"src/main.chatml","target":"one_off_v1"}}}|}
;;

let source =
  {|let rec count n total = if n == 0 then total else count(n - 1, total + 1)
let main input =
  match input with
  | `String(label) ->
      if label == "test exact cancellation"
      then Task.pure(`String(to_string(count(50000000, 0))))
      else if label == "test exact failure"
      then Task.fail("testing fixture operation failed")
      else Task.pure(input)
  | _ -> Task.pure(input)
|}
;;

let dirty = "let main input = Task.pure(unbound_draft_value)\n"

let policy ~project_root ~live ~repl ~bundle ~uploaded_testing =
  let module Capacity = S.Developer_startup_configuration.Capacity in
  let capacity = Capacity.sexp_of_t Capacity.standard_v1 |> Sexp.to_string_mach in
  let root = Sexp.to_string_mach (Sexp.Atom project_root) in
  let scopes =
    (if live then " developer.live.run" else "") ^ if repl then " developer.repl" else ""
  in
  let upload_policy =
    if not bundle
    then ""
    else (
      let operations =
        [ "upload_write"; "publish"; "bundle_read" ]
        @ if uploaded_testing then [ "rebind" ] else []
      in
      let grants =
        List.map operations ~f:(fun operation ->
          sprintf
            "((principal_id Embedded_operator) (authentication_kind embedded.local) \
             (operation %s))"
            operation)
        |> String.concat ~sep:" "
      in
      sprintf
        {|(authoring_upload_access
            ((mode augment_core) (grants (%s))
             (selections (((principal_id Embedded_operator)
                           (authentication_kind embedded.local)
                           (request (entry ((name main))))
                           (selected_environment default) (target one_off_v1))))))|}
        grants)
  in
  let uploaded_selection =
    if uploaded_testing
    then
      {|((source (Authoring_project (Uploaded_project (environment default))))
         (target One_off_v1)
         (principals (((principal_id Embedded_operator)
                       (authentication_kind embedded.local)))))|}
    else ""
  in
  sprintf
    {|(project_sources ((external_roots (%s))))
      (authoring_project_access
       ((read_grants
         (((root %s) (principal_id Embedded_operator) (authentication_kind embedded.local))))
        (selections
         (((root %s) (project testing.project.json)
           (request (entry ((name main)))) (target one_off_v1))))))
      (developer
       ((selections
         (((source
             (Authoring_project
               (Host_project (root %s) (project testing.project.json)
                 (request (Entry (name main) (environment ()))))))
            (target One_off_v1)
            (principals
             (((principal_id Embedded_operator) (authentication_kind embedded.local)))))
          %s))
        (capacity %s) (model Disabled) (approvals Disabled)
        (repl Standard_v1) (portable true) (traces Trace_full)))
      (developer_scopes (developer.check developer.fixture.run%s))
      %s|}
    root
    root
    root
    root
    uploaded_selection
    capacity
    scopes
    upload_policy
;;

let with_host
      ?(repl = false)
      ?(bundle = false)
      ?(uploaded_testing = false)
      ?(source = source)
      ?(project_declaration = project)
      ?(additional_sources = [])
      ?(project_folder = "project")
      ~sw
      ~env
      ~root
      ~live
      f
  =
  let fs = Eio.Stdenv.fs env in
  let directory name = Filename.concat root name in
  let project_root = directory project_folder in
  let workspace = directory "workspace" in
  let prompt_file = directory "prompt.chatmd" in
  let policy_path = directory "local-policy.sexp" in
  let save path text =
    Eio.Path.save ~create:(`Exclusive 0o600) Eio.Path.(fs / path) text
  in
  List.iter
    [ project_root; Filename.concat project_root "src"; workspace ]
    ~f:(fun path -> Eio.Path.mkdir ~perm:0o700 Eio.Path.(fs / path));
  save (Filename.concat project_root "testing.project.json") project_declaration;
  save (Filename.concat project_root "src/main.chatml") source;
  List.iter additional_sources ~f:(fun (member, contents) ->
    let path = Filename.concat project_root member in
    Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 Eio.Path.(fs / Filename.dirname path);
    save path contents);
  save prompt_file "<developer>Use only the offline Testing fixture.</developer>";
  save policy_path (policy ~project_root ~live ~repl ~bundle ~uploaded_testing);
  let local_policy =
    S.Config_validator.Embedded_local.load ~env ~path:policy_path
    |> Result.map_error ~f:(fun diagnostics ->
      Sexp.to_string_hum ([%sexp_of: S.Config.Diagnostic.t list] diagnostics))
    |> Result.ok_or_failwith
  in
  let options : S.Embedded.options =
    { prompt_file
    ; workspace
    ; tool_dir = workspace
    ; home = Some root
    ; storage = Transient
    ; start_immediately = false
    ; permission_profile = S.Embedded.default_permission_profile
    ; attachment_mode = Read_write
    ; event_capacity = 32
    }
  in
  let daemon_options =
    { S.Daemon.default_options with
      inference_policy =
        Agent_server_test_support.inference_policy
          ~default_model:"offline-testing-fixture"
          ~post_stream:(fun ~sw:_ ~inputs:_ ->
            failwith "Testing fixture attempted provider inference")
    }
  in
  S.Embedded.with_local_host
    ~sw
    ~env
    ~local_policy
    ~daemon_options
    options
    ~f:(fun host -> Ok (f host))
  |> ok
;;

let open_connection ?lose_first_submit ?after_developer ?after_repl host =
  let inner = S.Embedded.connect_host host |> ok in
  match lose_first_submit, after_developer, after_repl with
  | None, None, None -> inner
  | _ ->
    (* Deliver to the real Embedded dispatcher, then fail exactly the first
       Submit response at the test transport boundary. *)
    let request_developer ~bound:_ request =
      let open Result.Let_syntax in
      let%bind capabilities = C.Connection.developer_capabilities inner in
      let limits = D.Capabilities.limits capabilities in
      let%bind response = C.Connection.request_developer inner ~limits request in
      let%bind () =
        Option.value_map after_developer ~default:(Ok ()) ~f:(fun after -> after request)
      in
      match request, lose_first_submit with
      | W.Request.Submit _, Some should_lose when !should_lose ->
        should_lose := false;
        Error
          (P.Error.create
             Interrupted
             ~message:"Fixture dropped the Submit reply"
             ~retryable:true
             ())
      | _ -> W.Response.to_json response ~limits
    in
    let request_repl ~max_request_bytes:_ ~bound:_ request =
      let module R = P.Developer_repl_wire in
      let open Result.Let_syntax in
      let%bind capabilities = C.Connection.repl_capabilities inner in
      let limits = R.Capabilities.limits capabilities in
      let%bind response =
        match (request : R.Request.t) with
        | Capabilities -> Ok (R.Response.Capabilities capabilities)
        | _ -> C.Connection.request_repl inner ~limits request
      in
      let%bind () =
        Option.value_map after_repl ~default:(Ok ()) ~f:(fun after ->
          after request response)
      in
      R.Response.to_json response ~limits
    in
    let transport =
      C.Transport.create_with_developer_repl
        ~request:(C.Connection.request inner)
        ~request_developer
        ~request_repl
        ~next_notification:(fun () -> C.Connection.next_notification inner)
        ~close:(fun () -> C.Connection.close inner)
    in
    C.Connection.create transport
;;

let connect
      ?lose_first_submit
      ?after_developer
      ?after_repl
      ?(testing = true)
      ?(repl = false)
      ?(bundle = false)
      host
  =
  let connection = open_connection ?lose_first_submit ?after_developer ?after_repl host in
  let response =
    C.Session_handle.initialize_with_features
      connection
      ~implementation_name:"ochat Testing component acceptance"
      ~implementation_version:"1"
      ~features:
        ([ A.Features.core; A.Features.semantic ]
         @ (if testing
            then
              [ D.Features.run; D.Features.events; P.Developer_trace_wire.Features.trace ]
            else [])
         @ (if bundle then [ A.Features.bundle ] else [])
         @
         if repl
         then
           let module R = P.Developer_repl_wire in
           [ R.Features.repl; R.Features.events; R.Features.close_observed_epoch ]
         else [])
    |> ok
  in
  require
    (Bool.equal
       testing
       (List.mem response.enabled_features D.Features.events ~equal:String.equal))
    "Testing acceptance requires the real watch event feature";
  connection
;;

let open_request authoring =
  let roots = (C.Authoring.roots authoring |> ok).roots in
  let root = (List.hd_exn roots).id in
  let selection =
    A.Context.Selection.create ~target:(Entry "main") ~environment:None |> ok
  in
  A.Context.Open_request.create_host_project
    ~root
    ~dependency_roots:[]
    ~project_member:"testing.project.json"
    ~selection
  |> ok
;;

let open_capture ?saved_capture service connection =
  let authoring = C.Authoring.create connection |> ok in
  let request = open_request authoring in
  let capture =
    Option.value_or_thunk saved_capture ~default:(fun () ->
      Service.open_capture
        service
        ~request
        ~selection:Project
        ~target:One_off_v1
        ~entrypoint:"main"
      |> ok)
  in
  let draft = C.Authoring.open_context authoring request |> ok in
  let expected = A.Context.Expected.of_view draft in
  let inventory =
    A.Source_read.List_request.create
      ~context:expected
      ~package_namespace:None
      ~directory:None
    |> ok
    |> C.Authoring.list_sources authoring
    |> ok
  in
  let source =
    A.Source_read.List_result.sources inventory
    |> List.find_exn ~f:(fun source ->
      String.equal (Chatml_source.Id.relative_path (A.Source.id source)) "src/main.chatml")
  in
  let version =
    A.Document.Version_request.create ~context:expected ~source_id:(A.Source.id source)
    |> ok
    |> C.Authoring.document_version authoring
    |> ok
  in
  let replacement =
    A.Document.Replace_request.create
      ~expected:version
      ~next_editor_revision:1
      ~contents:dirty
    |> ok
    |> C.Authoring.replace_document authoring
    |> ok
  in
  require
    (Result.is_error
       (Run_capture.create
          ~authoring
          ~context:replacement.context
          ~selection:Project
          ~target:One_off_v1
          ~entrypoint:"main"))
    "Testing accepted the dirty draft as runnable";
  capture
;;

let live_plan input =
  Service.Plan.Live
    { input
    ; prompt = S.Catalog_identity.prompt_definition "embedded.prompt"
    ; workspace = S.Catalog_identity.workspace_definition "embedded.workspace"
    }
;;

let admission ?(input = `String "saved fixture result") connection capture =
  let limits =
    C.Connection.developer_capabilities connection |> ok |> D.Capabilities.limits
  in
  let fixtures =
    D.Fixture.create
      ~limits:(D.Limits.request limits)
      ~max_steps:(D.Limits.max_fixture_steps limits)
      ~max_bytes:(D.Limits.max_fixture_bytes limits)
      ~steps:[]
    |> ok
  in
  let live = live_plan input in
  Model.Admission.Capture
    { capture
    ; draft_edits_excluded = true
    ; fixture = Some (Fixture { input; fixtures })
    ; live = Some live
    }
;;

let with_connection
      ?lose_first_submit
      ?after_developer
      ?after_repl
      ?testing
      ?repl
      ?bundle
      host
      f
  =
  let connection =
    connect ?lose_first_submit ?after_developer ?after_repl ?testing ?repl ?bundle host
  in
  Exn.protect
    ~f:(fun () -> f connection)
    ~finally:(fun () -> C.Connection.close connection)
;;

let with_observation ~clock connection service f =
  let receive () =
    let lease = C.Connection.claim_notifications connection |> ok in
    Exn.protect
      ~f:(fun () ->
        let rec loop () =
          match C.Connection.next_owned_notification lease |> ok with
          | None -> Service.disconnected service ~connection
          | Some envelope ->
            Service.notify service ~connection envelope |> ok;
            loop ()
        in
        loop ())
      ~finally:(fun () -> C.Connection.release_notifications lease)
  in
  Eio.Fiber.first
    (fun () ->
       let () = Eio.Fiber.both receive (fun () -> Service.run_observer service ~clock) in
       failwith "Testing observation terminated early")
    f
;;

let await_receipt ~clock service kind =
  Eio.Time.with_timeout_exn clock 10. (fun () ->
    let rec loop () =
      let snapshot = Service.snapshot service in
      match
        Service.Snapshot.activity snapshot, Service.Snapshot.last_receipt snapshot
      with
      | Tracked { attempt; view; _ }, Some (link, receipt)
        when D.Kind.equal kind (Service.Attempt.kind attempt)
             && P.Developer_command_id.equal
                  (D.View.command_id view)
                  (Service.Receipt_link.command_id link) -> link, receipt
      | _ ->
        Service.await_after service snapshot;
        loop ()
    in
    loop ())
;;

let verify_trace connection link =
  let module T = P.Developer_trace_wire in
  let trace = C.Developer_trace_connection.create connection |> ok in
  let limits = C.Developer_trace_connection.capabilities trace |> T.Capabilities.limits in
  let lookup = link |> Service.Receipt_link.attempt |> Service.Attempt.lookup in
  let locator = T.Locator.Command lookup in
  let request = T.Page_request.create ~limits ~locator ~after:None ~limit:16 |> ok in
  match C.Developer_trace_connection.page trace request |> ok with
  | Retained page ->
    let header = T.Page.header page in
    require
      (T.Locator.equal locator (T.Page.locator page)
       && Chatml_source.Digest.equal
            (Service.Receipt_link.request_fingerprint link)
            (T.Header.submission_fingerprint header)
       && not (List.is_empty (T.Page.events page)))
      "Testing result did not open the exact retained trace"
  | _ -> failwith "Fixture trace was not retained"
;;
