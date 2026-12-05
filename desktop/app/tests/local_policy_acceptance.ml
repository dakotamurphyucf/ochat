open! Core
module C = Agent_client
module P = Agent_protocol
module A = P.Authoring
module Runtime = Ochat_desktop_session.Session_runtime
module Testing = Studio_testing.Testing_service
module Capture = Studio_testing.Run_capture
module Saved = Studio_saved_project.Saved
module Files = Saved.Files

let get = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let require condition message = if not condition then failwith message

let with_studio host f =
  let connection, initialized =
    Runtime.connect_studio (Local_host.runtime host)
    |> Result.map_error ~f:(function Unavailable error | Authority_changed error -> error)
    |> get
  in
  Exn.protect
    ~f:(fun () -> f connection initialized)
    ~finally:(fun () -> Eio.Cancel.protect (fun () -> C.Connection.close connection))
;;

let policy ~root =
  let root = Sexp.to_string_mach (Sexp.Atom root) in
  let module Capacity = Agent_server.Developer_startup_configuration.Capacity in
  sprintf
    {|(project_sources ((external_roots (%s))))
(authoring_project_access
 ((read_grants (((root %s) (principal_id Embedded_operator)
                (authentication_kind embedded.local))))
  (selections (((root %s) (project chatml.project.json)
                (request (entry ((name main)))) (target one_off_v1))
               ((root %s) (project chatml.project.json)
                (request (library ())) (target one_off_v1))
               ((root %s) (project chatml.project.json)
                (request (library ((environment alternate)))) (target one_off_v1))
               ((root %s) (project chatml.project.json)
                (request (entry ((name main) (environment alternate)))) (target one_off_v1))))))
(developer
 ((selections
   (((source (Authoring_project (Host_project (root %s) (project chatml.project.json)
               (request (Entry (name main) (environment ()))))))
     (target One_off_v1)
     (principals (((principal_id Embedded_operator) (authentication_kind embedded.local)))))
    ((source (Document_project
       (origin (Host_document (root %s) (member attached.chatmd)))
       (script_id attached)
       (authored_project ((project chatml.project.json) (environment ())))))
     (target One_off_v1)
     (principals (((principal_id Embedded_operator) (authentication_kind embedded.local)))))))
  (capacity %s) (model Disabled) (approvals Disabled) (repl Disabled) (portable true)))
(developer_scopes (developer.check))|}
    root
    root
    root
    root
    root
    root
    root
    root
    (Capacity.sexp_of_t Capacity.standard_v1 |> Sexp.to_string_mach)
;;

let project =
  {|{"schema_version":1,"namespace":"office","source_dirs":["src"],
  "default_environment":"office","environments":{"office":{"modules":{"Helpers":"self.Helpers"}},
  "alternate":{"modules":{"Helpers":"self.Helpers"}}},
  "entries":{"main":{"source":"src/main.chatml","target":"one_off_v1"}}}|}
;;

let unexpected_host () = failwith "invalid Developer policy opened a desktop host"

let run_check ?app ~domain_mgr ~clock ~mono ~workspace runtime connection initialized =
  let authoring = C.Authoring.create connection |> get in
  let roots = (C.Authoring.roots authoring |> get).roots in
  let root =
    match roots with
    | [ root ] -> root
    | _ -> failwith "expected just the policy-granted authoring root"
  in
  let escaped =
    A.Source_read.Host_read_request.create ~root:root.id ~member:"outside.chatml" |> get
  in
  (match C.Authoring.read_host_member authoring escaped with
   | Error failure ->
     require
       (P.Error.equal_code failure.code Permission_denied
        || (P.Error.equal_code failure.code Invalid_request
            && String.equal failure.message "authoring source unavailable"))
       "outside-root source returned an unrelated failure"
   | Ok _ -> failwith "outside-root source was disclosed through the symlink");
  let service = Testing.create connection |> get in
  require (Testing.can_submit service Check) "explicit policy did not authorize Check";
  require
    (not (Testing.can_submit service Fixture_run || Testing.can_submit service Live_run))
    "a Check-only policy exposed additional Studio execution";
  let capture_working_copy ~environment =
    Eio.Path.with_open_dir workspace (fun directory ->
      let files =
        Files.create directory ~max_bytes:262_144
        |> Result.map_error ~f:(fun error ->
          Error.create_s [%sexp (error : Files.Error.t)])
        |> Or_error.ok_exn
      in
      let manifest =
        Source.Portable_path.create "chatml.project.json" |> Or_error.ok_exn
      in
      let declaration = Saved.read_project files manifest |> Result.ok_or_failwith in
      let saved =
        Saved.capture files declaration ~entry:(Some "main") ~environment
        |> Result.ok_or_failwith
      in
      saved, declaration)
  in
  let saved, declaration = capture_working_copy ~environment:None in
  require (List.length (Saved.members saved) = 3) "the saved Project omitted a source";
  let helper = Eio.Path.(workspace / "src/helpers.chatml") in
  let original = Eio.Path.load helper in
  let write contents = Eio.Path.save ~create:(`Or_truncate 0o600) helper contents in
  write (original ^ "let changed = 1\n");
  Exn.protect
    ~finally:(fun () -> write original)
    ~f:(fun () ->
      match Studio_saved_project.prepare service ~root saved with
      | Error { code = Conflict; _ } -> ()
      | Error error -> raise_s [%sexp (error : P.Error.t)]
      | Ok capture ->
        Capture.close capture |> get;
        failwith "the changed helper was accepted into the saved Project");
  let capture = Studio_saved_project.prepare service ~root saved |> get in
  Exn.protect
    ~finally:(fun () -> Capture.close capture |> get)
    ~f:(fun () ->
      Testing_fixture.with_observation ~clock connection service (fun () ->
        Testing.submit service ~capture Check |> get;
        let link, receipt = Testing_fixture.await_receipt ~clock service Check in
        match Testing.Receipt_link.outcome link, P.Developer_receipt.value receipt with
        | Passed, Check Ready -> ()
        | _ -> failwith "the actual multi-file Developer Check did not pass"));
  let project =
    Studio_local_workspace.{ declaration; entry = Some "main"; environment = None }
  in
  Studio_analysis_probe.verify
    ~clock
    ~mono
    ~workspace
    runtime
    connection
    initialized
    ~root
    ~project
    saved;
  Option.iter app ~f:(fun app ->
    let alternate, _ = capture_working_copy ~environment:(Some "alternate") in
    let make_scope project saved =
      Studio_analysis_scope.Local_project
        { runtime; root; project; saved = (fun () -> Ok saved) }
    in
    let scope = make_scope project saved in
    let environment_scope =
      make_scope { project with environment = Some "alternate" } alternate
    in
    Studio_analysis_native_probe.verify
      app
      ~domain_mgr
      ~clock
      ~mono
      ~workspace
      ~scope
      ~environment_scope)
;;

let create_workspace_session connection ~key ~workspace_name ~prompt_name ~name =
  let prompt = C.Catalog.resolve_prompt connection ~name:prompt_name |> get in
  let workspace = C.Catalog.resolve_workspace connection ~name:workspace_name |> get in
  let spec =
    P.Session.Spec.create
      ~execution_host:Embedded
      ~prompt:(Catalog prompt.id)
      ~workspace:(Configured workspace.id)
      ~liveness:Process_bound
      ~persistence:Durable
      ~display_name:name
      ~start_immediately:false
      ~labels:[]
      ()
    |> get
  in
  let request =
    P.Session.Create_request.
      { spec
      ; requested_mode = None
      ; subscribe = false
      ; idempotency_key = P.Idempotency_key.of_string key |> get
      }
  in
  match C.Connection.request connection (Session_create request) |> get with
  | Session_create result -> result.session
  | _ -> failwith "the desktop-owned runtime returned a different creation method"
;;

let check_retained_studio_record () =
  let module Draft = Studio_draft_record in
  let module Document = Gpuio.Editor_document in
  let module Selection = Gpuio.Text_input.Selection in
  let saved = "original\r\n" in
  let body = "é😀\r\nselected" in
  let contents = Document.Contents.of_string body |> Or_error.ok_exn in
  let backing = "local-v1:synthetic" in
  let selection =
    Selection.create ~anchor:(String.length body) ~head:2 |> Or_error.ok_exn
  in
  let round_trip =
    Draft.create ~backing ~saved ~draft:contents ~selection
    |> Result.map ~f:Draft.encode
    |> Result.bind ~f:Draft.decode
  in
  require
    (match round_trip with
     | Ok draft ->
       String.equal saved (Draft.saved draft)
       && Document.Contents.equal contents (Draft.draft draft)
       && Selection.equal selection (Draft.selection draft)
     | Error _ -> false)
    "the retained Studio draft lost exact bytes or directed Unicode selection";
  List.iter [ 3; 7 ] ~f:(fun head ->
    let selection =
      Selection.create ~anchor:(String.length body) ~head |> Or_error.ok_exn
    in
    require
      (Result.is_error (Draft.create ~backing ~saved ~draft:contents ~selection))
      "retained Studio selection split a UTF-8 scalar or CRLF")
;;

let check_retained_studio_lineage env fixture =
  let module Draft = Studio_draft_record in
  let module Recovery = Studio_draft_recovery in
  let module Store = Desktop_draft_checkpoint in
  let module Files = Studio_workspace_files.Workspace_files in
  let path name = Eio.Path.(Eio.Stdenv.fs env / fixture / name) in
  let directory name = Eio.Path.mkdir ~perm:0o700 (path name) in
  let saved = "saved\r\n" in
  let create name = Eio.Path.save ~create:(`Exclusive 0o600) (path name) saved in
  directory "studio-draft-home";
  directory "studio-draft-copy";
  create "studio-draft-copy/original.chatmd";
  let member name placement : Recovery.member =
    { path = Source.Portable_path.create name |> Or_error.ok_exn; placement }
  in
  let original = member "original.chatmd" Editor in
  let sibling = member "separate.chatmd" Editor in
  let store =
    Store.create ~env ~home:(Some (Filename.concat fixture "studio-draft-home"))
  in
  Mirage_crypto_rng_unix.use_default ();
  let ok result = Result.ok result |> Option.value_exn in
  Eio.Path.with_open_dir (path "studio-draft-copy") (fun directory ->
    let files = ok (Files.create directory ~max_bytes:262_144) in
    let observe () = Files.observe files original.path in
    let disk = ok (observe ()) in
    let backing = Files.Observation.recovery_version disk |> Option.value_exn in
    let draft =
      Gpuio.Editor_document.Contents.of_string "unsaved edit" |> Or_error.ok_exn
    in
    let selection =
      Gpuio.Text_input.Selection.create ~anchor:12 ~head:0 |> Or_error.ok_exn
    in
    let record =
      Draft.create ~backing ~saved ~draft ~selection |> Result.ok_or_failwith
    in
    let current () = true in
    let folder () =
      Recovery.open_folder store files |> Result.ok_or_failwith |> Option.value_exn
    in
    let candidate member =
      Recovery.candidate (folder ()) member |> Result.ok_or_failwith
    in
    let lineage member = candidate member |> Option.value_exn |> Recovery.lineage in
    let prepare origin lineages action =
      Recovery.prepare_changes (folder ()) ~origin ~initial:None ~lineages action
      |> Result.ok_or_failwith
    in
    let apply origin lineages action =
      let review = ok (Store.review store) in
      let changes = prepare origin lineages action in
      ok (Store.apply ~review store changes ~still_current:current)
    in
    apply Local [] (`Keep [ original, record; sibling, record ]);
    let sibling_lineage = lineage sibling in
    let remains member = Option.is_some (candidate member) in
    let unchanged_sibling () = Recovery.equal_lineage sibling_lineage (lineage sibling) in
    let backup = { original with placement = Backup } in
    let pending_attach = candidate original |> Option.value_exn in
    require
      (Result.is_ok (Recovery.recheck pending_attach ~current))
      "current Studio draft was unavailable";
    apply Local [ lineage original ] (`Discard [ backup ]);
    require
      ((not (remains original))
       && (not (remains backup))
       && unchanged_sibling ()
       && Result.is_error (Recovery.recheck pending_attach ~current))
      "discarding a backed-up editor reopened its original checkpoint";
    let renamed = member "renamed.chatmd" Editor in
    apply Local [] (`Keep [ original, record ]);
    apply Local [ lineage original ] (`Keep [ renamed, record ]);
    require
      ((not (remains original)) && remains renamed && unchanged_sibling ())
      "keeping renamed edits left a second checkpoint under the original name";
    apply Local [ lineage renamed ] (`Keep [ backup, record ]);
    require
      ((not (remains renamed)) && remains backup && unchanged_sibling ())
      "keeping another draft retained the cleared editor's predecessor";
    apply Local [ lineage backup; sibling_lineage ] (`Discard [ backup; sibling ]);
    apply Local [] (`Keep [ original, record; sibling, record ]);
    let predecessor = lineage original in
    let reviewed_sibling = lineage sibling in
    let reviewed = [ predecessor; reviewed_sibling ] in
    let stale_review = ok (Store.review store) in
    let discard = prepare Local reviewed (`Discard [ original; sibling ]) in
    apply Local [ predecessor ] (`Keep [ original, record ]);
    let successor = lineage original in
    require
      ((not (Recovery.equal_lineage predecessor successor))
       && (match
             Store.apply ~review:stale_review store discard ~still_current:current
           with
           | Error Changed -> true
           | _ -> false)
       && Recovery.equal_lineage successor (lineage original)
       && Recovery.equal_lineage reviewed_sibling (lineage sibling))
      "a concurrent Studio replacement accepted the earlier Discard review";
    require
      (Result.is_error
         (Recovery.prepare_changes
            (folder ())
            ~origin:Local
            ~initial:None
            ~lineages:[ predecessor ]
            (`Keep [ original, record ])))
      "Keep replaced a newer Studio checkpoint";
    apply Local reviewed (`Discard [ original; sibling ]);
    require
      (Recovery.equal_lineage successor (lineage original) && not (remains sibling))
      "Discard removed the replacement or kept the matching Studio checkpoint";
    apply Local [ successor ] (`Discard [ original ]);
    apply Local [ successor ] (`Discard [ original ]);
    require (not (remains original)) "Discard brought back an absent Studio checkpoint";
    let digest = Chatml_source.Digest.of_contents "synthetic scope" ~checkpoint:ignore in
    let named : Recovery.origin =
      Named
        { profile = digest
        ; server = P.Id.Server.create ()
        ; root = digest
        ; project = (member "chatml.project.json" Editor).path
        ; selection =
            P.Authoring.Context.Selection.create ~target:Library ~environment:None |> get
        ; inventory = digest
        }
    in
    apply named [] (`Keep [ original, record ]);
    let named_lineage = lineage original in
    let stale = ok (Store.review store) in
    apply Local [] (`Discard [ original ]);
    apply Local [ successor ] (`Discard [ original ]);
    require
      (Recovery.equal_lineage named_lineage (lineage original)
       && Option.equal Recovery.equal_origin (Recovery.origin (folder ())) (Some named)
       &&
       match
         Store.apply
           ~review:stale
           store
           [ Store.Discard
               { key = named_lineage.key; previous = Some named_lineage.revision }
           ]
           ~still_current:current
       with
       | Error Changed -> true
       | _ -> false)
      "discarding a local edit touched a named checkpoint or left a prior review valid";
    let check_backing () =
      Studio_draft_restore.verify_backing disk ~observe:(fun () ->
        Result.map_error (observe ()) ~f:(fun _ -> "fixture observation failed"))
    in
    require (Result.is_ok (check_backing ())) "unchanged draft backing was unrecognized";
    Eio.Path.rename
      (path "studio-draft-copy/original.chatmd")
      (path "studio-draft-copy/previous.chatmd");
    create "studio-draft-copy/original.chatmd";
    require
      (Result.is_error (check_backing ()))
      "recovery admitted new backing with the same bytes")
;;

let verify ?app env root =
  check_retained_studio_record ();
  let home = Filename.concat root "home" in
  require
    (Option.equal String.equal (Sys.getenv "HOME") (Some home))
    "set HOME to the private fixture home";
  check_retained_studio_lineage env root;
  let path name = Filename.concat root name in
  let file name = Eio.Path.(Eio.Stdenv.fs env / path name) in
  let save name text = Eio.Path.save ~create:(`Exclusive 0o600) (file name) text in
  List.iter
    [ "design"; "operations"; "operations/src"; "operations/outbox" ]
    ~f:(fun name -> Eio.Path.mkdir ~perm:0o700 (file name));
  let prompt = "<developer>Retain the selected office session.</developer>\n" in
  save "design/notes.chatmd" prompt;
  save "operations/report.chatmd" prompt;
  save
    "operations/attached.chatmd"
    (String.concat
       ~sep:"\r\n"
       [ "<user>é 😀 before the declaration</user>"
       ; {|<script id="review-source" language="chatml" kind="tool" project="chatml.project.json" environment="alternate">|}
       ; "let decode thing = thing"
       ; {|let main input = Task.pure(`String(decode("ready")))|}
       ; "</script>"
       ; {|<script id="attached" language="chatml" kind="tool" src="attachment.chatml" project="chatml.project.json"/>|}
       ; {|<script id="cataloged" language="chatml" kind="tool" src="src/main.chatml" project="chatml.project.json"/>|}
       ]);
  save
    "operations/attachment.chatml"
    "(* é 😀 *)\r\nlet main input = Task.pure(`String(Helpers.normalize(input)))\r\n";
  save "design/private.chatml" "let confidential = 42\n";
  save "operations/outstanding.chatml" "let available = 1\n";
  Eio.Path.symlink ~link_to:"../design/private.chatml" (file "operations/outside.chatml");
  save "operations/chatml.project.json" project;
  save
    "operations/src/helpers.chatml"
    "let label = \"approved office project\"\n\
     let normalize : json -> string = fun input -> Json.stringify(input)\n";
  save "operations/src/main.chatml" "let main input = Task.pure(`String(Helpers.label))\n";
  save
    "catalog.sexp"
    {|(workspaces (((id operations) (source (physical ./operations)) (access shared_write))))
      (prompts (((id operations.report) (path ./operations/report.chatmd)
                  (allowed_workspaces (operations)) (permission_profile embedded.interactive))))|};
  let policy_with_profile id =
    policy ~root:(path "operations")
    ^ sprintf
        "\n\
         (permission_profiles (((id %s) (tool_default deny) (manifest_authorization \
         require_grant))))\n"
        id
  in
  let good_policy = policy_with_profile "office.interactive" in
  save "policy.sexp" good_policy;
  save "check-only-policy.sexp" (policy ~root:(path "operations"));
  save "invalid-policy.sexp" (good_policy ^ "\n(server ())\n");
  save "conflicting-policy.sexp" (policy_with_profile "embedded.interactive");
  let source =
    Local_host.Source.create
      ~env
      ~workspace:(path "design")
      ~prompt_file:(path "design/notes.chatmd")
    |> Result.ok_or_failwith
  in
  let startup = Local_host.{ catalog_path = None; developer_policy_path = None } in
  let open_ startup f = Local_host.with_open ~env startup source ~f in
  let scope (proof : P.Initialize.Response.t) scope =
    P.Principal.has_scope proof.principal scope
  in
  let same_identity (server, principal) (proof : P.Initialize.Response.t) =
    P.Id.Server.equal server proof.server_id
    && P.Id.Principal.equal principal proof.principal.id
    && String.equal proof.principal.authentication_kind "embedded.local"
  in
  let default_identity, default_session =
    open_ startup (fun host ->
      with_studio host (fun connection proof ->
        require (not (scope proof Developer_check)) "ordinary launch granted Check";
        let legacy =
          create_workspace_session
            connection
            ~key:"office-design-retained"
            ~workspace_name:"embedded.workspace"
            ~prompt_name:"embedded.prompt"
            ~name:"Design meeting notes"
        in
        Ok ((proof.server_id, proof.principal.id), legacy)))
    |> get
  in
  let original_expected host =
    let original =
      (Local_host.sessions host |> get).items
      |> List.find_exn ~f:(fun row ->
        P.Id.Session.equal row.session.id default_session.id)
    in
    original.expected
  in
  let open_original host ~key =
    let runtime = Local_host.runtime host in
    Runtime.select_retained runtime (original_expected host) |> get;
    let connection, initialized_as =
      Runtime.connect runtime ~max_inbound_event_bytes:None
      |> Result.map_error ~f:(function Unavailable error | Authority_changed error ->
          error)
      |> get
    in
    Exn.protect
      ~finally:(fun () -> Eio.Cancel.protect (fun () -> C.Connection.close connection))
      ~f:(fun () ->
        let attached =
          C.Connection.attach_session
            connection
            ~initialized_as
            { session_id = default_session.id
            ; requested_mode = Read_write
            ; subscribe = false
            ; after_sequence = None
            ; history_budget = None
            ; reclaim_token = None
            ; idempotency_key = P.Idempotency_key.of_string key |> get
            }
          |> get
        in
        require
          (P.Id.Session.equal attached.attachment.session_id default_session.id)
          "policy-only launch attached to a different session")
  in
  let check_studio host =
    with_studio host (fun connection proof ->
      require
        (same_identity default_identity proof)
        "policy-only launch changed the durable operator identity";
      let service = Testing.create connection |> get in
      require
        (scope proof Developer_check && Testing.can_submit service Check)
        "policy-only launch did not authorize Studio Check";
      Ok ())
  in
  let developer_policy_path = Some (path "policy.sexp") in
  open_ { startup with developer_policy_path } (fun host ->
    (match Runtime.select_retained (Local_host.runtime host) (original_expected host) with
     | Error error when P.Error.equal_code error.code Configuration_invalid ->
       require
         (String.is_substring
            error.message
            ~substring:"pinned permission profile revision is unavailable."
          && String.is_substring
               error.message
               ~substring:"original authorized permission profile"
          && String.is_substring error.message ~substring:"choose another session.")
         "profile replacement did not explain the exact missing pin"
     | Error error -> raise_s [%sexp (error : P.Error.t)]
     | Ok () -> failwith "standalone replacement restored a removed permission profile");
    check_studio host)
  |> get;
  open_
    { startup with developer_policy_path = Some (path "check-only-policy.sexp") }
    (fun host ->
       open_original host ~key:"original-under-check-only";
       check_studio host)
  |> get;
  let startup = { startup with catalog_path = Some (path "catalog.sexp") } in
  let configured = { startup with developer_policy_path } in
  let invalid =
    { startup with developer_policy_path = Some (path "invalid-policy.sexp") }
  in
  let policy_session =
    open_ configured (fun host ->
      open_original host ~key:"original-under-catalog-profile";
      with_studio host (fun connection proof ->
        require
          (same_identity default_identity proof)
          "configured launch changed the durable operator identity";
        let profile name =
          (C.Catalog.resolve_prompt connection ~name |> get).permission_profile
        in
        require
          (String.equal (profile "embedded.prompt") "office.interactive"
           && String.equal (profile "operations.report") "embedded.interactive")
          "the prompt profile override was applied outside the generated prompt";
        let session =
          create_workspace_session
            connection
            ~key:"office-operations-retained"
            ~workspace_name:"operations"
            ~prompt_name:"operations.report"
            ~name:"Quarterly operations review"
        in
        run_check
          ?app
          ~domain_mgr:(Eio.Stdenv.domain_mgr env)
          ~clock:(Eio.Stdenv.clock env)
          ~mono:(Eio.Stdenv.mono_clock env)
          ~workspace:(file "operations")
          (Local_host.runtime host)
          connection
          proof;
        Ok session))
    |> get
  in
  (match open_ invalid (fun _ -> unexpected_host ()) with
   | Error error when P.Error.equal_code error.code Configuration_invalid ->
     require
       (String.is_substring error.message ~substring:"unknown field server. Remove"
        && not (String.is_substring error.message ~substring:".."))
       "the policy error did not separate its diagnosis and remediation"
   | Error error -> raise_s [%sexp (error : P.Error.t)]
   | Ok _ -> unexpected_host ());
  let require_regular_file startup =
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 3.0 (fun () ->
      match open_ startup (fun _ -> unexpected_host ()) with
      | Error error
        when P.Error.equal_code error.code Configuration_invalid
             && String.is_substring error.message ~substring:"readable regular file" -> ()
      | Error error -> raise_s [%sexp (error : P.Error.t)]
      | Ok _ -> unexpected_host ())
  in
  require_regular_file { startup with developer_policy_path = Some (path "operations") };
  let catalog_fifo = path "catalog.fifo" in
  Caml_unix.mkfifo catalog_fifo 0o600;
  require_regular_file { startup with catalog_path = Some catalog_fifo };
  let collision =
    { startup with developer_policy_path = Some (path "conflicting-policy.sexp") }
  in
  (match open_ collision (fun _ -> unexpected_host ()) with
   | Error error ->
     require
       (String.is_substring
          error.message
          ~substring:"Give the policy profile a distinct ID")
       "the profile collision did not identify the recovery"
   | Ok _ -> unexpected_host ());
  open_ startup (fun host ->
    let sessions = Local_host.sessions host |> get in
    require
      (List.exists sessions.items ~f:(fun row ->
         P.Id.Session.equal row.session.id default_session.id))
      "the legacy session disappeared while configuring Studio";
    let original =
      List.find_exn sessions.items ~f:(fun row ->
        P.Id.Session.equal row.session.id policy_session.id)
    in
    require
      (Option.equal
         P.Id.Prompt_revision.equal
         original.session.prompt_revision
         policy_session.prompt_revision
       && Option.is_some original.session.prompt_revision
       && Option.equal
            P.Id.Workspace_instance.equal
            original.session.workspace_instance
            policy_session.workspace_instance)
      "reopening after policy failure changed the saved source or workspace";
    with_studio host (fun _ proof ->
      require
        (not (scope proof Developer_check))
        "the catalog or retained session enabled Check";
      require
        (same_identity default_identity proof)
        "reopening after policy failure changed the durable operator identity";
      Ok ()))
  |> get;
  Eio.Flow.copy_string
    "Default denied Check. Changed helper refused, exact saved Project checked. \
     Outside-root read and additional methods denied. Durable catalog session and \
     operator survived policy failure and reopen. Check-only and explicitly retained \
     catalog profile opened the original session. Standalone profile replacement refused \
     the unavailable pin.\n"
    (Eio.Stdenv.stdout env)
;;

let () =
  match Sys.get_argv () with
  | [| _; root |] when Filename.is_absolute root ->
    Eio_main.run (fun env -> verify env root)
  | [| _; "--native-delay"; root |] when Filename.is_absolute root ->
    let module App = Gpuio_eio.App in
    App.run ~exit_on_last_window:false (fun env app ->
      Gpuio_eio.Scope.start
        (App.scope app)
        ~f:(fun () -> verify ~app env root)
        ~on_result:(fun result ->
          Bonsai.Effect.of_thunk (fun () ->
            App.shutdown app;
            Or_error.ok_exn result))
      |> Or_error.ok_exn
      |> ignore)
  | _ ->
    failwith
      "usage: local_policy_acceptance.exe [--native-delay] ABSOLUTE_PRIVATE_FIXTURE_ROOT"
;;
