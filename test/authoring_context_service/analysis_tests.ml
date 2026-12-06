open! Core
module P = Agent_protocol
module A = P.Authoring.Analysis
module Q = A.Query
module Core_owner = Agent_server.Authoring_context_service
module Testing = Agent_server.Authoring_context_service.For_testing
module Analyze = Core_owner.Semantic
module Sources = Agent_server.Authoring_source_host
module Selection = Core_owner.Semantic.Script_selection
module Build = Chatml_project_build
module Captured = Chatml_source
module Ledger = Chatml_authoring_context
module Assistance_wire = P.Authoring_assistance.Assistance

let%test_unit "compiler admission errors retain resource, selection and internal truth" =
  let module C = Chatml_compilation in
  let policy code =
    C.Analysis_error.Policy { C.code; message = "not a wire message"; diagnostic = None }
  in
  let cases =
    [ policy "chatml.source_limit", `Resource
    ; policy "chatml.entry_mismatch", `Selection
    ; policy "chatml.compiler_failed", `Internal
    ; C.Analysis_error.Analysis Chatml_semantics.Error.Work_limit, `Resource
    ; C.Analysis_error.Analysis Chatml_semantics.Error.Incompatible_contract, `Selection
    ; C.Analysis_error.Analysis Chatml_semantics.Error.Invalid_cursor, `Invalid
    ]
  in
  List.iter cases ~f:(fun (error, expected) ->
    match Testing.classify_compilation_error error, expected with
    | `Resource, `Resource
    | `Selection, `Selection
    | `Internal, `Internal
    | `Invalid, `Invalid -> ()
    | _ -> failwith "semantic admission error lost its category")
;;

let query_limits () =
  Analyze.Query_limits.create
    ~max_host_work_steps:100_000
    ~projection:
      (Chatml_authoring_query.Limits.create
         ~max_items:32
         ~max_member_depth:4
         ~max_member_edges:128
         ~max_label_bytes:4096
         ~max_work_steps:100_000
         ~type_display:
           (Chatml_type_display.Limits.create
              ~max_nodes:512
              ~max_edges:1024
              ~max_depth:16
              ~max_work_steps:100_000
              ~max_text_bytes:1024
              ~max_output_bytes:4096
            |> Or_error.ok_exn)
       |> Or_error.ok_exn)
  |> Or_error.ok_exn
;;

let ok = function
  | Ok value -> value
  | Error _ -> failwith "unexpected Analyze fixture failure"
;;

let%test_unit "failed syntax projection stops at first omitted site" =
  let collect ~max_sites units =
    let polls = ref 0 in
    let exceeded = Failure "traversed omitted syntax tail" in
    let result =
      Testing.syntax_prefix_for_testing ~max_sites units ~checkpoint:(fun () ->
        incr polls;
        if !polls > 20 then raise exceeded)
    in
    result, !polls
  in
  let long_tail = [ [ 0; 1; 2 ]; []; [ 3; 4; 5 ]; List.init 20_000 ~f:Fn.id ] in
  let (prefix, truncated), polls = collect ~max_sites:4 long_tail in
  [%test_eq: int list] prefix [ 0; 1; 2; 3 ];
  [%test_eq: bool] truncated true;
  assert (polls < 20);
  let (all, truncated), _ = collect ~max_sites:6 [ [ 0; 1; 2 ]; []; [ 3; 4; 5 ] ] in
  [%test_eq: int list] all [ 0; 1; 2; 3; 4; 5 ];
  [%test_eq: bool] truncated false
;;

let project_build_limits () =
  Chatml_project_build.Limits.create
    ~max_work_steps:1_000_000
    ~max_input_bytes:(Some 64_000)
    ~document:Document_schema.Limits.default
  |> Or_error.ok_exn
;;

let analysis_limits () =
  Analyze.Limits.create
    ~max_document_bundle_files:4
    ~max_document_bundle_bytes:2048
    ~max_parser_work_steps:100_000
    ~max_diagnostic_work_steps:100_000
    ~max_selection_rows:32
    ~max_retained_selection_source_bytes:(16 * 1024 * 1024)
    ~max_retained_selection_input_bytes:(16 * 1024 * 1024)
    ~max_selection_work_steps:1_000_000
  |> Or_error.ok_exn
;;

let prefix_limits () =
  Analyze.Prefix_limits.create
    ~max_document_bundle_files:4
    ~max_document_bundle_bytes:2048
    ~max_parser_work_steps:100_000
    ~max_host_work_steps:100_000
  |> Or_error.ok_exn
;;

let analyzer ?(script_selection = None) owner env =
  Analyze.create
    ~owner
    ~env
    ~document_dir:(Eio.Stdenv.cwd env)
    ~script_selection
    ~project_metadata:None
    ~project_build_limits:(project_build_limits ())
    ~limits:(analysis_limits ())
    ~query_limits:(query_limits ())
    ~prefix_limits:(prefix_limits ())
;;

let selected_build
      ?contract
      ?(check_identity_boundary = false)
      ?(replace = fun _ -> None)
      body
  =
  let module Fixtures = Chatml_project_build_tests.Fixtures in
  let module Support = Chatml_project_build_tests.Support in
  let fixture = Fixtures.make ?contract () in
  let base = Fixtures.compose fixture |> ok in
  let sources =
    Chatml_prepared_program.sources (Build.prepared base)
    |> List.map ~f:(fun source ->
      let id = Captured.id source in
      let contents =
        if Captured.Id.equal id (Captured.id (Fixtures.main fixture))
        then Some body
        else replace id
      in
      match contents with
      | None -> source
      | Some contents ->
        Captured.create
          id
          ~contents
          ~expected_digest:None
          ~max_bytes:None
          ~checkpoint:ignore
        |> Or_error.ok_exn)
  in
  let build =
    Build.Effective.recompose
      base
      ~sources
      ~lock_id:(Support.id ~namespace:"root" "analyze-script.lock.json")
      ~contract:(Fixtures.contract fixture)
      ~limits:(Support.limits ())
      ~checkpoint:ignore
    |> ok
  in
  if check_identity_boundary
  then (
    let allocation = ref 0 in
    ignore
      (Chatml.Chatml_compiler_contract.input_bytes
         (Fixtures.contract fixture)
         ~checkpoint:ignore
         ~allocate:(fun bytes -> allocation := !allocation + bytes)
       : int);
    assert (!allocation > 1);
    let limits =
      Selection.Limits.create
        ~max_identity_bytes:(!allocation - 1)
        ~max_work_steps:1_000_000
      |> Or_error.ok_exn
    in
    match
      Selection.Selected.admit
        ~build
        ~contract:(Fixtures.contract fixture)
        ~limits
        ~checkpoint:ignore
    with
    | Error Selection.Error.Identity_limit -> ()
    | Ok _ | Error _ -> failwith "undersized actual contract admission passed");
  let selected =
    Selection.Selected.admit
      ~build
      ~contract:(Fixtures.contract fixture)
      ~limits:
        (Selection.Limits.create
           ~max_identity_bytes:(16 * 1024 * 1024)
           ~max_work_steps:1_000_000
         |> Or_error.ok_exn)
      ~checkpoint:ignore
    |> ok
  in
  build, selected
;;

let%expect_test "only a negotiated, exact miss of one configured export offers a repair" =
  let analyze ~feature ?replace body =
    let _, selected = selected_build ?replace body in
    let selection =
      Selection.Policy.create
        ~select_script:
          (fun
            ~original_actor:_ ~actor:_ ~current:_ ~parsed:_ ~declaration:_ ~metadata:_ ->
          Some selected)
    in
    let contents =
      sprintf {|<script id="s" language="chatml" kind="tool">%s</script>|} body
    in
    Foundation_tests.with_supplied_owner
      ~contents
      ~result_bytes:65536
      ~extra_features:
        (if feature then [ P.Authoring.Features.diagnostic_repairs ] else [])
      ~analysis_policy:
        (Service_tests.analysis_policy
           ~compilation:
             { Chatml_compilation.wall_seconds = 10.; max_source_bytes = 512 * 1024 }
           ())
      (fun owner actor connection expected env ->
         let semantic = analyzer ~script_selection:(Some selection) owner env in
         let request =
           A.Analyze.Request.create
             ~context:expected
             ~target:(A.Target.selected_script "s" |> ok)
           |> ok
         in
         let result = Analyze.analyze semantic ~actor ~connection request |> ok in
         contents, A.Analyze.to_json result |> A.Analyze.of_json |> ok)
  in
  let inspect (contents, result) =
    match result with
    | A.Analyze.Failed { diagnostics = [ diagnostic ]; _ } ->
      (match A.Diagnostic.repair diagnostic with
       | None -> print_endline "diagnostic only"
       | Some repair ->
         let range = A.Diagnostic.Repair.range repair in
         let source = A.Byte_range.source range in
         let start = A.Byte_range.start_byte range in
         let stop = A.Byte_range.end_byte range in
         let replacement = A.Diagnostic.Repair.replacement repair in
         printf
           "%s: %s → %s\n"
           (Captured.Id.relative_path (P.Authoring.Source.id source))
           (String.sub contents ~pos:start ~len:(stop - start))
           replacement)
    | A.Analyze.Complete { diagnostics = []; _ } -> print_endline "checked clean"
    | _ -> failwith "unexpected configured export analysis result"
  in
  let typo = "let main input = let ignored = Imported.valu in Task.pure(input)" in
  inspect (analyze ~feature:true typo);
  inspect (analyze ~feature:false typo);
  let replace id =
    match Captured.Id.package_namespace id, Captured.Id.relative_path id with
    | "lib", "src/util.chatml" -> Some "let value = 1;; let valud = 2"
    | "lib", "src/util.chatmli" -> Some "val value : int;; val valud : int"
    | _ -> None
  in
  inspect (analyze ~feature:true ~replace typo);
  inspect
    (analyze
       ~feature:true
       "let main input = let row = { value = 1 } in let ignored = row.valu in \
        Task.pure(input)");
  inspect
    (analyze
       ~feature:true
       "let main input = let ignored = Imported.value in Task.pure(input)");
  [%expect
    {|
    draft.chatmd: valu → value
    diagnostic only
    diagnostic only
    diagnostic only
    checked clean
    |}]
;;

let%expect_test "Initialize negotiates navigation and preserves checked site provenance" =
  let module Support = Agent_server_test_support in
  let module Daemon = Agent_server.Daemon in
  let module Policy = Agent_server.Authoring_installation.Host_policy in
  let module Client = Agent_client.Authoring in
  let module Features = P.Authoring.Features in
  let compiled =
    {|let main input = let marker = "😀" in let ignored = Imported.value in Task.pure(input)|}
  in
  let authored =
    String.substr_replace_first compiled ~pattern:"main input" ~with_:"main inRAW|put|RAW"
  in
  let contents =
    sprintf
      "<user>Authoring fixture.</user>\r\n\
       <script id=\"s\" language=\"chatml\" kind=\"tool\">%s</script>"
      authored
  in
  let _, selected = selected_build compiled in
  let allowed = ref true in
  let after_query_borrow = ref Fn.id in
  let selection =
    Selection.Policy.create
      ~select_script:
        (fun
          ~original_actor:_ ~actor:_ ~current:_ ~parsed:_ ~declaration:_ ~metadata:_ ->
        !after_query_borrow ();
        Option.some_if !allowed selected)
  in
  let semantic_extensions =
    [ Features.binding_navigation
    ; Features.diagnostic_repairs
    ; Features.authored_type_at
    ; Features.configured_exports
    ]
  in
  let core_and_semantic = [ Features.core; Features.semantic ] in
  let initialize connection ~features ~expected =
    let initialized =
      Agent_client.Session_handle.initialize_with_features
        connection
        ~implementation_name:"authoring-navigation-test"
        ~implementation_version:"1"
        ~features
      |> Support.protocol_ok
    in
    let has_feature = List.mem initialized.enabled_features ~equal:String.equal in
    [%test_eq: string list]
      (List.filter (core_and_semantic @ semantic_extensions) ~f:has_feature)
      expected
  in
  let qualify_first_use connection client ~dispatch_current ~analyze_disjoint ~selected =
    let document body =
      sprintf "<script id=\"s\" language=\"chatml\" kind=\"tool\">%s\n</script>" body
    in
    let source_and_context context =
      let source =
        match P.Authoring.Context.basis context with
        | Document { source; _ } -> source
        | Project _ -> failwith "authoring fixture did not open the document"
      in
      source, P.Authoring.Context.Expected.of_view context
    in
    let target = A.Target.selected_script "s" |> Support.protocol_ok in
    let source, context =
      P.Authoring.Context.Open_request.create_supplied_document
        ~member:"draft.chatmd"
        ~default_environment:None
        ~contents:(document "let seed = 1;; let main input = Task.pure(input)")
      |> Support.protocol_ok
      |> Client.open_context client
      |> Support.protocol_ok
      |> source_and_context
    in
    (match
       A.Analyze.Request.create ~context ~target
       |> Support.protocol_ok
       |> Client.analyze client
       |> Support.protocol_ok
     with
     | Complete _ -> ()
     | _ -> failwith "first-use fixture did not retain a checked selected script");
    let version =
      P.Authoring.Document.Version_request.create
        ~context
        ~source_id:(P.Authoring.Source.id source)
      |> Support.protocol_ok
      |> Client.document_version client
      |> Support.protocol_ok
    in
    let replace expected ~next_editor_revision ~contents =
      P.Authoring.Document.Replace_request.create
        ~expected
        ~next_editor_revision
        ~contents
      |> Support.protocol_ok
      |> Client.replace_document client
      |> Support.protocol_ok
    in
    let prefix_request (draft : P.Authoring.Document.Result.t) contents member =
      let source, context = source_and_context draft.context in
      let caret =
        String.substr_index_exn contents ~pattern:member + String.length member
      in
      A.Prefix.Request.create ~context ~target ~source ~cursor_byte:caret
      |> Support.protocol_ok
    in
    let analyzed_draft draft contents member =
      prefix_request draft contents member
      |> Client.analyze_prefix client
      |> Support.protocol_ok
    in
    let contents = document "let seed = 1;; let main input = Imported." in
    let draft = replace version ~next_editor_revision:1 ~contents in
    let prefix = analyzed_draft draft contents "Imported." in
    let provisional =
      match prefix with
      | Provisional provisional -> provisional
      | Unavailable { reason; _ } ->
        failwith (Sexp.to_string_hum (A.Prefix.sexp_of_unavailable reason))
    in
    let native = A.Prefix.full_source provisional in
    let byte_offset = A.Prefix.cursor_byte provisional in
    let make_query ~source ~byte_offset =
      Q.Request.create
        ~evidence:(Provisional provisional)
        ~source
        ~byte_offset
        ~kind:Check_configured_exports
        ~max_items:1
    in
    let query_on_connection request =
      Agent_client.Connection.request_without_history
        connection
        (Authoring (Query request))
    in
    let expect_error code = function
      | Error { P.Error.code = actual; _ } -> [%test_eq: P.Error.code] actual code
      | Ok _ -> failwith "unexpected configured-export success"
    in
    expect_error
      Invalid_request
      (make_query ~source:native ~byte_offset:(byte_offset - 1));
    expect_error
      Invalid_request
      (make_query ~source:(A.Prefix.prefix_source provisional) ~byte_offset);
    let request =
      make_query ~source:native ~byte_offset
      |> Support.protocol_ok
      |> Q.Request.to_json
      |> Q.Request.of_json
      |> Support.protocol_ok
    in
    let checked_member request =
      let result =
        Client.query_semantics client request
        |> Support.protocol_ok
        |> Q.to_json
        |> Q.of_json
        |> Support.protocol_ok
      in
      assert (Q.Request.equal (Q.request result) request);
      match Q.payload result with
      | Configured_exports_result
          (Checked_members { items = [ member ]; truncated = false }) ->
        [%test_eq: string] member.name "value";
        [%test_eq: string] (Q.Display.text member.signature) "int";
        member
      | _ -> failwith "first use did not return the checked public import"
    in
    let next_contents = document "let answer = Imported.va" in
    if selected
    then (
      let member = checked_member request in
      let with_name name =
        Q.create
          ~request
          ~payload:
            (Configured_exports_result
               (Checked_members { items = [ { member with name } ]; truncated = false }))
      in
      List.iter [ "_"; "let"; "bad.name"; "bad\nname"; "@member"; "café" ] ~f:(fun name ->
        expect_error Invalid_request (with_name name));
      ignore (with_name "Upper_module" |> Support.protocol_ok : Q.t);
      Exn.protect
        ~finally:(fun () -> allowed := true)
        ~f:(fun () ->
          allowed := false;
          match Client.query_semantics client request with
          | Error error ->
            [%test_eq: P.Authoring.Failure.reason]
              (P.Authoring.Failure.classify error)
              Environment_unavailable
          | Ok _ -> failwith "revoked script selection disclosed exports");
      let next_draft =
        replace draft.version ~next_editor_revision:2 ~contents:next_contents
      in
      expect_error Conflict (Client.query_semantics client request);
      (match query_on_connection request with
       | Error error ->
         [%test_eq: P.Authoring.Failure.reason]
           (P.Authoring.Failure.classify error)
           Stale_context
       | Ok _ -> failwith "edited source reused its previous export query");
      (match analyzed_draft next_draft next_contents "Imported.va" with
       | Provisional provisional ->
         [%test_eq: int] (A.Prefix.end_byte provisional) 0;
         [%test_eq: int]
           (P.Authoring.Source.byte_length (A.Prefix.prefix_source provisional))
           0;
         let authored = A.Prefix.authored_request provisional |> Option.value_exn in
         [%test_eq: int]
           (A.Prefix.Authored_request.cursor_byte authored)
           (String.substr_index_exn next_contents ~pattern:"Imported.va" + 11);
         let request =
           Q.Request.create
             ~evidence:(Provisional provisional)
             ~source:(A.Prefix.full_source provisional)
             ~byte_offset:(A.Prefix.cursor_byte provisional)
             ~kind:Check_configured_exports
             ~max_items:1
           |> Support.protocol_ok
         in
         ignore (checked_member request : Q.configured_member);
         let replacement = ref None in
         (after_query_borrow
          := fun () ->
               after_query_borrow := Fn.id;
               let request = prefix_request next_draft next_contents "Imported.va" in
               (* Use the same initialized server lease while the first Client
                  holds its request lock. The daemon still checks authority. *)
               match
                 dispatch_current
                   (P.Command.Authoring (P.Authoring.Wire.Request.Prefix request))
                 |> Support.protocol_ok
               with
               | P.Public.Result.Non_history result ->
                 (match P.Public.Result.Non_history.value result with
                  | P.Method_result.Authoring (P.Authoring.Wire.Response.Prefix next) ->
                    replacement := Some next
                  | _ -> failwith "the second request returned a non-Prefix result")
               | _ -> failwith "Prefix exposed an unexpected public response");
         let superseded =
           Exn.protect
             ~finally:(fun () -> after_query_borrow := Fn.id)
             ~f:(fun () -> Client.query_semantics client request)
         in
         (match superseded with
          | Error error ->
            [%test_eq: P.Authoring.Failure.reason]
              (P.Authoring.Failure.classify error)
              Stale_context
          | Ok _ -> failwith "a newer prefix left its old provisional result available");
         let request =
           match Option.value_exn !replacement with
           | Provisional provisional ->
             Q.Request.create
               ~evidence:(Provisional provisional)
               ~source:(A.Prefix.full_source provisional)
               ~byte_offset:(A.Prefix.cursor_byte provisional)
               ~kind:Check_configured_exports
               ~max_items:1
             |> Support.protocol_ok
           | Unavailable _ -> failwith "the current draft could not publish a new prefix"
         in
         let member = checked_member request in
         let disjoint_finished = ref false in
         (after_query_borrow
          := fun () ->
               after_query_borrow := Fn.id;
               analyze_disjoint ();
               disjoint_finished := true);
         let overlapping =
           Exn.protect
             ~finally:(fun () -> after_query_borrow := Fn.id)
             ~f:(fun () -> Client.query_semantics client request)
         in
         assert !disjoint_finished;
         let observed = overlapping |> Support.protocol_ok |> Q.payload in
         (match observed with
          | Configured_exports_result
              (Checked_members { items = [ found ]; truncated = false }) ->
            [%test_eq: string] found.name member.name;
            [%test_eq: string]
              (Q.Display.text found.signature)
              (Q.Display.text member.signature)
          | _ -> failwith "disjoint diagnostics changed the checked members");
         ignore (checked_member request : Q.configured_member);
         print_endline
           "configured query survived disjoint analysis and rejected replaced evidence"
       | _ -> failwith "first-statement member fragment did not acquire an empty prefix");
      print_endline
        "first-use public exports were exact and invalidated by authority and edit")
    else (
      expect_error Incompatible_protocol (Client.query_semantics client request);
      expect_error Method_not_found (query_on_connection request);
      let next_draft =
        replace draft.version ~next_editor_revision:2 ~contents:next_contents
      in
      (match analyzed_draft next_draft next_contents "Imported.va" with
       | Unavailable { reason = Prefix_rejected _; _ } -> ()
       | _ -> failwith "unselected configured feature changed ordinary Prefix");
      print_endline
        "unselected configured exports were unavailable; checked prefix worked")
  in
  let qualify connection ~dispatch_current ~analyze_disjoint ~navigation_selected =
    let features =
      if navigation_selected
      then
        core_and_semantic
        @ [ Features.binding_navigation
          ; Features.diagnostic_repairs
          ; Features.authored_type_at
          ]
      else core_and_semantic @ [ Features.configured_exports ]
    in
    initialize connection ~features ~expected:features;
    let client = Client.create connection |> Support.protocol_ok in
    qualify_first_use
      connection
      client
      ~dispatch_current
      ~analyze_disjoint
      ~selected:(not navigation_selected);
    let context =
      P.Authoring.Context.Open_request.create_supplied_document
        ~member:"draft.chatmd"
        ~default_environment:None
        ~contents
      |> Support.protocol_ok
      |> Client.open_context client
      |> Support.protocol_ok
      |> P.Authoring.Context.Expected.of_view
    in
    let analysis =
      A.Analyze.Request.create
        ~context
        ~target:(A.Target.selected_script "s" |> Support.protocol_ok)
      |> Support.protocol_ok
    in
    let evidence, authored_source, compiled_source =
      match Client.analyze client analysis |> Support.protocol_ok with
      | Complete { capture; snapshot; validated_graph; _ } ->
        (match A.Capture.target capture with
         | Script_input target ->
           ( Q.Certified { capture; snapshot; validated_graph }
           , A.Target.document_source target
           , A.Target.selected_script_source target )
         | Project_input -> failwith "public Analyze lost its selected script")
      | _ -> failwith "public Analyze did not obtain checked evidence"
    in
    let query_request ~source ~byte_offset kind =
      Q.Request.create ~evidence ~source ~byte_offset ~kind ~max_items:1
      |> Support.protocol_ok
    in
    let authored_declaration pattern prefix =
      query_request
        ~source:authored_source
        ~byte_offset:(String.substr_index_exn contents ~pattern + String.length prefix)
        (Navigate { purpose = Declaration; coordinates = Authored_document; after = None })
    in
    let use_offset =
      String.substr_index_exn compiled ~pattern:"Task.pure(input)"
      + String.length "Task.pure("
    in
    (match
       query_request ~source:compiled_source ~byte_offset:use_offset Q.References
       |> Client.query_semantics client
       |> Support.protocol_ok
       |> Q.payload
     with
     | References_result (Available { items = [ reference ]; truncated = false }) ->
       let native = Q.Item.reference_selection reference |> A.Site.native in
       assert (P.Authoring.Source.equal (A.Byte_range.source native) compiled_source);
       [%test_eq: int * int]
         (A.Byte_range.start_byte native, A.Byte_range.end_byte native)
         (use_offset, use_offset + String.length "input")
     | _ -> failwith "legacy References lost the checked use");
    let parameter = authored_declaration "Task.pure(input)" "Task.pure(" in
    let authored_type byte_offset =
      query_request ~source:authored_source ~byte_offset Q.Authored_type_at
    in
    let emoji = String.substr_index_exn contents ~pattern:"😀" in
    if navigation_selected
    then (
      let one_destination = function
        | Q.Navigation_result (Navigation_page { items = [ site ]; next_cursor = None })
          -> site
        | _ -> failwith "Navigate did not return exactly one checked declaration"
      in
      let parameter =
        Client.query_semantics client parameter
        |> Support.protocol_ok
        |> Q.payload
        |> one_destination
      in
      let native = A.Site.native parameter in
      let start =
        String.substr_index_exn compiled ~pattern:"main input" + String.length "main "
      in
      assert (P.Authoring.Source.equal (A.Byte_range.source native) compiled_source);
      [%test_eq: int * int]
        (A.Byte_range.start_byte native, A.Byte_range.end_byte native)
        (start, start + String.length "input");
      (match A.Site.projection parameter with
       | Some (Approximate_declaration _) -> ()
       | _ -> failwith "discontinuous declaration lost its attribution");
      let imported = authored_declaration "Imported.value" "Imported." in
      let destination =
        Client.query_semantics client imported
        |> Support.protocol_ok
        |> Q.payload
        |> one_destination
        |> A.Site.native
      in
      let source = A.Byte_range.source destination in
      let id = P.Authoring.Source.id source in
      [%test_eq: string] (Captured.Id.package_namespace id) "lib";
      [%test_eq: string] (Captured.Id.relative_path id) "src/util.chatml";
      let implementation = "let value = 1" in
      let declaration_start = String.substr_index_exn implementation ~pattern:"value" in
      assert (
        Captured.Digest.equal
          (P.Authoring.Source.digest source)
          (Captured.Digest.of_contents implementation ~checkpoint:ignore));
      [%test_eq: int * int]
        (A.Byte_range.start_byte destination, A.Byte_range.end_byte destination)
        (declaration_start, declaration_start + String.length "value");
      let query_authored_type byte_offset =
        Client.query_semantics client (authored_type byte_offset)
      in
      (match query_authored_type emoji |> Support.protocol_ok |> Q.payload with
       | Type_result (Selected display) ->
         [%test_eq: string] (Q.Display.text display) "string"
       | _ -> failwith "authored type query lost the real Unicode string literal");
      let raw_delimiter = String.substr_index_exn contents ~pattern:"RAW|" in
      List.iter
        [ 0; raw_delimiter + 1 ]
        ~f:(fun byte_offset ->
          match query_authored_type byte_offset |> Support.protocol_ok |> Q.payload with
          | No_exact_authored_point -> ()
          | _ -> failwith "an unmapped ChatMD point acquired a compiled type");
      List.iter
        [ emoji + 1; String.substr_index_exn contents ~pattern:"\r\n" + 1 ]
        ~f:(fun byte_offset ->
          match query_authored_type byte_offset with
          | Error { code = Invalid_request; _ } -> ()
          | _ -> failwith "a split scalar or CRLF was accepted as an authored point");
      allowed := false;
      (match Client.query_semantics client imported with
       | Error error ->
         [%test_eq: P.Authoring.Failure.reason]
           (P.Authoring.Failure.classify error)
           Environment_unavailable
       | Ok _ -> failwith "revoked script navigation returned source evidence");
      (match query_authored_type emoji with
       | Error error ->
         [%test_eq: P.Authoring.Failure.reason]
           (P.Authoring.Failure.classify error)
           Environment_unavailable
       | Ok _ -> failwith "revoked authored type query returned checked evidence");
      print_endline "selected navigation preserved declarations and current authority")
    else (
      (* The typed client rejects this request locally when navigation was not
         selected. Send it through the initialized connection to test the server. *)
      List.iter
        [ parameter; authored_type emoji ]
        ~f:(fun request ->
          match
            Agent_client.Connection.request_without_history
              connection
              (Authoring (Query request))
          with
          | Error { code = Method_not_found; message; _ } ->
            [%test_eq: string] message "authoring method unavailable"
          | Error error -> raise_s [%sexp (error : P.Error.t)]
          | Ok _ -> failwith "an unselected semantic extension returned checked evidence");
      print_endline "unselected navigation was unavailable; References worked")
  in
  Eio_main.run (fun env ->
    let root = Support.temporary_root env in
    let directory = Eio.Path.(env#fs / root) in
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree directory)
      ~f:(fun () ->
        let prompt = "authoring.chatmd" in
        Eio.Path.save
          ~create:(`Exclusive 0o600)
          Eio.Path.(directory / prompt)
          "<developer>Authoring negotiation fixture.</developer>";
        let defaults = { Daemon.default_options with startup_mode = Operator_only } in
        let semantic =
          Policy.Semantic.create
            ~script_selection:(Some selection)
            ~project_metadata:None
            ~project_build_limits:(project_build_limits ())
            ~limits:(analysis_limits ())
            ~prefix_limits:(prefix_limits ())
            ~query_limits:(query_limits ())
            ~document_dir:directory
        in
        let authoring =
          Policy.basic_supplied ~initialize_limits:defaults.protocol_limits
          |> Support.protocol_ok
          |> Policy.with_semantic ~semantic
          |> Support.protocol_ok
        in
        Eio.Switch.run (fun sw ->
          let daemon =
            Daemon.start
              ~sw
              ~env
              ~config:(Support.config root root (Filename.concat root prompt))
              ~tool_dir:root
              ~home:root
              ~process_start_identity:None
              ~options:{ defaults with authoring = Some authoring }
              ()
            |> Support.protocol_ok
          in
          Exn.protect
            ~finally:(fun () -> Daemon.shutdown daemon |> Support.protocol_ok)
            ~f:(fun () ->
              let principal =
                Support.principal_with_scopes "pri_authoring_navigation" P.Scope.Set.empty
              in
              let actor = Operator_authorization.trusted_local principal in
              let with_connection f =
                let context =
                  Agent_server.Connection_context.create_authenticated
                    ~actor
                    ~connection_id:P.Id.Transaction.(create () |> to_string)
                    ~transport:In_memory
                    ~publish_notification:ignore
                    ~max_attachments:8
                in
                let dispatch command =
                  Agent_server.Dispatcher.dispatch_command
                    (Daemon.dispatcher daemon)
                    ~context
                    command
                in
                let connection =
                  Agent_client.In_memory.create
                    ~notifications:(Eio.Stream.create 8)
                    ~request:dispatch
                    ~close:(fun () -> Daemon.close_connection daemon context)
                in
                Exn.protect
                  ~finally:(fun () -> Agent_client.Connection.close connection)
                  ~f:(fun () -> f connection dispatch)
              in
              with_connection (fun connection _ ->
                initialize
                  connection
                  ~features:(Features.core :: semantic_extensions)
                  ~expected:[ Features.core ]);
              List.iter [ false; true ] ~f:(fun navigation_selected ->
                with_connection (fun connection dispatch_current ->
                  with_connection (fun background _ ->
                    initialize
                      background
                      ~features:core_and_semantic
                      ~expected:core_and_semantic;
                    let client = Client.create background |> Support.protocol_ok in
                    let context =
                      P.Authoring.Context.Open_request.create_supplied_document
                        ~member:"independent-diagnostics.chatmd"
                        ~default_environment:None
                        ~contents
                      |> Support.protocol_ok
                      |> Client.open_context client
                      |> Support.protocol_ok
                      |> P.Authoring.Context.Expected.of_view
                    in
                    let request =
                      A.Analyze.Request.create
                        ~context
                        ~target:(A.Target.selected_script "s" |> Support.protocol_ok)
                      |> Support.protocol_ok
                    in
                    let analyze_disjoint () =
                      match Client.analyze client request |> Support.protocol_ok with
                      | Complete _ -> ()
                      | _ ->
                        failwith
                          "independent diagnostics did not produce checked evidence"
                    in
                    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 20. (fun () ->
                      qualify
                        connection
                        ~dispatch_current
                        ~analyze_disjoint
                        ~navigation_selected))))))));
  [%expect
    {|
    configured query survived disjoint analysis and rejected replaced evidence
    first-use public exports were exact and invalidated by authority and edit
    unselected navigation was unavailable; References worked
    unselected configured exports were unavailable; checked prefix worked
    selected navigation preserved declarations and current authority
    |}]
;;

let selected_assistance owner selection =
  let module Assistance = Core_owner.Assistance in
  Assistance.create
    ~owner
    ~script_selection:(Some selection)
    ~project_metadata:None
    ~selected_tools:None
    ~project_build_limits:
      (Build.Limits.create
         ~max_work_steps:1_000_000
         ~max_input_bytes:(Some 64_000)
         ~document:Document_schema.Limits.default
       |> Or_error.ok_exn)
    ~limits:
      (Assistance.Limits.create
         ~protocol_limits:
           (P.Authoring.Limits.create
              ~max_sources:4
              ~max_source_bytes:1024
              ~max_context_source_bytes:4096
              ~max_request_bytes:4096
              ~max_result_bytes:65536
              ~max_path_candidates:16
            |> ok)
         ~max_scan_work_steps:1_000_000
         ~max_assistance_work_steps:1_000_000
         ~max_contract_identity_bytes:(16 * 1024 * 1024)
         ~max_contract_work_steps:1_000_000
         ~max_projection_work_steps:1_000_000
         ~max_parser_input_bytes:1024
         ~max_imported_inputs:4
         ~max_selected_tools:16
         ~max_tool_metadata_bytes:4096
       |> Or_error.ok_exn)
  |> ok
;;

let inspect_capture owner actor connection expected =
  let state =
    Testing.capture_state owner ~actor ~connection ~expected ~checkpoint:ignore |> ok
  in
  state.parsed, state.source_matches, state.complete_rows
;;

let%expect_test "supplied Analyze retains only authentic root syntax without Build" =
  let cases =
    [ ( "root-only"
      , {|<script id="s" language="chatml" kind="tool">let x = 1</script>|}
      , true )
    ; "missing import", {|<import src="missing.chatmd"/>|}, false
    ]
  in
  List.iter cases ~f:(fun (label, contents, should_capture) ->
    Foundation_tests.with_supplied_owner
      ~contents
      (fun owner actor connection expected env ->
         let request =
           A.Analyze.Request.create
             ~context:expected
             ~target:(A.Target.selected_script "s" |> ok)
           |> ok
         in
         let result =
           match Analyze.analyze (analyzer owner env) ~actor ~connection request with
           | Ok result -> result
           | Error error ->
             let protocol = Core_owner.Error.to_protocol error in
             failwith ("Analyze error: " ^ P.Error.code_to_string protocol.code)
         in
         let reason =
           match result with
           | A.Analyze.Unavailable { reason; _ } -> reason
           | Complete _ | Failed _ -> failwith "unselected script became certified"
         in
         let capture, source_matches, rows =
           inspect_capture owner actor connection expected
         in
         [%test_eq: bool] capture should_capture;
         [%test_eq: int] rows 0;
         print_s
           [%sexp
             (label : string)
           , (reason : A.Analyze.unavailable)
           , (capture : bool)
           , (source_matches : bool)
           , (rows : int)]));
  [%expect
    {|
      (root-only No_validated_project true true 0)
      ("missing import" Incomplete_or_malformed_document false false 0) |}]
;;

let%expect_test "selected supplied script publishes certified or same-run failed facts" =
  let module Contract = Chatml.Chatml_compiler_contract in
  let module Checked = Assistance_wire.Checked_template in
  let tool_body = {|let run ctx input = Task.pure(`Complete(input))|} in
  let moderator_body =
    {|let initial_state = 0
let on_event ctx state event = Task.pure(state)|}
  in
  let native_contract =
    Contract.for_static_surface
      (Chatml.Chatml_static_surface.of_runtime_surface
         Chatml.Chatml_builtin_surface.empty
         ~checkpoint:ignore)
      ~required_bindings:[]
  in
  List.iter
    [ "valid-default", "let main input = Task.pure(input)", None, None, false, None
    ; ( "valid"
      , "let main input = Task.pure(input)"
      , None
      , None
      , true
      , Some Checked.One_off_v1 )
    ; ( "edited"
      , "let main input = Task.pure(input)"
      , Some "let main = 0"
      , None
      , true
      , Some Checked.One_off_v1 )
    ; ( "invalid"
      , "let x = 1;; let broken = true + 1"
      , None
      , None
      , true
      , Some Checked.One_off_v1 )
    ; "native", "let main = 1", None, Some native_contract, true, None
    ; ( "tool"
      , tool_body
      , None
      , Some (Contract.for_target Tool_v1 ~checkpoint:ignore)
      , true
      , Some Checked.Tool_v1 )
    ; ( "developer"
      , tool_body
      , None
      , Some (Contract.for_target Developer_tool_v1 ~checkpoint:ignore)
      , true
      , Some Checked.Developer_tool_v1 )
    ; ( "moderator"
      , moderator_body
      , None
      , Some (Contract.for_target Moderator_v1 ~checkpoint:ignore)
      , true
      , Some Checked.Moderator_v1 )
    ; ( "delegated"
      , moderator_body
      , None
      , Some (Contract.for_target Delegated_moderator_v1 ~checkpoint:ignore)
      , true
      , Some Checked.Delegated_moderator_v1 )
    ]
    ~f:(fun (label, body, selected_body, contract, checked_template, expected_target) ->
      let _, selected =
        selected_build
          ?contract
          ~check_identity_boundary:(String.equal label "moderator")
          (Option.value selected_body ~default:body)
      in
      let selection =
        Selection.Policy.create
          ~select_script:
            (fun
              ~original_actor:_
              ~actor:_
              ~current:_
              ~parsed:_
              ~declaration:_
              ~metadata:_
            -> Some selected)
      in
      let script id =
        sprintf {|<script id="%s" language="chatml" kind="tool">%s</script>|} id body
      in
      let contents = script "s" ^ if String.equal label "valid" then script "t" else "" in
      let source = ref None in
      Foundation_tests.with_supplied_owner
        ~contents
        ~result_bytes:65536
        ~analysis_policy:
          (Service_tests.analysis_policy
             ~compilation:
               { Chatml_compilation.wall_seconds = 10.; max_source_bytes = 512 * 1024 }
             ())
        ~on_context:(fun context ->
          match P.Authoring.Context.basis context with
          | Document { source = captured; _ } -> source := Some captured
          | Project _ -> failwith "script fixture gained a project")
        (fun owner actor connection expected env ->
           let semantic = analyzer ~script_selection:(Some selection) owner env in
           let request =
             A.Analyze.Request.create
               ~context:expected
               ~target:(A.Target.selected_script "s" |> ok)
             |> ok
           in
           let request =
             if checked_template
             then A.Analyze.Request.with_checked_template request
             else request
           in
           let result =
             match Analyze.analyze semantic ~actor ~connection request with
             | Ok result -> result
             | Error error ->
               failwith
                 ("Analyze fixture ("
                  ^ label
                  ^ "): "
                  ^ Jsonaf.to_string
                      (P.Error.to_json (Core_owner.Error.to_protocol error)))
           in
           let kind, diagnostic_count =
             match result with
             | A.Analyze.Complete { diagnostics; _ } ->
               "complete", List.length diagnostics
             | Failed { diagnostics; _ } -> "failed", List.length diagnostics
             | Unavailable { reason; _ } ->
               Sexp.to_string_hum (A.Analyze.sexp_of_unavailable reason), 0
           in
           (match result with
            | A.Analyze.Failed { capture; syntax; _ } ->
              let first = List.hd_exn syntax in
              let native = A.Site.native (A.Syntax_site.site first) in
              let source = A.Byte_range.source native in
              let query =
                Q.Request.create
                  ~evidence:(Q.Syntax_only capture)
                  ~source
                  ~byte_offset:(A.Byte_range.start_byte native)
                  ~kind:Q.Syntax_at
                  ~max_items:4
                |> ok
              in
              (match Analyze.query semantic ~actor ~connection query with
               | Ok answer ->
                 (match Q.payload answer with
                  | Syntax_result (Available page) when not (List.is_empty page.items) ->
                    ()
                  | _ -> failwith "failed check lost same-run parsed syntax")
               | Error error ->
                 failwith
                   ("Syntax-only query: "
                    ^ P.Error.code_to_string (Core_owner.Error.to_protocol error).code))
            | Complete _ | Unavailable _ -> ());
           let capture, sources, rows = inspect_capture owner actor connection expected in
           let authored = Option.value_exn !source in
           let cursor_byte =
             String.length {|<script id="s" language="chatml" kind="tool">|} + 4
           in
           let assistance_request =
             Assistance_wire.Request.create
               ~context:expected
               ~source:authored
               ~cursor_byte
               ~max_items:(if String.equal label "edited" then 1 else 8)
             |> ok
           in
           let checked_items, status =
             match
               Core_owner.Assistance.handle_assistance
                 (selected_assistance owner selection)
                 ~actor
                 ~connection
                 assistance_request
             with
             | Ok (Assistance result) ->
               ( List.filter (Assistance_wire.Result.items result) ~f:(fun item ->
                   match Assistance_wire.Suggestion.evidence item with
                   | Checked_template _ -> true
                   | _ -> false)
               , Assistance_wire.Result.status result )
             | Ok _ -> failwith "assistance returned another method"
             | Error error ->
               failwith
                 ("assistance fixture ("
                  ^ label
                  ^ "): "
                  ^ Jsonaf.to_string
                      (P.Error.to_json (Core_owner.Error.to_protocol error)))
           in
           let expected_checked = Option.is_some expected_target in
           [%test_eq: int] (List.length checked_items) (if expected_checked then 1 else 0);
           List.iter checked_items ~f:(fun item ->
             let example = Assistance_wire.Suggestion.insert_text item in
             let expected_example =
               match Option.value_exn expected_target with
               | Checked.One_off_v1 -> {|let main input = Task.pure(input)|}
               | Tool_v1 | Developer_tool_v1 -> tool_body
               | Moderator_v1 | Delegated_moderator_v1 -> moderator_body
             in
             [%test_eq: string] example expected_example;
             let replace = Assistance_wire.Suggestion.replace item in
             let body_start =
               String.length {|<script id="s" language="chatml" kind="tool">|}
             in
             [%test_eq: int] (Assistance_wire.Range.start_byte replace) body_start;
             [%test_eq: int]
               (Assistance_wire.Range.end_byte replace)
               (body_start + String.length body);
             assert (
               Captured.Id.equal
                 (P.Authoring.Source.id (Assistance_wire.Range.source replace))
                 (P.Authoring.Source.id authored));
             match Assistance_wire.Suggestion.evidence item with
             | Checked_template checked ->
               assert (
                 Checked.equal_target
                   (Checked.target checked)
                   (Option.value_exn expected_target));
               assert (
                 Captured.Digest.equal
                   (Checked.example_digest checked)
                   (Captured.Digest.of_contents example ~checkpoint:ignore))
             | _ -> failwith "checked item lost checked evidence");
           print_s
             [%sexp
               (label : string)
             , (kind : string)
             , (diagnostic_count : int)
             , (capture : bool)
             , (sources : bool)
             , (rows : int)
             , (List.length checked_items : int)
             , (status : Assistance_wire.Status.t)];
           if String.equal label "valid"
           then (
             let first_index =
               Testing.index_view owner ~actor ~connection ~expected ~checkpoint:ignore
               |> ok
             in
             let second_request =
               A.Analyze.Request.create
                 ~context:expected
                 ~target:(A.Target.selected_script "t" |> ok)
               |> ok
             in
             let second =
               match
                 Analyze.analyze
                   (analyzer ~script_selection:(Some selection) owner env)
                   ~actor
                   ~connection
                   second_request
               with
               | Ok result -> result
               | Error error ->
                 failwith
                   ("Analyze fixture ("
                    ^ label
                    ^ ", second): "
                    ^ Jsonaf.to_string
                        (P.Error.to_json (Core_owner.Error.to_protocol error)))
             in
             match result, second with
             | A.Analyze.Complete first, A.Analyze.Complete second ->
               let same_graph =
                 Captured.Digest.equal first.validated_graph second.validated_graph
               in
               let current_index =
                 Testing.index_view owner ~actor ~connection ~expected ~checkpoint:ignore
                 |> ok
               in
               let transitioned =
                 Testing.transition_index_to_current
                   owner
                   first_index
                   ~actor
                   ~connection
                   ~expected
                   ~checkpoint:ignore
                 |> ok
               in
               let old_evicted =
                 not
                   (Testing.row_matches
                      current_index
                      ~capture:first.capture
                      ~snapshot:first.snapshot)
               in
               let new_active =
                 Testing.row_matches
                   current_index
                   ~capture:second.capture
                   ~snapshot:second.snapshot
               in
               let old_index_retired =
                 not
                   (Testing.row_matches
                      transitioned
                      ~capture:first.capture
                      ~snapshot:first.snapshot)
               in
               print_s
                 [%sexp
                   (same_graph : bool)
                 , (old_evicted : bool)
                 , (new_active : bool)
                 , (old_index_retired : bool)];
               let published = ref false in
               (match
                  Testing.with_publication_probe
                    owner
                    ~actor
                    ~connection
                    ~expected
                    ~feature:Testing.Semantic
                    ~checkpoint:ignore
                    ~after_borrow:(fun probe ->
                      Testing.replace_head probe Testing.Parsed_capture |> ok)
                    ~final_check:(fun () -> Ok ())
                    ~publish:(fun () -> published := true)
                with
                | Error Testing.Stale_context -> ()
                | Ok _ | Error _ -> failwith "evicted capture passed final CAS");
               assert (not !published);
               (match
                  Core_owner.Assistance.handle_assistance
                    (selected_assistance owner selection)
                    ~actor
                    ~connection
                    assistance_request
                with
                | Ok (Assistance response) ->
                  assert (
                    List.for_all (Assistance_wire.Result.items response) ~f:(fun item ->
                      match Assistance_wire.Suggestion.evidence item with
                      | Checked_template _ -> false
                      | _ -> true))
                | Ok _ | Error _ ->
                  failwith "ordinary Analyze did not retire checked example")
             | _ -> failwith "second genuine declaration was not certified")));
  [%expect
    {|
      (valid-default complete 0 true true 1 0 (Truncated Item_limit))
      (valid complete 0 true true 1 1 (Truncated Item_limit))
      (true true true true)
      (edited complete 0 true true 1 1 (Truncated Item_limit))
      (invalid failed 1 true true 0 1 (Truncated Item_limit))
      (native complete 0 true true 1 0 (Truncated Item_limit))
      (tool complete 0 true true 1 1 (Truncated Item_limit))
      (developer complete 0 true true 1 1 (Truncated Item_limit))
      (moderator complete 0 true true 1 1 (Truncated Item_limit))
      (delegated complete 0 true true 1 1 (Truncated Item_limit)) |}]
;;

let%test_unit
    "developer capture uses the retained supplied script and final current target"
  =
  let contents = {|<script id="s" language="chatml" kind="tool">let main = 1</script>|} in
  Foundation_tests.with_supplied_owner
    ~contents
    (fun owner actor connection expected env ->
       let target = Chatml.Chatml_compiler_contract.Target.One_off_v1 in
       let contracts =
         Agent_server.Authoring_standard_contracts.create
           ~targets:[ target ]
           ~max_identity_bytes:(16 * 1024 * 1024)
           ~max_work_steps:1_000_000
           ~checkpoint:ignore
         |> ok
       in
       let entry =
         Agent_server.Authoring_standard_contracts.find contracts target
         |> Option.value_exn
       in
       let selected =
         Core_owner.Developer.Selected_contract.of_standard_entry entry |> ok
       in
       let allowed = ref true in
       let request_actor =
         Operator_authorization.guarded
           ~principal:(Operator_authorization.principal actor)
           ~is_current:(fun () -> !allowed)
       in
       let policy =
         Core_owner.Developer.Target_policy.create
           ~local_project:(fun _ ~root:_ ~project:_ ~selection:_ -> None)
           ~local_source:(fun _ ~root:_ ~member:_ -> None)
           ~authoring_project:(fun _ ~origin:_ ~context:_ ~current:_ -> None)
           ~document_project:
             (fun
               _
               ~origin:_
               ~context:_
               ~current:_
               ~parsed:_
               ~declaration:_
               ~build:_
               ~metadata:_ -> None)
           ~document_source:
             (fun
               _ ~origin:_ ~context:_ ~current:_ ~parsed:_ ~declaration:_ ~script:_ ->
             if !allowed then Some selected else None)
       in
       let limits =
         Core_owner.Developer.Limits.create
           ~max_prepared_input_bytes:4096
           ~max_document_origin_bytes:16_384
           ~max_editor_versions:8
           ~build:
             (Build.Limits.create
                ~max_work_steps:100_000
                ~max_input_bytes:(Some 4096)
                ~document:Document_schema.Limits.default
              |> Or_error.ok_exn)
         |> Or_error.ok_exn
       in
       let developer =
         Core_owner.Developer.create ~owner ~policy ~limits ~historical_recording:None
       in
       let analyze =
         A.Analyze.Request.create
           ~context:expected
           ~target:(A.Target.selected_script "s" |> ok)
         |> ok
       in
       (match Analyze.analyze (analyzer owner env) ~actor ~connection analyze with
        | Ok (A.Analyze.Unavailable _) -> ()
        | Ok _ | Error _ -> failwith "source-only Analyze did not retain Parsed script");
       let request =
         Core_owner.Developer.Request.create
           ~entrypoint:"main"
           ~target:One_off_v1
           ~input:`Null
           ~fixtures:None
           ~json_bounds:
             (Chatml_developer_capture.Json_bounds.create
                ~max_bytes:4096
                ~max_depth:16
                ~max_nodes:128
              |> Or_error.ok_exn)
           ~checkpoint:ignore
         |> ok
       in
       let candidate =
         match
           Core_owner.Developer.prepare_document_script
             developer
             ~actor:request_actor
             ~connection
             ~expected
             ~script:
               (Core_owner.Developer.Document_script.create
                  ~selector:(A.Target.selected_script "s" |> ok))
             ~request
             ~checkpoint:ignore
         with
         | Ok candidate -> candidate
         | Error error -> failwith (Jsonaf.to_string (P.Error.to_json error))
       in
       let capture = Core_owner.Developer.Candidate.capture candidate in
       let check =
         Core_owner.Developer.Candidate.final_admission
           candidate
           ~actor:request_actor
           ~capture
           ~checkpoint:ignore
         |> ok
       in
       check () |> ok;
       assert (
         Result.is_error
           (Core_owner.Developer.Candidate.final_admission
              candidate
              ~actor
              ~capture
              ~checkpoint:ignore));
       allowed := false;
       match check () with
       | Error { P.Error.code = Permission_denied; _ } -> ()
       | Error _ | Ok () -> failwith "revoked developer target passed final check")
;;
