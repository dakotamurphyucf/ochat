open! Core
module P = Agent_protocol
module A = P.Authoring
module C = Agent_client
module Runtime = Ochat_desktop_session.Session_runtime
module Backend = Studio_analysis_backend
module Service = Backend.Analysis_service
module Admission = Backend.Analysis_admission
module Queue = Backend.Analysis_queue
module Scope = Studio_analysis_scope

let get = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let optional condition = if not condition then failwith "Studio analysis proof failed"

let location_probe () =
  let open Backend.Analysis_locations in
  let contents = "(* é 😀 *)\r\nlet item = 1\r\n" in
  let id =
    Chatml_source.Id.create ~package_namespace:"fixture" ~relative_path:"src/a.chatml"
    |> Or_error.ok_exn
  in
  let source =
    A.Source.create
      ~id
      ~digest:(Chatml_source.Digest.of_contents contents ~checkpoint:ignore)
      ~byte_length:(String.length contents)
      ~editor_revision:(Some 7)
    |> get
  in
  let index = create source ~contents |> Option.value_exn in
  let byte_range start_byte end_byte =
    A.Analysis.Byte_range.create ~source ~start_byte ~end_byte |> get
  in
  let native = byte_range 3 11 in
  let projection = function
    | None -> A.Analysis.Site.create ~native ~projection:None |> get
    | Some projection ->
      A.Analysis.Site.create ~native ~projection:(Some projection) |> get
  in
  let project site =
    project
      site
      ~authored:(fun _ -> Some index)
      ~external_read:(fun ~member:_ ~digest:_ -> Some index)
  in
  (match (project (projection (Some (Authored_exact native)))).attribution with
   | Exact { utf16; _ } ->
     let open Chatml_editor_position in
     optional (Int.equal (Position.column (Range.start utf16)) 3);
     optional (Int.equal (Position.column (Range.finish utf16)) 8)
   | _ -> failwith "valid combining and supplementary source lost its exact range");
  let after_emoji = byte_range 11 11 in
  (match (project (projection (Some (Authored_exact after_emoji)))).attribution with
   | Exact { grapheme_column; _ } -> optional (Int.equal grapheme_column 6)
   | _ -> failwith "the authored grapheme column was unavailable");
  let inside_crlf = byte_range 15 15 in
  (match (project (projection (Some (Authored_exact inside_crlf)))).attribution with
   | Exact_unavailable _ -> ()
   | _ -> failwith "a byte inside CRLF acquired an editor location");
  (match (project (projection (Some (Approximate_declaration native)))).attribution with
   | Approximate _ -> ()
   | _ -> failwith "inexact attribution became exact");
  let external_site =
    A.Analysis.Site.create
      ~native
      ~projection:
        (Some
           (External_origin
              { member = "src/a.chatml"
              ; body_digest = A.Source.digest source
              ; start_byte = 3
              ; end_byte = 11
              }))
    |> get
  in
  (match (project external_site).attribution with
   | External { admitted = Some _; _ } -> ()
   | _ -> failwith "independent external source lost provenance");
  match
    (Backend.Analysis_locations.project
       external_site
       ~authored:(fun _ -> Some index)
       ~external_read:(fun ~member:_ ~digest:_ -> None))
      .attribution
  with
  | External { admitted = None; _ } -> ()
  | _ -> failwith "external source reused the declaring editor without an authorized read"
;;

let navigation_probe scope ~path ~baseline =
  let contents = "let main input = Task.pure(`String(Helpers.label))\n" in
  let active = Scope.member ~path ~baseline ~contents ~editor_revision:1 in
  Scope.with_source
    scope
    ~current:(fun () -> true)
    ~active
    ~related:[]
    ~f:(fun input ->
      let module Assistance = Service.Assistance in
      let checked = Assistance.check input |> get |> Option.value_exn in
      let byte_offset = String.substr_index_exn contents ~pattern:"label" + 1 in
      let declaration =
        match
          Assistance.navigate
            checked
            ~position:(Editor_byte byte_offset)
            ~purpose:Declaration
            ~after:None
            ~max_items:1
          |> get
        with
        | Navigation_page { items = [ declaration ]; _ } -> declaration
        | _ -> failwith "closed Project helper had no checked declaration"
      in
      let destination = Assistance.destination checked declaration |> get in
      let ({ member; location } : Assistance.reveal) =
        Option.value_exn destination.reveal
      in
      optional (String.equal member "src/helpers.chatml");
      let source = location.source in
      let foreign =
        let id =
          Chatml_source.Id.create
            ~package_namespace:"another-project"
            ~relative_path:member
          |> Or_error.ok_exn
        in
        A.Source.create
          ~id
          ~digest:(A.Source.digest source)
          ~byte_length:(A.Source.byte_length source)
          ~editor_revision:(A.Source.editor_revision source)
        |> get
      in
      let workspace =
        Service.Workspace.project [ source; foreign ] ~source_id:(fun path ->
          Option.some_if (String.equal path member) (A.Source.id source))
      in
      optional
        (Option.equal
           String.equal
           (Service.Workspace.member workspace (A.Source.id source))
           (Some member));
      optional (Option.is_none (Service.Workspace.member workspace (A.Source.id foreign)));
      let range = Chatml_source.Location.span location.bytes in
      let range =
        A.Analysis.Byte_range.create
          ~source:foreign
          ~start_byte:range.left.offset
          ~end_byte:range.right.offset
        |> get
      in
      let site = A.Analysis.Site.create ~native:range ~projection:None |> get in
      let collision = Assistance.destination checked site |> get in
      optional (Option.is_none collision.reveal);
      Ok ())
  |> get;
  printf
    "Studio navigation resolved a closed Project helper and rejected a foreign ID with \
     identical path and bytes.\n\
     %!"
;;

let completion_probe scope ~path ~baseline =
  let contents = "let answer = Helpers.la" in
  let byte_offset = String.length contents in
  let active = Scope.member ~path ~baseline ~contents ~editor_revision:1 in
  Scope.with_source
    scope
    ~current:(fun () -> true)
    ~active
    ~related:[]
    ~f:(fun input ->
      let module Assistance = Service.Assistance in
      let source = Assistance.source input in
      let members =
        match Assistance.qualified_members input ~byte_offset ~max_items:8 |> get with
        | Members ([ member ] as members) when String.equal member.name "label" ->
          optional member.provisional;
          optional
            (Option.exists member.display ~f:(fun display ->
               String.equal (Assistance.Query.Display.text display) "string"));
          optional (A.Source.equal (A.Analysis.Byte_range.source member.replace) source);
          optional
            (Int.equal
               (A.Analysis.Byte_range.start_byte member.replace)
               (byte_offset - 2));
          optional (Int.equal (A.Analysis.Byte_range.end_byte member.replace) byte_offset);
          members
        | Members _ | Not_applicable | Unavailable ->
          failwith "first-use Project completion did not use checked configured members"
      in
      (match Studio_assistance_values.members ~source members with
       | Candidates batch ->
         (match Gpuio.Editor_completion.Expert.to_described_wire batch with
          | Some [ { candidate; detail = Some detail } ] ->
            optional (String.equal candidate.label "label");
            optional (String.equal detail "Provisional · string")
          | Some _ | None -> failwith "first-use completion lost its separate detail")
       | Empty | Unavailable ->
         failwith "checked member became unavailable in the adapter");
      Ok ())
  |> get;
  printf
    "Studio first-use completion retained the checked signature and exact authored edit \
     in the epoch 9 candidate.\n\
     %!"
;;

let completion_after_undo_probe scope ~path ~baseline =
  let completed =
    "(* é 😀 *)\r\n\
     let marker = \"review\"\r\n\
     let first = Helpers.normalize(`String(marker))\r\n\
     let second = Helpers.normalize(`String(first))\r\n\
     let main input = Task.pure(`String(second))\r\n"
  in
  let contents =
    String.substr_replace_first completed ~pattern:"Helpers.normalize" ~with_:"Helpers."
  in
  let qualifier = "Helpers." in
  let byte_offset =
    String.substr_index_exn contents ~pattern:qualifier + String.length qualifier
  in
  let check ~revision =
    let active = Scope.member ~path ~baseline ~contents ~editor_revision:revision in
    Scope.with_source
      scope
      ~current:(fun () -> true)
      ~active
      ~related:[]
      ~f:(fun input ->
        let module Assistance = Service.Assistance in
        let source = Assistance.source input in
        optional
          (Option.equal Int.equal (A.Source.editor_revision source) (Some revision));
        match Assistance.qualified_members input ~byte_offset ~max_items:8 |> get with
        | Members members ->
          let member =
            List.find_exn members ~f:(fun member -> String.equal member.name "normalize")
          in
          optional member.provisional;
          optional (A.Source.equal (A.Analysis.Byte_range.source member.replace) source);
          optional
            (Int.equal (A.Analysis.Byte_range.start_byte member.replace) byte_offset);
          optional (Int.equal (A.Analysis.Byte_range.end_byte member.replace) byte_offset);
          optional
            (Option.exists member.display ~f:(fun display ->
               String.equal (Assistance.Query.Display.text display) "fun(json) -> string"));
          Ok source
        | Not_applicable | Unavailable ->
          failwithf "Missing checked configured members at editor revision %d" revision ())
    |> get
  in
  let first = check ~revision:1 in
  let active = Scope.member ~path ~baseline ~contents:completed ~editor_revision:2 in
  let saved_edit = Scope.run scope ~current:(fun () -> true) ~active ~related:[] |> get in
  (match saved_edit.evidence with
   | Checked (Complete _, _) -> ()
   | Checked _ | Scanned _ -> failwith "The fixture's accepted completion did not check");
  let undone = check ~revision:3 in
  optional (Chatml_source.Digest.equal (A.Source.digest first) (A.Source.digest undone));
  optional (not (A.Source.equal first undone));
  printf
    "Studio reopened identical Undo bytes at a new revision with checked completion.\n%!"
;;

let hover_probe scope ~path ~baseline =
  let contents =
    "(* é *)\r\n\
     let render_signature : {mode: [`Pass | `Review(string)]; request: {context: json; \
     title: string}} -> string = fun input -> input.request.title\r\n\
     let preview_signature = render_signature\r\n\
     let main input = Task.pure(`String(Helpers.normalize(`String(\"😀\"))))\r\n"
  in
  let draft ~contents ~editor_revision =
    Scope.member ~path ~baseline ~contents ~editor_revision
  in
  let scan active =
    let { Service.lexical; _ } =
      Scope.run scope ~current:(fun () -> true) ~active ~related:[] |> get
    in
    Some (Option.value_exn lexical)
  in
  let active = draft ~contents ~editor_revision:1 in
  let lexical = scan active in
  let stale_contents =
    String.substr_replace_first contents ~pattern:"normalize" ~with_:"normalization"
  in
  let stale_scan = scan (draft ~contents:stale_contents ~editor_revision:2) in
  Scope.with_source
    scope
    ~current:(fun () -> true)
    ~active
    ~related:[]
    ~f:(fun input ->
      let module Assistance = Service.Assistance in
      let module Range = Gpuio.Editor_assistance.Range in
      let source = Assistance.source input in
      let checked = Assistance.check input |> get |> Option.value_exn in
      let byte_start = String.substr_index_exn contents ~pattern:"normalize" in
      let byte_end = byte_start + String.length "normalize" in
      let byte_offset = byte_start + 3 in
      let scan = Assistance.Hover_scan.create () in
      let display, occurrence =
        (* A ready pointer does not have to wait for a passive diagnostics
           receipt. Its own fresh checked query can obtain lexical evidence. *)
        Assistance.hover_at checked ~scan ~lexical:None ~byte_offset
        |> get
        |> Option.value_exn
      in
      let environment = Assistance.environment checked in
      let long_byte =
        String.substr_index_exn contents ~pattern:"= render_signature"
        + String.length "= "
        + 4
      in
      let long_display, long_occurrence =
        Assistance.hover_at checked ~scan ~lexical ~byte_offset:long_byte
        |> get
        |> Option.value_exn
      in
      let long =
        Studio_assistance_values.hover
          ~source
          ~byte_offset:long_byte
          ~occurrence:long_occurrence
          ~environment
          long_display
        |> Option.value_exn
      in
      let expected_type =
        "fun({mode: [`Pass | `Review(string)]; request: {context: json; title: string}}) \
         -> string"
      in
      (match Gpuio.Editor_information.Expert.to_wire long.content with
       | Styled_hover { text; spans } ->
         let expected = expected_type ^ "\nChecked · " ^ environment in
         if not (String.equal text expected)
         then failwithf "Expected exact checked hover %S, got %S" expected text ();
         List.iter
           [ "fun", 0xcbb5faffL
           ; "json", 0xa3c4ffffL
           ; "`Pass", 0xf0add6ffL
           ; "request", 0xabc7fbffL
           ; "->", 0xe4a7c9ffL
           ]
           ~f:(fun (token, foreground) ->
             let start_byte = String.substr_index_exn expected_type ~pattern:token in
             let end_byte = start_byte + String.length token in
             optional
               (List.exists spans ~f:(fun span ->
                  Int64.equal span.start_byte (Int64.of_int start_byte)
                  && Int64.equal span.end_byte (Int64.of_int end_byte)
                  && Int64.equal span.foreground foreground)));
         List.iter spans ~f:(fun span ->
           optional Int64.(span.end_byte <= of_int (String.length expected_type)))
       | _ -> failwith "checked record and variant display lost its foreground runs");
      let module D = Assistance.Query.Display in
      let prefix =
        "(" ^ String.concat ~sep:" * " (List.init 512 ~f:(fun _ -> "int")) ^ " * {"
      in
      let suffix = ": json})" in
      let display_bytes = A.Analysis.Limits.max_display_bytes in
      let field =
        String.make (display_bytes - String.length prefix - String.length suffix) 'a'
      in
      let dense_text = prefix ^ field ^ suffix in
      let dense_display =
        D.create
          ~format:Chatml_display_v1
          ~kind:Type
          ~completeness:Complete
          ~text:dense_text
        |> get
      in
      let script_id = String.make 256 's' in
      let environment_label = String.make 1024 'e' in
      let dense_hover =
        Studio_assistance_values.hover
          ~source
          ~byte_offset:long_byte
          ~occurrence:long_occurrence
          ~environment:environment_label
          ~script_id
          dense_display
        |> Option.value_exn
      in
      (match Gpuio.Editor_information.Expert.to_wire dense_hover.content with
       | Styled_hover { text; spans } ->
         optional
           (String.equal
              text
              (dense_text ^ "\nChecked · " ^ script_id ^ " · " ^ environment_label));
         optional (List.length spans = Gpuio.Editor_information.Hover.max_spans);
         List.iter spans ~f:(fun span ->
           optional Int64.(span.end_byte <= of_int display_bytes))
       | _ ->
         failwith "maximum checked display lost its exact text or bounded foregrounds");
      let make_hover ~source ~byte_offset =
        Studio_assistance_values.hover
          ~source
          ~byte_offset
          ~occurrence
          ~environment
          display
      in
      let hover = make_hover ~source ~byte_offset |> Option.value_exn in
      (match hover.anchor, Gpuio.Editor_information.Expert.to_wire hover.content with
       | Range range, Styled_hover content ->
         optional (Int.equal (Range.byte_start range) byte_start);
         optional (Int.equal (Range.byte_end range) byte_end);
         optional
           (String.equal content.text ("fun(json) -> string\nChecked · " ^ environment))
       | _ -> failwith "checked pointer display lost its native hover lease");
      optional (Option.is_none (make_hover ~source ~byte_offset:byte_end));
      let module Byte_range = A.Analysis.Byte_range in
      let uncached = Assistance.Hover_scan.create () in
      let verify_symbol ~lexical ~byte_offset =
        let _, span =
          Assistance.hover_at checked ~scan:uncached ~lexical ~byte_offset
          |> get
          |> Option.value_exn
        in
        optional (A.Source.equal (Byte_range.source span) source);
        optional (Int.equal (Byte_range.start_byte span) byte_start);
        optional (Int.equal (Byte_range.end_byte span) byte_end)
      in
      verify_symbol ~lexical:stale_scan ~byte_offset;
      verify_symbol ~lexical:None ~byte_offset:(byte_offset + 1);
      let literal_offset = String.substr_index_exn contents ~pattern:"😀" in
      let expected =
        match Assistance.type_at checked ~byte_offset:literal_offset |> get with
        | Some (Selected display) ->
          let text = Assistance.Query.Display.text display in
          if not (String.equal text "string")
          then
            failwithf
              "Expected a checked string at literal byte %d, got %S"
              literal_offset
              text
              ();
          display
        | _ -> failwith "Expected checked information at the Unicode literal"
      in
      let verify_literal ~lexical =
        let byte_offset = literal_offset in
        let display, occurrence =
          Assistance.hover_at checked ~scan ~lexical ~byte_offset
          |> get
          |> Option.value_exn
        in
        let text = Assistance.Query.Display.text in
        optional (String.equal (text display) (text expected));
        optional (Int.equal (Byte_range.start_byte occurrence) byte_offset);
        optional
          (Int.equal (Byte_range.end_byte occurrence) (byte_offset + String.length "😀"))
      in
      verify_literal ~lexical;
      verify_literal ~lexical:None;
      let stale_source =
        A.Source.create
          ~id:(A.Source.id source)
          ~digest:(A.Source.digest source)
          ~byte_length:(A.Source.byte_length source)
          ~editor_revision:(Some 2)
        |> get
      in
      optional (Option.is_none (make_hover ~source:stale_source ~byte_offset));
      Ok ())
  |> get;
  printf "Studio pointer hover retained the exact checked function occurrence.\n%!"
;;

let document_inventory_probe () =
  let module Scripts = Studio_document_scripts in
  let too_long = String.make 257 'a' in
  let contents =
    String.concat
      ~sep:"\r\n"
      [ {|<script language="chatml" kind="moderator">moderator_body</script>|}
      ; sprintf
          {|<script language="chatml" kind="shell_matcher" id="%s">long_body</script>|}
          too_long
      ; {|<script language="chatml" kind="shell_reviewer" id="review">reviewer_body</script>|}
      ; {|<script language="chatml" kind="tool" id="tool">tool_body</script>|}
      ]
  in
  let inventory =
    Scripts.parse ~path:"legacy.chatmd" ~contents
    |> Result.map_error ~f:Scripts.message
    |> Result.ok_or_failwith
  in
  let check body expected =
    let selection = Scripts.At_caret (String.substr_index_exn contents ~pattern:body) in
    let declaration =
      Scripts.select inventory selection
      |> Result.map_error ~f:Scripts.message
      |> Result.ok_or_failwith
    in
    optional (String.equal expected (Scripts.script_id declaration))
  in
  check "moderator_body" "main";
  check "reviewer_body" "review";
  check "tool_body" "tool";
  match
    Scripts.select
      inventory
      (At_caret (String.substr_index_exn contents ~pattern:"long_body"))
  with
  | Error No_declaration -> ()
  | Error _ | Ok _ -> failwith "an unsupported selector ID acquired a declaration"
;;

let chatmd_completion_probe scope client ~path ~baseline ~contents ~root ~member =
  let module Assistance = Service.Assistance in
  let module S = Assistance.Suggestions in
  let module Values = Studio_assistance_values in
  let module Completion = Gpuio.Editor_completion.Expert in
  let inspect ?script ?(revision = 1) contents ~f =
    let active = Scope.member ~path ~baseline ~contents ~editor_revision:revision in
    Scope.with_source ?script scope ~current:(fun () -> true) ~active ~related:[] ~f
    |> get
  in
  let check_edit ~source item ~start_byte ~end_byte ~text =
    let replace = S.Suggestion.replace item in
    optional (A.Source.equal source (S.Range.source replace));
    optional (Int.equal start_byte (S.Range.start_byte replace));
    optional (Int.equal end_byte (S.Range.end_byte replace));
    optional (String.equal text (S.Suggestion.insert_text item))
  in
  let verify_native ~label ~detail ~start_byte ~end_byte ~text = function
    | Values.Candidates batch ->
      optional
        (Option.exists
           (Completion.to_described_wire batch)
           ~f:
             (List.exists
                ~f:
                  (fun
                    ({ candidate; detail = visible_detail } : Completion.Wire.Described.t)
                  ->
                  String.equal candidate.label label
                  && Option.equal String.equal visible_detail (Some detail)
                  && Int64.equal candidate.edit.start (Int64.of_int start_byte)
                  && Int64.equal candidate.edit.end_ (Int64.of_int end_byte)
                  && String.equal candidate.edit.replacement text)))
    | Empty | Unavailable -> failwith "ChatMD completion was unavailable to the adapter"
  in
  let header_end = {|environment="alternate">|} in
  let body_start =
    String.substr_index_exn contents ~pattern:header_end + String.length header_end
  in
  let body_end = String.substr_index_exn contents ~pattern:"</script>" in
  let byte_offset = String.substr_index_exn contents ~pattern:{|decode("ready")|} + 2 in
  inspect ~script:(Studio_document_scripts.At_caret byte_offset) contents ~f:(fun input ->
    let source = Assistance.source input in
    let ordinary = Assistance.complete input ~byte_offset ~max_items:8 |> get in
    optional
      (List.for_all (S.Result.items ordinary) ~f:(fun item ->
         match S.Suggestion.evidence item with
         | Checked_template _ -> false
         | _ -> true));
    let replacement, example =
      Assistance.complete_checked_template input ~byte_offset |> get |> Option.value_exn
    in
    (match replacement, S.Suggestion.evidence example with
     | Script_body, Checked_template checked ->
       optional
         (S.Checked_template.equal_target (S.Checked_template.target checked) One_off_v1)
     | _ -> failwith "the selected ChatMD script did not yield a checked one-off example");
    let text = "let main input = Task.pure(input)" in
    check_edit ~source example ~start_byte:body_start ~end_byte:body_end ~text;
    verify_native
      ~label:"Checked one-off script example"
      ~detail:"Checked template · Replaces the selected script body"
      ~start_byte:body_start
      ~end_byte:body_end
      ~text
      (Values.checked_template ~source replacement example);
    Ok ());
  let prefix = "attachm" in
  let draft = String.substr_replace_first contents ~pattern:member ~with_:prefix in
  let path_start = String.substr_index_exn draft ~pattern:("src=\"" ^ prefix) + 5 in
  let authorized_paths ~revision ~contents ~byte_offset ~f =
    inspect ~revision contents ~f:(fun input ->
      let open Result.Let_syntax in
      let%map suggestions = Assistance.complete input ~byte_offset ~max_items:16 in
      f input suggestions)
  in
  let scoped_root =
    authorized_paths
      ~revision:2
      ~contents:draft
      ~byte_offset:(path_start + String.length prefix)
      ~f:(fun input suggestions ->
        let source = Assistance.source input in
        let current_root = Assistance.document_root input |> Option.value_exn in
        let item =
          List.find_exn (S.Result.items suggestions) ~f:(fun item ->
            String.equal (S.Suggestion.insert_text item) member)
        in
        (match S.Suggestion.kind item, S.Suggestion.evidence item with
         | Path, Host_root admitted when P.Id.Authoring_root.equal admitted current_root
           -> ()
         | _ -> failwith "the completed path did not come from the current document root");
        check_edit
          ~source
          item
          ~start_byte:path_start
          ~end_byte:(path_start + String.length prefix)
          ~text:member;
        verify_native
          ~label:member
          ~detail:"Authorized path"
          ~start_byte:path_start
          ~end_byte:(path_start + String.length prefix)
          ~text:member
          (Values.completions ~source suggestions);
        current_root)
  in
  let read root =
    A.Source_read.Host_read_request.create ~root ~member
    |> get
    |> C.Authoring.read_host_member client
  in
  ignore (read root |> get : A.Source_read.Host_read_result.t);
  (match read scoped_root with
   | Error error ->
     optional (A.Failure.equal_reason (A.Failure.classify error) Source_unavailable)
   | Ok _ -> failwith "the completion's root leaked into a different connection");
  let siblings = "out" in
  let sibling_draft =
    String.substr_replace_first contents ~pattern:member ~with_:siblings
  in
  authorized_paths
    ~revision:3
    ~contents:sibling_draft
    ~byte_offset:(path_start + String.length siblings)
    ~f:(fun input suggestions ->
      let current_root = Assistance.document_root input |> Option.value_exn in
      let paths =
        S.Result.items suggestions
        |> List.filter_map ~f:(fun item ->
          match S.Suggestion.kind item, S.Suggestion.evidence item with
          | Path, Host_root admitted when P.Id.Authoring_root.equal admitted current_root
            -> Some (S.Suggestion.insert_text item)
          | _ -> None)
        |> List.sort ~compare:String.compare
      in
      [%test_eq: string list] paths [ "outbox"; "outstanding.chatml" ]);
  let outside = "../design/no" in
  let draft = String.substr_replace_first contents ~pattern:member ~with_:outside in
  authorized_paths
    ~revision:4
    ~contents:draft
    ~byte_offset:(path_start + String.length outside)
    ~f:(fun _ suggestions ->
      optional
        (List.for_all (S.Result.items suggestions) ~f:(fun item ->
           match S.Suggestion.evidence item with
           | Host_root _ -> false
           | _ -> true)));
  printf
    "Studio offered one checked ChatMD body replacement and only admitted host paths.\n%!"
;;

let external_probe scope connection ~(root : A.Source_read.Root.t) ~workspace =
  let module Assistance = Service.Assistance in
  let module Scripts = Studio_document_scripts in
  let path = "attached.chatmd" in
  let member = "attachment.chatml" in
  let read member = Eio.Path.load Eio.Path.(workspace / member) in
  let contents = read path in
  let body = read member in
  let client = C.Authoring.create connection |> get in
  let baseline =
    A.Source_read.Host_read_request.create ~root:root.id ~member:path
    |> get
    |> C.Authoring.read_host_member client
    |> get
    |> A.Source_read.Host_read_result.source
  in
  let active = Scope.member ~path ~baseline ~contents ~editor_revision:1 in
  chatmd_completion_probe scope client ~path ~baseline ~contents ~root:root.id ~member;
  let inspect ~script ~f =
    Scope.with_source scope ~script ~current:(fun () -> true) ~active ~related:[] ~f
    |> get
  in
  let require_checked input =
    match Assistance.check input |> get with
    | Some checked -> checked
    | None -> failwith "the exact ChatMD selection had no checked adapter result"
  in
  let declaration checked position =
    match
      Assistance.navigate checked ~position ~purpose:Declaration ~after:None ~max_items:1
      |> get
    with
    | Navigation_page { items = [ site ]; _ } -> site
    | _ -> failwith "the fixture did not return its checked declaration"
  in
  let embedded_use = String.substr_index_exn contents ~pattern:{|decode("ready")|} + 2 in
  let embedded_decl = String.substr_index_exn contents ~pattern:"decode thing" in
  inspect ~script:(Scripts.At_caret embedded_use) ~f:(fun input ->
    let checked = require_checked input in
    optional
      (Option.equal String.equal (Assistance.script_id checked) (Some "review-source"));
    optional (String.equal (Assistance.environment checked) "alternate");
    let verified_type byte_offset =
      match Assistance.type_at checked ~byte_offset |> get with
      | Some (Selected display) -> display
      | _ -> failwith "the selected authored script lost its checked type"
    in
    let literal = String.substr_index_exn contents ~pattern:{|"ready"|} in
    optional
      (String.equal (Assistance.Query.Display.text (verified_type literal)) "string");
    let display, occurrence =
      Assistance.hover_at
        checked
        ~scan:(Assistance.Hover_scan.create ())
        ~lexical:None
        ~byte_offset:embedded_use
      |> get
      |> Option.value_exn
    in
    let selected = verified_type embedded_use in
    let text = Assistance.Query.Display.text in
    let source = Assistance.source input in
    let module Byte_range = A.Analysis.Byte_range in
    optional (A.Source.equal (Byte_range.source occurrence) source);
    optional (String.equal (text display) (text selected));
    let hover =
      Studio_assistance_values.hover
        ~source
        ~byte_offset:embedded_use
        ~occurrence
        ~environment:(Assistance.environment checked)
        ?script_id:(Assistance.script_id checked)
        display
      |> Option.value_exn
    in
    (match hover.anchor, Gpuio.Editor_information.Expert.to_wire hover.content with
     | Range range, Styled_hover content ->
       let module Range = Gpuio.Editor_assistance.Range in
       optional (Int.equal (Range.byte_start range) (embedded_use - 2));
       optional
         (Int.equal (Range.byte_end range) (embedded_use - 2 + String.length "decode"));
       optional
         (String.equal
            content.text
            (text selected ^ "\nChecked · review-source · alternate"))
     | _ -> failwith "the authored hover lost its editor-point range");
    let site = declaration checked (Editor_byte embedded_use) in
    let revealed =
      (Assistance.destination checked site |> get).reveal |> Option.value_exn
    in
    let bytes = Chatml_source.Location.span revealed.location.bytes in
    optional (String.equal revealed.member path);
    optional (Int.equal bytes.left.offset embedded_decl);
    optional (Int.equal bytes.right.offset (embedded_decl + String.length "decode"));
    Ok ());
  let tag_byte = String.substr_index_exn contents ~pattern:member in
  let first_external =
    inspect ~script:(Scripts.External_at tag_byte) ~f:(fun input ->
      let checked = require_checked input in
      optional (String.equal (Assistance.environment checked) "office");
      let captured = Assistance.external_script checked |> get in
      optional (String.equal captured.script_id "attached");
      optional (String.equal captured.environment "office");
      optional (String.equal captured.contents body);
      let navigate position =
        Assistance.navigate
          checked
          ~position
          ~purpose:Declaration
          ~after:None
          ~max_items:1
        |> get
      in
      (match navigate (Editor_byte tag_byte) with
       | No_exact_document_point -> ()
       | _ -> failwith "a ChatMD external tag acquired an exact body position");
      (match Assistance.type_at checked ~byte_offset:tag_byte |> get with
       | None -> ()
       | _ -> failwith "a ChatMD external tag acquired a checked type");
      let use = String.substr_index_exn body ~pattern:"normalize(input)" + 10 in
      let position =
        Assistance.external_position
          checked
          ~source:captured.source
          ~fingerprint:captured.fingerprint
          ~byte_offset:use
        |> get
      in
      let site = declaration checked position in
      let native = A.Analysis.Site.native site in
      let source = A.Analysis.Byte_range.source native in
      let first = String.substr_index_exn body ~pattern:"main input" + 5 in
      let last = first + String.length "input" in
      let digest = Chatml_source.Digest.of_contents body ~checkpoint:ignore in
      optional (Chatml_source.Digest.equal (A.Source.digest source) digest);
      optional (Int.equal (A.Analysis.Byte_range.start_byte native) first);
      optional (Int.equal (A.Analysis.Byte_range.end_byte native) last);
      (match A.Analysis.Site.projection site with
       | Some (External_origin { member = projected; body_digest; start_byte; end_byte })
         ->
         optional (String.equal projected member);
         optional (Chatml_source.Digest.equal body_digest digest);
         optional (Int.equal start_byte first && Int.equal end_byte last)
       | _ -> failwith "checked declaration lost its external member projection");
      let target =
        (Assistance.destination checked site |> get).reveal |> Option.value_exn
      in
      optional
        (String.equal target.member member && A.Source.equal target.location.source source);
      let module Position = Chatml_editor_position in
      optional
        (Int.equal
           (Position.Position.line (Position.Range.start target.location.utf16))
           1);
      optional
        (Int.equal
           (Position.Position.column (Position.Range.start target.location.utf16))
           9);
      let references =
        Assistance.navigate
          checked
          ~position
          ~purpose:Binding_references
          ~after:None
          ~max_items:8
        |> get
      in
      (match references with
       | Navigation_page { items; _ } ->
         optional
           (List.exists items ~f:(fun site ->
              Int.equal
                (A.Analysis.Byte_range.start_byte (A.Analysis.Site.native site))
                use))
       | _ -> failwith "the verified external member lost its binding references");
      (match
         Assistance.external_position
           checked
           ~source:captured.source
           ~fingerprint:
             (Chatml_source.Digest.of_contents "other project" ~checkpoint:ignore)
           ~byte_offset:use
       with
       | Error { code = Conflict; _ } -> ()
       | _ -> failwith "a different checked input acquired external coordinates");
      let same_owner = require_checked input in
      let same_capture = Assistance.external_script same_owner |> get in
      optional (A.Source.equal captured.source same_capture.source);
      optional (Chatml_source.Digest.equal captured.fingerprint same_capture.fingerprint);
      optional
        (Result.is_ok
           (Assistance.external_position
              same_owner
              ~source:captured.source
              ~fingerprint:captured.fingerprint
              ~byte_offset:use));
      let helper = Eio.Path.(workspace / "src/helpers.chatml") in
      let original = Eio.Path.load helper in
      let write = Eio.Path.save ~create:(`Or_truncate 0o600) helper in
      let changed =
        String.substr_replace_first
          original
          ~pattern:"Json.stringify(input)"
          ~with_:{|"changed"|}
      in
      optional (not (String.equal original changed));
      Exn.protect
        ~finally:(fun () -> write original)
        ~f:(fun () ->
          write changed;
          let new_owner_graph = require_checked input in
          let new_capture = Assistance.external_script new_owner_graph |> get in
          optional (String.equal new_capture.contents captured.contents);
          optional (A.Source.equal new_capture.source captured.source);
          optional
            (not
               (Chatml_source.Digest.equal new_capture.fingerprint captured.fingerprint));
          match
            Assistance.external_position
              new_owner_graph
              ~source:captured.source
              ~fingerprint:captured.fingerprint
              ~byte_offset:use
          with
          | Error { code = Conflict; _ } -> ()
          | _ -> failwith "a changed dependency redirected the retained attachment");
      let unadmitted = P.Id.Authoring_root.create () in
      let request =
        A.Source_read.Host_read_request.create ~root:unadmitted ~member |> get
      in
      (match C.Authoring.read_host_member client request with
       | Error error ->
         optional (A.Failure.equal_reason (A.Failure.classify error) Source_unavailable)
       | Ok _ -> failwith "an unadmitted root returned the attached source");
      Ok captured)
  in
  inspect ~script:(External_named "attached") ~f:(fun input ->
    let new_check = require_checked input in
    let second = Assistance.external_script new_check |> get in
    optional (String.equal second.contents first_external.contents);
    optional (not (A.Source.equal second.source first_external.source));
    (match
       Assistance.external_position
         new_check
         ~source:first_external.source
         ~fingerprint:first_external.fingerprint
         ~byte_offset:0
     with
     | Error { code = Conflict; _ } -> ()
     | _ -> failwith "another authoring context borrowed an uncataloged attachment");
    Ok ());
  let first_project =
    inspect ~script:(External_named "cataloged") ~f:(fun input ->
      Assistance.external_script (require_checked input))
  in
  inspect ~script:(External_named "cataloged") ~f:(fun input ->
    let second = require_checked input in
    let second_project = Assistance.external_script second |> get in
    optional (A.Source.equal first_project.source second_project.source);
    optional
      (Chatml_source.Digest.equal first_project.fingerprint second_project.fingerprint);
    let byte_offset =
      String.substr_index_exn second_project.contents ~pattern:"Helpers.label"
      + String.length "Helpers."
    in
    let position =
      Assistance.external_position
        second
        ~source:first_project.source
        ~fingerprint:first_project.fingerprint
        ~byte_offset
      |> get
    in
    ignore (declaration second position : A.Analysis.Site.t);
    Ok ());
  printf
    "Studio selected the embedded and external declarations at real authored points, \
     retained their distinct environments, used the verified external native byte range \
     and refused an unadmitted root.\n\
     %!"
;;

let authoring_admission_probe ~clock scope ~path ~baseline =
  let module Assistance = Service.Assistance in
  let lane = Admission.create () in
  let host = Scope.host_id scope in
  let opened, open_context = Eio.Promise.create () in
  let waiting, wait_for_turn = Eio.Promise.create () in
  let yielded, yield_context = Eio.Promise.create () in
  let finish_cleanup, allow_cleanup = Eio.Promise.create () in
  let diagnostic_finished, finish_diagnostic = Eio.Promise.create () in
  let interactive_finished, finish_interactive = Eio.Promise.create () in
  let diagnostic_attempts = ref 0 in
  let cleaned = ref false in
  let interactive_used = ref false in
  let contents = "let main input = Task.pure(`String(Helpers.label))\n" in
  let unchanged () = true in
  let interrupted =
    P.Error.create
      Interrupted
      ~message:"fixture canceled obsolete diagnostics"
      ~retryable:false
      ()
  in
  let diagnostic () =
    let active = Scope.member ~path ~baseline ~contents ~editor_revision:1 in
    let analyze ~current =
      Int.incr diagnostic_attempts;
      let first = Int.equal !diagnostic_attempts 1 in
      let result =
        Scope.with_source scope ~current ~active ~related:[] ~f:(fun source ->
          if first
          then (
            Eio.Promise.resolve open_context ();
            Eio.Promise.await waiting;
            optional (not (current ()));
            Eio.Promise.resolve yield_context ();
            Eio.Promise.await finish_cleanup;
            Error interrupted)
          else Service.analyze source)
      in
      if first then cleaned := true;
      result
    in
    let result =
      Admission.with_turn lane ~host ~kind:Diagnostics ~current:unchanged ~f:analyze
      |> get
    in
    (match result.evidence with
     | Checked (Complete _, []) -> ()
     | _ -> failwith "deferred diagnostics did not check the original exact draft");
    Eio.Promise.resolve finish_diagnostic ()
  in
  let interactive () =
    let current () =
      if not (Eio.Promise.is_resolved waiting) then Eio.Promise.resolve wait_for_turn ();
      true
    in
    let active = Scope.member ~path ~baseline ~contents ~editor_revision:3 in
    Admission.with_turn lane ~host ~kind:Interactive ~current ~f:(fun ~current ->
      optional !cleaned;
      interactive_used := true;
      Scope.with_source scope ~current ~active ~related:[] ~f:(fun source ->
        let open Result.Let_syntax in
        let%bind checked = Assistance.check source in
        match checked with
        | Some checked ->
          let byte_offset = String.substr_index_exn contents ~pattern:"label" in
          let%map result =
            Assistance.navigate
              checked
              ~position:(Editor_byte byte_offset)
              ~purpose:Declaration
              ~after:None
              ~max_items:1
          in
          (match result with
           | Navigation_page { items = [ _ ]; _ } -> ()
           | _ -> failwith "the admitted explicit intent lost its checked destination")
        | None -> failwith "the admitted explicit intent never checked"))
    |> get;
    Eio.Promise.resolve finish_interactive ()
  in
  Eio.Time.with_timeout_exn clock 20. (fun () ->
    Eio.Switch.run (fun sw ->
      Eio.Fiber.fork ~sw diagnostic;
      Eio.Promise.await opened;
      Eio.Fiber.fork ~sw interactive;
      Eio.Promise.await yielded;
      optional (not !interactive_used);
      let other_host = P.Id.Server.create () in
      Admission.with_turn
        lane
        ~host:other_host
        ~kind:Interactive
        ~current:unchanged
        ~f:(fun ~current:_ -> Ok ())
      |> get;
      let canceled, cancel_waiter = Eio.Promise.create () in
      let canceled_finished, finish_canceled = Eio.Promise.create () in
      let stale_waiting, wait_stale = Eio.Promise.create () in
      let stale_finished, finish_stale = Eio.Promise.create () in
      let fresh = ref true in
      Eio.Fiber.fork ~sw (fun () ->
        (match
           Eio.Cancel.sub (fun scope ->
             let current () =
               if not (Eio.Promise.is_resolved canceled)
               then Eio.Promise.resolve cancel_waiter scope;
               true
             in
             Admission.with_turn
               lane
               ~host
               ~kind:Interactive
               ~current
               ~f:(fun ~current:_ -> failwith "a canceled authoring waiter ran"))
         with
         | exception Eio.Cancel.Cancelled _ -> ()
         | _ -> failwith "authoring waiter was not canceled");
        Eio.Promise.resolve finish_canceled ());
      Eio.Fiber.fork ~sw (fun () ->
        let current () =
          if not (Eio.Promise.is_resolved stale_waiting)
          then Eio.Promise.resolve wait_stale ();
          !fresh
        in
        (match
           Admission.with_turn lane ~host ~kind:Diagnostics ~current ~f:(fun ~current:_ ->
             failwith "an obsolete diagnostic waiter ran")
         with
         | Error { code = Interrupted; _ } -> ()
         | _ -> failwith "obsolete diagnostics did not retire");
        Eio.Promise.resolve finish_stale ());
      let pending = Eio.Promise.await canceled in
      Eio.Promise.await stale_waiting;
      Eio.Cancel.cancel pending Exit;
      fresh := false;
      Admission.wake_waiters lane;
      Eio.Promise.await canceled_finished;
      Eio.Promise.await stale_finished;
      optional (not !interactive_used);
      Eio.Promise.resolve allow_cleanup ();
      Eio.Promise.await interactive_finished;
      Eio.Promise.await diagnostic_finished;
      optional (Int.equal !diagnostic_attempts 2)));
  printf
    "Studio authoring let the exact interactive declaration wait through cleanup, then \
     resumed current diagnostics.\n\
     %!"
;;

let explicit_assistance_probe () =
  let module Explicit = Studio_editor_assistance.Explicit in
  let module Feedback = Studio_editor_assistance.Feedback in
  let module Assistance = Gpuio.Editor_assistance in
  let module Wire = Assistance.Expert.Wire in
  let selection =
    Gpuio.Text_input.Selection.create ~anchor:198 ~head:198 |> Or_error.ok_exn
  in
  let focused : Wire.Context.t =
    { revision = 1L
    ; selection = { anchor = 198L; head = 198L }
    ; composition = None
    ; focused = true
    ; available = true
    }
  in
  let context wire = Assistance.Expert.context_of_wire wire |> Or_error.ok_exn in
  let expect ~current wire outcome =
    assert (
      Explicit.equal_admission (Explicit.admit ~current ~selection (context wire)) outcome)
  in
  (* This is the opening ChatMD caret from the installed fixture. No checked
     diagnostics or previous result is needed by the explicit input handoff. *)
  expect ~current:true focused Admitted;
  expect ~current:false focused Retired;
  expect ~current:true { focused with selection = { anchor = 199L; head = 199L } } Retired;
  expect ~current:true { focused with focused = false } Unavailable;
  expect
    ~current:true
    { focused with composition = Some { anchor = 198L; head = 200L } }
    Unavailable;
  let live () = true in
  let refusal ~still_requested =
    Feedback.definition_refusal
      "This position has no exact authored script mapping."
      ~context:(context focused)
      ~still_requested
  in
  let feedback = refusal ~still_requested:live in
  let survives ?(active = live) feedback trigger wire =
    Feedback.survives_observation feedback ~active ~trigger (context wire)
  in
  if not (survives feedback Pointer_left focused)
  then failwith "Same-context pointer departure withdrew the definition refusal";
  assert (
    not
      (survives
         (Feedback.message "The source editor is unavailable.")
         Pointer_left
         focused));
  assert (not (survives ~active:(fun () -> false) feedback Pointer_left focused));
  assert (not (survives (refusal ~still_requested:(fun () -> false)) Pointer_left focused));
  List.iter
    [ { focused with revision = 2L }
    ; { focused with selection = { anchor = 197L; head = 198L } }
    ; { focused with selection = { anchor = 198L; head = 199L } }
    ; { focused with focused = false }
    ; { focused with available = false }
    ; { focused with composition = Some { anchor = 198L; head = 200L } }
    ]
    ~f:(fun changed -> assert (not (survives feedback Pointer_left changed)));
  List.iter
    Assistance.Trigger.[ Initial; Source_changed; Selection_changed; Eligibility_changed ]
    ~f:(fun trigger -> assert (not (survives feedback trigger focused)))
;;

let first_pointer_probe () =
  let module First_pointer = Studio_editor_assistance.First_pointer in
  let module Assistance = Gpuio.Editor_assistance in
  let module Wire = Assistance.Expert.Wire in
  let first_paint : Wire.Context.t =
    { revision = 0L
    ; selection = { anchor = 0L; head = 0L }
    ; composition = None
    ; focused = true
    ; available = true
    }
  in
  let check state context ~current_move ~should_sample =
    let context = Assistance.Expert.context_of_wire context |> Or_error.ok_exn in
    let state, sample = First_pointer.observe state context ~current_move in
    assert (Bool.equal sample should_sample);
    state
  in
  let waiting = First_pointer.Awaiting_eligibility in
  let state =
    check
      waiting
      { first_paint with available = false }
      ~current_move:true
      ~should_sample:false
  in
  let state =
    check
      state
      { first_paint with focused = false }
      ~current_move:true
      ~should_sample:false
  in
  let state =
    check
      state
      { first_paint with composition = Some { anchor = 0L; head = 1L } }
      ~current_move:true
      ~should_sample:false
  in
  assert (First_pointer.equal state Awaiting_eligibility);
  let state = check state first_paint ~current_move:true ~should_sample:true in
  assert (First_pointer.equal state Eligible);
  let state =
    check
      state
      { first_paint with focused = false }
      ~current_move:false
      ~should_sample:false
  in
  ignore
    (check state first_paint ~current_move:true ~should_sample:false : First_pointer.t);
  (* A changed tab/revision or explicit dismissal removes the current move
     before an otherwise eligible native observation arrives. *)
  let state = check waiting first_paint ~current_move:false ~should_sample:false in
  assert (First_pointer.equal state Eligible);
  let queued = First_pointer.new_move () in
  assert (First_pointer.owns ~queued ~current:(Some queued));
  assert (not (First_pointer.owns ~queued ~current:None));
  assert (not (First_pointer.owns ~queued ~current:(Some (First_pointer.new_move ()))))
;;

let verify ~clock ~mono ~workspace runtime connection initialized ~root ~project saved =
  explicit_assistance_probe ();
  first_pointer_probe ();
  location_probe ();
  document_inventory_probe ();
  let path = "src/main.chatml" in
  let baseline =
    let captured =
      Studio_saved_project.Saved.members saved
      |> List.find_exn ~f:(fun source ->
        String.equal (Chatml_source.Id.relative_path (Chatml_source.id source)) path)
    in
    A.Source.create
      ~id:(Chatml_source.id captured)
      ~digest:(Chatml_source.digest captured)
      ~byte_length:(Chatml_source.byte_length captured)
      ~editor_revision:None
    |> get
  in
  let named_opened = ref false in
  Runtime.with_borrowed
    ~authority:(Runtime.Authority.of_initialized initialized)
    ~connect:(fun () ->
      named_opened := true;
      Ok connection)
    ~f:(fun borrowed ->
      let active =
        Scope.member ~path ~baseline ~contents:"retained local draft" ~editor_revision:1
      in
      match
        Scope.run (Local_document borrowed) ~current:(fun () -> true) ~active ~related:[]
      with
      | Error { code = Permission_denied; _ } -> optional (not !named_opened)
      | _ -> failwith "ordinary local editing opened a named runtime connection");
  let scope =
    Scope.Local_project { runtime; root; saved = (fun () -> Ok saved); project }
  in
  navigation_probe scope ~path ~baseline;
  external_probe scope connection ~root ~workspace;
  completion_probe scope ~path ~baseline;
  completion_after_undo_probe scope ~path ~baseline;
  hover_probe scope ~path ~baseline;
  authoring_admission_probe ~clock scope ~path ~baseline;
  let entered, enter = Eio.Promise.create () in
  let concluded, conclude = Eio.Promise.create () in
  let held_first, release_first = Eio.Promise.create () in
  let held_second, release_second = Eio.Promise.create () in
  let retired, retire = Eio.Promise.create () in
  let delivered, deliver = Eio.Promise.create () in
  let requests = ref [] in
  let answers = ref [] in
  let run revision ~current =
    let contents =
      if revision = 5
      then "(* é 😀 *)\r\nlet main input = Task.pure(`String(Helpers.label))\r\n"
      else "(* é 😀 *)\r\nlet main input = Task.pure(`String(Helpers.missing))\r\n"
    in
    let active = Scope.member ~path ~baseline ~contents ~editor_revision:revision in
    let result = Scope.run scope ~current ~active ~related:[] |> get in
    optional
      (Option.equal Int.equal (A.Source.editor_revision result.source) (Some revision));
    requests := revision :: !requests;
    (match revision, result.evidence with
     | 1, Checked (Failed _, diagnostics) ->
       optional
         (List.exists diagnostics ~f:(fun diagnostic ->
            match diagnostic.primary with
            | Some { attribution = Exact _; _ } -> true
            | _ -> false));
       Eio.Promise.resolve enter ();
       Eio.Promise.await held_first;
       Eio.Promise.resolve retire ()
     | 3, Checked (Failed _, _) ->
       Eio.Promise.resolve conclude ();
       Eio.Promise.await held_second
     | 5, Checked (Complete _, []) -> ()
     | _ -> failwith "service did not analyze the exact admitted overlay");
    result
  in
  Eio.Time.with_timeout_exn clock 20. (fun () ->
    let queue = Queue.create ~clock:mono in
    Eio.Fiber.first
      (fun () ->
         Eio.Switch.run (fun sw ->
           Queue.run queue ~sw ~perform:run ~deliver:(fun revision result ->
             answers := (revision, result) :: !answers;
             Eio.Promise.resolve deliver ())))
      (fun () ->
         let offer revision = Queue.offer queue (Some revision) ~equal:Int.equal in
         offer 1;
         Eio.Promise.await entered;
         offer 2;
         offer 3;
         Eio.Promise.await concluded;
         offer 4;
         offer 5;
         (* Both admitted analysis calls are unrelated to the selected session
           transport. It keeps serving real RPC while their replies are held. *)
         ignore (C.Catalog.resolve_workspace connection ~name:"operations" |> get);
         Eio.Promise.resolve release_second ();
         Eio.Promise.await delivered;
         Eio.Promise.resolve release_first ();
         Eio.Promise.await retired;
         Eio.Fiber.yield ();
         (match !answers with
          | [ (5, _) ] -> ()
          | _ -> failwith "stale result published");
         optional (List.equal Int.equal (List.rev !requests) [ 1; 3; 5 ])));
  printf
    "Studio analysis used 3 real contexts, coalesced 2 edits, dropped stale replies, and \
     isolated local draft bytes.\n\
     %!"
;;
