open! Core
module P = Agent_protocol
module A = P.Authoring
module Client = Agent_client.Authoring
module Expected = A.Context.Expected
module Bytes = Chatml_source
module Locations = Analysis_locations
module Lexical = A.Assistance.Lexical
module Analyze = A.Analysis.Analyze

module Draft = struct
  type t =
    { base : A.Source.t
    ; editor : A.Source.t
    ; contents : string
    ; editor_revision : int
    }

  let create ~base ~editor ~contents ~editor_revision =
    { base; editor; contents; editor_revision }
  ;;
end

type input =
  | Semantic of A.Analysis.Target.selector * Lexical.View.t
  | Lexical of Lexical.View.t

type diagnostic =
  { value : A.Analysis.Diagnostic.t
  ; primary : Locations.site option
  ; related : (A.Analysis.Diagnostic.Related.t * Locations.site) list
  }

type evidence =
  | Checked of Analyze.t * diagnostic list
  | Scanned of Lexical.Result.t * P.Error.t option

module Classification = struct
  type role =
    | Module
    | Member
    | Type
    | Variant

  type fidelity =
    | Certified
    | Syntax_only

  type t =
    { fidelity : fidelity
    ; spans : (A.Analysis.Byte_range.t * role) list
    ; partial : bool
    }

  let span ~source site role =
    let open A.Analysis in
    let selected =
      match Site.projection site with
      | None -> Some (Site.native site)
      | Some (Authored_exact range) -> Some range
      | Some (External_origin _ | Approximate_declaration _) -> None
    in
    Option.bind selected ~f:(fun range ->
      Option.some_if (A.Source.equal source (Byte_range.source range)) (range, role))
  ;;

  let syntax ~source sites ~partial =
    let spans =
      List.filter_map sites ~f:(fun syntax_site ->
        let open A.Analysis.Syntax_site in
        let classification =
          match role syntax_site with
          | Module_binder | Module_reference -> Some Module
          | Type_binder
          | Type_parameter_binder
          | Type_reference
          | Constraint_name
          | Constraint_parameter_reference -> Some Type
          | Variant_tag -> Some Variant
          | Value_reference | Value_binder | Signature_value_binder | Field_label -> None
        in
        Option.bind classification ~f:(span ~source (site syntax_site)))
    in
    { fidelity = Syntax_only; spans; partial }
  ;;

  let qualified_identifiers scan contents =
    List.filter_map (Lexical.Result.spans scan) ~f:(fun span ->
      match Lexical.Span.role span with
      | Identifier ->
        let range = Lexical.Span.range span in
        let start = Lexical.Range.start_byte range in
        let stop = Lexical.Range.end_byte range in
        Option.some_if
          (start < stop
           && stop < String.length contents
           && Char.is_uppercase contents.[start]
           && Char.equal contents.[stop] '.')
          start
      | Keyword
      | Operator
      | Punctuation
      | String_literal
      | Number_literal
      | Boolean_literal
      | Comment
      | Type_variable
      | Variant_tag
      | Tag_name
      | Attribute_name
      | Attribute_value
      | Raw_delimiter
      | Raw_text
      | Script_body -> None)
  ;;

  let certified
        client
        ~current
        ~source
        ~contents
        ~lexical
        ~capture
        ~snapshot
        ~validated_graph
    =
    let open Option.Let_syntax in
    let module Query = A.Analysis.Query in
    let%bind scan = lexical in
    let%bind points =
      match Lexical.Result.owner scan with
      | Chatml _ when current () -> Some (qualified_identifiers scan contents)
      | Chatml _ | Chatmd _ -> None
    in
    (* Sample at most four qualified identifiers per check. Each query only
       colors the typed sites the host returns. *)
    let requested, omitted = List.split_n points 4 in
    let query (spans, partial) byte_offset =
      if current ()
      then (
        let response =
          let%bind request =
            Query.Request.create
              ~evidence:(Certified { capture; snapshot; validated_graph })
              ~source
              ~byte_offset
              ~kind:References
              ~max_items:64
            |> Result.ok
          in
          Client.query_semantics client request |> Result.ok
        in
        match Option.map response ~f:Query.payload with
        | Some (References_result (Available { items; truncated })) ->
          let matches =
            List.filter_map items ~f:(fun item ->
              let open Query.Item in
              let role : role option =
                match reference_target item with
                | Configured_module _ -> Some Module
                | Language_type _ -> Some Type
                | Unlocated_module_member -> Some Member
                | Symbol _ | Structural_label -> None
              in
              Option.bind role ~f:(span ~source (reference_selection item)))
          in
          List.rev_append matches spans, partial || truncated
        | None
        | Some
            ( References_result (Unavailable _)
            | Definitions_result _
            | Type_result _
            | No_exact_authored_point
            | Candidates_result _
            | Configured_modules_result _
            | Configured_exports_result _
            | Syntax_result _
            | Navigation_result _ ) -> spans, true)
      else spans, true
    in
    let spans, partial =
      List.fold requested ~init:([], not (List.is_empty omitted)) ~f:query
    in
    Some { fidelity = Certified; spans; partial }
  ;;
end

type t =
  { context : Expected.t
  ; source : A.Source.t
  ; evidence : evidence
  ; provisional : A.Analysis.Prefix.provisional option
  ; lexical : Lexical.Result.t option
  ; classification : Classification.t option
  ; editors : (A.Source.t * A.Source.t) list
  }

module Workspace = struct
  type t =
    { source_at : string -> A.Source.t option
    ; path_of : Bytes.Id.t -> string option
    }

  let project sources ~source_id =
    let inventory =
      List.map sources ~f:(fun source -> A.Source.id source, source)
      |> Map.of_alist_exn (module Bytes.Id)
    in
    let source_at member = Option.bind (source_id member) ~f:(Map.find inventory) in
    let path_of id =
      let path = Bytes.Id.relative_path id in
      Option.some_if
        (Option.exists (source_at path) ~f:(fun source ->
           Bytes.Id.equal id (A.Source.id source)))
        path
    in
    { source_at; path_of }
  ;;

  let document source ~member =
    { source_at = (fun path -> Option.some_if (String.equal path member) source)
    ; path_of = (fun id -> Option.some_if (Bytes.Id.equal id (A.Source.id source)) member)
    }
  ;;

  let source t ~member = t.source_at member
  let member t id = t.path_of id
end

type prepared =
  { client : Client.t
  ; current : unit -> bool
  ; input : input
  ; admit_script : (document:A.Source.t -> A.Analysis.Target.script_stamp -> bool) option
  ; context : Expected.t
  ; source : A.Source.t
  ; active : Draft.t
  ; sources : (A.Source.t * Draft.t) list
  ; workspace : Workspace.t
  ; document_root : P.Id.Authoring_root.t option
  }

type drafts =
  { active : Draft.t
  ; related : Draft.t list
  ; workspace : Workspace.t
  }

let failure code message = Error (P.Error.create code ~message ~retryable:false ())

let check_current current =
  if current () then Ok () else failure Interrupted "The analysis input changed."
;;

let check_prefix client ~current ~context ~source ~byte_offset target =
  let module Prefix = A.Analysis.Prefix in
  let open Result.Let_syntax in
  let%bind () = check_current current in
  let%bind request =
    Prefix.Request.create ~context ~target ~source ~cursor_byte:byte_offset
  in
  let%map result = Client.analyze_prefix client request in
  match result with
  | Provisional receipt -> Some receipt
  | Unavailable _ -> None
;;

let provisional client ~current ~context ~source ~byte_offset target =
  check_prefix client ~current ~context ~source ~byte_offset target
  |> Result.ok
  |> Option.join
;;

let bound (drafts : Draft.t list) =
  if
    List.length drafts <= 6
    && List.sum (module Int) drafts ~f:(fun draft -> String.length draft.contents)
       <= 1024 * 1024
    && not
         (List.contains_dup drafts ~compare:(fun a b ->
            Bytes.Id.compare (A.Source.id a.base) (A.Source.id b.base)))
  then Ok ()
  else failure Resource_limit "The open drafts exceed the Studio analysis limit."
;;

let replace client ~current ~context (draft : Draft.t) =
  let open Result.Let_syntax in
  let%bind () = check_current current in
  let checkpoint = Eio.Fiber.check in
  let digest = Bytes.Digest.of_contents draft.contents ~checkpoint in
  if
    Bytes.Digest.equal digest (A.Source.digest draft.base)
    && Int.equal (String.length draft.contents) (A.Source.byte_length draft.base)
  then Ok draft.base
  else (
    let%bind request =
      A.Document.Version_request.create
        ~context:(Expected.of_view !context)
        ~source_id:(A.Source.id draft.base)
    in
    let%bind expected = Client.document_version client request in
    let%bind () = check_current current in
    if not (A.Source.equal draft.base (A.Document.Version.source expected))
    then failure Conflict "The captured source changed before analysis."
    else (
      let%bind request =
        A.Document.Replace_request.create
          ~expected
          ~next_editor_revision:draft.editor_revision
          ~contents:draft.contents
      in
      let%bind receipt = Client.replace_document client request in
      context := receipt.context;
      let confirmed = A.Document.Version.source receipt.version in
      if Bytes.Digest.equal digest (A.Source.digest confirmed)
      then Ok confirmed
      else failure Conflict "The host acknowledged different draft bytes."))
;;

let validate_script admit_script ~source (result : Analyze.t) =
  match admit_script, result with
  | None, _ | Some _, Unavailable _ -> Ok ()
  | Some admits, (Complete { capture; _ } | Failed { capture; _ }) ->
    (match A.Analysis.Capture.target capture with
     | Script_input stamp when admits ~document:source stamp -> Ok ()
     | Project_input | Script_input _ ->
       failure Conflict "The host checked a different ChatMD declaration.")
;;

let semantic client ~current ~context ~source ~admit_script ~drafts target =
  let open Result.Let_syntax in
  let%bind request = Analyze.Request.create ~context ~target in
  let%bind result = Client.analyze client request in
  let%map () = validate_script admit_script ~source result in
  let diagnostics =
    match result with
    | Analyze.Complete { diagnostics; _ } | Failed { diagnostics; _ } -> diagnostics
    | Unavailable _ -> []
  in
  let indexes =
    List.map drafts ~f:(fun (source, contents) ->
      source, lazy (Locations.create source ~contents))
  in
  let authored source =
    List.find indexes ~f:(fun (known, _) -> A.Source.equal source known)
    |> Option.bind ~f:(fun (_, index) -> Lazy.force index)
  in
  let external_reads = ref [] in
  let remaining_reads = ref 2 in
  let inventory =
    lazy
      (let%bind request =
         A.Source_read.List_request.create
           ~context
           ~package_namespace:None
           ~directory:None
       in
       let%bind response = Client.list_sources client request in
       if A.Source_read.List_result.truncated response
       then failure Resource_limit "The external source inventory is incomplete."
       else Ok (A.Source_read.List_result.sources response))
  in
  let external_read ~member ~digest =
    match
      List.find !external_reads ~f:(fun (name, known, _) ->
        String.equal name member && Bytes.Digest.equal digest known)
    with
    | Some (_, _, index) -> index
    | None when !remaining_reads > 0 && current () ->
      Int.decr remaining_reads;
      let read =
        let open Option.Let_syntax in
        let%bind sources = Lazy.force inventory |> Result.ok in
        let candidates =
          List.filter sources ~f:(fun source ->
            String.equal member (Bytes.Id.relative_path (A.Source.id source))
            && Bytes.Digest.equal digest (A.Source.digest source))
        in
        match candidates with
        | [ source ] when current () && A.Source.byte_length source <= 256 * 1024 ->
          let%bind request =
            A.Source_read.Read_request.create ~context ~source_id:(A.Source.id source)
            |> Result.ok
          in
          let%bind receipt = Client.read_source client request |> Result.ok in
          Locations.create source ~contents:(A.Source_read.Read_result.contents receipt)
        | _ -> None
      in
      external_reads := (member, digest, read) :: !external_reads;
      read
    | None -> None
  in
  let project site = Locations.project site ~authored ~external_read in
  let diagnostics =
    List.map diagnostics ~f:(fun value ->
      let module Diagnostic = A.Analysis.Diagnostic in
      let primary = Option.map (Diagnostic.site value) ~f:project in
      let related =
        List.map (Diagnostic.related value) ~f:(fun related ->
          related, project (Diagnostic.Related.site related))
      in
      { value; primary; related })
  in
  Checked (result, diagnostics)
;;

let with_source ?admit_script client ~current ~open_context ~drafts ~input ~f =
  let open Result.Let_syntax in
  let%bind () = check_current current in
  let%bind initial, basis = open_context () in
  let context = ref initial in
  Exn.protect
    ~finally:(fun () ->
      Eio.Cancel.protect (fun () ->
        let expected = Expected.of_view !context in
        ignore
          (Client.close_context client (A.Context.Close_request.create ~expected)
           : (_, _) result)))
    ~f:(fun () ->
      let%bind () = check_current current in
      let%bind { active; related; workspace } = drafts initial basis in
      let%bind () = bound (active :: related) in
      let%bind source = replace client ~current ~context active in
      let%bind rest =
        List.fold_result related ~init:[] ~f:(fun captured (draft : Draft.t) ->
          let%map source = replace client ~current ~context draft in
          (source, draft) :: captured)
      in
      let sources = (source, active) :: rest in
      let context = Expected.of_view !context in
      let document_root =
        match A.Context.origin initial with
        | Host_document { root; _ } -> Some root
        | Supplied_document _ | Host_project _ | Uploaded_project _ -> None
      in
      let%bind () = check_current current in
      let result =
        f
          { client
          ; current
          ; input
          ; admit_script
          ; context
          ; source
          ; active
          ; sources
          ; workspace
          ; document_root
          }
      in
      if Client.is_current_context client context && current ()
      then result
      else failure Interrupted "The analysis context changed.")
;;

let scan_lexical ~client ~current ~context ~source ~view =
  let open Result.Let_syntax in
  let%bind () = check_current current in
  let%bind request = Lexical.Request.create ~context ~source ~view in
  Client.lexical client request
;;

let analyze { client; current; input; admit_script; context; source; active; sources; _ } =
  let open Result.Let_syntax in
  let scan view = scan_lexical ~client ~current ~context ~source ~view in
  let%bind evidence, lexical, classification, provisional =
    match input with
    | Semantic (target, view) ->
      let drafts =
        List.map sources ~f:(fun (source, (draft : Draft.t)) -> source, draft.contents)
      in
      (match semantic client ~current ~context ~source ~admit_script ~drafts target with
       | Error
           ({ P.Error.code = Interrupted | Server_shutting_down; retryable = true; _ } as
            error) -> Error error
       | Error error ->
         (match scan view with
          | Ok result -> Ok (Scanned (result, Some error), Some result, None, None)
          | Error _ -> Error error)
       | Ok evidence ->
         let lexical = Result.ok (scan view) in
         let classification =
           match evidence with
           | Checked (Analyze.Failed { syntax; truncated_syntax; _ }, _) ->
             Some (Classification.syntax ~source syntax ~partial:truncated_syntax)
           | Checked (Complete { capture; snapshot; validated_graph; _ }, _) ->
             Classification.certified
               client
               ~current
               ~source
               ~contents:active.contents
               ~lexical
               ~capture
               ~snapshot
               ~validated_graph
           | Checked (Unavailable _, _) | Scanned _ -> None
         in
         let provisional =
           match target, evidence with
           | Project, Checked (Failed { phase = Parse { source = parsed; _ }; _ }, _)
             when A.Source.equal source parsed ->
             provisional
               client
               ~current
               ~context
               ~source
               ~byte_offset:(A.Source.byte_length source)
               target
           | _ -> None
         in
         Ok (evidence, lexical, classification, provisional))
    | Lexical view ->
      let%map result = scan view in
      Scanned (result, None), Some result, None, None
  in
  let editors =
    List.map sources ~f:(fun (source, (draft : Draft.t)) -> draft.editor, source)
  in
  Ok { context; source; evidence; provisional; lexical; classification; editors }
;;

module Assistance = struct
  module Suggestions = A.Assistance.Assistance
  module Query = A.Analysis.Query

  let source (prepared : prepared) = prepared.source
  let document_root (prepared : prepared) = prepared.document_root

  let complete (prepared : prepared) ~byte_offset ~max_items =
    let open Result.Let_syntax in
    let%bind () = check_current prepared.current in
    let%bind request =
      Suggestions.Request.create
        ~context:prepared.context
        ~source:prepared.source
        ~cursor_byte:byte_offset
        ~max_items
    in
    Client.assist prepared.client request
  ;;

  type template_replacement =
    | Script_body
    | Project_entry

  let complete_checked_template (prepared : prepared) ~byte_offset =
    let open Result.Let_syntax in
    let%bind () = check_current prepared.current in
    match prepared.input with
    | Semantic (target, view)
      when Client.feature_selected prepared.client A.Features.semantic
           && Client.feature_selected prepared.client A.Features.assistance ->
      let%bind request = Analyze.Request.create ~context:prepared.context ~target in
      let%bind answer =
        Client.analyze prepared.client (Analyze.Request.with_checked_template request)
      in
      let%bind () =
        validate_script prepared.admit_script ~source:prepared.source answer
      in
      (match answer with
       | Unavailable _ -> Ok None
       | Complete _ | Failed _ ->
         let%map suggestions = complete prepared ~byte_offset ~max_items:1 in
         let replacement =
           match view with
           | Chatml -> Project_entry
           | Chatmd_authored | Chatmd_effective -> Script_body
         in
         List.find_map (Suggestions.Result.items suggestions) ~f:(fun suggestion ->
           match Suggestions.Suggestion.evidence suggestion with
           | Checked_template _ -> Some (replacement, suggestion)
           | _ -> None))
    | Semantic _ | Lexical _ -> Ok None
  ;;

  type checked =
    { prepared : prepared
    ; capture : A.Analysis.Capture.t
    ; snapshot : A.Analysis.Snapshot_id.t
    ; validated_graph : Bytes.Digest.t
    ; mutable indexes : (A.Source.t * Locations.index option) list
    ; mutable external_indexes : (A.Source.t * Locations.index option) list
    ; mutable remaining_reads : int
    }

  let query
        { prepared; capture; snapshot; validated_graph; _ }
        ~source
        ~byte_offset
        ~kind
        ~max_items
    =
    let open Result.Let_syntax in
    let%bind () = check_current prepared.current in
    let%bind request =
      Query.Request.create
        ~evidence:(Certified { capture; snapshot; validated_graph })
        ~source
        ~byte_offset
        ~kind
        ~max_items
    in
    Result.map (Client.query_semantics prepared.client request) ~f:Query.payload
  ;;

  let check (prepared : prepared) =
    let open Result.Let_syntax in
    let%bind () = check_current prepared.current in
    match prepared.input with
    | Lexical _ -> Ok None
    | Semantic (target, _) ->
      let%bind request = Analyze.Request.create ~context:prepared.context ~target in
      let%bind answer = Client.analyze prepared.client request in
      let%map () = validate_script prepared.admit_script ~source:prepared.source answer in
      (match answer with
       | Complete { capture; snapshot; validated_graph; _ } ->
         Some
           { prepared
           ; capture
           ; snapshot
           ; validated_graph
           ; indexes = []
           ; external_indexes = []
           ; remaining_reads = 4
           }
       | Failed _ | Unavailable _ -> None)
  ;;

  let environment checked = A.Analysis.Capture.environment checked.capture

  let script_id checked =
    match A.Analysis.Capture.target checked.capture with
    | Script_input stamp -> Some (A.Analysis.Target.script_id stamp)
    | Project_input -> None
  ;;

  type member =
    { name : string
    ; replace : A.Analysis.Byte_range.t
    ; display : Query.Display.t option
    ; provisional : bool
    }

  let qualifier (prepared : prepared) ~byte_offset =
    let open Result.Let_syntax in
    let%bind request =
      Lexical.Request.create
        ~context:prepared.context
        ~source:prepared.source
        ~view:Chatml
    in
    let%map scan = Client.lexical prepared.client request in
    let identifiers =
      List.filter_map (Lexical.Result.spans scan) ~f:(fun span ->
        match Lexical.Span.role span with
        | Identifier ->
          let range = Lexical.Span.range span in
          Some (Lexical.Range.start_byte range, Lexical.Range.end_byte range)
        | _ -> None)
    in
    let first, last =
      List.find identifiers ~f:(fun (start, finish) ->
        start <= byte_offset && byte_offset <= finish)
      |> Option.value ~default:(byte_offset, byte_offset)
    in
    let contents = prepared.active.contents in
    let open Option.Let_syntax in
    let%bind () = Option.some_if (first > 0 && Char.equal contents.[first - 1] '.') () in
    let%bind start, stop =
      List.find identifiers ~f:(fun (_, stop) -> Int.equal stop (first - 1))
    in
    let%bind () =
      Option.some_if (start < stop && Char.is_uppercase contents.[start]) ()
    in
    let%map replace =
      A.Analysis.Byte_range.create
        ~source:prepared.source
        ~start_byte:first
        ~end_byte:last
      |> Result.ok
    in
    ( String.sub contents ~pos:start ~len:(stop - start)
    , String.sub contents ~pos:first ~len:(byte_offset - first)
    , start
    , replace )
  ;;

  let module_exports answer ~qualifier =
    let open Option.Let_syntax in
    let%bind modules =
      match answer with
      | Query.Configured_modules_result (Selected page) -> Some page.items
      | _ -> None
    in
    let%bind found =
      match
        List.filter modules ~f:(fun item ->
          String.equal qualifier (Query.Item.configured_module_name item)
          && Option.is_none (Query.Item.configured_module_shadowed_by item))
      with
      | [ item ] -> Some item
      | _ -> None
    in
    match Query.Item.configured_module_exports found with
    | Available exports -> Some (Query.Item.export_values exports).items
    | Unavailable _ -> None
  ;;

  type qualified_members =
    | Not_applicable
    | Members of member list
    | Unavailable

  let first_use (prepared : prepared) ~byte_offset ~max_items ~replace ~otherwise =
    let open Result.Let_syntax in
    let%bind prefix =
      check_prefix
        prepared.client
        ~current:prepared.current
        ~context:prepared.context
        ~source:prepared.source
        ~byte_offset
        A.Analysis.Target.project
    in
    match prefix with
    | None -> otherwise ()
    | Some receipt ->
      let module Prefix = A.Analysis.Prefix in
      let%bind () = check_current prepared.current in
      let%bind request =
        Query.Request.create
          ~evidence:(Provisional receipt)
          ~source:(Prefix.full_source receipt)
          ~byte_offset:(Prefix.cursor_byte receipt)
          ~kind:Check_configured_exports
          ~max_items
      in
      let%bind answer = Client.query_semantics prepared.client request in
      (match Query.payload answer with
       | Configured_exports_result (Checked_members { items; _ }) ->
         Ok
           (Members
              (List.map items ~f:(fun ({ name; signature } : Query.configured_member) ->
                 { name; replace; display = Some signature; provisional = true })))
       | Configured_exports_result Qualifier_shadowed -> Ok Not_applicable
       | Configured_exports_result (Qualifier_unavailable | Configured_module_unchecked)
         -> Ok Unavailable
       | _ -> failure Conflict "The host returned different configured members.")
  ;;

  let captured_members
        (prepared : prepared)
        ~allow_prefix
        ~byte_offset
        ~max_items
        (qualifier, prefix, alias_byte, replace)
    =
    let open Result.Let_syntax in
    let%bind checked = check prepared in
    let%map answer =
      match checked with
      | Some checked ->
        query
          checked
          ~source:prepared.source
          ~byte_offset:alias_byte
          ~kind:Configured_modules
          ~max_items
        |> Result.map ~f:(fun answer -> Some (answer, false))
      | None when allow_prefix ->
        let%bind prefix =
          check_prefix
            prepared.client
            ~current:prepared.current
            ~context:prepared.context
            ~source:prepared.source
            ~byte_offset
            A.Analysis.Target.project
        in
        (match prefix with
         | None -> Ok None
         | Some receipt ->
           let%bind () = check_current prepared.current in
           let%bind request =
             Query.Request.create
               ~evidence:(Provisional receipt)
               ~source:(A.Analysis.Prefix.prefix_source receipt)
               ~byte_offset:(A.Analysis.Prefix.end_byte receipt)
               ~kind:Configured_modules
               ~max_items
           in
           Client.query_semantics prepared.client request
           |> Result.map ~f:(fun answer -> Some (Query.payload answer, true)))
      | None -> Ok None
    in
    match answer with
    | None -> Not_applicable
    | Some (answer, provisional) ->
      (match module_exports answer ~qualifier with
       | None -> Not_applicable
       | Some items ->
         Members
           (List.filter_map items ~f:(fun item ->
              let name = Query.Item.binding_name item in
              Option.some_if
                (String.is_prefix name ~prefix)
                { name
                ; replace
                ; display = Query.Item.binding_selected_signature item
                ; provisional
                })))
  ;;

  let qualified_members (prepared : prepared) ~byte_offset ~max_items =
    let open Result.Let_syntax in
    let%bind () = check_current prepared.current in
    let%bind () =
      if byte_offset >= 0 && byte_offset <= A.Source.byte_length prepared.source
      then Ok ()
      else failure Invalid_request "The caret is outside the selected source."
    in
    let first_use_selected =
      Client.feature_selected prepared.client A.Features.configured_exports
    in
    let semantic_selected = Client.feature_selected prepared.client A.Features.semantic in
    let lexical_selected = Client.feature_selected prepared.client A.Features.lexical in
    match prepared.input with
    | Semantic (Project, Chatml) when semantic_selected && lexical_selected ->
      let%bind qualified = qualifier prepared ~byte_offset in
      (match qualified with
       | None -> Ok Not_applicable
       | Some ((_, _, _, replace) as qualified) when first_use_selected ->
         let otherwise () =
           let%map captured =
             captured_members
               prepared
               ~allow_prefix:false
               ~byte_offset
               ~max_items
               qualified
           in
           match captured with
           | Not_applicable -> Unavailable
           | Members _ | Unavailable -> captured
         in
         first_use prepared ~byte_offset ~max_items ~replace ~otherwise
       | Some qualified ->
         captured_members prepared ~allow_prefix:true ~byte_offset ~max_items qualified)
    | Semantic _ | Lexical _ -> Ok Not_applicable
  ;;

  let type_at checked ~byte_offset =
    let kind : Query.kind option =
      match checked.prepared.input with
      | Semantic (_, Chatml) -> Some Type_at
      | Semantic (_, Chatmd_authored)
        when Client.feature_selected checked.prepared.client A.Features.authored_type_at
        -> Some Authored_type_at
      | Semantic (_, (Chatmd_authored | Chatmd_effective)) | Lexical _ -> None
    in
    match kind with
    | None -> Ok None
    | Some kind ->
      let open Result.Let_syntax in
      let%bind answer =
        query checked ~source:checked.prepared.source ~byte_offset ~kind ~max_items:1
      in
      (match answer with
       | Type_result value -> Ok (Some value)
       | No_exact_authored_point -> Ok None
       | _ -> failure Conflict "The host returned different symbol information.")
  ;;

  let lexical_source_matches scan ~source =
    match Lexical.Result.owner scan with
    | Chatml owner | Chatmd { captured_source = owner; view = Authored; _ } ->
      A.Source.equal source owner
    | Chatmd _ -> false
  ;;

  module Hover_scan = struct
    type state =
      | Unread
      | Sampled of Lexical.Result.t option

    type t = { mutable state : state }

    let create () = { state = Unread }

    let for_source t (prepared : prepared) ~lexical =
      let { client; current; context; source; input; _ } = prepared in
      let exact scan = lexical_source_matches scan ~source in
      match Option.filter lexical ~f:exact with
      | Some _ as scan ->
        t.state <- Sampled scan;
        scan
      | None ->
        (match t.state with
         | Sampled scan -> Option.filter scan ~f:exact
         | Unread ->
           (* Reserve the single supplementary scan even if this hover is cancelled. *)
           t.state <- Sampled None;
           let view =
             match input with
             | Semantic (_, view) | Lexical view -> view
           in
           let scan =
             if Client.feature_selected client A.Features.lexical
             then
               scan_lexical ~client ~current ~context ~source ~view
               |> Result.ok
               |> Option.filter ~f:exact
             else None
           in
           t.state <- Sampled scan;
           scan)
    ;;
  end

  let lexical_symbol_range scan ~byte_offset =
    List.find_map (Lexical.Result.spans scan) ~f:(fun span ->
      match Lexical.Span.role span with
      | Identifier | Type_variable | Variant_tag ->
        let range = Lexical.Span.range span in
        let start_byte = Lexical.Range.start_byte range in
        let end_byte = Lexical.Range.end_byte range in
        Option.some_if
          (start_byte <= byte_offset && byte_offset < end_byte)
          (start_byte, end_byte)
      | _ -> None)
  ;;

  let pointer_range contents ~byte_offset =
    let length = String.length contents in
    if byte_offset < 0 || byte_offset >= length
    then None
    else (
      match contents.[byte_offset] with
      | '\n' when byte_offset > 0 && Char.equal contents.[byte_offset - 1] '\r' -> None
      | '\r' when byte_offset + 1 < length && Char.equal contents.[byte_offset + 1] '\n'
        -> Some (byte_offset, byte_offset + 2)
      | _ ->
        let decoded = Stdlib.String.get_utf_8_uchar contents byte_offset in
        Option.some_if
          (Stdlib.Uchar.utf_decode_is_valid decoded)
          (byte_offset, byte_offset + Stdlib.Uchar.utf_decode_length decoded))
  ;;

  let hover_at checked ~scan ~lexical ~byte_offset =
    let open Result.Let_syntax in
    let%map selected = type_at checked ~byte_offset in
    match selected with
    | Some (Selected display) ->
      let { source; active; _ } = checked.prepared in
      let occurrence =
        let lexical = Hover_scan.for_source scan checked.prepared ~lexical in
        match Option.bind lexical ~f:(lexical_symbol_range ~byte_offset) with
        | Some _ as symbol -> symbol
        | None -> pointer_range active.contents ~byte_offset
      in
      Option.bind occurrence ~f:(fun (start_byte, end_byte) ->
        A.Analysis.Byte_range.create ~source ~start_byte ~end_byte
        |> Result.ok
        |> Option.map ~f:(fun range -> display, range))
    | Some (Missing _ | Ambiguous _) | None -> None
  ;;

  type navigation_position =
    | Editor_byte of int
    | Compiled_script_byte of int

  let navigate checked ~position ~purpose ~after ~max_items =
    let open Result.Let_syntax in
    let%bind source, byte_offset, (coordinates : Query.navigation_coordinates) =
      match position with
      | Editor_byte byte_offset ->
        let coordinates =
          match checked.prepared.input with
          | Semantic (_, Chatml) | Lexical Chatml -> Query.Compiled_source
          | Semantic (_, (Chatmd_authored | Chatmd_effective))
          | Lexical (Chatmd_authored | Chatmd_effective) -> Authored_document
        in
        Ok (checked.prepared.source, byte_offset, coordinates)
      | Compiled_script_byte byte_offset ->
        (match A.Analysis.Capture.target checked.capture with
         | Script_input target ->
           Ok
             ( A.Analysis.Target.selected_script_source target
             , byte_offset
             , Compiled_source )
         | Project_input -> failure Invalid_request "No checked script is selected.")
    in
    let kind = Query.Navigate { purpose; coordinates; after } in
    let%bind answer = query checked ~source ~byte_offset ~kind ~max_items in
    match answer with
    | Navigation_result value -> Ok value
    | _ -> failure Conflict "The host returned a different navigation result."
  ;;

  type reveal =
    { member : string
    ; location : Locations.exact
    }

  type destination =
    { site : A.Analysis.Site.t
    ; reveal : reveal option
    }

  let index checked source =
    match List.Assoc.find checked.indexes source ~equal:A.Source.equal with
    | Some index -> index
    | None ->
      let prepared = checked.prepared in
      let contents =
        match List.Assoc.find prepared.sources source ~equal:A.Source.equal with
        | Some draft -> Some draft.contents
        | None ->
          let open Option.Let_syntax in
          let identity = A.Source.id source in
          let%bind () =
            Option.some_if
              (checked.remaining_reads > 0 && A.Source.byte_length source <= 256 * 1024)
              ()
          in
          checked.remaining_reads <- checked.remaining_reads - 1;
          let%bind request =
            A.Source_read.Read_request.create
              ~context:prepared.context
              ~source_id:identity
            |> Result.ok
          in
          let%bind receipt = Client.read_source prepared.client request |> Result.ok in
          Option.some_if
            (A.Source.equal source (A.Source_read.Read_result.source receipt))
            (A.Source_read.Read_result.contents receipt)
      in
      let index =
        Option.bind contents ~f:(fun contents -> Locations.create source ~contents)
      in
      checked.indexes <- (source, index) :: checked.indexes;
      index
  ;;

  type external_script =
    { script_id : string
    ; environment : string
    ; fingerprint : Bytes.Digest.t
    ; source : A.Source.t
    ; contents : string
    }

  let read_external checked source =
    let prepared = checked.prepared in
    let open Result.Let_syntax in
    let%bind () = check_current prepared.current in
    let%bind root =
      match document_root prepared with
      | Some root -> Ok root
      | None ->
        failure
          Workspace_unavailable
          "Open this ChatMD from an authorized Project to open its external script."
    in
    let member = Bytes.Id.relative_path (A.Source.id source) in
    let%bind () =
      if checked.remaining_reads > 0 && A.Source.byte_length source <= 256 * 1024
      then Ok ()
      else failure Resource_limit "The external script exceeds an assistance limit."
    in
    checked.remaining_reads <- checked.remaining_reads - 1;
    let module Read = A.Source_read in
    let%bind request = Read.Host_read_request.create ~root ~member in
    let%bind read = Client.read_host_member prepared.client request in
    let contents = Read.Host_read_result.contents read in
    let%bind () = check_current prepared.current in
    match Locations.create source ~contents with
    | None -> failure Conflict "The external script changed. Open it again from ChatMD."
    | Some index -> Ok (contents, index)
  ;;

  let external_script checked =
    let open Result.Let_syntax in
    match A.Analysis.Capture.target checked.capture with
    | Project_input -> failure Invalid_request "Select a ChatMD script first."
    | Script_input script ->
      let source = A.Analysis.Target.selected_script_source script in
      let%map contents, _ = read_external checked source in
      { script_id = A.Analysis.Target.script_id script
      ; environment = environment checked
      ; fingerprint = A.Analysis.Capture.input_fingerprint checked.capture
      ; source
      ; contents
      }
  ;;

  let external_position checked ~source ~fingerprint ~byte_offset =
    match A.Analysis.Capture.target checked.capture with
    | Script_input stamp
      when A.Source.equal source (A.Analysis.Target.selected_script_source stamp)
           && Bytes.Digest.equal
                fingerprint
                (A.Analysis.Capture.input_fingerprint checked.capture) ->
      Ok (Compiled_script_byte byte_offset)
    | Project_input | Script_input _ ->
      failure Conflict "The external script changed. Open it again from ChatMD."
  ;;

  let external_index checked source ~member ~digest =
    let identity = A.Source.id source in
    let is_selected_script =
      match A.Analysis.Capture.target checked.capture with
      | Script_input target ->
        A.Source.equal source (A.Analysis.Target.selected_script_source target)
      | Project_input -> false
    in
    if
      not
        (String.equal member (Bytes.Id.relative_path identity)
         && is_selected_script
         && Bytes.Digest.equal digest (A.Source.digest source))
    then None
    else (
      match List.Assoc.find checked.external_indexes source ~equal:A.Source.equal with
      | Some index -> index
      | None ->
        let index = Result.ok (read_external checked source) |> Option.map ~f:snd in
        checked.external_indexes <- (source, index) :: checked.external_indexes;
        index)
  ;;

  let destination ?(native_script = false) checked site =
    let open Result.Let_syntax in
    let prepared = checked.prepared in
    let%bind () =
      if prepared.current () then Ok () else failure Interrupted "The source changed."
    in
    let native = A.Analysis.Site.native site in
    let authored range =
      let open Option.Let_syntax in
      let%bind member =
        Workspace.member
          prepared.workspace
          (A.Source.id (A.Analysis.Byte_range.source range))
      in
      let%map location = Locations.exact_range range ~authored:(index checked) in
      { member; location }
    in
    let reveal =
      match A.Analysis.Site.projection site with
      | Some (Authored_exact range) -> authored range
      | None when native_script ->
        let source = A.Analysis.Byte_range.source native in
        let member = Bytes.Id.relative_path (A.Source.id source) in
        let index source =
          external_index checked source ~member ~digest:(A.Source.digest source)
        in
        Option.map (Locations.exact_range native ~authored:index) ~f:(fun location ->
          { member; location })
      | None -> authored native
      | Some (Approximate_declaration _) -> None
      | Some (External_origin _) ->
        let source = A.Analysis.Byte_range.source native in
        let projection =
          Locations.project
            site
            ~authored:(fun _ -> None)
            ~external_read:(external_index checked source)
        in
        (match projection.attribution with
         | External { member; admitted = Some location; _ } -> Some { member; location }
         | _ -> None)
    in
    if prepared.current ()
    then Ok { site; reveal }
    else failure Interrupted "The source changed."
  ;;

  let declaration_destination checked =
    let open Result.Let_syntax in
    match A.Analysis.Capture.target checked.capture with
    | Project_input -> failure Invalid_request "Select a ChatMD script first."
    | Script_input script ->
      let offset = A.Analysis.Target.declaration_start_byte script in
      let%bind native =
        A.Analysis.Byte_range.create
          ~source:(A.Analysis.Target.document_source script)
          ~start_byte:offset
          ~end_byte:offset
      in
      let%bind site = A.Analysis.Site.create ~native ~projection:None in
      destination checked site
  ;;
end
