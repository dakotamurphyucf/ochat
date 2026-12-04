open Core
module Captured = Chatml_source
module Semantics = Chatml_semantics
module Snapshot = Semantics.Snapshot
module Wire = Agent_protocol.Authoring_analysis
module Budget = Authoring_query_budget
module Evidence = Authoring_query_evidence
module Fact = Authoring_query_fact
module Site = Authoring_query_site
module Error = Authoring_query_error

let evidence_error = function
  | Evidence.Evidence_mismatch -> Error.Evidence_mismatch
  | Stale_source -> Stale_source
  | Source_unavailable -> Source_unavailable
;;

let budget_error = function
  | Budget.Work_limit -> Error.Work_limit
  | Label_byte_limit -> Label_byte_limit
  | Member_edge_limit -> Member_edge_limit
;;

let query result = Result.map_error result ~f:(fun error -> Error.Query error)

let admit_payload request payload =
  Wire.Query.create ~request ~payload
  |> Result.map_error ~f:(fun error -> Error.Wire error)
  |> Result.map ~f:(fun _ -> payload)
;;

let limits budget request =
  Snapshot.Query_limits.create
    ~max_results:
      (Int.min (Budget.max_items budget) (Wire.Query.Request.max_items request))
    ~max_work_steps:(Budget.max_work_steps budget)
  |> Or_error.ok_exn
;;

let page budget ~max_items ~truncated ~charge_item items ~f =
  let rec collect count reversed = function
    | [] -> Ok { Wire.Query.items = List.rev reversed; truncated }
    | _ :: _ when count >= max_items ->
      Ok { Wire.Query.items = List.rev reversed; truncated = true }
    | item :: rest ->
      if charge_item && not (Budget.item budget)
      then Ok { Wire.Query.items = List.rev reversed; truncated = true }
      else (
        let () = Budget.checkpoint budget in
        Result.bind (f item) ~f:(fun projected ->
          collect (count + 1) (projected :: reversed) rest))
  in
  collect 0 [] items
;;

let reserve_root_items budget ~max_items items =
  let rec loop count = function
    | [] -> count
    | _ when count >= max_items -> count
    | _ :: tail -> if Budget.item budget then loop (count + 1) tail else count
  in
  loop 0 items
;;

let unavailable = function
  | Snapshot.Unavailable.Not_checked -> Wire.Query.Not_checked
  | No_recorded_context -> No_recorded_context
  | No_recorded_type -> No_recorded_type
  | No_nominal_members -> No_nominal_members
;;

let found_page budget request fact ~f =
  match fact with
  | Snapshot.Unavailable reason -> Ok (Wire.Query.Unavailable (unavailable reason))
  | Available page_value ->
    Result.map
      (page
         budget
         ~max_items:(Wire.Query.Request.max_items request)
         ~truncated:page_value.Snapshot.truncated
         ~charge_item:true
         page_value.Snapshot.items
         ~f)
      ~f:(fun page_value -> Wire.Query.Available page_value)
;;

let selected_page budget request selection ~charge_ambiguous_items ~f =
  match selection with
  | Snapshot.Missing reason -> Ok (Wire.Query.Missing (unavailable reason))
  | Selected value -> Result.map (f value) ~f:(fun value -> Wire.Query.Selected value)
  | Ambiguous page_value ->
    Result.map
      (page
         budget
         ~max_items:(Wire.Query.Request.max_items request)
         ~truncated:page_value.Snapshot.truncated
         ~charge_item:charge_ambiguous_items
         page_value.Snapshot.items
         ~f)
      ~f:(fun page_value -> Wire.Query.Ambiguous page_value)
;;

let namespace = function
  | Wire.Query.Value -> Snapshot.Namespace.Value
  | Type -> Type
  | Type_parameter -> Type_parameter
;;

let point snapshot source byte_offset ~budget =
  let open Result.Let_syntax in
  let%bind location =
    Captured.locate
      source
      ~start_byte:byte_offset
      ~end_byte:byte_offset
      ~checkpoint:(fun () -> Budget.checkpoint budget)
    |> Result.map_error ~f:(fun _ -> Error.Stale_source)
  in
  Snapshot.point snapshot location |> query
;;

let project_snapshot snapshot source request ~byte_offset ~sites ~budget =
  let open Result.Let_syntax in
  let%bind point = point snapshot source byte_offset ~budget in
  let query_limits = limits budget request in
  let checkpoint () = Budget.checkpoint budget in
  let facts =
    Fact.create
      snapshot
      ~budget
      ~sites
      ~max_page_items:(Wire.Query.Request.max_items request)
  in
  match Wire.Query.Request.kind request with
  | References ->
    let%bind references =
      Snapshot.references_at snapshot point ~limits:query_limits ~checkpoint |> query
    in
    let%map found = found_page budget request references ~f:(Fact.reference facts) in
    Wire.Query.References_result found
  | Definitions ->
    let%bind definitions =
      Snapshot.definitions_at snapshot point ~limits:query_limits ~checkpoint |> query
    in
    let%map found = found_page budget request definitions ~f:(Fact.symbol facts) in
    Wire.Query.Definitions_result found
  | Type_at | Authored_type_at ->
    let%bind selected =
      Snapshot.type_at snapshot point ~limits:query_limits ~checkpoint |> query
    in
    let%bind () =
      match selected with
      | Snapshot.Selected _ when not (Budget.item budget) -> Error Error.Projection_limit
      | Selected _ | Missing _ | Ambiguous _ -> Ok ()
    in
    let render root = Fact.display facts root ~kind:Chatml_type_display.Kind.Type in
    let%map selected =
      selected_page budget request selected ~charge_ambiguous_items:true ~f:render
    in
    Wire.Query.Type_result selected
  | Candidates namespace_value ->
    let%bind contexts =
      Snapshot.context_at snapshot point ~limits:query_limits ~checkpoint |> query
    in
    let selected context =
      let%bind candidates =
        Snapshot.candidates
          snapshot
          context
          ~namespace:(namespace namespace_value)
          ~limits:query_limits
          ~checkpoint
        |> query
      in
      let reserved =
        reserve_root_items
          budget
          ~max_items:(Wire.Query.Request.max_items request)
          candidates.Snapshot.items
      in
      page
        budget
        ~max_items:reserved
        ~truncated:candidates.Snapshot.truncated
        ~charge_item:false
        candidates.Snapshot.items
        ~f:(fun value -> Fact.binding facts value ~depth:0)
    in
    let%map selected =
      selected_page budget request contexts ~charge_ambiguous_items:false ~f:selected
    in
    Wire.Query.Candidates_result selected
  | Configured_modules ->
    let%bind contexts =
      Snapshot.context_at snapshot point ~limits:query_limits ~checkpoint |> query
    in
    let selected context =
      let%bind modules =
        Snapshot.configured_modules snapshot context ~limits:query_limits ~checkpoint
        |> query
      in
      let reserved =
        reserve_root_items
          budget
          ~max_items:(Wire.Query.Request.max_items request)
          modules.Snapshot.items
      in
      page
        budget
        ~max_items:reserved
        ~truncated:modules.Snapshot.truncated
        ~charge_item:false
        modules.Snapshot.items
        ~f:(Fact.configured_module facts)
    in
    let%map selected =
      selected_page budget request contexts ~charge_ambiguous_items:false ~f:selected
    in
    Wire.Query.Configured_modules_result selected
  | Syntax_at | Navigate _ | Check_configured_exports -> Error Error.Unsupported_kind
;;

let project evidence ~request ~sites ~limits ~checkpoint =
  let budget = Budget.create limits ~checkpoint in
  Budget.run budget ~f:(fun () ->
    match Wire.Query.Request.kind request with
    | Syntax_at | Navigate _ | Check_configured_exports | Authored_type_at ->
      Error Error.Unsupported_kind
    | References | Definitions | Type_at | Candidates _ | Configured_modules ->
      Result.bind
        (Evidence.semantic evidence request ~budget |> Result.map_error ~f:evidence_error)
        ~f:(fun (snapshot, source) ->
          let byte_offset = Wire.Query.Request.byte_offset request in
          project_snapshot snapshot source request ~byte_offset ~sites ~budget))
  |> Result.map_error ~f:budget_error
  |> Result.join
  |> Result.bind ~f:(admit_payload request)
;;

let authored_type_at snapshot ~request ~compiled_point ~sites ~limits ~checkpoint =
  let open Result.Let_syntax in
  let budget = Budget.create limits ~checkpoint in
  Budget.run budget ~f:(fun () ->
    match Wire.Query.Request.kind request, Wire.Query.Request.evidence request with
    | Authored_type_at, Certified { capture; _ } ->
      let%bind selected =
        match Wire.Capture.target capture with
        | Script_input script -> Ok (Wire.Target.selected_script_source script)
        | Project_input -> Error Error.Evidence_mismatch
      in
      let%bind _, source =
        Evidence.certified snapshot capture ~source:selected ~budget
        |> Result.map_error ~f:evidence_error
      in
      (match compiled_point with
       | None -> Ok Wire.Query.No_exact_authored_point
       | Some (mapped_source, _) when not (Wire.Source.equal selected mapped_source) ->
         Error Error.Evidence_mismatch
       | Some (_, byte_offset) ->
         (match Chatml_editor_position.validate_byte_offset source ~byte_offset with
          | Ok () -> project_snapshot snapshot source request ~byte_offset ~sites ~budget
          | Error _ -> Ok Wire.Query.No_exact_authored_point))
    | _ -> Error Error.Unsupported_kind)
  |> Result.map_error ~f:budget_error
  |> Result.join
  |> Result.bind ~f:(admit_payload request)
;;

let configured_exports exports ~request ~limits ~checkpoint =
  let budget = Budget.create limits ~checkpoint in
  Budget.run budget ~f:(fun () ->
    match exports with
    | Semantics.Configured_exports.Unavailable -> Ok Wire.Query.Qualifier_unavailable
    | Shadowed -> Ok Qualifier_shadowed
    | Unchecked -> Ok Configured_module_unchecked
    | Members { members; types; truncated } ->
      let open Result.Let_syntax in
      let%map page =
        page
          budget
          ~max_items:(Wire.Query.Request.max_items request)
          ~truncated
          ~charge_item:true
          members
          ~f:(fun (name, root) ->
            Budget.charge_bytes budget (String.length name);
            let%map signature = Fact.render_display types root ~kind:Signature ~budget in
            { Wire.Query.name; signature })
      in
      Wire.Query.Checked_members page)
  |> Result.map_error ~f:budget_error
  |> Result.join
  |> Result.bind ~f:(fun result ->
    admit_payload request (Wire.Query.Configured_exports_result result))
;;

let navigate
      snapshot
      ~request
      ~compiled_point
      ~start
      ~next_cursor
      ~sites
      ~limits:policy
      ~checkpoint
  =
  let open Result.Let_syntax in
  let budget = Budget.create policy ~checkpoint in
  let checkpoint () = Budget.checkpoint budget in
  let result =
    Budget.run budget ~f:(fun () ->
      match Wire.Query.Request.kind request, Wire.Query.Request.evidence request with
      | Navigate { purpose; _ }, Certified { capture; _ } ->
        (match compiled_point with
         | None -> Ok Wire.Query.No_exact_document_point
         | Some (source, byte_offset) ->
           let%bind _, source =
             Evidence.certified snapshot capture ~source ~budget
             |> Result.map_error ~f:evidence_error
           in
           let%bind point = point snapshot source byte_offset ~budget in
           let limits = limits budget request in
           let%bind binding =
             Snapshot.binding_at snapshot point ~limits ~checkpoint |> query
           in
           let locate location =
             Site.project (Snapshot.sources snapshot) location ~projection:sites ~budget
           in
           (match binding with
            | Absent -> Ok Wire.Query.No_binding
            | Ambiguous -> Ok Ambiguous_binding
            | Unlocated -> Ok Unlocated_binding
            | Unchecked -> Ok Unchecked_source
            | Resolved symbol ->
              (match purpose with
               | Declaration ->
                 (match Snapshot.Symbol.origin symbol with
                  | Authored location ->
                    let%map site = locate location in
                    Wire.Query.Navigation_page { items = [ site ]; next_cursor = None }
                  | Host _ | Implicit_specification_parameter _ -> Ok Unlocated_binding)
               | Binding_references ->
                 let%bind page =
                   Snapshot.binding_references
                     snapshot
                     (Snapshot.Symbol.id symbol)
                     ~start
                     ~limits
                     ~checkpoint
                   |> query
                 in
                 let%bind reversed =
                   List.fold_result page.items ~init:[] ~f:(fun previous location ->
                     let%map site = locate location in
                     site :: previous)
                 in
                 let items = List.rev reversed in
                 let%map next_cursor =
                   if page.truncated
                   then
                     next_cursor (start + List.length items)
                     |> Result.map_error ~f:(fun error -> Error.Wire error)
                     |> Result.map ~f:Option.some
                   else Ok None
                 in
                 Wire.Query.Navigation_page { items; next_cursor })))
      | _ -> Error Error.Unsupported_kind)
    |> Result.map_error ~f:budget_error
    |> Result.join
  in
  let%bind result = result in
  admit_payload request (Navigation_result result)
;;

let syntax_role = function
  | Semantics.Sites.Role.Value_reference -> Wire.Syntax_site.Value_reference
  | Value_binder -> Value_binder
  | Module_binder -> Module_binder
  | Module_reference -> Module_reference
  | Type_binder -> Type_binder
  | Type_parameter_binder -> Type_parameter_binder
  | Type_reference -> Type_reference
  | Signature_value_binder -> Signature_value_binder
  | Field_label -> Field_label
  | Variant_tag -> Variant_tag
  | Constraint_name -> Constraint_name
  | Constraint_parameter_reference -> Constraint_parameter_reference
;;

let syntax_at partial ~request ~sites ~limits ~checkpoint =
  let budget = Budget.create limits ~checkpoint in
  Budget.run budget ~f:(fun () ->
    let open Result.Let_syntax in
    if not (Wire.Query.equal_kind (Wire.Query.Request.kind request) Syntax_at)
    then Error Error.Unsupported_kind
    else (
      let%bind captured =
        Evidence.syntax partial request ~budget |> Result.map_error ~f:evidence_error
      in
      let rec select = function
        | [] -> Ok None
        | syntax :: tail ->
          Budget.checkpoint budget;
          let source = Semantics.Partial.Syntax.source syntax in
          if Budget.equal_source_id budget (Captured.id source) (Captured.id captured)
          then
            if Captured.Digest.equal (Captured.digest source) (Captured.digest captured)
            then Ok (Some (Semantics.Partial.Syntax.sites syntax))
            else Error Error.Stale_source
          else select tail
      in
      let%bind selected = select (Semantics.Partial.parsed partial) in
      match selected with
      | None -> Ok (Wire.Query.Syntax_result (Wire.Query.Unavailable No_syntax))
      | Some table ->
        let offset = Wire.Query.Request.byte_offset request in
        let rec collect count reversed = function
          | [] -> Ok { Wire.Query.items = List.rev reversed; truncated = false }
          | item :: tail ->
            Budget.checkpoint budget;
            let location = Semantics.Sites.Site.location item in
            let span = Captured.Location.span location in
            if span.left.offset <= offset && offset < span.right.offset
            then
              if count >= Wire.Query.Request.max_items request || not (Budget.item budget)
              then Ok { Wire.Query.items = List.rev reversed; truncated = true }
              else (
                let%bind site =
                  Site.project
                    (Semantics.Partial.sources partial)
                    location
                    ~projection:sites
                    ~budget
                in
                let name = Budget.label budget (Semantics.Sites.Site.name item) in
                let%bind projected =
                  Wire.Syntax_site.create
                    ~role:(syntax_role (Semantics.Sites.Site.role item))
                    ~name
                    ~site
                  |> Result.map_error ~f:(fun error -> Error.Wire error)
                in
                collect (count + 1) (projected :: reversed) tail)
            else collect count reversed tail
        in
        let%map page = collect 0 [] (Semantics.Sites.sites table) in
        Wire.Query.Syntax_result (Wire.Query.Available page)))
  |> Result.map_error ~f:budget_error
  |> Result.join
  |> Result.bind ~f:(admit_payload request)
;;
