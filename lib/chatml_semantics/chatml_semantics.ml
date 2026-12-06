open Core
module Captured = Chatml_source
module Parse = Chatml.Chatml_parse
module Frozen = Chatml_typechecker.Type_snapshot
module Sites = Chatml.Chatml_syntax_sites
module Identity = Chatml_semantic_identity
module Snapshot = Chatml_semantic_snapshot
module Partial = Chatml_semantic_partial
module Limits = Chatml_semantic_limits
module Error = Chatml_semantic_error
module Prepared = Chatml_prepared_program
module Contract = Chatml.Chatml_compiler_contract
module Budget = Chatml_semantic_budget
module Publication = Chatml_semantic_publication
module Driver = Chatml_checked_graph
module Provisional_input = Chatml_semantic_provisional_input

type t =
  | Complete of Snapshot.t
  | Failed of Partial.t

module Provisional = struct
  type t =
    { full_input_fingerprint : Captured.Digest.t
    ; full_source_digest : Captured.Digest.t
    ; prefix_source_digest : Captured.Digest.t
    ; selected_source : Captured.Id.t
    ; end_byte : int
    ; snapshot : Snapshot.t
    }

  let full_input_fingerprint t = t.full_input_fingerprint
  let full_source_digest t = t.full_source_digest
  let prefix_source_digest t = t.prefix_source_digest
  let selected_source t = t.selected_source
  let end_byte t = t.end_byte
  let snapshot t = t.snapshot
end

module Configured_exports = struct
  let max_members = 128

  type t =
    | Members of
        { members : (string * Frozen.Id.t) list
        ; types : Frozen.t
        ; truncated : bool
        }
    | Unavailable
    | Shadowed
    | Unchecked

  type error =
    | Evidence_mismatch
    | Resource_limit

  let project exports ~prefix ~max_items ~charge ~checkpoint =
    let open Result.Let_syntax in
    match Driver.Check.Public_module.value_scheme exports with
    | Module (Row (fields, Empty_row)) ->
      let fields =
        Map.to_sequence fields
        |> Sequence.filter ~f:(fun (name, _) ->
          charge (String.length name);
          String.is_prefix name ~prefix)
        |> (fun matches -> Sequence.take matches (max_items + 1))
        |> Sequence.to_list
      in
      let truncated = List.length fields > max_items in
      let fields = List.take fields max_items in
      let%bind () =
        if List.exists fields ~f:(fun (name, _) -> String.length name > 256)
        then Error Resource_limit
        else Ok ()
      in
      let groups =
        List.map fields ~f:(fun (_, scheme) -> Frozen.Input_group.create [ scheme ])
      in
      let limits =
        Frozen.Limits.create ~max_nodes:4096 ~max_edges:8192 ~max_label_bytes:65536
        |> Or_error.ok_exn
      in
      let%map types =
        Frozen.freeze groups ~limits ~checkpoint
        |> Result.map_error ~f:(fun _ -> Resource_limit)
      in
      let members =
        List.map2_exn fields (Frozen.roots types) ~f:(fun (name, _) -> function
          | [ root ] -> name, root
          | _ -> assert false)
      in
      Members { members; types; truncated }
    | _ -> Ok Unchecked
  ;;

  exception Work_limit

  let check
        (prefix : Provisional.t)
        prepared
        ~full_source
        ~cursor_byte
        ~max_items
        ~contract
        ~max_dependency_depth
        ~checkpoint
    =
    let open Result.Let_syntax in
    let remaining = ref 150_000 in
    let charge amount =
      checkpoint ();
      if amount > !remaining then raise_notrace Work_limit;
      remaining := !remaining - amount
    in
    let poll () = charge 1 in
    let scope_limits =
      Snapshot.Query_limits.create ~max_results:2 ~max_work_steps:150_000
      |> Or_error.ok_exn
    in
    let query_error = function
      | Snapshot.Error.Query_work_limit -> Resource_limit
      | _ -> Evidence_mismatch
    in
    try
      if max_items <= 0 || max_items > max_members || max_dependency_depth <= 0
      then Error Resource_limit
      else if
        (not
           (Captured.Digest.equal
              prefix.full_input_fingerprint
              (Prepared.fingerprint prepared)
            && Captured.Digest.equal
                 prefix.full_source_digest
                 (Captured.digest full_source)
            && Captured.Id.equal prefix.selected_source (Captured.id full_source)))
        || cursor_byte < prefix.end_byte
        || cursor_byte > Captured.byte_length full_source
      then Error Evidence_mismatch
      else (
        match
          Parse.configured_qualifier
            ~top_level_only:(Int.equal prefix.end_byte 0)
            full_source
            ~after_byte:prefix.end_byte
            ~cursor_byte
            ~charge
        with
        | None -> Ok Unavailable
        | Some { name; member_prefix; _ } ->
          let snapshot = prefix.snapshot in
          let%bind prefix_source =
            List.find (Snapshot.sources snapshot) ~f:(fun source ->
              poll ();
              Captured.Id.equal (Captured.id source) prefix.selected_source
              && Captured.Digest.equal
                   (Captured.digest source)
                   prefix.prefix_source_digest)
            |> Result.of_option ~error:Evidence_mismatch
          in
          let%bind location =
            Captured.locate
              prefix_source
              ~start_byte:prefix.end_byte
              ~end_byte:prefix.end_byte
              ~checkpoint:poll
            |> Result.map_error ~f:(fun _ -> Evidence_mismatch)
          in
          let%bind point =
            Snapshot.point snapshot location |> Result.map_error ~f:query_error
          in
          let%bind context =
            Snapshot.context_at snapshot point ~limits:scope_limits ~checkpoint:poll
            |> Result.map_error ~f:query_error
          in
          (match context with
           | Missing _ | Ambiguous _ -> Ok Unavailable
           | Selected context ->
             let%bind root =
               Snapshot.configured_root
                 snapshot
                 context
                 ~name
                 ~limits:scope_limits
                 ~checkpoint:poll
               |> Result.map_error ~f:query_error
             in
             (match root with
              | No_configured_root -> Ok Unavailable
              | Shadowed_root -> Ok Shadowed
              | Admitted_root root ->
                let limits =
                  Driver.Session.Roots.Limits.create
                    ~max_checked_modules:16
                    ~max_edges:256
                    ~max_dependency_depth:(Int.min 16 max_dependency_depth)
                  |> Or_error.ok_exn
                in
                (match
                   Driver.Configured_exports.check
                     prepared
                     ~root
                     ~contract
                     ~limits
                     ~checkpoint:poll
                 with
                 | Ok exports ->
                   project
                     exports
                     ~prefix:member_prefix
                     ~max_items
                     ~charge
                     ~checkpoint:poll
                 | Error Unknown_root -> Error Evidence_mismatch
                 | Error Resource_limit -> Error Resource_limit
                 | Error (Failed_check _) -> Ok Unchecked))))
    with
    | Work_limit -> Error Resource_limit
  ;;
end

module Prefix = struct
  type unavailable =
    | No_complete_statement
    | Unsupported_source_phase
    | Unchecked_source
    | Prefix_rejected of Partial.Invalidity.t
    | Invalid_rebased_metadata
  [@@deriving sexp_of]

  type t =
    | Provisional of Provisional.t
    | Unavailable of unavailable
end

let admit input ~contract ~max_dependency_depth ~limits ~checkpoint =
  checkpoint ();
  if
    Prepared.Accounting.input_bytes (Prepared.accounting input)
    > Limits.max_input_bytes limits
  then Budget.reject Input_limit;
  if max_dependency_depth <= 0 then Budget.reject Invalid_dependency_depth;
  let selected_contract = Contract.fingerprint contract ~checkpoint in
  if not (Captured.Digest.equal selected_contract (Prepared.compiler_contract input))
  then Budget.reject Incompatible_contract;
  selected_contract
;;

let analyze input ~contract ~max_dependency_depth ~limits ~checkpoint =
  let budget = Budget.create limits in
  Budget.run budget ~checkpoint ~f:(fun ~checkpoint ->
    let selected_contract =
      admit input ~contract ~max_dependency_depth ~limits ~checkpoint
    in
    let identity = Identity.create input ~selected_contract in
    match
      Driver.check
        input
        ~recording:(Limits.recording limits)
        ~contract
        ~max_dependency_depth
        ~checkpoint
    with
    | Ok checked ->
      let snapshot =
        Publication.publish input checked ~identity ~limits ~budget ~checkpoint
      in
      checkpoint ();
      Complete snapshot
    | Error failure ->
      let diagnostic = Driver.Failure.diagnostic failure in
      (match Driver.Failure.kind failure with
       | Sites error -> Budget.reject (Sites error)
       | Recording error -> Budget.reject (Recording error)
       | Admission -> Budget.reject (Invalid_input diagnostic)
       | Compiler _ ->
         let partial =
           Partial.create
             input
             ~identity
             ~invalidity:(Driver.Failure.invalidity failure |> Option.value_exn)
             ~parsed:(Driver.Failure.parsed failure)
             ~diagnostic
             ~budget
             ~checkpoint
         in
         checkpoint ();
         Failed partial))
;;

let configured_fragment input source ~after_byte ~cursor_byte ~checkpoint =
  Parse.configured_qualifier
    ~top_level_only:(Int.equal after_byte 0)
    source
    ~after_byte
    ~cursor_byte
    ~charge:(fun _ -> checkpoint ())
  |> Option.filter ~f:(fun { Parse.name; _ } ->
    Option.exists
      (Prepared.find_scope input (Captured.id source))
      ~f:(fun scope -> Option.is_some (Prepared.Scope.find scope ~name)))
;;

let failed_configured_fragment
      input
      original
      revised
      failure
      ~after_byte
      ~cursor_byte
      ~checkpoint
  =
  match configured_fragment input original ~after_byte ~cursor_byte ~checkpoint with
  | Some { name = _; member_prefix; qualifier_start; member_start }
    when not (String.is_empty member_prefix) ->
    let diagnostic = Driver.Failure.diagnostic failure in
    let same_source location =
      Captured.Id.equal (Captured.Location.source location) (Captured.id revised)
      && Captured.Digest.equal
           (Captured.Location.source_digest location)
           (Captured.digest revised)
    in
    Option.exists diagnostic.site ~f:(fun site ->
      let location = Chatml_diagnostic.Site.location site in
      let span = Captured.Location.span location in
      same_source location
      && Int.equal span.right.offset cursor_byte
      && (Int.equal span.left.offset qualifier_start
          || Int.equal span.left.offset member_start))
    &&
      (match
         Captured.locate
           revised
           ~start_byte:member_start
           ~end_byte:cursor_byte
           ~checkpoint
       with
      | Error _ -> false
      | Ok location ->
        List.exists (Driver.Failure.parsed failure) ~f:(fun parsed ->
          checkpoint ();
          Captured.Id.equal
            (Captured.id (Driver.Parsed.source parsed))
            (Captured.id revised)
          &&
          match
            Sites.at_span
              (Driver.Parsed.sites parsed)
              (Captured.Location.span location)
              ~role:Field_label
              ~checkpoint
          with
          | Unique site -> same_source (Sites.Site.location site)
          | Missing | Ambiguous -> false))
  | Some _ | None -> false
;;

let analyze_prefix
      ?(configured_member_prefix = false)
      input
      ~source
      ~cursor_byte
      ~contract
      ~max_dependency_depth
      ~limits
      ~checkpoint
  =
  let budget = Budget.create limits in
  Budget.run budget ~checkpoint ~f:(fun ~checkpoint ->
    let selected_contract =
      admit input ~contract ~max_dependency_depth ~limits ~checkpoint
    in
    match Prepared.find_source input source with
    | None -> Prefix.Unavailable Unsupported_source_phase
    | Some original ->
      let is_implementation =
        Captured.Id.equal (Prepared.entry input) source
        || List.exists (Prepared.definitions input) ~f:(fun definition ->
          checkpoint ();
          Captured.Id.equal (Prepared.Definition.implementation definition) source)
      in
      let is_project_metadata =
        match Prepared.provenance input with
        | Implicit -> false
        | Project { declaration; lock } ->
          Captured.Id.equal declaration source
          || Option.value_map lock ~default:false ~f:(Captured.Id.equal source)
      in
      if (not is_implementation) || is_project_metadata
      then Prefix.Unavailable Unsupported_source_phase
      else (
        let witness =
          Parse.Top_level_prefix.find original ~cursor_byte ~checkpoint
          |> function
          | Ok witness -> witness
          | Error Parse.Top_level_prefix.Invalid_cursor ->
            Budget.reject Error.Invalid_cursor
        in
        let can_check_empty_scope =
          configured_member_prefix && Captured.Id.equal (Prepared.entry input) source
        in
        let rec check end_byte ~previous_end_byte =
          match
            Provisional_input.create
              input
              ~original
              ~end_byte
              ~max_input_bytes:(Limits.max_input_bytes limits)
              ~checkpoint
          with
          | Error () -> Prefix.Unavailable Invalid_rebased_metadata
          | Ok revised ->
            let identity = Identity.create revised ~selected_contract in
            (match
               Driver.Provisional.check
                 revised
                 ~recording:(Limits.recording limits)
                 ~contract
                 ~max_dependency_depth
                 ~checkpoint
             with
             | Error failure ->
               let diagnostic = Driver.Failure.diagnostic failure in
               (match Driver.Failure.kind failure with
                | Sites error -> Budget.reject (Sites error)
                | Recording error -> Budget.reject (Recording error)
                | Admission -> Budget.reject (Invalid_input diagnostic)
                | Compiler _ ->
                  let invalidity =
                    Driver.Failure.invalidity failure |> Option.value ~default:Dependency
                  in
                  let rejected = Prefix.Unavailable (Prefix_rejected invalidity) in
                  (match previous_end_byte, invalidity with
                   | Some earlier, Implementation failed_source
                     when Captured.Id.equal failed_source source ->
                     let selected =
                       Prepared.find_source revised source |> Option.value_exn
                     in
                     if
                       failed_configured_fragment
                         input
                         original
                         selected
                         failure
                         ~after_byte:earlier
                         ~cursor_byte
                         ~checkpoint
                     then check earlier ~previous_end_byte:None
                     else rejected
                   | _ -> rejected))
             | Ok checked ->
               let selected_was_checked =
                 List.exists (Driver.Provisional.parsed checked) ~f:(fun parsed ->
                   checkpoint ();
                   Captured.Id.equal (Captured.id (Driver.Parsed.source parsed)) source
                   && Chatml_configured_lookup.Phase.equal
                        (Driver.Parsed.phase parsed)
                        Implementation)
               in
               if not selected_was_checked
               then Prefix.Unavailable Unchecked_source
               else (
                 let snapshot =
                   Publication.publish_provisional
                     revised
                     checked
                     ~identity
                     ~limits
                     ~budget
                     ~checkpoint
                 in
                 checkpoint ();
                 Prefix.Provisional
                   { full_input_fingerprint = Prepared.fingerprint input
                   ; full_source_digest = Captured.digest original
                   ; prefix_source_digest =
                       Prepared.find_source revised source
                       |> Option.value_exn
                       |> Captured.digest
                   ; selected_source = source
                   ; end_byte
                   ; snapshot
                   }))
        in
        match witness with
        | None ->
          if
            can_check_empty_scope
            && Option.is_some
                 (configured_fragment
                    input
                    original
                    ~after_byte:0
                    ~cursor_byte
                    ~checkpoint)
          then check 0 ~previous_end_byte:None
          else Prefix.Unavailable No_complete_statement
        | Some witness ->
          let end_byte = Parse.Top_level_prefix.end_byte witness in
          let previous_end_byte =
            if configured_member_prefix && Int.equal end_byte cursor_byte
            then (
              match Parse.Top_level_prefix.previous_end_byte witness with
              | None when can_check_empty_scope -> Some 0
              | previous -> previous)
            else None
          in
          check end_byte ~previous_end_byte))
;;
