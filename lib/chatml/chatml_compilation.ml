open Core
module X = Chatml.Chatml_extension_surface

type target =
  | One_off_v1
  | Tool_v1
  | Developer_tool_v1
  | Moderator_v1
  | Delegated_moderator_v1
[@@deriving sexp, equal]

module Tool_contract = struct
  type t =
    | Standard
    | Developer_model_spawn
  [@@deriving sexp, equal, compare]

  let target = function
    | Standard -> Tool_v1
    | Developer_model_spawn -> Developer_tool_v1
  ;;
end

type limits =
  { wall_seconds : float
  ; max_source_bytes : int
  }

let default_limits = { wall_seconds = 5.; max_source_bytes = 256 * 1024 }

type policy =
  | Unrestricted
  | Bounded of limits

type error =
  { code : string
  ; message : string
  ; diagnostic : Chatml_host_runtime.compilation_diagnostic option
  }
[@@deriving sexp_of]

let max_error_bytes = 16 * 1024
let bounded_message message = String.prefix message max_error_bytes

let error ?diagnostic code message =
  Error { code; message = bounded_message message; diagnostic }
;;

let surface = function
  | One_off_v1 -> X.one_off_v1, X.one_off_entrypoints
  | Tool_v1 -> X.tool_v1, X.tool_entrypoints
  | Developer_tool_v1 -> X.developer_tool_v1, X.tool_entrypoints
  | Moderator_v1 -> X.moderator_v1, X.moderator_entrypoints
  | Delegated_moderator_v1 -> X.delegated_moderator_v1, X.moderator_entrypoints
;;

let static_target = function
  | One_off_v1 -> Chatml.Chatml_compiler_contract.Target.One_off_v1
  | Tool_v1 -> Tool_v1
  | Developer_tool_v1 -> Developer_tool_v1
  | Moderator_v1 -> Moderator_v1
  | Delegated_moderator_v1 -> Delegated_moderator_v1
;;

(* Keep the existing standard compiler.v1 identity; the owner computes it from
   actual callback-free metadata rather than accepting a caller's second claim. *)
let contract target =
  let checkpoint () = () in
  Chatml.Chatml_compiler_contract.for_target (static_target target) ~checkpoint
  |> fun contract -> Chatml.Chatml_compiler_contract.identity contract ~checkpoint
;;

let validate_limits limits =
  if
    (not (Float.is_finite limits.wall_seconds))
    || Float.(limits.wall_seconds <= 0.)
    || limits.max_source_bytes <= 0
  then error "chatml.invalid_limits" "invalid compiler resource limits"
  else Ok ()
;;

(* Compilation owns its mutable inference/resolution state. Only immutable source,
   builtin type descriptions and the finished program cross the domain boundary.
   Checkpoints run between stages and within inference: this is cooperative cancellation,
   not a hard time or memory sandbox around arbitrary compiler code. *)
module Input = struct
  type t =
    | Text of string
    | Captured of Chatml_source.t

  let byte_length = function
    | Text contents -> String.length contents
    | Captured source -> Chatml_source.byte_length source
  ;;

  let compile t ~checkpoint ~surface ~required_bindings =
    match t with
    | Text source ->
      Chatml_host_runtime.compile_script_detailed
        ~checkpoint
        ~surface
        ~required_bindings
        ~source
        ()
    | Captured source ->
      Chatml_host_runtime.compile_captured_script
        source
        ~checkpoint
        ~surface
        ~required_bindings
        ()
  ;;
end

(* Text/captured, linked and semantic callers share admission, elapsed policy,
   exception mapping and joined domain cleanup. Metadata preparation runs under
   that SAME budget before
   domain creation, so static projection cannot evade bounded compilation. *)
type exception_policy =
  | Legacy_mapping
  | Preserve_unexpected

let run_worker
      ~input_bytes
      ~policy
      ~env
      ~map_policy_error
      ~exception_policy
      ~prepare
      ~compile
  =
  let open Result.Let_syntax in
  let%bind () =
    Result.map_error
      (match policy with
       | Unrestricted -> Ok ()
       | Bounded limits ->
         let%bind () = validate_limits limits in
         if input_bytes > limits.max_source_bytes
         then error "chatml.source_limit" "script exceeds the compiler source limit"
         else Ok ())
      ~f:map_policy_error
  in
  let execute () =
    let clock = Eio.Stdenv.mono_clock env in
    let started = Eio.Time.Mono.now clock in
    let check () =
      Eio.Fiber.check ();
      match policy with
      | Unrestricted -> ()
      | Bounded limits ->
        let elapsed = Mtime.span started (Eio.Time.Mono.now clock) in
        if Float.(Mtime.Span.to_float_ns elapsed >= limits.wall_seconds *. 1e9)
        then raise Eio.Time.Timeout
    in
    (* Dense metadata/type traversals may checkpoint per emitted field. Keep
       cancellation/deadline checks at that granularity while bounding scheduler
       entries independently. Preparation hands this owner to its joined domain;
       the two phases never invoke it concurrently. *)
    let checkpoints =
      Chatml_compilation_checkpoint.create ~check ~yield:Eio.Fiber.yield
    in
    let checkpoint () = Chatml_compilation_checkpoint.run checkpoints in
    let%bind input = prepare ~checkpoint in
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
      compile input ~checkpoint)
  in
  try
    match policy with
    | Unrestricted -> execute ()
    | Bounded limits ->
      Eio.Time.Timeout.run_exn
        (Eio.Time.Timeout.seconds (Eio.Stdenv.mono_clock env) limits.wall_seconds)
        execute
  with
  | Eio.Time.Timeout ->
    Result.map_error
      (error "chatml.compile_timeout" "compiler cooperative time budget exceeded")
      ~f:map_policy_error
  | Eio.Cancel.Cancelled _ as exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    Exn.raise_with_original_backtrace exn backtrace
  | exn ->
    let backtrace = Stdlib.Printexc.get_raw_backtrace () in
    (match exception_policy with
     | Preserve_unexpected -> Exn.raise_with_original_backtrace exn backtrace
     | Legacy_mapping ->
       let failure =
         match exn with
         | Stack_overflow -> error "chatml.compiler_limit" "compiler stack limit exceeded"
         | _ -> error "chatml.compiler_failed" "compiler failed unexpectedly"
       in
       Result.map_error failure ~f:map_policy_error)
;;

let trace_compile_start () =
  Chatml_trace.Scope.observe_unlocated
    ~kind:(Chatml_trace.Event.Kind.Phase_started Chatml_trace.Event.Phase.Compilation)
    ~correlation:None
;;

let trace_compile_finish result =
  (match result with
   | Ok _ ->
     Chatml_trace.Scope.observe_unlocated
       ~kind:(Chatml_trace.Event.Kind.Phase_finished Chatml_trace.Event.Phase.Compilation)
       ~correlation:None
   | Error error ->
     let kind, site =
       match error.diagnostic with
       | None ->
         let kind =
           match error.code with
           | "chatml.compile_timeout" | "chatml.compiler_limit" | "chatml.source_limit" ->
             Chatml_trace.Event.Failure.Resource_limit
           | _ -> Other
         in
         kind, None
       | Some diagnostic ->
         let kind =
           match diagnostic.stage with
           | Parse -> Chatml_trace.Event.Failure.Parse
           | Typecheck -> Typecheck
           | Link -> Link
         in
         kind, diagnostic.diagnostic.site
     in
     Chatml_trace.Scope.observe_site
       ~kind:(Chatml_trace.Event.Kind.Unrecovered_failure kind)
       ~site
       ~correlation:None);
  result
;;

let compile_input source ~policy ~env ~target =
  trace_compile_start ();
  let result =
    run_worker
      ~map_policy_error:Fn.id
      ~exception_policy:Legacy_mapping
      ~input_bytes:(Input.byte_length source)
      ~policy
      ~env
      ~prepare:(fun ~checkpoint:_ -> Ok (source, target))
      ~compile:(fun (source, target) ~checkpoint ->
        let surface, required_bindings = surface target in
        match Input.compile source ~checkpoint ~surface ~required_bindings with
        | Ok compiled -> Ok compiled
        | Error diagnostic ->
          error ~diagnostic "chatml.invalid_handler" diagnostic.formatted)
  in
  trace_compile_finish result
;;

let compile_with_policy ~policy ~env ~target ~source () =
  compile_input (Input.Text source) ~policy ~env ~target
;;

let compile ?(limits = default_limits) ~env ~target ~source () =
  compile_with_policy ~policy:(Bounded limits) ~env ~target ~source ()
;;

let compile_with_surface
      ?(limits = default_limits)
      ~env
      ~surface
      ~required_bindings
      ~source
      ()
  =
  trace_compile_start ();
  let result =
    run_worker
      ~input_bytes:(String.length source)
      ~policy:(Bounded limits)
      ~env
      ~exception_policy:Preserve_unexpected
      ~map_policy_error:Fn.id
      ~prepare:(fun ~checkpoint:_ -> Ok source)
      ~compile:(fun source ~checkpoint ->
        match Input.compile (Text source) ~checkpoint ~surface ~required_bindings with
        | Ok compiled -> Ok compiled
        | Error diagnostic ->
          error ~diagnostic "chatml.invalid_handler" diagnostic.formatted)
  in
  trace_compile_finish result
;;

let compile_captured_with_policy source ~policy ~env ~target () =
  compile_input (Input.Captured source) ~policy ~env ~target
;;

let compile_captured source ?(limits = default_limits) ~env ~target () =
  compile_captured_with_policy source ~policy:(Bounded limits) ~env ~target ()
;;

let compile_graph input contract ~max_dependency_depth ~checkpoint =
  match
    Chatml_linked_program.compile input ~contract ~max_dependency_depth ~checkpoint
  with
  | Ok compiled -> Ok compiled
  | Error failure ->
    let stage =
      match Chatml_linked_program.Failure.stage failure with
      | Parse -> Chatml_host_runtime.Parse
      | Typecheck -> Typecheck
      | Link -> Link
    in
    let diagnostic =
      Chatml_host_runtime.compilation_diagnostic
        (Chatml_linked_program.Failure.diagnostic failure)
        ~stage
        ~source_text:None
        ~checkpoint
    in
    error ~diagnostic "chatml.invalid_handler" diagnostic.formatted
;;

let compile_prepared_with_policy input ~policy ~max_dependency_depth ~env ~target () =
  trace_compile_start ();
  let result =
    run_worker
      ~map_policy_error:Fn.id
      ~exception_policy:Legacy_mapping
      ~input_bytes:
        (Chatml_prepared_program.Accounting.input_bytes
           (Chatml_prepared_program.accounting input))
      ~policy
      ~env
      ~prepare:(fun ~checkpoint ->
        Ok
          ( input
          , Chatml.Chatml_compiler_contract.for_target (static_target target) ~checkpoint
          ))
      ~compile:(fun (input, contract) ~checkpoint ->
        compile_graph input contract ~max_dependency_depth ~checkpoint)
  in
  trace_compile_finish result
;;

let compile_prepared
      input
      ?(limits = default_limits)
      ~max_dependency_depth
      ~env
      ~target
      ()
  =
  compile_prepared_with_policy
    input
    ~policy:(Bounded limits)
    ~max_dependency_depth
    ~env
    ~target
    ()
;;

module Entry_expectation = struct
  type t =
    { contents : string
    ; digest : Chatml_source.Digest.t
    }
end

exception Metadata_limit
exception Metadata_allocation_limit

let admit_prepared_contract input ~contract ?expected_entry ~policy ~checkpoint () =
  let module Prepared = Chatml_prepared_program in
  let module Captured = Chatml_source in
  let module Contract = Chatml.Chatml_compiler_contract in
  let input_bytes = Prepared.Accounting.input_bytes (Prepared.accounting input) in
  let remaining =
    match policy with
    | Unrestricted -> None
    | Bounded limits -> Some (ref (limits.max_source_bytes - input_bytes))
  in
  let retain bytes =
    match remaining with
    | None -> ()
    | Some remaining ->
      if bytes > !remaining then raise Metadata_limit;
      remaining := !remaining - bytes
  in
  try
    let open Result.Let_syntax in
    let%bind entry =
      match Prepared.find_source input (Prepared.entry input) with
      | Some source -> Ok source
      | None -> error "chatml.entry_mismatch" "prepared entry is unavailable"
    in
    let%bind () =
      match expected_entry with
      | None -> Ok ()
      | Some (expected : Entry_expectation.t) ->
        let actual = Captured.contents entry in
        (* Only physical retained-string sharing avoids a second input debit. *)
        if not (phys_equal actual expected.contents)
        then retain (String.length expected.contents);
        checkpoint ();
        if
          (not (Int.equal (String.length actual) (String.length expected.contents)))
          || not (Captured.Digest.equal (Captured.digest entry) expected.digest)
        then error "chatml.entry_mismatch" "prepared entry differs from its source owner"
        else (
          let rec equal offset =
            checkpoint ();
            if offset >= String.length actual
            then true
            else (
              let stop = Int.min (String.length actual) (offset + 4096) in
              let rec bytes index =
                if index >= stop
                then equal stop
                else if Char.equal actual.[index] expected.contents.[index]
                then bytes (index + 1)
                else false
              in
              bytes offset)
          in
          if equal 0
          then Ok ()
          else
            error "chatml.entry_mismatch" "prepared entry differs from its source owner")
    in
    (* A quotient/residue debit represents 32 times the remaining canonical
       allowance without overflowing a maximal host integer. *)
    let conversion_remaining =
      Option.map remaining ~f:(fun remaining -> ref (!remaining, 0))
    in
    let allocate bytes =
      Option.iter conversion_remaining ~f:(fun remaining ->
        let units, residue = !remaining in
        let whole = bytes / 32 in
        let part = bytes % 32 in
        if whole > units || (Int.equal whole units && part > residue)
        then raise Metadata_allocation_limit;
        remaining
        := if part <= residue
           then units - whole, residue - part
           else units - whole - 1, residue + 32 - part)
    in
    retain (Contract.input_bytes contract ~checkpoint ~allocate);
    checkpoint ();
    Ok (input, contract)
  with
  | Metadata_limit ->
    error "chatml.source_limit" "native entry/contract exceeds compiler input allowance"
  | Metadata_allocation_limit ->
    error
      "chatml.metadata_allocation_limit"
      "native contract exceeds conservative conversion allowance"
;;

let compile_prepared_with_contract_and_policy
      input
      ~contract
      ?expected_entry
      ~policy
      ~max_dependency_depth
      ~env
      ()
  =
  let module Prepared = Chatml_prepared_program in
  let module Captured = Chatml_source in
  let module Contract = Chatml.Chatml_compiler_contract in
  let input_bytes = Prepared.Accounting.input_bytes (Prepared.accounting input) in
  trace_compile_start ();
  let result =
    run_worker
      ~map_policy_error:Fn.id
      ~exception_policy:Legacy_mapping
      ~input_bytes
      ~policy
      ~env
      ~prepare:(fun ~checkpoint ->
        admit_prepared_contract input ~contract ?expected_entry ~policy ~checkpoint ())
      ~compile:(fun (input, contract) ~checkpoint ->
        compile_graph input contract ~max_dependency_depth ~checkpoint)
  in
  trace_compile_finish result
;;

let compile_prepared_with_contract
      input
      ~contract
      ?expected_entry
      ?(limits = default_limits)
      ~max_dependency_depth
      ~env
      ()
  =
  compile_prepared_with_contract_and_policy
    input
    ~contract
    ?expected_entry
    ~policy:(Bounded limits)
    ~max_dependency_depth
    ~env
    ()
;;

module Analysis_error = struct
  type t =
    | Policy of error
    | Analysis of Chatml_semantics.Error.t
end

let analyze_prepared_with_policy
      input
      ~policy
      ~semantic_limits
      ~max_dependency_depth
      ~env
      ~target
      ()
  =
  run_worker
    ~map_policy_error:(fun error -> Analysis_error.Policy error)
    ~exception_policy:Preserve_unexpected
    ~input_bytes:
      (Chatml_prepared_program.Accounting.input_bytes
         (Chatml_prepared_program.accounting input))
    ~policy
    ~env
    ~prepare:(fun ~checkpoint ->
      Ok
        ( input
        , Chatml.Chatml_compiler_contract.for_target (static_target target) ~checkpoint ))
    ~compile:(fun (input, contract) ~checkpoint ->
      Chatml_semantics.analyze
        input
        ~contract
        ~max_dependency_depth
        ~limits:semantic_limits
        ~checkpoint
      |> Result.map_error ~f:(fun error -> Analysis_error.Analysis error))
;;

let analyze_prepared
      input
      ?(limits = default_limits)
      ~semantic_limits
      ~max_dependency_depth
      ~env
      ~target
      ()
  =
  analyze_prepared_with_policy
    input
    ~policy:(Bounded limits)
    ~semantic_limits
    ~max_dependency_depth
    ~env
    ~target
    ()
;;

let analyze_prepared_prefix_with_policy
      input
      ~source
      ~cursor_byte
      ~policy
      ~semantic_limits
      ~max_dependency_depth
      ~env
      ~target
      ()
  =
  run_worker
    ~map_policy_error:(fun error -> Analysis_error.Policy error)
    ~exception_policy:Preserve_unexpected
    ~input_bytes:
      (Chatml_prepared_program.Accounting.input_bytes
         (Chatml_prepared_program.accounting input))
    ~policy
    ~env
    ~prepare:(fun ~checkpoint ->
      Ok
        ( input
        , Chatml.Chatml_compiler_contract.for_target (static_target target) ~checkpoint ))
    ~compile:(fun (input, contract) ~checkpoint ->
      Chatml_semantics.analyze_prefix
        input
        ~source
        ~cursor_byte
        ~contract
        ~max_dependency_depth
        ~limits:semantic_limits
        ~checkpoint
      |> Result.map_error ~f:(fun error -> Analysis_error.Analysis error))
;;

let analyze_prepared_prefix
      input
      ~source
      ~cursor_byte
      ?(limits = default_limits)
      ~semantic_limits
      ~max_dependency_depth
      ~env
      ~target
      ()
  =
  analyze_prepared_prefix_with_policy
    input
    ~source
    ~cursor_byte
    ~policy:(Bounded limits)
    ~semantic_limits
    ~max_dependency_depth
    ~env
    ~target
    ()
;;

let analyze_prepared_with_contract_and_policy
      input
      ~contract
      ~policy
      ~semantic_limits
      ~max_dependency_depth
      ~env
      ()
  =
  run_worker
    ~map_policy_error:(fun error -> Analysis_error.Policy error)
    ~exception_policy:Preserve_unexpected
    ~input_bytes:
      (Chatml_prepared_program.Accounting.input_bytes
         (Chatml_prepared_program.accounting input))
    ~policy
    ~env
    ~prepare:(fun ~checkpoint ->
      admit_prepared_contract input ~contract ~policy ~checkpoint ()
      |> Result.map_error ~f:(fun error -> Analysis_error.Policy error))
    ~compile:(fun (input, contract) ~checkpoint ->
      Chatml_semantics.analyze
        input
        ~contract
        ~max_dependency_depth
        ~limits:semantic_limits
        ~checkpoint
      |> Result.map_error ~f:(fun error -> Analysis_error.Analysis error))
;;

let analyze_prepared_prefix_with_contract_and_policy
      ?(configured_member_prefix = false)
      input
      ~source
      ~cursor_byte
      ~contract
      ~policy
      ~semantic_limits
      ~max_dependency_depth
      ~env
      ()
  =
  run_worker
    ~map_policy_error:(fun error -> Analysis_error.Policy error)
    ~exception_policy:Preserve_unexpected
    ~input_bytes:
      (Chatml_prepared_program.Accounting.input_bytes
         (Chatml_prepared_program.accounting input))
    ~policy
    ~env
    ~prepare:(fun ~checkpoint ->
      admit_prepared_contract input ~contract ~policy ~checkpoint ()
      |> Result.map_error ~f:(fun error -> Analysis_error.Policy error))
    ~compile:(fun (input, contract) ~checkpoint ->
      Chatml_semantics.analyze_prefix
        ~configured_member_prefix
        input
        ~source
        ~cursor_byte
        ~contract
        ~max_dependency_depth
        ~limits:semantic_limits
        ~checkpoint
      |> Result.map_error ~f:(fun error -> Analysis_error.Analysis error))
;;

module Configured_exports_error = struct
  type t =
    | Policy of error
    | Query of Chatml_semantics.Configured_exports.error
end

let check_configured_exports
      prefix
      input
      ~full_source
      ~cursor_byte
      ~max_items
      ~contract
      ~limits
      ~max_dependency_depth
      ~env
  =
  let policy = Bounded limits in
  run_worker
    ~map_policy_error:(fun error -> Configured_exports_error.Policy error)
    ~exception_policy:Preserve_unexpected
    ~input_bytes:
      (Chatml_prepared_program.Accounting.input_bytes
         (Chatml_prepared_program.accounting input))
    ~policy
    ~env
    ~prepare:(fun ~checkpoint ->
      admit_prepared_contract input ~contract ~policy ~checkpoint ()
      |> Result.map_error ~f:(fun error -> Configured_exports_error.Policy error))
    ~compile:(fun (input, contract) ~checkpoint ->
      Chatml_semantics.Configured_exports.check
        prefix
        input
        ~full_source
        ~cursor_byte
        ~max_items
        ~contract
        ~max_dependency_depth
        ~checkpoint
      |> Result.map_error ~f:(fun error -> Configured_exports_error.Query error))
;;
