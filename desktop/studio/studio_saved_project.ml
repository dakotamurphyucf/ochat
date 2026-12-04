open! Core
module P = Agent_protocol
module A = P.Authoring
module Context = A.Context
module Read = A.Source_read
module Developer = P.Developer_common
module Testing = Studio_testing.Testing_service
module Run = Studio_testing.Run_capture
module Saved = Studio_workspace_files.Workspace_saved_capture
module Captured = Chatml_source
module Lock = Chatml_project.Lock

let has_entry saved =
  match Saved.selection saved with
  | Project { entry = Some _; _ } -> true
  | Standalone _ | Project { entry = None; _ } -> false
;;

let can_prepare service =
  Testing.can_submit service Check
  || Testing.can_submit service Fixture_run
  || Testing.can_submit service Live_run
;;

let error code message = Error (P.Error.create code ~message ~retryable:false ())

let same_inventory saved actual =
  let saved =
    List.sort saved ~compare:(fun a b ->
      Captured.Id.compare (Captured.id a) (Captured.id b))
  in
  let actual =
    List.sort actual ~compare:(fun a b ->
      Captured.Id.compare (A.Source.id a) (A.Source.id b))
  in
  Int.equal (List.length saved) (List.length actual)
  && List.for_all2_exn saved actual ~f:(fun source metadata ->
    Eio.Fiber.check ();
    Captured.Id.equal (Captured.id source) (A.Source.id metadata)
    && Captured.Digest.equal (Captured.digest source) (A.Source.digest metadata)
    && Int.equal (Captured.byte_length source) (A.Source.byte_length metadata)
    && Option.is_none (A.Source.editor_revision metadata))
;;

let runtime_lock =
  Captured.Id.create
    ~package_namespace:"@ochat.authoring.lock"
    ~relative_path:"authoring.lock"
  |> Or_error.ok_exn
;;

let mismatch =
  P.Error.create
    Conflict
    ~message:"The host capture differs from the saved working copy. Review both versions."
    ~retryable:false
    ()
;;

let verify_lock authoring context metadata ~root_id ~entrypoint ~target ~admitted =
  let open Result.Let_syntax in
  let%bind request =
    Read.Read_request.create
      ~context:(Context.Expected.of_view context)
      ~source_id:runtime_lock
  in
  let%bind response = Agent_client.Authoring.read_source authoring request in
  let checkpoint = Eio.Fiber.check in
  let%bind source =
    Captured.create
      runtime_lock
      ~contents:(Read.Read_result.contents response)
      ~expected_digest:(Some (A.Source.digest metadata))
      ~max_bytes:(Some (A.Source.byte_length metadata))
      ~checkpoint
    |> Result.map_error ~f:(fun _ -> mismatch)
  in
  let%bind lock =
    Lock.decode source ~limits:Document_schema.Limits.default ~checkpoint
    |> Result.map_error ~f:(fun _ -> mismatch)
  in
  match Lock.Entry.selection (Lock.entry_selection lock) with
  | Declared entry
    when Option.is_none (A.Source.editor_revision metadata)
         && Int.equal (Captured.byte_length source) (A.Source.byte_length metadata)
         && Captured.Id.equal (Lock.root lock) root_id
         && String.equal entry entrypoint
         && String.equal (Lock.environment lock) admitted.Context.environment
         && String.equal (Lock.target_name lock) (Developer.Target.to_string target)
         && Captured.Digest.equal (Lock.compiler_contract lock) admitted.compiler_contract
    -> Ok ()
  | _ -> Error mismatch
;;

let verify
      saved
      ~root
      ~manifest
      ~selection
      ~entrypoint
      ~target
      ~effective_environment
      authoring
      context
  =
  let open Result.Let_syntax in
  let%bind admitted =
    match Context.origin context, Context.basis context with
    | Host_project host, Project { selection = admitted; _ }
      when P.Id.Authoring_root.equal host.root root
           && List.is_empty host.dependency_roots
           && String.equal host.project_member manifest
           && Context.Selection.equal host.selection selection
           && String.equal admitted.environment effective_environment -> Ok admitted
    | _ -> Error mismatch
  in
  let%bind request =
    Read.List_request.create
      ~context:(Context.Expected.of_view context)
      ~package_namespace:None
      ~directory:None
  in
  let%bind listed = Agent_client.Authoring.list_sources authoring request in
  if Read.List_result.truncated listed
  then error Resource_limit "The host could not return the complete saved inventory."
  else (
    (* The host's generated build lock is the one expected extra member. Its
       selected root/entry/environment/contract are checked separately. *)
    let receipts, members =
      List.partition_tf (Read.List_result.sources listed) ~f:(fun source ->
        Captured.Id.equal runtime_lock (A.Source.id source))
    in
    let expected = Saved.members saved in
    let root_source =
      List.find expected ~f:(fun source ->
        String.equal manifest (Captured.Id.relative_path (Captured.id source)))
    in
    match receipts, root_source with
    | [ metadata ], Some declaration when same_inventory expected members ->
      let%map () =
        verify_lock
          authoring
          context
          metadata
          ~root_id:(Captured.id declaration)
          ~entrypoint
          ~target
          ~admitted
      in
      members
    | _ -> Error mismatch)
;;

let prepared_request ~(root : Read.Root.t) saved =
  let open Result.Let_syntax in
  match Saved.selection saved with
  | Standalone _ | Project { entry = None; _ } ->
    error Invalid_request "Select and capture a saved Project entry."
  | Project
      { manifest
      ; entry = Some (entrypoint, target)
      ; requested_environment
      ; effective_environment
      } ->
    let manifest = Source.Portable_path.to_string manifest in
    let%bind selection =
      Context.Selection.create
        ~target:(Entry entrypoint)
        ~environment:requested_environment
    in
    let%bind target = Developer.Target.of_string target in
    let%map request =
      Context.Open_request.create_host_project
        ~root:root.id
        ~dependency_roots:[]
        ~project_member:manifest
        ~selection
    in
    ( request
    , target
    , entrypoint
    , verify
        saved
        ~root:root.id
        ~manifest
        ~selection
        ~entrypoint
        ~target
        ~effective_environment )
;;

let open_for_analysis authoring ~root saved =
  let open Result.Let_syntax in
  let%bind request, _, _, verify = prepared_request ~root saved in
  let%bind context = Agent_client.Authoring.open_context authoring request in
  let retained = ref false in
  Exn.protect
    ~finally:(fun () ->
      if not !retained
      then
        Eio.Cancel.protect (fun () ->
          let expected = Context.Expected.of_view context in
          ignore
            (Agent_client.Authoring.close_context
               authoring
               (Context.Close_request.create ~expected)
             : (_, _) result)))
    ~f:(fun () ->
      let%map members = verify authoring context in
      retained := true;
      context, members)
;;

let prepare service ~root saved =
  let open Result.Let_syntax in
  if not (can_prepare service)
  then error Permission_denied "The selected runtime has no authorized Developer mode."
  else (
    let%bind request, target, entrypoint, verify = prepared_request ~root saved in
    Testing.open_capture_checked
      service
      ~request
      ~selection:Project
      ~target
      ~entrypoint
      ~verify:(fun authoring context -> Result.map (verify authoring context) ~f:ignore))
;;

let rec retire_capture testing capture =
  let snapshot = Testing.snapshot testing in
  let activity = Testing.Snapshot.activity snapshot in
  let attempt =
    match activity with
    | Submitting attempt | Submission_unknown { attempt; _ } | Tracked { attempt; _ } ->
      Some attempt
    | Idle | Rejected _ -> None
  in
  if
    Testing.Activity.blocks_submission activity
    && Option.exists attempt ~f:(fun attempt ->
      Run.Summary.equal (Run.summary capture) (Testing.Attempt.capture attempt))
  then (
    Testing.await_after testing snapshot;
    retire_capture testing capture)
  else ignore (Run.close capture : (unit, P.Error.t) result)
;;
