open! Core
module Documents = Studio_workspace_native.Workspace_documents
module Files = Documents.Files
module Recovery = Studio_draft_recovery
module Native = Documents.Native
module Value = Gpuio.Editor_document
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Record = Studio_draft_record

let unavailable =
  Error "The retained draft remains available. Select its original working copy again."
;;

let scoped scope f =
  Effect.Expert.of_fun ~f:(fun ~callback ->
    match
      Scope.start scope ~f ~on_result:(fun result ->
        Effect.of_thunk (fun () ->
          callback (Result.ok result |> Option.value ~default:unavailable)))
    with
    | Ok _ -> ()
    | Error _ -> callback unavailable)
;;

let await action =
  let receipt, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map action ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await receipt
;;

let verify_backing disk ~observe =
  let open Result.Let_syntax in
  let%bind latest = observe () in
  let original = Files.Observation.recovery_version disk in
  if
    Option.is_some original
    && Option.equal String.equal original (Files.Observation.recovery_version latest)
    && String.equal (Files.Observation.contents disk) (Files.Observation.contents latest)
  then Ok ()
  else Error "The backing file changed. Reopen it to review the retained draft."
;;

let install
      documents
      tab
      ~scope
      ~clock
      ~disk
      ~observe
      ~record
      ~authority
      candidate
      ~current
      ~remember
  =
  let current () =
    current ()
    && Option.exists (Documents.current documents) ~f:(phys_equal tab)
    && Option.exists (Documents.Tab.local tab) ~f:(phys_equal disk)
  in
  let document = Documents.Tab.document tab in
  let rec attached delay =
    if not (current ())
    then unavailable
    else (
      match await (Native.read document) with
      | Error _ -> unavailable
      | Ok snapshot ->
        let value = Native.Snapshot.value snapshot in
        if
          (not (current ()))
          || (not (Value.Status.equal (Value.Snapshot.status value) Clean))
          || Option.is_some (Value.Snapshot.composition value)
          || (not
                (Value.Backing.equal
                   (Value.Snapshot.backing value)
                   (Version (Documents.backing disk))))
          || not
               (String.equal
                  (Files.Observation.contents disk)
                  (Value.Contents.text (Value.Snapshot.contents value)))
        then unavailable
        else if Option.is_none (Value.Snapshot.attachment value)
        then (
          Eio.Time.Mono.sleep clock delay;
          attached (Float.min 0.1 (delay *. 2.0)))
        else Ok snapshot)
  in
  scoped scope (fun () ->
    let open Result.Let_syntax in
    let%bind snapshot = attached 0.01 in
    let%bind () = Recovery.recheck candidate ~current in
    let%bind () = if current () then verify_backing disk ~observe else unavailable in
    let%bind () = if current () then Ok () else unavailable in
    Option.iter authority ~f:(Documents.guard_draft_authority tab);
    let edit =
      Value.Edit.create
        ~byte_start:0
        ~byte_end:(String.length (Files.Observation.contents disk))
        ~replacement:(Record.draft record)
      |> Or_error.ok_exn
    in
    let edits = Value.Edit_batch.create [ edit ] |> Or_error.ok_exn in
    let%map snapshot =
      await
        (Native.apply_edits
           document
           ~if_current:snapshot
           ~edits
           ~selection:(Record.selection record))
      |> Result.map_error ~f:(fun _ ->
        "The editor changed. The retained Studio draft is still available.")
    in
    remember (Recovery.lineage candidate) ~retire:(fun ~current ->
      scoped scope (fun () -> Recovery.retire candidate ~current));
    Documents.update_status documents tab snapshot)
;;
