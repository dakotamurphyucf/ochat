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

let install
      documents
      tab
      ~scope
      ~clock
      ~disk
      ~record
      ~from_backup
      ~authority
      candidate
      ~current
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
    Documents.retain_draft_checkpoint tab ~from_backup (fun current ->
      scoped scope (fun () -> Recovery.retire candidate ~current));
    Documents.update_status documents tab snapshot)
;;
