open! Core
module Documents = Studio_workspace_native.Workspace_documents
module Files = Documents.Files
module Tab = Documents.Tab
module Native = Documents.Native
module Observed = Files.Observation
module Value = Gpuio.Editor_document
module Path = Source.Portable_path
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect

type target =
  { copy : int
  ; scope : Scope.t
  ; files : Files.t
  ; tab : Tab.t
  ; expected : Observed.t
  ; still_current : unit -> bool
  ; on_admit : unit -> unit
  }

let target ~copy ~scope ~files tab ~still_current ~on_admit =
  Option.map (Tab.local tab) ~f:(fun expected ->
    { copy; scope; files; tab; expected; still_current; on_admit })
;;

let member t = Observed.member t.expected
let document t = Tab.document t.tab
let value = Native.Snapshot.value
let contents snapshot = Value.Snapshot.contents (value snapshot)
let status snapshot = Value.Snapshot.status (value snapshot)

module Review = struct
  type t =
    { target : target
    ; snapshot : Native.Snapshot.t
    ; disk : Observed.t
    ; problem : string option
    }

  let member t = Path.to_string (member t.target)
  let draft t = Value.Contents.text (contents t.snapshot)
  let on_disk t = Observed.contents t.disk
  let dirty t = Value.Status.equal (status t.snapshot) Dirty
  let conflict t = Option.is_some t.problem
  let notice t = t.problem
end

module Retained_review = struct
  type t =
    { target : target
    ; draft : string
    ; current : unit -> bool
    ; restore : unit -> unit Effect.t
    ; discard : unit -> unit Effect.t
    }

  let member t = Path.to_string (member t.target)
  let draft t = t.draft
  let on_disk t = Observed.contents t.target.expected
end

type draft_checkpoint =
  { lineage : Studio_draft_recovery.lineage
  ; retire : current:(unit -> bool) -> (unit, string) result Effect.t
  }

module Draft_backup = struct
  type t =
    { copy : int
    ; member : Path.t
    ; backing : Observed.t
    ; contents : Value.Contents.t
    ; selection : Gpuio.Text_input.Selection.t
    ; checkpoint : draft_checkpoint option
    }

  let lineage t = Option.map t.checkpoint ~f:(fun checkpoint -> checkpoint.lineage)
end

type backup = Draft_backup.t

type notice =
  | Saved
  | Message of string

type t =
  { documents : Documents.t
  ; changed : unit -> unit
  ; mutable review : Review.t option
  ; mutable retained_review : Retained_review.t option
  ; mutable checkpoints : draft_checkpoint Int.Map.t
  ; mutable notice : (Tab.t * notice) option
  ; mutable backups : backup list
  }

let create documents ~changed =
  { documents
  ; changed
  ; review = None
  ; retained_review = None
  ; checkpoints = Int.Map.empty
  ; notice = None
  ; backups = []
  }
;;

let current t target =
  target.still_current ()
  && Option.exists (Documents.current t.documents) ~f:(phys_equal target.tab)
  && Option.exists (Tab.local target.tab) ~f:(phys_equal target.expected)
;;

let draft_lineage t tab =
  Map.find t.checkpoints (Tab.id tab)
  |> Option.map ~f:(fun checkpoint -> checkpoint.lineage)
;;

let checkpoint_current t =
  let checkpoints = t.checkpoints in
  fun () -> phys_equal checkpoints t.checkpoints
;;

let attach_checkpoint t tab checkpoint =
  let id = Tab.id tab in
  t.checkpoints <- Map.set t.checkpoints ~key:id ~data:checkpoint;
  Documents.retain_draft_checkpoint tab (fun current ->
    let open Effect.Let_syntax in
    let%map result = checkpoint.retire ~current in
    if
      Result.is_ok result
      && Option.exists (Map.find t.checkpoints id) ~f:(phys_equal checkpoint)
    then t.checkpoints <- Map.remove t.checkpoints id;
    result)
;;

let remember_checkpoint t tab lineage ~retire =
  attach_checkpoint t tab { lineage; retire }
;;

let move_checkpoint_to_backup t (target : target) =
  let id = Tab.id target.tab in
  match Map.find t.checkpoints id with
  | None -> ()
  | Some checkpoint ->
    t.backups
    <- List.map t.backups ~f:(fun backup ->
         if Int.equal target.copy backup.copy && Path.equal (member target) backup.member
         then { backup with checkpoint = Some checkpoint }
         else backup);
    t.checkpoints <- Map.remove t.checkpoints id;
    Documents.release_draft_checkpoint target.tab
;;

let saved_earlier = "Saved the earlier revision. Newer edits remain unsaved."

let notice t target =
  Option.filter t.notice ~f:(fun (tab, _) -> phys_equal tab target.tab)
  |> Option.map ~f:(function
    | _, Message message -> message
    | tab, Saved ->
      (match Tab.status tab with
       | Clean -> "Saved to disk."
       | Dirty | Composing -> saved_earlier))
;;

let store_notice t target notice =
  t.notice <- Some (target.tab, notice);
  t.changed ()
;;

let set_notice t target message = store_notice t target (Message message)
let review t = Option.filter t.review ~f:(fun review -> current t review.target)

let dismiss t request =
  Effect.of_thunk (fun () ->
    if Option.exists t.review ~f:(phys_equal request)
    then (
      t.review <- None;
      t.changed ()))
;;

let retained_review t =
  Option.filter t.retained_review ~f:(fun request ->
    request.current () && current t request.target)
;;

let review_retained t target ~draft ~still_current ~restore ~discard =
  if current t target && still_current ()
  then (
    t.retained_review <- Some { target; draft; current = still_current; restore; discard };
    t.changed ())
;;

let decide_retained t request action =
  let open Effect.Let_syntax in
  let%bind admitted =
    Effect.of_thunk (fun () ->
      if Option.exists (retained_review t) ~f:(phys_equal request)
      then (
        t.retained_review <- None;
        t.changed ();
        true)
      else false)
  in
  if admitted
  then (
    match action with
    | `Cancel -> Effect.Ignore
    | `Restore -> request.restore ()
    | `Discard -> request.discard ())
  else Effect.Ignore
;;

let name_collision_message = "This name already exists in the working copy."

let describe error =
  let message =
    match Files.Error.code error with
    | Missing -> "This file or folder is no longer available."
    | Exists -> name_collision_message
    | Changed -> "This file or folder changed on disk."
    | Denied -> "Access to this working-copy item was denied."
    | Unsupported_kind -> "Choose a regular file without symbolic or hard links."
    | Unsupported_permissions ->
      "Studio cannot preserve this file's permissions or attributes."
    | Unsupported_provider | Unsupported_filesystem ->
      "Studio cannot safely replace files on this volume."
    | Invalid_member -> "Choose a file inside this working copy."
    | Invalid_contents -> "This file is not valid editor text."
    | Limit_exceeded -> "This item exceeds the working copy's local file limits."
    | Unavailable -> "Studio could not read or modify this working-copy item."
  in
  match Files.Error.progress error, Files.Error.recovery error with
  | Unchanged, _ -> message
  | Commit_unverified, None ->
    message ^ " A change reached disk. Review the files before retrying."
  | Commit_unverified, Some displaced ->
    sprintf
      "%s Your save may already occupy the original name. Recover the displaced file \
       from %s in this working copy."
      message
      (Path.to_string displaced)
;;

module Name_error = struct
  type t =
    | Collision
    | Failed of string

  let message = function
    | Collision -> name_collision_message
    | Failed message -> message
  ;;

  let of_files error =
    match Files.Error.code error, Files.Error.progress error with
    | Exists, Unchanged -> Collision
    | _ -> Failed (describe error)
  ;;
end

let disk target = Files.observe target.files (member target)

let same_disk a b =
  Path.equal (Observed.member a) (Observed.member b)
  && String.equal (Observed.backing_version a) (Observed.backing_version b)
  && String.equal (Observed.contents a) (Observed.contents b)
;;

type failure =
  | Filesystem of Files.Error.t
  | Interrupted
  | Scope_closed

let failure_message = function
  | Filesystem problem -> describe problem
  | Interrupted -> "The working-copy request was interrupted."
  | Scope_closed -> "The working copy is unavailable."
;;

let should_compare = function
  | Filesystem error ->
    Files.Error.equal_code (Files.Error.code error) Changed
    || Files.Error.equal_progress (Files.Error.progress error) Commit_unverified
  | Interrupted | Scope_closed -> false
;;

let job target ~f ~received =
  Effect.of_thunk (fun () ->
    let scheduled =
      Scope.start target.scope ~f ~on_result:(fun result ->
        received
          (match result with
           | Ok (Ok result) -> Ok result
           | Ok (Error error) -> Error (Filesystem error)
           | Error _ -> Error Interrupted))
    in
    if Result.is_error scheduled then Effect.Expert.handle (received (Error Scope_closed)))
;;

let use ?(on_rejected = fun () -> Effect.Ignore) t target f =
  let open Effect.Let_syntax in
  let%bind admitted =
    Effect.of_thunk (fun () ->
      if current t target && Documents.admit_local t.documents target.tab
      then (
        t.notice <- None;
        target.on_admit ();
        true)
      else false)
  in
  if admitted then f () else on_rejected ()
;;

let finish t = Effect.of_thunk (fun () -> Documents.finish_local t.documents)

let failure t target message =
  Effect.of_thunk (fun () ->
    set_notice t target message;
    Documents.finish_local t.documents)
;;

let show_comparison t target ~problem =
  let open Effect.Let_syntax in
  let%bind read = Native.read (document target) in
  match read with
  | Error _ ->
    failure
      t
      target
      (Option.value problem ~default:"The current draft could not be read.")
  | Ok snapshot when Value.Status.equal (status snapshot) Composing ->
    failure
      t
      target
      (Option.value problem ~default:"Finish composing text before reloading the file.")
  | Ok snapshot ->
    job
      target
      ~f:(fun () -> disk target)
      ~received:(function
        | Error cause ->
          failure t target (Option.value problem ~default:(failure_message cause))
        | Ok disk ->
          Effect.of_thunk (fun () ->
            if current t target
            then (
              t.review <- Some { Review.target; snapshot; disk; problem };
              Option.iter problem ~f:(set_notice t target);
              t.changed ());
            Documents.finish_local t.documents))
;;

let compare_disk t target =
  use t target (fun () -> show_comparison t target ~problem:None)
;;

let save_using t target ~replace =
  use t target (fun () ->
    let open Effect.Let_syntax in
    let doc = document target in
    let%bind prepared = Native.prepare_save doc in
    match prepared with
    | Error _ -> failure t target "Finish composing or wait for the current save."
    | Ok prepared ->
      let acknowledge outcome = Native.acknowledge_save doc prepared outcome in
      let%bind dispatch =
        Effect.of_thunk (fun () ->
          current t target
          && Value.Backing.equal
               (Native.Save.backing prepared)
               (Version (Documents.backing target.expected)))
      in
      if not dispatch
      then (
        let%bind _ = acknowledge Failed in
        finish t)
      else (
        let saved result =
          match result with
          | Error cause ->
            let conflict = should_compare cause in
            let problem = failure_message cause in
            let%bind _ = acknowledge (if conflict then Conflict else Failed) in
            if conflict
            then show_comparison t target ~problem:(Some problem)
            else failure t target problem
          | Ok observed ->
            let%bind _ =
              Effect.of_thunk (fun () ->
                Documents.update_local
                  t.documents
                  target.tab
                  ~from:target.expected
                  observed)
            in
            let%bind acknowledged =
              acknowledge (Persisted (Documents.backing observed))
            in
            let%bind retirement =
              match acknowledged with
              | Ok (Saved_current | Saved_earlier) ->
                Documents.retire_draft_checkpoint target.tab ~current:(fun () ->
                  current t { target with expected = observed })
              | Ok (Failure_recorded | Conflict_recorded) | Error _ ->
                Effect.return (Ok ())
            in
            let%bind read = Native.read doc in
            Effect.of_thunk (fun () ->
              Result.iter read ~f:(Documents.update_status t.documents target.tab);
              let notice =
                match retirement, acknowledged with
                | Error message, _ -> Message ("The file was saved. " ^ message)
                | Ok (), Ok Saved_earlier when Result.is_error read ->
                  Message saved_earlier
                | Ok (), Ok (Saved_current | Saved_earlier) -> Saved
                | Ok (), (Ok (Failure_recorded | Conflict_recorded) | Error _) ->
                  Message
                    "The file was saved. The editor could not confirm its checkpoint."
              in
              store_notice t target notice;
              Documents.finish_local t.documents)
        in
        let bytes = Native.Save.contents prepared |> Value.Contents.text in
        job
          target
          ~f:(fun () -> replace target.files ~expected:target.expected ~contents:bytes)
          ~received:saved))
;;

let save t target = save_using t target ~replace:Files.replace

module For_testing = struct
  let save_using = save_using
end

let matching_backup (target : target) (backup : backup) =
  Int.equal target.copy backup.copy && Path.equal (member target) backup.member
;;

let backup t target = List.find t.backups ~f:(matching_backup target)
let has_backup t target = Option.is_some (backup t target)
let has_backups t = not (List.is_empty t.backups)
let draft_backups t = t.backups

let save_backup t target snapshot =
  let contents = contents snapshot in
  match backup t target with
  | Some previous ->
    Value.Contents.equal previous.contents contents
    && Gpuio.Text_input.Selection.equal
         previous.selection
         (Value.Snapshot.selection (value snapshot))
    && Option.equal
         phys_equal
         previous.checkpoint
         (Map.find t.checkpoints (Tab.id target.tab))
  | None when List.length t.backups >= 6 -> false
  | None ->
    t.backups
    <- { copy = target.copy
       ; member = member target
       ; backing = target.expected
       ; contents
       ; selection = Value.Snapshot.selection (value snapshot)
       ; checkpoint = None
       }
       :: t.backups;
    t.changed ();
    true
;;

let install_reload t (request : Review.t) observed =
  let open Effect.Let_syntax in
  let target = request.target in
  let changed () =
    failure t target "The editor changed while reloading. Review the file again."
  in
  let%bind latest = Native.read (document target) in
  match latest with
  | Ok snapshot
    when current t target
         && (not (Value.Status.equal (status snapshot) Composing))
         && Value.Guard.equal
              (Value.Snapshot.guard (value request.snapshot))
              (Value.Snapshot.guard (value snapshot)) ->
    let dirty = Review.dirty request in
    if dirty && not (save_backup t target snapshot)
    then
      failure
        t
        target
        "The draft was kept. Restore an existing backup before replacing it."
    else (
      let%bind result =
        Native.reload
          (document target)
          ~if_unchanged:(Native.Snapshot.guard snapshot)
          ~policy:(if dirty then Discard_local else If_clean)
          ~contents:
            (Value.Contents.of_string (Observed.contents observed) |> Or_error.ok_exn)
          ~backing:(Documents.backing observed)
      in
      match result with
      | Error _ -> changed ()
      | Ok snapshot ->
        Effect.of_thunk (fun () ->
          if dirty then move_checkpoint_to_backup t target;
          ignore
            (Documents.update_local t.documents target.tab ~from:target.expected observed
             : bool);
          Documents.update_status t.documents target.tab snapshot;
          set_notice t target "Reloaded from disk.";
          Documents.finish_local t.documents))
  | _ -> changed ()
;;

let reload t (request : Review.t) =
  let target = request.target in
  if not (Option.exists (review t) ~f:(phys_equal request))
  then Effect.Ignore
  else
    use t target (fun () ->
      let open Effect.Let_syntax in
      let%bind () = dismiss t request in
      job
        target
        ~f:(fun () -> disk target)
        ~received:(function
          | Error cause -> failure t target (failure_message cause)
          | Ok observed when not (same_disk observed request.disk) ->
            failure t target "The file changed again. Review the current disk version."
          | Ok observed -> install_reload t request observed))
;;

let restore t target =
  use t target (fun () ->
    let open Effect.Let_syntax in
    match backup t target with
    | None -> finish t
    | Some _ when Option.is_some (draft_lineage t target.tab) ->
      failure t target "Close the current retained draft before restoring another one."
    | Some saved ->
      let%bind read = Native.read (document target) in
      (match read with
       | Ok snapshot when Value.Status.equal (status snapshot) Clean ->
         job
           target
           ~f:(fun () -> disk target)
           ~received:(function
             | Error cause -> failure t target (failure_message cause)
             | Ok current_disk when not (same_disk target.expected current_disk) ->
               failure
                 t
                 target
                 "The file changed on disk. Review it before restoring a draft."
             | Ok _ ->
               let%bind admitted =
                 Effect.of_thunk (fun () ->
                   current t target && Option.is_none (draft_lineage t target.tab))
               in
               if not admitted
               then finish t
               else (
                 let edit =
                   Value.Edit.create
                     ~byte_start:0
                     ~byte_end:(Value.Contents.text (contents snapshot) |> String.length)
                     ~replacement:saved.contents
                   |> Or_error.ok_exn
                 in
                 let edits = Value.Edit_batch.create [ edit ] |> Or_error.ok_exn in
                 let%bind restored =
                   Native.apply_edits
                     (document target)
                     ~if_current:snapshot
                     ~edits
                     ~selection:saved.selection
                 in
                 match restored with
                 | Error _ ->
                   failure t target "The editor changed. The backup is still available."
                 | Ok snapshot ->
                   Effect.of_thunk (fun () ->
                     Option.iter saved.checkpoint ~f:(attach_checkpoint t target.tab);
                     t.backups
                     <- List.filter t.backups ~f:(fun candidate ->
                          not (phys_equal candidate saved));
                     Documents.update_status t.documents target.tab snapshot;
                     set_notice t target "Restored the backed-up draft.";
                     Documents.finish_local t.documents)))
       | Ok _ | Error _ ->
         failure
           t
           target
           "Save or back up the current edits before restoring another draft."))
;;

let rename t target name ~check ~on_result =
  let on_rejected () =
    on_result
      (Error (Name_error.Failed "Select the original file again before renaming."))
  in
  use ~on_rejected t target (fun () ->
    let open Effect.Let_syntax in
    job
      target
      ~f:(fun () ->
        match check target.files (member target) with
        | Error message -> Ok (Error (Name_error.Failed message))
        | Ok () ->
          Files.rename_chatmd target.files ~expected:target.expected name
          |> Result.map ~f:Result.return)
      ~received:(fun result ->
        let%bind () =
          Effect.of_thunk (fun () ->
            (match result with
             | Error _ | Ok (Error _) -> ()
             | Ok (Ok observed) ->
               ignore
                 (Documents.update_local
                    t.documents
                    target.tab
                    ~from:target.expected
                    observed
                  : bool);
               t.backups
               <- List.map t.backups ~f:(fun backup ->
                    if matching_backup target backup
                    then { backup with member = Observed.member observed }
                    else backup));
            Documents.finish_local t.documents)
        in
        on_result
          (Result.map_error result ~f:(function
             | Filesystem error -> Name_error.of_files error
             | (Interrupted | Scope_closed) as error ->
               Name_error.Failed (failure_message error))
           |> Result.join
           |> Result.map ~f:ignore)))
;;
