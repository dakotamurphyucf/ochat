open! Core
module Documents = Studio_workspace_native.Workspace_documents
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Files = Studio_local_copy.Files
module Name_error = Studio_file_edit.Name_error
module Member = Source.Portable_path
module Recovery = Studio_draft_recovery
module Draft_record = Studio_draft_record
module Saved = Studio_workspace_files.Workspace_saved_capture
module Copy = Studio_remote_working_copy.Remote_working_copy
module P = Agent_protocol

type project =
  { declaration : Saved.project
  ; entry : string option
  ; environment : string option
  }

type draft_authority =
  { current : unit -> bool
  ; recheck : Member.t list -> (unit, string) result
  }

type local_copy =
  { id : int
  ; folder : Studio_local_copy.t
  ; imported : Copy.Provenance.t option
  ; mutable draft_origin : Studio_draft_recovery.origin option
  ; mutable draft_authority : draft_authority option
  ; mutable draft_index : Recovery.t option
  ; mutable directory : Member.t option
  ; mutable members : Files.Entry.t list
  ; mutable busy : bool
  ; mutable message : string option
  ; mutable project : project option
  ; mutable saved : Saved.t option
  }

type t =
  { app : App.t
  ; env : Eio_unix.Stdenv.base
  ; documents : Documents.t
  ; draft_checkpoint : Desktop_draft_checkpoint.t option
  ; file_edits : Studio_file_edit.t
  ; next_id : unit -> int
  ; changed : unit -> unit
  ; mutable visible : bool
  ; mutable local_copies : local_copy list
  ; mutable local : local_copy option
  ; mutable picker : unit ref option
  ; mutable picker_message : string option
  }

let create ?draft_checkpoint app ~env ~documents ~next_id ~changed =
  { app
  ; env
  ; documents
  ; draft_checkpoint
  ; file_edits = Studio_file_edit.create documents ~changed
  ; next_id
  ; changed
  ; visible = false
  ; local_copies = []
  ; local = None
  ; picker = None
  ; picker_message = None
  }
;;

let publish t = t.changed ()
let file_edits t = t.file_edits

let draft_review_current t =
  let copies = t.local_copies in
  let selected = t.local in
  let origins =
    List.map copies ~f:(fun copy -> copy, copy.draft_origin, copy.draft_authority)
  in
  let backups = Studio_file_edit.draft_backups t.file_edits in
  let checkpoints_current = Studio_file_edit.checkpoint_current t.file_edits in
  fun () ->
    checkpoints_current ()
    && phys_equal t.local_copies copies
    && phys_equal t.local selected
    && phys_equal (Studio_file_edit.draft_backups t.file_edits) backups
    && List.for_all origins ~f:(fun (copy, origin, authority) ->
      phys_equal copy.draft_origin origin && phys_equal copy.draft_authority authority)
;;

let draft_copies t ~readmit =
  List.map t.local_copies ~f:(fun copy ->
    let origin ~action (members : Recovery.member list) =
      match copy.draft_origin, action with
      | Some Local, _ -> Ok (Some Recovery.Local)
      | Some (Named named), `Discard -> Ok (Some (Recovery.Named named))
      | Some (Named named), `Keep ->
        let open Result.Let_syntax in
        let%bind authority = readmit named in
        let%map () =
          authority.recheck (List.map members ~f:(fun member -> member.path))
        in
        Some (Recovery.Named named)
      | None, `Discard -> Ok None
      | None, `Keep ->
        Error "The original Studio runtime cannot verify this working copy."
    in
    ({ id = copy.id; files = Studio_local_copy.files copy.folder; origin }
     : Studio_draft_quit.copy))
;;

let selected_local t = Option.filter t.local ~f:(fun _ -> t.visible)
let local_current t copy = Option.exists (selected_local t) ~f:(phys_equal copy)

let file_target t =
  let open Option.Let_syntax in
  let%bind copy = selected_local t in
  let%bind tab = Documents.current t.documents in
  Studio_file_edit.target
    ~copy:copy.id
    ~scope:(Studio_local_copy.scope copy.folder)
    ~files:(Studio_local_copy.files copy.folder)
    tab
    ~still_current:(fun () -> local_current t copy)
    ~on_admit:(fun () ->
      if Option.is_some copy.message
      then (
        copy.message <- None;
        publish t))
;;

let active t = Option.is_some (selected_local t)

let restore_selection t =
  Documents.select_copy
    t.documents
    (Option.map (selected_local t) ~f:(fun copy -> copy.id))
;;

let deactivate t = t.local <- None

let cancel_picker t =
  t.picker <- None;
  t.picker_message <- None
;;

let set_visible t ~visible ~changed_route =
  t.visible <- visible;
  if changed_route then cancel_picker t
;;

let activate_local (t : t) (copy : local_copy) =
  t.local <- Some copy;
  t.picker <- None;
  t.picker_message <- None;
  Documents.select_copy t.documents (Some copy.id);
  publish t
;;

let select_local t id =
  Effect.of_thunk (fun () ->
    if t.visible
    then
      List.find t.local_copies ~f:(fun copy -> Int.equal copy.id id)
      |> Option.iter ~f:(activate_local t))
;;

let run_local t copy ~f ~on_result =
  let open Effect.Let_syntax in
  let rejected message = on_result (Error (Error.of_string message)) in
  let%bind started =
    Effect.of_thunk (fun () ->
      if copy.busy || not (local_current t copy)
      then Error "Select the original working copy and wait for its current request."
      else (
        copy.busy <- true;
        copy.message <- None;
        publish t;
        Scope.start
          (Studio_local_copy.scope copy.folder)
          ~f:(fun () -> f (Studio_local_copy.files copy.folder))
          ~on_result:(fun result ->
            let%bind () =
              Effect.of_thunk (fun () ->
                copy.busy <- false;
                publish t)
            in
            on_result result)
        |> Result.map ~f:ignore
        |> Result.map_error ~f:(fun _ ->
          copy.busy <- false;
          publish t;
          "The working copy is no longer available.")))
  in
  match started with
  | Ok () -> Effect.Ignore
  | Error message -> rejected message
;;

let read_local t copy ~f ~on_ok =
  run_local t copy ~f ~on_result:(function
    | Ok (Ok result) when local_current t copy -> on_ok result
    | Ok (Ok _) -> Effect.Ignore
    | (Error _ | Ok (Error _)) as failure ->
      Effect.of_thunk (fun () ->
        copy.message
        <- Some
             (match failure with
              | Ok (Error error) -> Studio_file_edit.describe error
              | Error _ -> "The working-copy request was interrupted."
              | Ok (Ok _) -> assert false);
        publish t))
;;

let browse t directory =
  match selected_local t with
  | None -> Effect.Ignore
  | Some copy ->
    (match
       Option.value_map directory ~default:(Ok None) ~f:(fun text ->
         Or_error.map (Member.create text) ~f:Option.some)
     with
     | Error _ -> Effect.Ignore
     | Ok directory ->
       read_local
         t
         copy
         ~f:(fun files -> Files.list_entries files ~directory)
         ~on_ok:(fun members ->
           Effect.of_thunk (fun () ->
             copy.directory <- directory;
             copy.members <- members;
             publish t)))
;;

let report t (copy : local_copy) message =
  Effect.of_thunk (fun () ->
    if local_current t copy
    then (
      copy.message <- Some message;
      publish t))
;;

let open_local_member
      t
      (copy : local_copy)
      ?(placement = Recovery.Editor)
      member
      ~on_selected
  =
  let directory = copy.directory in
  let visible () =
    local_current t copy && Option.equal Member.equal directory copy.directory
  in
  let admitted () = List.exists t.local_copies ~f:(phys_equal copy) in
  let source_current () =
    Option.for_all copy.draft_authority ~f:(fun authority -> authority.current ())
  in
  let selected ~restoring base =
    let authorized () = admitted () && ((not restoring) || source_current ()) in
    Documents.open_local t.documents ~copy:copy.id base ~authorized ~still_current:visible
  in
  let observe files =
    Files.observe files member |> Result.map_error ~f:Studio_file_edit.describe
  in
  let get_recovery files =
    match t.draft_checkpoint with
    | None -> Ok None
    | Some store -> Recovery.open_folder store files
  in
  run_local
    t
    copy
    ~f:(fun files ->
      let open Result.Let_syntax in
      let draft =
        match get_recovery files with
        | Error _ as error -> error
        | Ok None -> Ok None
        | Ok (Some folder) ->
          (match Recovery.origin folder with
           | None -> Ok None
           | Some origin
             when Option.exists copy.draft_origin ~f:(Recovery.equal_origin origin) ->
             let%bind candidate =
               Recovery.candidate folder { path = member; placement }
             in
             (match candidate with
              | None -> Ok None
              | Some candidate ->
                let%bind () =
                  match origin, copy.draft_authority with
                  | Local, _ -> Ok ()
                  | Named _, Some authority -> authority.recheck [ member ]
                  | Named _, None ->
                    Error "Connect to the original Studio runtime to recover this draft."
                in
                let%map record =
                  Recovery.read candidate ~current:(fun () ->
                    visible () && source_current ())
                in
                Some (candidate, record))
           | Some _ ->
             Error "Connect to the original Studio runtime to recover this draft.")
      in
      let%map observed = observe files in
      observed, draft)
    ~on_result:(function
      | Ok (Ok (observed, Error message)) when visible () ->
        selected ~restoring:false observed ~on_selected:(fun () -> report t copy message)
      | Ok (Ok (observed, Ok None)) when visible () ->
        selected ~restoring:false observed ~on_selected
      | Ok (Ok (observed, Ok (Some (candidate, record))))
        when visible () && source_current () ->
        selected ~restoring:true observed ~on_selected:(fun () ->
          let open Effect.Let_syntax in
          match Documents.current t.documents with
          | None -> Effect.Ignore
          | Some tab
            when Option.exists
                   (Studio_file_edit.draft_lineage t.file_edits tab)
                   ~f:(Recovery.equal_lineage (Recovery.lineage candidate)) ->
            (* Explorer selection also reaches this path for a live tab. Its
               edits and Undo history remain authoritative until it closes. *)
            on_selected ()
          | Some tab when Option.is_some (Studio_file_edit.draft_lineage t.file_edits tab)
            ->
            report t copy "Close the current retained draft before restoring another one."
          | Some tab ->
            let unchanged =
              Option.exists
                (Files.Observation.recovery_version observed)
                ~f:(String.equal (Draft_record.backing record))
              && String.equal
                   (Files.Observation.contents observed)
                   (Draft_record.saved record)
            in
            let current () =
              visible ()
              && source_current ()
              && Option.exists (Documents.current t.documents) ~f:(phys_equal tab)
            in
            let install record =
              let recognized =
                Option.filter (Documents.Tab.local tab) ~f:(fun attached ->
                  String.equal
                    (Files.Observation.backing_version attached)
                    (Files.Observation.backing_version observed))
              in
              let%bind installed =
                match recognized with
                | None ->
                  Effect.return
                    (Error "Reload the changed backing file before restoring this draft.")
                | Some disk ->
                  Studio_draft_restore.install
                    t.documents
                    tab
                    ~scope:(Studio_local_copy.scope copy.folder)
                    ~clock:t.env#mono_clock
                    ~disk
                    ~observe:(fun () -> observe (Studio_local_copy.files copy.folder))
                    ~record
                    ~authority:
                      (Option.map copy.draft_authority ~f:(fun _ -> source_current))
                    candidate
                    ~current:(fun () ->
                      current ()
                      && Option.is_none (Studio_file_edit.draft_lineage t.file_edits tab))
                    ~remember:(Studio_file_edit.remember_checkpoint t.file_edits tab)
              in
              match installed with
              | Ok () -> on_selected ()
              | Error message -> report t copy message
            in
            if unchanged && Recovery.equal_placement placement Editor
            then install record
            else (
              match file_target t with
              | None -> report t copy "The retained draft remains available."
              | Some target ->
                let restore () =
                  run_local
                    t
                    copy
                    ~f:(fun files ->
                      let open Result.Let_syntax in
                      let%bind () =
                        match copy.draft_authority with
                        | None -> Ok ()
                        | Some authority -> authority.recheck [ member ]
                      in
                      let%bind latest = Recovery.read candidate ~current in
                      let%map () =
                        Studio_draft_restore.verify_backing observed ~observe:(fun () ->
                          observe files)
                      in
                      latest)
                    ~on_result:(function
                      | Ok (Ok latest) when current () -> install latest
                      | Ok (Error message) -> report t copy message
                      | Ok (Ok _) | Error _ ->
                        report t copy "The retained draft remains available.")
                in
                let discard () =
                  run_local
                    t
                    copy
                    ~f:(fun _ -> Recovery.retire candidate ~current)
                    ~on_result:(function
                      | Ok (Ok ()) ->
                        report t copy "The retained Studio draft was discarded."
                      | Ok (Error message) -> report t copy message
                      | Error _ -> report t copy "The retained draft remains available.")
                in
                Effect.of_thunk (fun () ->
                  Studio_file_edit.review_retained
                    t.file_edits
                    target
                    ~draft:
                      (Draft_record.draft record |> Gpuio.Editor_document.Contents.text)
                    ~still_current:current
                    ~restore
                    ~discard)))
      | Ok (Ok _) -> Effect.Ignore
      | Ok (Error message) -> report t copy message
      | Error _ -> report t copy "The working-copy request was interrupted.")
;;

let load_opened_folder t (copy : local_copy) ~readmit =
  run_local
    t
    copy
    ~f:(fun files ->
      let checkpoint =
        match t.draft_checkpoint with
        | None -> Ok None
        | Some store -> Recovery.open_folder store files
      in
      let open Result.Let_syntax in
      let checkpoint =
        let%bind folder = checkpoint in
        match Option.bind folder ~f:Recovery.origin with
        | None | Some Local -> Ok (folder, None)
        | Some (Named original) ->
          let%map authority = readmit original in
          folder, Some (original, authority)
      in
      let initial =
        Result.ok checkpoint
        |> Option.bind ~f:(fun (folder, _) -> Option.bind folder ~f:Recovery.initial)
      in
      let directory =
        Option.bind initial ~f:(fun (member : Recovery.member) ->
          Member.to_string member.path
          |> String.rsplit2 ~on:'/'
          |> Option.bind ~f:(fun (parent, _) -> Member.create parent |> Result.ok))
      in
      let listing = Files.list_entries files ~directory in
      checkpoint, initial, directory, listing)
    ~on_result:(function
      | Ok (checkpoint, initial, directory, Ok members) when local_current t copy ->
        let open Effect.Let_syntax in
        let%bind () =
          Effect.of_thunk (fun () ->
            (match checkpoint with
             | Ok (index, Some (original, authority)) ->
               copy.draft_index <- index;
               copy.draft_origin <- Some (Named original);
               copy.draft_authority <- Some authority
             | Ok (index, None) -> copy.draft_index <- index
             | Error _ -> ());
            copy.directory <- directory;
            copy.members <- members;
            publish t)
        in
        (match checkpoint, initial with
         | Error message, _ -> report t copy message
         | Ok _, None -> Effect.Ignore
         | Ok _, Some member ->
           open_local_member
             t
             copy
             member.path
             ~placement:member.placement
             ~on_selected:(fun () -> Effect.Ignore))
      | Ok (_, _, _, Error error) -> report t copy (Studio_file_edit.describe error)
      | Ok _ -> Effect.Ignore
      | Error _ -> report t copy "The working-copy request was interrupted.")
;;

let pick_local t window ~readmit =
  let open Effect.Let_syntax in
  let%bind attempt =
    Effect.of_thunk (fun () ->
      if (not t.visible) || Option.is_some t.picker
      then None
      else (
        let token = ref () in
        t.picker <- Some token;
        t.picker_message <- None;
        Some token))
  in
  match attempt with
  | None -> Effect.Ignore
  | Some token ->
    let config =
      Gpuio.File_dialog.Open.create
        ~selection:Directories
        ~title:"Open local working copy"
        ~accept_label:"Choose folder"
        ()
      |> Or_error.ok_exn
    in
    let%bind answer = Gpuio_eio.File_dialog.open_ window ~config in
    Effect.of_thunk (fun () ->
      let current () = t.visible && Option.exists t.picker ~f:(phys_equal token) in
      let failed () =
        if current ()
        then (
          t.picker <- None;
          t.picker_message <- Some "The selected folder could not be opened.";
          publish t)
      in
      if current ()
      then (
        match answer with
        | Ok (Some [ path ]) ->
          Studio_local_copy.start
            ~parent:(App.scope t.app)
            ~env:t.env
            path
            ~failed
            ~admit:(fun folder ->
              if not (current ())
              then false
              else (
                t.picker <- None;
                match
                  List.find t.local_copies ~f:(fun copy ->
                    Files.same_directory
                      (Studio_local_copy.files folder)
                      (Studio_local_copy.files copy.folder))
                with
                | Some copy ->
                  activate_local t copy;
                  if not copy.busy
                  then Effect.Expert.handle (load_opened_folder t copy ~readmit);
                  false
                | None when List.length t.local_copies >= 8 ->
                  t.picker_message
                  <- Some "Studio has reached its retained working-copy limit.";
                  publish t;
                  false
                | None ->
                  let copy =
                    { id = t.next_id ()
                    ; folder
                    ; imported = None
                    ; draft_origin = Some Local
                    ; draft_authority = None
                    ; draft_index = None
                    ; directory = None
                    ; members = []
                    ; busy = false
                    ; message = None
                    ; project = None
                    ; saved = None
                    }
                  in
                  t.local_copies <- copy :: t.local_copies;
                  activate_local t copy;
                  Effect.Expert.handle (load_opened_folder t copy ~readmit);
                  true))
        | Ok None | Error Closed -> t.picker <- None
        | Ok (Some _) | Error _ -> failed ()))
;;

let backed_up_candidate t =
  let open Option.Let_syntax in
  let%bind copy = selected_local t in
  let%bind index = copy.draft_index in
  let%bind tab = Documents.current t.documents in
  let%bind observed = Documents.Tab.local tab in
  let path = Files.Observation.member observed in
  Option.some_if (Recovery.has_candidate index { path; placement = Backup }) (copy, path)
;;

let has_retained_backup t = Option.is_some (backed_up_candidate t)

let review_retained_backup t =
  Option.value_map (backed_up_candidate t) ~default:Effect.Ignore ~f:(fun (copy, path) ->
    open_local_member t copy path ~placement:Backup ~on_selected:(fun () -> Effect.Ignore))
;;

let has_source_member (copy : local_copy) member =
  List.exists copy.members ~f:(fun (entry : Files.Entry.t) ->
    Member.equal entry.member member
    &&
    match entry.kind with
    | File | Unknown -> true
    | Directory | Unsupported -> false)
;;

let open_member t member ~on_selected =
  match selected_local t with
  | None -> Effect.Ignore
  | Some copy ->
    (match Member.create member with
     | Ok member when has_source_member copy member ->
       open_local_member t copy member ~on_selected
     | Ok _ | Error _ -> Effect.Ignore)
;;

let observe_trace_member t ~copy:id member =
  let open Option.Let_syntax in
  let%bind copy =
    Option.filter (selected_local t) ~f:(fun copy -> Int.equal id copy.id)
  in
  let%bind observed =
    Files.observe (Studio_local_copy.files copy.folder) member |> Result.ok
  in
  Option.some_if (local_current t copy) observed
;;

let owns_copy t id = List.exists t.local_copies ~f:(fun copy -> Int.equal id copy.id)

let open_navigation_member
      t
      (target : Studio_analysis_backend.Analysis_service.Assistance.reveal)
      ~current
      ~on_selected
      ~on_changed
  =
  let module Authored = Agent_protocol.Authoring.Source in
  let source = target.location.source in
  match selected_local t, Member.create target.member with
  | Some copy, Ok member when current () ->
    read_local
      t
      copy
      ~f:(fun files -> Files.observe files member)
      ~on_ok:(fun observed ->
        if
          current ()
          && Chatml_source.Digest.equal
               (Authored.digest source)
               (Files.Observation.digest observed)
          && Int.equal
               (Authored.byte_length source)
               (String.length (Files.Observation.contents observed))
        then
          Documents.open_local
            t.documents
            ~copy:copy.id
            observed
            ~authorized:(fun () -> List.exists t.local_copies ~f:(phys_equal copy))
            ~still_current:(fun () -> current () && local_current t copy)
            ~on_selected
        else on_changed ())
  | Some _, _ | None, _ -> on_changed ()
;;

let can_install t = t.visible && List.length t.local_copies < 8 && Option.is_none t.picker

let install_copy
      t
      path
      plan
      ~name
      ~initial
      ~draft_origin
      ~still_reviewed
      ~on_admitted
      ~on_selected
      ~on_error
  =
  Effect.of_thunk (fun () ->
    if not (can_install t && still_reviewed ())
    then on_error "Select the original capture and make room for the local copy."
    else (
      let token = ref () in
      t.picker <- Some token;
      let owns_picker () = Option.exists t.picker ~f:(phys_equal token) in
      let current () = t.visible && still_reviewed () && owns_picker () in
      let provenance = Copy.provenance plan in
      let folder_name = Files.Copy_name.to_string name in
      let install ~sw ~destination =
        Copy.install plan ~sw ~destination ~name ~still_reviewed:current
        |> Result.map_error ~f:(function
          | Remote { code = Permission_denied | Unauthenticated; _ } ->
            "The current account cannot read the original Project capture."
          | Remote _ -> "The original Project capture is unavailable. Select it again."
          | Local problem ->
            (match Files.Error.progress problem, Files.Error.code problem with
             | Commit_unverified, _ ->
               "The copy folder “"
               ^ folder_name
               ^ "” was created but could not be verified. Review it in the chosen \
                  folder."
             | Unchanged, Exists ->
               "A file or folder already has that name. Choose a new name."
             | Unchanged, _ ->
               "The selected destination could not hold the complete working copy."))
      in
      Studio_local_copy.start_copy
        ~parent:(App.scope t.app)
        ~env:t.env
        path
        ~name
        ~install
        ~failed:(fun issue ->
          let admitted = current () in
          if owns_picker () then t.picker <- None;
          if admitted then on_error issue)
        ~admit:(fun folder ->
          if not (current ())
          then (
            if owns_picker () then t.picker <- None;
            false)
          else (
            let directory =
              Member.to_string initial
              |> String.rsplit2 ~on:'/'
              |> Option.bind ~f:(fun (directory, _) ->
                Member.create directory |> Result.ok)
            in
            let copy =
              { id = t.next_id ()
              ; folder
              ; imported = Some provenance
              ; draft_origin =
                  Option.map draft_origin ~f:(fun original -> Recovery.Named original)
              ; draft_authority = None
              ; draft_index = None
              ; directory
              ; members = []
              ; busy = false
              ; message = None
              ; project = None
              ; saved = None
              }
            in
            t.local_copies <- copy :: t.local_copies;
            on_admitted copy.id;
            activate_local t copy;
            Effect.Expert.handle
              (run_local
                 t
                 copy
                 ~f:(fun files ->
                   let open Result.Let_syntax in
                   let%bind project =
                     Saved.read_project files (Copy.Provenance.declaration provenance)
                     |> Result.map_error ~f:(fun _ -> `Capture)
                   in
                   let%map members =
                     Files.list_entries files ~directory
                     |> Result.map_error ~f:(fun _ -> `Inventory)
                   in
                   project, members)
                 ~on_result:(function
                   | Ok (Ok (declaration, members)) when local_current t copy ->
                     let { P.Authoring.Context.Selection.target; environment } =
                       Copy.Provenance.selection provenance
                     in
                     let entry =
                       match target with
                       | Entry entry -> Some entry
                       | Library -> None
                     in
                     copy.project <- Some { declaration; entry; environment };
                     copy.members <- members;
                     publish t;
                     open_local_member t copy initial ~on_selected
                   | Ok (Ok _) -> Effect.Ignore
                   | Ok (Error _) | Error _ ->
                     Effect.of_thunk (fun () ->
                       copy.message
                       <- Some "The copy is saved. Reopen its Project from Explorer.";
                       publish t)));
            true))))
;;

let can_rename t =
  match selected_local t, Documents.current t.documents with
  | Some copy, Some tab ->
    Option.is_none copy.directory
    && Option.exists (Documents.Tab.local tab) ~f:(fun observation ->
      let member = Files.Observation.member observation |> Member.to_string in
      Result.is_ok (Files.Name.create member))
  | _ -> false
;;

let update_root_members (copy : local_copy) ~remove added =
  if Option.is_none copy.directory
  then
    copy.members
    <- { Files.Entry.member = added; kind = File }
       :: List.filter copy.members ~f:(fun (member : Files.Entry.t) ->
         (not (Member.equal added member.member))
         && not (Option.exists remove ~f:(Member.equal member.member)))
       |> List.sort ~compare:Files.Entry.compare
;;

let create_chatmd t ~copy:id name ~on_result =
  match selected_local t with
  | Some copy when Int.equal copy.id id ->
    run_local
      t
      copy
      ~f:(fun files -> Files.create_chatmd files name)
      ~on_result:(function
        | Ok (Ok observed) ->
          let open Effect.Let_syntax in
          let%bind () =
            Effect.of_thunk (fun () ->
              update_root_members copy ~remove:None (Files.Observation.member observed);
              publish t)
          in
          let%bind () = on_result (Ok ()) in
          Documents.open_local
            t.documents
            ~copy:id
            observed
            ~authorized:(fun () -> List.exists t.local_copies ~f:(phys_equal copy))
            ~still_current:(fun () -> local_current t copy)
            ~on_selected:(fun () -> Effect.Ignore)
        | Ok (Error error) -> on_result (Error (Name_error.of_files error))
        | Error error -> on_result (Error (Name_error.Failed (Error.to_string_hum error))))
  | Some _ | None ->
    on_result (Error (Name_error.Failed "Select the original local working copy again."))
;;

let rename_chatmd t ~tab name ~on_result =
  match selected_local t, Documents.current t.documents, file_target t with
  | Some copy, Some current, Some target when phys_equal current tab && can_rename t ->
    let previous =
      Documents.Tab.local tab |> Option.value_exn |> Files.Observation.member
    in
    Studio_file_edit.rename
      t.file_edits
      target
      name
      ~check:Saved.check_rename
      ~on_result:(fun result ->
        let open Effect.Let_syntax in
        let%bind () =
          Effect.of_thunk (fun () ->
            if Result.is_ok result
            then (
              let renamed =
                Documents.Tab.local tab |> Option.value_exn |> Files.Observation.member
              in
              update_root_members copy ~remove:(Some previous) renamed;
              publish t))
        in
        on_result result)
  | _ ->
    on_result
      (Error
         (Name_error.Failed "Select a standalone ChatMD file in the working-copy root."))
;;

let local_project_request t (copy : local_copy) ~f ~on_ok =
  run_local t copy ~f ~on_result:(fun result ->
    Effect.of_thunk (fun () ->
      if local_current t copy
      then (
        (match result with
         | Ok (Ok value) -> on_ok value
         | Ok (Error error) -> copy.message <- Some error
         | Error _ -> copy.message <- Some "The project request was interrupted.");
        publish t)))
;;

let read_project t member =
  match selected_local t with
  | None -> Effect.Ignore
  | Some copy ->
    (match Member.create member with
     | Error _ -> Effect.Ignore
     | Ok member when has_source_member copy member ->
       local_project_request
         t
         copy
         ~f:(fun files -> Saved.read_project files member)
         ~on_ok:(fun declaration ->
           let entry = List.hd (Saved.entries declaration) in
           copy.project <- Some { declaration; entry; environment = None };
           copy.saved <- None)
     | Ok _ -> Effect.Ignore)
;;

let change_local_project t (copy : local_copy) ~choose =
  Effect.of_thunk (fun () ->
    if local_current t copy && not copy.busy
    then (
      match Option.bind copy.project ~f:choose with
      | None -> ()
      | Some project ->
        copy.project <- Some project;
        copy.saved <- None;
        publish t))
;;

let select_entry t entry =
  match selected_local t with
  | None -> Effect.Ignore
  | Some copy ->
    change_local_project t copy ~choose:(fun project ->
      let valid =
        Option.for_all
          entry
          ~f:(List.mem (Saved.entries project.declaration) ~equal:String.equal)
      in
      Option.some_if valid { project with entry })
;;

let select_environment t environment =
  match selected_local t with
  | None -> Effect.Ignore
  | Some copy ->
    change_local_project t copy ~choose:(fun project ->
      let valid =
        Option.for_all
          environment
          ~f:(List.mem (Saved.environments project.declaration) ~equal:String.equal)
      in
      Option.some_if valid { project with environment })
;;

let can_capture t =
  match selected_local t with
  | None -> false
  | Some copy ->
    Option.is_some copy.project
    || Option.exists (Documents.current t.documents) ~f:(fun tab ->
      Option.exists (Documents.Tab.local tab) ~f:(fun source ->
        let member = Files.Observation.member source |> Member.to_string in
        String.is_suffix member ~suffix:".chatmd"
        || String.is_suffix member ~suffix:".chatml"))
;;

let portable_capture t files (project : project) =
  match project.entry with
  | Some entry ->
    Studio_portable_project.capture
      files
      project.declaration
      ~entry
      ~environment:project.environment
      ~clock:t.env#mono_clock
  | None -> Error "Select a saved Project entry before capturing it."
;;

let capture_saved t =
  match selected_local t with
  | Some copy when can_capture t ->
    let prepare =
      match copy.project with
      | Some ({ entry = Some _; _ } as project) when Option.is_some copy.imported ->
        fun files -> portable_capture t files project
      | Some { declaration; entry; environment } ->
        fun files -> Saved.capture files declaration ~entry ~environment
      | None ->
        let expected =
          Option.bind (Documents.current t.documents) ~f:Documents.Tab.local
        in
        fun files ->
          (match expected with
           | Some expected -> Saved.standalone files expected
           | None -> Error "Open a saved ChatMD or ChatML member to capture it.")
    in
    local_project_request t copy ~f:prepare ~on_ok:(fun captured ->
      copy.saved <- Some captured)
  | Some _ | None -> Effect.Ignore
;;

let verify_saved t ~id ~expected =
  match selected_local t with
  | Some copy
    when Int.equal copy.id id
         && Option.is_some copy.imported
         && Option.exists copy.saved ~f:(phys_equal expected) ->
    let open Result.Let_syntax in
    let%bind project =
      Result.of_option copy.project ~error:"The selected working-copy Project changed."
    in
    let%bind current = portable_capture t (Studio_local_copy.files copy.folder) project in
    if Chatml_source.Digest.equal (Saved.fingerprint expected) (Saved.fingerprint current)
    then Ok ()
    else Error "Saved files changed. Capture and review the current saved revision."
  | _ -> Error "Select and review the current saved Project before publishing."
;;

let verify_testing_capture t ~id ~expected =
  let open Result.Let_syntax in
  let changed = "Saved files changed. Capture and verify the current saved revision." in
  let%bind copy =
    List.find t.local_copies ~f:(fun copy -> Int.equal copy.id id)
    |> Result.of_option ~error:changed
  in
  let%bind () =
    if Option.exists copy.saved ~f:(phys_equal expected) then Ok () else Error changed
  in
  let%bind project = Result.of_option copy.project ~error:changed in
  let files = Studio_local_copy.files copy.folder in
  let%bind observed =
    if Option.is_some copy.imported
    then portable_capture t files project
    else
      Saved.capture
        files
        project.declaration
        ~entry:project.entry
        ~environment:project.environment
  in
  if Chatml_source.Digest.equal (Saved.fingerprint expected) (Saved.fingerprint observed)
  then Ok ()
  else Error changed
;;

let analysis_capture t project =
  match selected_local t with
  | Some copy when Option.exists copy.project ~f:(phys_equal project) ->
    Saved.capture
      (Studio_local_copy.files copy.folder)
      project.declaration
      ~entry:project.entry
      ~environment:project.environment
  | _ -> Error "The selected working-copy Project changed."
;;

let saved_project t id =
  List.find t.local_copies ~f:(fun copy -> Int.equal copy.id id)
  |> Option.bind ~f:(fun copy -> copy.saved)
;;

let saved_projects t =
  List.filter_map t.local_copies ~f:(fun copy ->
    Option.bind copy.saved ~f:(fun saved ->
      Option.some_if
        (Studio_saved_project.has_entry saved)
        (Studio_local_copy.name copy.folder, copy.id)))
;;

type view =
  { copies : (string * int) list
  ; active : (string * int) option
  ; directory : string option
  ; members : Files.Entry.t list
  ; project : project option
  ; saved : Saved.t option
  ; busy : bool
  ; message : string option
  }

let view t =
  let local = selected_local t in
  let describe (copy : local_copy) = Studio_local_copy.name copy.folder, copy.id in
  let message =
    Option.first_some
      t.picker_message
      (Option.first_some
         (Option.bind local ~f:(fun copy -> copy.message))
         (Option.bind (file_target t) ~f:(Studio_file_edit.notice t.file_edits)))
  in
  { copies = List.map t.local_copies ~f:describe
  ; active = Option.map local ~f:describe
  ; directory =
      Option.bind local ~f:(fun copy -> Option.map copy.directory ~f:Member.to_string)
  ; members = Option.value_map local ~default:[] ~f:(fun copy -> copy.members)
  ; project = Option.bind local ~f:(fun copy -> copy.project)
  ; saved = Option.bind local ~f:(fun copy -> copy.saved)
  ; busy = Option.exists local ~f:(fun copy -> copy.busy)
  ; message
  }
;;
