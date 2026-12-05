open! Core
module Sources = Studio_workspace_sources.Workspace_sources
module Value = Gpuio.Editor_document
module Native = Gpuio_eio.Editor_document
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Var = Bonsai.Cont.Expert.Var
module Expected = Sources.A.Context.Expected
module Preview = Studio_source_highlighting.Source_preview
module Lexical_paint = Preview.Paint
module Files = Studio_workspace_files.Workspace_files

let backing observation =
  Files.Observation.backing_version observation
  |> Value.Backing.Version.of_string
  |> Or_error.ok_exn
;;

let local_source ~copy observation =
  let id =
    Chatml_source.Id.create
      ~package_namespace:(sprintf "studio-local-%d" copy)
      ~relative_path:
        (Source.Portable_path.to_string (Files.Observation.member observation))
    |> Or_error.ok_exn
  in
  Sources.A.Source.create
    ~id
    ~digest:(Files.Observation.digest observation)
    ~byte_length:(String.length (Files.Observation.contents observation))
    ~editor_revision:None
  |> Result.map_error ~f:(fun (error : Agent_protocol.Error.t) ->
    Error.of_string error.message)
  |> Or_error.ok_exn
;;

type script_capture =
  { owner : int
  ; owner_guard : Value.Guard.t
  ; script_id : string
  ; environment : string
  ; fingerprint : Chatml_source.Digest.t
  }
[@@deriving equal]

type origin =
  | Working_copy
  | Captured of Expected.t
  | Script_capture of script_capture
[@@deriving equal]

module Tab = struct
  type t =
    { id : int
    ; copy : int
    ; mutable label : string
    ; mutable kind : Studio_source_kind.t
    ; mutable source : Agent_protocol.Authoring.Source.t
    ; mutable local : Files.Observation.t option
    ; origin : origin
    ; document : Native.t
    ; authorized : unit -> bool
    ; mutable status : Value.Status.t
    ; mutable draft_checkpoint : ((unit -> bool) -> (unit, string) result Effect.t) option
    ; mutable draft_authority : (unit -> bool) option
    ; mutable source_guard : Value.Guard.t option
    ; mutable attachment : Value.Attachment.t option
    ; mutable visible : bool
    ; mutable observation : Scope.Task.t option
    ; lexical_lock : Eio.Mutex.t
    ; mutable lexical : Lexical_paint.t
    }

  let id t = t.id
  let label t = t.label
  let kind t = t.kind
  let source t = t.source
  let origin t = t.origin
  let local t = t.local
  let document t = t.document
  let status t = t.status
  let source_guard t = t.source_guard
  let attachment t = t.attachment

  let pending_lexical t =
    Option.map t.source_guard ~f:Value.Guard.revision
    |> Option.filter ~f:(fun revision ->
      Lexical_paint.admits t.lexical ~revision ~quality:Preview)
  ;;
end

type close_request =
  { tab : Tab.t
  ; guard : Native.Guard.t
  ; check : Value.Guard.t
  ; status : Value.Status.t
  ; discard : bool
  }

type t =
  { app : App.t
  ; clock : Eio.Time.Mono.ty Eio.Time.Mono.t
  ; changes : int Var.t
  ; mutable entries : Tab.t Int.Map.t
  ; mutable copy : int option
  ; mutable active : int Int.Map.t
  ; mutable serial : int
  ; mutable busy : bool
  ; mutable error : string option
  ; mutable close_requested : close_request option
  ; mutable selection_revision : int
  ; mutable focus_editor : bool
  ; mutable focus_current : unit -> bool
  ; bundled_paint : Bundled_paint_worker.t
  ; mutable lexical_refresh : Scope.Task.t option
  ; mutable lexical_refresh_serial : int
  }

let create app ~clock ~domain_mgr =
  { app
  ; clock :> Eio.Time.Mono.ty Eio.Time.Mono.t
  ; changes = Var.create 0
  ; entries = Int.Map.empty
  ; copy = None
  ; active = Int.Map.empty
  ; serial = 0
  ; busy = false
  ; error = None
  ; close_requested = None
  ; selection_revision = 0
  ; focus_editor = false
  ; focus_current = (fun () -> true)
  ; bundled_paint = Bundled_paint_worker.create (App.scope app) ~domain_mgr
  ; lexical_refresh = None
  ; lexical_refresh_serial = 0
  }
;;

(* Leave room in the workbench's editor workspace profile for the retained
   REPL composer and a secondary input alongside the source placements. *)
let capacity = Int.min Value.Limits.max_open_documents 6
let changes t = Var.value t.changes
let error t = t.error
let publish t = Var.set t.changes (Var.get t.changes + 1)

let clear_error t =
  if Option.is_some t.error
  then (
    t.error <- None;
    publish t)
;;

let busy t = t.busy

let set_busy t busy =
  t.busy <- busy;
  publish t
;;

let may_show (tab : Tab.t) =
  tab.authorized () && Option.for_all tab.draft_authority ~f:(fun gate -> gate ())
;;

let belongs t (tab : Tab.t) =
  Option.exists t.copy ~f:(Int.equal tab.copy)
  && Option.exists (Map.find t.entries tab.id) ~f:(phys_equal tab)
  && may_show tab
;;

let tabs t =
  Map.data t.entries |> List.filter ~f:(fun tab -> tab.visible && belongs t tab)
;;

let mountable_tabs t =
  Map.data t.entries |> List.filter ~f:(fun tab -> tab.visible && may_show tab)
;;

let current t =
  let open Option.Let_syntax in
  let%bind copy = t.copy in
  let%bind id = Map.find t.active copy in
  Option.filter (Map.find t.entries id) ~f:(fun tab -> tab.visible && belongs t tab)
;;

let has_dirty t =
  Map.exists t.entries ~f:(fun tab ->
    Option.is_some tab.draft_checkpoint
    || not (Value.Status.equal (Tab.status tab) Value.Status.Clean))
;;

let confirm_quit t =
  let rec check = function
    | [] -> Effect.return false
    | tab :: rest ->
      let open Effect.Let_syntax in
      let%bind snapshot = Native.read (Tab.document tab) in
      (match snapshot with
       | Ok snapshot
         when Value.Status.equal
                (Value.Snapshot.status (Native.Snapshot.value snapshot))
                Clean
              && Option.is_none tab.draft_checkpoint
              && Option.is_none
                   (Value.Snapshot.composition (Native.Snapshot.value snapshot)) ->
         check rest
       | Ok _ | Error _ -> Effect.return true)
  in
  check (Map.data t.entries)
;;

module Draft_review = struct
  type documents = t

  type entry =
    { tab : Tab.t
    ; local : Files.Observation.t
    ; guard : Value.Guard.t
    ; selection : Gpuio.Text_input.Selection.t
    ; dirty : bool
    ; contents : Value.Contents.t option
    ; journal_guard : Value.Guard.t option
    ; selected : bool
    }

  type t =
    { documents : documents
    ; selection_revision : int
    ; entries : entry list
    }

  let copy entry = entry.tab.copy
  let local entry = entry.local
  let selected entry = entry.selected
  let dirty entry = entry.dirty
  let contents entry = entry.contents
  let selection entry = entry.selection
  let tab entry = entry.tab
  let entries t = t.entries
  let can_review t = not (t.busy || Option.is_some t.close_requested)

  let still_current t =
    let documents = t.documents in
    can_review documents
    && Int.equal t.selection_revision documents.selection_revision
    && Int.equal
         (List.length t.entries)
         (Map.data documents.entries
          |> List.count ~f:(fun tab -> Option.is_some (Tab.local tab)))
    && List.for_all t.entries ~f:(fun entry ->
      let tab = entry.tab in
      Option.exists (Map.find documents.entries tab.id) ~f:(phys_equal tab)
      && Option.exists (Tab.local tab) ~f:(phys_equal entry.local)
      && Option.equal Value.Guard.equal entry.journal_guard (Tab.source_guard tab))
  ;;

  let read tab =
    let open Effect.Let_syntax in
    let%map result = Native.read (Tab.document tab) in
    match result with
    | Error _ -> Error "Studio could not confirm a working-copy draft."
    | Ok snapshot ->
      let value = Native.Snapshot.value snapshot in
      if
        Value.Status.equal (Value.Snapshot.status value) Composing
        || Option.is_some (Value.Snapshot.composition value)
      then Error "Finish or cancel the current Studio text composition before quitting."
      else Ok value
  ;;

  let prepare documents ~keep =
    let open Effect.Let_syntax in
    let%bind source =
      Effect.of_thunk (fun () ->
        if not (can_review documents)
        then Error "Finish the current Studio file operation before quitting."
        else
          Ok (documents.selection_revision, documents.active, Map.data documents.entries))
    in
    let rec collect selected rev entries = function
      | [] ->
        let state = { documents; selection_revision = rev; entries = List.rev entries } in
        Effect.return
          (if still_current state
           then Ok state
           else Error "Studio changed while reviewing drafts. Review Quit again.")
      | tab :: rest ->
        (match Tab.local tab with
         | None -> collect selected rev entries rest
         | Some local ->
           let%bind snapshot = read tab in
           (match snapshot with
            | Error error -> Effect.return (Error error)
            | Ok value ->
              let dirty = Value.Status.equal (Value.Snapshot.status value) Dirty in
              let entry =
                { tab
                ; local
                ; guard = Value.Snapshot.guard value
                ; selection = Value.Snapshot.selection value
                ; dirty
                ; contents =
                    Option.some_if (keep && dirty) (Value.Snapshot.contents value)
                ; journal_guard = Tab.source_guard tab
                ; selected =
                    Option.exists (Map.find selected tab.copy) ~f:(Int.equal tab.id)
                }
              in
              collect selected rev (entry :: entries) rest))
    in
    match source with
    | Error error -> Effect.return (Error error)
    | Ok (rev, selected, tabs) -> collect selected rev [] tabs
  ;;

  let recheck t =
    let open Effect.Let_syntax in
    let rec check = function
      | [] -> Effect.return (still_current t)
      | entry :: rest ->
        let%bind snapshot = read entry.tab in
        (match snapshot with
         | Ok value
           when Value.Guard.equal entry.guard (Value.Snapshot.guard value)
                && Gpuio.Text_input.Selection.equal
                     entry.selection
                     (Value.Snapshot.selection value)
                && Bool.equal
                     entry.dirty
                     (Value.Status.equal (Value.Snapshot.status value) Dirty) ->
           check rest
         | Ok _ | Error _ -> Effect.return false)
    in
    if still_current t then check t.entries else Effect.return false
  ;;
end

let selection_changed ?(focus_current = fun () -> true) t ~focus_editor =
  t.selection_revision <- t.selection_revision + 1;
  t.focus_editor <- focus_editor;
  t.focus_current <- focus_current
;;

let select_copy t copy =
  if not (Option.equal Int.equal t.copy copy)
  then (
    t.copy <- copy;
    t.error <- None;
    t.close_requested <- None;
    selection_changed t ~focus_editor:false;
    publish t)
;;

let show t (tab : Tab.t) ~focus_editor =
  tab.visible <- true;
  t.active <- Map.set t.active ~key:tab.copy ~data:tab.id;
  t.error <- None;
  selection_changed t ~focus_editor;
  publish t
;;

let select t tab =
  Effect.of_thunk (fun () ->
    if belongs t tab && tab.visible then show t tab ~focus_editor:false)
;;

let select_for_reveal t tab =
  Effect.of_thunk (fun () ->
    if belongs t tab && tab.visible then show t tab ~focus_editor:true)
;;

let local_tab t ~copy member =
  List.find (Map.data t.entries) ~f:(fun (tab : Tab.t) ->
    Int.equal copy tab.copy
    && belongs t tab
    && Option.exists tab.local ~f:(fun observed ->
      Source.Portable_path.equal member (Files.Observation.member observed)))
;;

let select_for_trace t tab ~current:allowed =
  Effect.of_thunk (fun () ->
    if allowed () && belongs t tab
    then (
      if not (Option.exists (current t) ~f:(phys_equal tab))
      then show t tab ~focus_editor:false;
      Some t.selection_revision)
    else None)
;;

let focus_trace t tab ~current:allowed ~still_selected =
  Effect.of_thunk (fun () ->
    if allowed () && Option.exists (current t) ~f:(phys_equal tab)
    then (
      selection_changed ~focus_current:still_selected t ~focus_editor:true;
      publish t))
;;

let await_effect request =
  let result, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await result
;;

let selection_revision t = t.selection_revision

let focus_request t =
  if t.focus_editor && t.focus_current ()
  then Option.map (current t) ~f:(fun tab -> Tab.id tab, t.selection_revision)
  else None
;;

let focus_view t window editor ~id ~request =
  Effect.of_thunk (fun () ->
    let still_requested () =
      Option.exists (focus_request t) ~f:(fun (tab, focus) ->
        Int.equal id tab && Int.equal request focus)
    in
    let rec focus tab remaining =
      if remaining > 0 && still_requested ()
      then (
        let retry () =
          if remaining > 1 && still_requested ()
          then (
            Eio.Time.Mono.sleep t.clock 0.025;
            focus tab (remaining - 1))
        in
        match await_effect (Native.read (Tab.document tab)) with
        | Ok snapshot when still_requested () ->
          (match
             await_effect (Native.View.command editor ~if_attached:snapshot Focus)
           with
           | Ok () -> ()
           | Error _ -> retry ())
        | Error Value.Error.Busy -> retry ()
        | Ok _ | Error _ -> ())
    in
    Option.iter (current t) ~f:(fun tab ->
      if still_requested ()
      then
        Scope.start
          (App.Window.scope window)
          ~f:(fun () -> focus tab 25)
          ~on_result:(fun _ -> Effect.Ignore)
        |> ignore))
;;

let read_status snapshot = Value.Snapshot.status (Native.Snapshot.value snapshot)

let observe_snapshot t (tab : Tab.t) snapshot =
  let value = Native.Snapshot.value snapshot in
  let status = Value.Snapshot.status value in
  let source_guard = Some (Value.Snapshot.guard value) in
  let attachment = Value.Snapshot.attachment value in
  if
    (not (Value.Status.equal tab.status status))
    || (not (Option.equal Value.Guard.equal tab.source_guard source_guard))
    || not (Option.equal Value.Attachment.equal tab.attachment attachment)
  then (
    tab.source_guard <- source_guard;
    tab.attachment <- attachment;
    tab.status <- status;
    tab.kind
    <- Studio_source_kind.of_source
         ~member:tab.label
         ~text:(Value.Contents.text (Value.Snapshot.contents value));
    publish t)
;;

let lexical_revision value = Value.Snapshot.guard value |> Value.Guard.revision

let paint_lexical (tab : Tab.t) snapshot ~quality ~current spans =
  let value = Native.Snapshot.value snapshot in
  let revision = lexical_revision value in
  Eio.Mutex.use_rw ~protect:true tab.lexical_lock (fun () ->
    if
      current ()
      && may_show tab
      && Lexical_paint.admits tab.lexical ~revision ~quality
      && Option.is_some (Value.Snapshot.attachment value)
      && Option.is_none (Value.Snapshot.composition value)
    then (
      (* A replacement becomes durable in the native draft once acknowledged,
         including across detach/remount. Serialize both producers through that
         acknowledgement so a delayed preview cannot overwrite checked paint. *)
      let settled =
        match spans () with
        | None -> true
        | Some spans ->
          await_effect
            (Native.set_highlights
               tab.document
               ~if_current:snapshot
               ~layer:Lexical
               ~spans)
          |> Result.is_ok
      in
      if settled then tab.lexical <- Lexical_paint.accepted revision))
;;

let paint_checked_lexical tab snapshot ~current ~spans =
  paint_lexical tab snapshot ~quality:Checked ~current (fun () -> Some spans)
;;

let paint_preview tab snapshot ~current =
  paint_lexical tab snapshot ~quality:Preview ~current (fun () ->
    let contents =
      Native.Snapshot.value snapshot |> Value.Snapshot.contents |> Value.Contents.text
    in
    Preview.scan (Sources.A.Source.id tab.source) ~expected_digest:None ~contents)
;;

let paint_selected t (tab : Tab.t) snapshot ~current =
  match Tab.kind tab with
  | Common kind ->
    let value = Native.Snapshot.value snapshot in
    let contents = Value.Snapshot.contents value |> Value.Contents.text in
    (* Waiting for a grammar never holds the journal reader or native paint
       lock. Both the UI selection and the native snapshot are checked again
       after the background scan. *)
    (match Bundled_paint_worker.highlight t.bundled_paint kind ~contents with
     | Cancelled -> ()
     | Unavailable ->
       paint_lexical tab snapshot ~quality:Preview ~current (fun () -> None)
     | Complete spans | Prefix { spans; _ } ->
       paint_lexical tab snapshot ~quality:Preview ~current (fun () ->
         Studio_source_highlighting.Source_highlights.bundled spans))
  | _ -> paint_preview tab snapshot ~current
;;

let refresh_lexical t window selected ~current:visible =
  Effect.of_thunk (fun () ->
    Option.iter t.lexical_refresh ~f:Scope.Task.cancel;
    t.lexical_refresh <- None;
    t.lexical_refresh_serial <- t.lexical_refresh_serial + 1;
    let serial = t.lexical_refresh_serial in
    Option.iter selected ~f:(fun (tab : Tab.t) ->
      let current_tab () =
        Int.equal serial t.lexical_refresh_serial
        && visible ()
        && Option.exists (current t) ~f:(phys_equal tab)
      in
      let needs_paint () = current_tab () && Option.is_some (Tab.pending_lexical tab) in
      (* A same-revision mount has no document journal event. This one scoped
         probe stays eligible only while the editor is selected, with a
         backoff for a delayed or unavailable mount. *)
      let rec wait_for_attachment delay =
        if needs_paint ()
        then (
          match await_effect (Native.read tab.document) with
          | Ok snapshot when needs_paint () ->
            let value = Native.Snapshot.value snapshot in
            if
              Option.is_some (Value.Snapshot.attachment value)
              && Option.is_none (Value.Snapshot.composition value)
            then paint_selected t tab snapshot ~current:current_tab;
            if needs_paint ()
            then (
              Eio.Time.Mono.sleep t.clock delay;
              wait_for_attachment (Float.min 0.5 (delay *. 2.)))
          | Ok _ | Error _ -> ())
      in
      if needs_paint ()
      then
        t.lexical_refresh
        <- Scope.start
             (App.Window.scope window)
             ~f:(fun () -> wait_for_attachment 0.025)
             ~on_result:(fun _ -> Effect.Ignore)
           |> Result.ok))
;;

let observe t (tab : Tab.t) =
  let rec loop () =
    match await_effect (Native.Changes.resnapshot tab.document) with
    | Error _ -> ()
    | Ok snapshot ->
      observe_snapshot t tab snapshot;
      (* The native open already painted revision zero. Later committed edits
         invalidate the native layers and wake this existing source observer.
         No checked-analysis debounce or second journal reader is involved. *)
      (match Tab.kind tab with
       | Common _ -> ()
       | _ -> paint_preview tab snapshot ~current:(fun () -> true));
      (match
         Native.Changes.await tab.document ~after:(Native.Changes.cursor snapshot)
       with
       | Error _ -> ()
       | Ok (Advanced _ | Resnapshot_required) -> loop ())
  in
  Result.ok (Scope.start (App.scope t.app) ~f:loop ~on_result:(fun _ -> Effect.Ignore))
;;

let invalid_source contents =
  if String.length contents > Value.Limits.max_source_bytes
  then Some "This file exceeds the native editor's source byte limit."
  else if String.contains contents '\000'
  then Some "This file contains NUL bytes and cannot be opened in the source editor."
  else if not (String.Utf8.is_valid contents)
  then Some "This file is not valid UTF-8 and cannot be opened in the source editor."
  else None
;;

let fail t message =
  t.error <- Some message;
  publish t
;;

let matches_source (tab : Tab.t) ~copy ~origin source =
  Int.equal tab.copy copy
  && equal_origin tab.origin origin
  && (match origin with
      | Script_capture _ -> Sources.A.Source.equal tab.source source
      | Working_copy | Captured _ -> true)
  && Chatml_source.Id.equal
       (Agent_protocol.Authoring.Source.id tab.source)
       (Agent_protocol.Authoring.Source.id source)
;;

let open_document
      t
      ~focus_editor
      ~copy
      ~origin
      ~label
      ~source
      ~bytes
      ~backing
      ~local
      ~still_current
      ~authorized
      ~on_selected
  =
  let open Effect.Let_syntax in
  let current () = still_current () && Option.exists t.copy ~f:(Int.equal copy) in
  let%bind admission =
    Effect.of_thunk (fun () ->
      if t.busy || not (current ())
      then `Ignored
      else (
        match
          List.find (Map.data t.entries) ~f:(fun tab ->
            matches_source tab ~copy ~origin source)
        with
        | Some tab ->
          show t tab ~focus_editor;
          `Selected
        | None when Map.length t.entries >= capacity ->
          fail t "Close an unused source tab before opening another file.";
          `Ignored
        | None ->
          (match invalid_source bytes with
           | Some issue ->
             fail t issue;
             `Ignored
           | None ->
             t.serial <- t.serial + 1;
             set_busy t true;
             `Mount (t.serial, t.selection_revision))))
  in
  match admission with
  | `Ignored -> Effect.Ignore
  | `Selected -> on_selected ()
  | `Mount (serial, selection_revision) ->
    let contents = Value.Contents.of_string bytes |> Or_error.ok_exn in
    let id = Value.Id.of_string (sprintf "studio.tab.%d" serial) |> Or_error.ok_exn in
    let%bind result =
      let initial_lexical =
        Preview.scan
          (Sources.A.Source.id source)
          ~expected_digest:(Some (Sources.A.Source.digest source))
          ~contents:bytes
      in
      Native.open_document ?initial_lexical t.app ~id ~contents ~backing:(Version backing)
    in
    let%bind disposition =
      Effect.of_thunk (fun () ->
        set_busy t false;
        match result with
        | Error _ ->
          if current ()
          then fail t "The native editor cannot open another source document.";
          `Ignored
        | Ok document when current () ->
          let kind = Studio_source_kind.of_source ~member:label ~text:bytes in
          let tab =
            { Tab.id = serial
            ; copy
            ; label
            ; kind
            ; source
            ; local
            ; origin
            ; document
            ; authorized
            ; status = Clean
            ; draft_checkpoint = None
            ; draft_authority = None
            ; source_guard = None
            ; attachment = None
            ; visible = true
            ; observation = None
            ; lexical_lock = Eio.Mutex.create ()
            ; lexical =
                (match kind with
                 | Common _ -> Lexical_paint.pending
                 | _ -> Lexical_paint.initial)
            }
          in
          t.entries <- Map.set t.entries ~key:serial ~data:tab;
          tab.observation <- observe t tab;
          if Int.equal selection_revision t.selection_revision
          then (
            show t tab ~focus_editor;
            `Selected)
          else (
            publish t;
            `Ignored)
        | Ok document -> `Retire document)
    in
    (match disposition with
     | `Ignored -> Effect.Ignore
     | `Selected -> on_selected ()
     | `Retire document ->
       let%bind found = Native.read document in
       (match found with
        | Ok snapshot ->
          Effect.map
            (Native.close
               document
               ~if_unchanged:(Native.Snapshot.guard snapshot)
               ~policy:Require_clean)
            ~f:ignore
        | Error _ -> Effect.Ignore))
;;

let open_source t ~copy ~origin ~label read ~still_current ~authorized ~on_selected =
  let source = Sources.Source.metadata read in
  let backing =
    Sources.A.Source.digest source
    |> Chatml_source.Digest.to_hex
    |> Value.Backing.Version.of_string
    |> Or_error.ok_exn
  in
  open_document
    t
    ~focus_editor:true
    ~copy
    ~origin
    ~label
    ~source
    ~bytes:(Sources.Source.contents read)
    ~backing
    ~local:None
    ~still_current
    ~authorized
    ~on_selected
;;

let open_script
      t
      ~owner
      ~guard
      ~script_id
      ~environment
      ~fingerprint
      ~source
      ~contents
      ~still_current
      ~authorized
      ~on_selected
  =
  let still_current () =
    authorized ()
    && belongs t owner
    && Option.exists (Tab.source_guard owner) ~f:(Value.Guard.equal guard)
    && Option.exists (current t) ~f:(phys_equal owner)
    && still_current ()
  in
  let member = Chatml_source.Id.relative_path (Sources.A.Source.id source) in
  let backing =
    Sources.A.Source.digest source
    |> Chatml_source.Digest.to_hex
    |> Value.Backing.Version.of_string
    |> Or_error.ok_exn
  in
  open_document
    t
    ~focus_editor:true
    ~copy:owner.copy
    ~origin:
      (Script_capture
         { owner = Tab.id owner
         ; owner_guard = guard
         ; script_id
         ; environment
         ; fingerprint
         })
    ~label:member
    ~source
    ~bytes:contents
    ~backing
    ~local:None
    ~still_current
    ~authorized
    ~on_selected
;;

let open_local
      t
      ?(focus_editor = true)
      ~copy
      observed
      ~still_current
      ~authorized
      ~on_selected
  =
  let label = Source.Portable_path.to_string (Files.Observation.member observed) in
  open_document
    t
    ~focus_editor
    ~copy
    ~origin:Working_copy
    ~label
    ~source:(local_source ~copy observed)
    ~bytes:(Files.Observation.contents observed)
    ~backing:(backing observed)
    ~local:(Some observed)
    ~still_current
    ~authorized
    ~on_selected
;;

let admit_local t tab =
  if
    t.busy
    || Option.is_some t.close_requested
    || not (Option.exists (current t) ~f:(phys_equal tab))
  then false
  else (
    set_busy t true;
    true)
;;

let finish_local t = set_busy t false

let update_local t (tab : Tab.t) ~from observed =
  if
    (not (Option.exists tab.local ~f:(phys_equal from)))
    || not (Option.exists (Map.find t.entries tab.id) ~f:(phys_equal tab))
  then false
  else (
    tab.local <- Some observed;
    tab.label <- Source.Portable_path.to_string (Files.Observation.member observed);
    tab.source <- local_source ~copy:tab.copy observed;
    publish t;
    true)
;;

let update_status t (tab : Tab.t) snapshot =
  tab.status <- read_status snapshot;
  publish t
;;

let guard_draft_authority (tab : Tab.t) guard = tab.draft_authority <- Some guard
let retain_draft_checkpoint (tab : Tab.t) retire = tab.draft_checkpoint <- Some retire
let release_draft_checkpoint (tab : Tab.t) = tab.draft_checkpoint <- None

let retire_draft_checkpoint (tab : Tab.t) ~current =
  let open Effect.Let_syntax in
  match tab.draft_checkpoint with
  | None -> Effect.return (Ok ())
  | Some retire as original ->
    let%bind result = retire current in
    Effect.of_thunk (fun () ->
      if Result.is_ok result && phys_equal tab.draft_checkpoint original
      then tab.draft_checkpoint <- None;
      result)
;;

let hide t (tab : Tab.t) =
  let neighbors =
    tabs t |> List.filter ~f:(fun other -> not (Int.equal tab.id other.id))
  in
  tab.visible <- false;
  if Option.exists (Map.find t.active tab.copy) ~f:(Int.equal tab.id)
  then (
    selection_changed t ~focus_editor:false;
    let previous, next =
      List.partition_tf neighbors ~f:(fun other -> other.id < tab.id)
    in
    match Option.first_some (List.last previous) (List.hd next) with
    | None -> t.active <- Map.remove t.active tab.copy
    | Some other -> t.active <- Map.set t.active ~key:tab.copy ~data:other.id);
  publish t
;;

let retire_tab t (tab : Tab.t) ~guard ~policy ~restore =
  hide t tab;
  let rec after_detach remaining =
    match await_effect (Native.read tab.document) with
    | Error _ -> Error Value.Error.Closed
    | Ok settled ->
      if Option.is_none (Value.Snapshot.attachment (Native.Snapshot.value settled))
      then await_effect (Native.close tab.document ~if_unchanged:guard ~policy)
      else if remaining < 1
      then Error Busy
      else (
        Eio.Time.Mono.sleep t.clock 0.025;
        after_detach (remaining - 1))
  in
  let launched =
    Scope.start
      (App.scope t.app)
      ~f:(fun () -> after_detach 40)
      ~on_result:(fun result ->
        Effect.of_thunk (fun () ->
          match result with
          | Ok (Ok Closed) ->
            Option.iter tab.observation ~f:Scope.Task.cancel;
            t.entries <- Map.remove t.entries tab.id;
            set_busy t false
          | Ok (Ok (Recovered _) | Error _) | Error _ ->
            restore "The source changed while closing. The tab was retained."))
  in
  if Result.is_error launched
  then restore "The source could not close. The tab was retained."
;;

let close t (tab : Tab.t) =
  let open Effect.Let_syntax in
  let%bind admitted =
    Effect.of_thunk (fun () ->
      if t.busy || Option.is_some t.close_requested || not (belongs t tab && tab.visible)
      then false
      else (
        clear_error t;
        set_busy t true;
        true))
  in
  if not admitted
  then Effect.Ignore
  else (
    let%bind snapshot = Native.read tab.document in
    Effect.of_thunk (fun () ->
      let restore message =
        set_busy t false;
        tab.visible <- true;
        if belongs t tab
        then (
          if Option.is_none (current t) then show t tab ~focus_editor:true;
          fail t message)
      in
      match snapshot with
      | _ when not (belongs t tab) -> set_busy t false
      | Error _ -> restore "The source document is unavailable."
      | Ok snapshot ->
        (match read_status snapshot with
         | Composing -> restore "Finish composing text before closing the tab."
         | Clean when Option.is_none tab.draft_checkpoint ->
           retire_tab
             t
             tab
             ~guard:(Native.Snapshot.guard snapshot)
             ~policy:Require_clean
             ~restore
         | (Dirty | Clean) as status ->
           set_busy t false;
           if belongs t tab
           then (
             t.close_requested
             <- Some
                  { tab
                  ; guard = Native.Snapshot.guard snapshot
                  ; check = Value.Snapshot.guard (Native.Snapshot.value snapshot)
                  ; status
                  ; discard = Value.Status.equal status Clean
                  };
             publish t))))
;;

let pending_close t =
  Option.filter t.close_requested ~f:(fun request -> belongs t request.tab)
;;

let closing_tab request = request.tab
let closing_clean_retained_draft request = Value.Status.equal request.status Clean

let cancel_close t request =
  Effect.of_thunk (fun () ->
    if Option.exists t.close_requested ~f:(phys_equal request)
    then (
      t.close_requested <- None;
      publish t))
;;

let keep_draft t request =
  let open Effect.Let_syntax in
  let%bind result = Native.read (Tab.document request.tab) in
  Effect.of_thunk (fun () ->
    if (not request.discard) && Option.exists (pending_close t) ~f:(phys_equal request)
    then (
      t.close_requested <- None;
      match result with
      | Ok snapshot ->
        let latest = Native.Snapshot.value snapshot in
        if
          Value.Guard.equal request.check (Value.Snapshot.guard latest)
          && Value.Status.equal (Value.Snapshot.status latest) request.status
        then hide t request.tab
        else fail t "This draft changed. Review the tab before closing it."
      | Error _ -> fail t "This draft could not be checked. Its tab was retained."))
;;

let is_discard request = request.discard

let review_discard t request =
  Effect.of_thunk (fun () ->
    if Option.exists (pending_close t) ~f:(phys_equal request)
    then (
      t.close_requested <- Some { request with discard = true };
      publish t))
;;

let discard t request =
  let open Effect.Let_syntax in
  let%bind admitted =
    Effect.of_thunk (fun () ->
      let current () = Option.exists (pending_close t) ~f:(phys_equal request) in
      if request.discard && (not t.busy) && current ()
      then (
        set_busy t true;
        Some current)
      else None)
  in
  match admitted with
  | None -> Effect.Ignore
  | Some current ->
    let%bind snapshot = Native.read request.tab.document in
    let%bind retired =
      match snapshot with
      | Ok snapshot
        when current ()
             && Value.Guard.equal
                  request.check
                  (Value.Snapshot.guard (Native.Snapshot.value snapshot))
             && Value.Status.equal (read_status snapshot) request.status ->
        retire_draft_checkpoint request.tab ~current
      | Ok _ | Error _ ->
        Effect.return (Error "This draft changed. Review the tab before closing it.")
    in
    Effect.of_thunk (fun () ->
      match retired with
      | Error message ->
        set_busy t false;
        if current () then fail t message
      | Ok () when current () ->
        t.close_requested <- None;
        retire_tab
          t
          request.tab
          ~guard:request.guard
          ~policy:
            (if Value.Status.equal request.status Clean then Require_clean else Discard)
          ~restore:(fun message ->
            set_busy t false;
            request.tab.visible <- true;
            if belongs t request.tab
            then (
              show t request.tab ~focus_editor:true;
              fail t message))
      | Ok () -> set_busy t false)
;;

let reveal t ?current:(allowed = fun () -> true) tab ~snapshot location =
  let open Effect.Let_syntax in
  let%bind admitted =
    Effect.of_thunk (fun () ->
      let value = Native.Snapshot.value snapshot in
      let source = Tab.source tab in
      allowed ()
      && Option.exists (current t) ~f:(phys_equal tab)
      && Value.Handle.equal
           (Native.handle (Tab.document tab))
           (Value.Snapshot.guard value |> Value.Guard.document)
      && Chatml_source.Id.equal
           (Agent_protocol.Authoring.Source.id source)
           (Chatml_source.Location.source location)
      && (not (Value.Status.equal (Value.Snapshot.status value) Composing))
      && Chatml_source.Digest.equal
           (Chatml_source.Location.source_digest location)
           (Value.Snapshot.contents value
            |> Value.Contents.text
            |> Chatml_source.Digest.of_contents ~checkpoint:(fun () -> ())))
  in
  if not admitted
  then Effect.return (Error Value.Error.Stale_revision)
  else (
    let span = Chatml_source.Location.span location in
    match
      Gpuio.Text_input.Selection.create ~anchor:span.left.offset ~head:span.right.offset
    with
    | Error _ -> Effect.return (Error Value.Error.Invalid_selection)
    | Ok selection ->
      Native.navigate (Tab.document tab) ~if_current:snapshot Reveal ~selection)
;;
