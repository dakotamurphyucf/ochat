open! Core
module Checkpoint = Desktop_draft_checkpoint
module Files = Studio_workspace_files.Workspace_files
module Observed = Files.Observation
module Documents = Studio_workspace_native.Workspace_documents
module Review = Documents.Draft_review
module Backup = Studio_file_edit.Draft_backup
module Recovery = Studio_draft_recovery
module Effect = Bonsai.Effect

type copy =
  { id : int
  ; files : Files.t
  ; origin :
      action:[ `Keep | `Discard ]
      -> Recovery.member list
      -> (Recovery.origin option, string) result
  }

type t =
  { changes : Checkpoint.change list
  ; native : Review.t
  ; current : unit -> bool
  }

type draft =
  { copy : int
  ; member : Recovery.member
  ; observed : Observed.t
  ; contents : Gpuio.Editor_document.Contents.t option
  ; selection : Gpuio.Text_input.Selection.t
  ; selected : bool
  ; lineage : Recovery.lineage option
  }

let changes t = t.changes
let still_current t = t.current () && Review.still_current t.native

let recheck t =
  let open Effect.Let_syntax in
  let%map native = Review.recheck t.native in
  native && t.current ()
;;

let available = "The original working copy or Studio runtime is unavailable."
let changed = "Studio changed while reviewing drafts. Review Quit again."

let record entry =
  match Observed.recovery_version entry.observed, entry.contents with
  | Some backing, Some draft ->
    Studio_draft_record.create
      ~backing
      ~saved:(Observed.contents entry.observed)
      ~draft
      ~selection:entry.selection
  | None, _ -> Error "This file system cannot verify the Studio draft's backing file."
  | Some _, None -> Error changed
;;

let collect native edits =
  let editors =
    Review.entries native
    |> List.filter_map ~f:(fun entry ->
      let lineage = Studio_file_edit.draft_lineage edits (Review.tab entry) in
      if not (Review.dirty entry || Option.is_some lineage)
      then None
      else (
        let observed = Review.local entry in
        Some
          { copy = Review.copy entry
          ; member = { path = Observed.member observed; placement = Editor }
          ; observed
          ; contents = Review.contents entry
          ; selection = Review.selection entry
          ; selected = Review.selected entry
          ; lineage
          }))
  in
  let backups =
    List.map (Studio_file_edit.draft_backups edits) ~f:(fun (backup : Backup.t) ->
      { copy = backup.copy
      ; member = { path = backup.member; placement = Backup }
      ; observed = backup.backing
      ; contents = Some backup.contents
      ; selection = backup.selection
      ; selected = false
      ; lineage = Backup.lineage backup
      })
  in
  editors @ backups
;;

let requires_review native ~edits = not (List.is_empty (collect native edits))

let prepare store ~native ~edits ~current ~copies action =
  let open Result.Let_syntax in
  let drafts = collect native edits in
  let prepare_copy (copy : copy) =
    let drafts = List.filter drafts ~f:(fun entry -> Int.equal entry.copy copy.id) in
    match drafts with
    | [] -> Ok []
    | _ ->
      let lineages = List.filter_map drafts ~f:(fun entry -> entry.lineage) in
      let action, retained =
        match action with
        | `Discard -> `Discard, []
        | `Keep ->
          (* A recovered editor returned to its saved backing has no body
             to Keep. Retire its exact predecessor with any other changes. *)
          let retained =
            List.filter drafts ~f:(fun entry -> Option.is_some entry.contents)
          in
          if List.is_empty retained then `Discard, [] else `Keep, retained
      in
      let%bind folder = Recovery.open_folder store copy.files in
      (match folder with
       | None
         when match action with
              | `Discard -> true
              | `Keep -> false -> Ok []
       | None -> Error "This file system cannot verify the original Studio working copy."
       | Some folder ->
         let members = List.map drafts ~f:(fun entry -> entry.member) in
         let admitted =
           match action with
           | `Discard -> members
           | `Keep -> List.map retained ~f:(fun entry -> entry.member)
         in
         let%bind origin = copy.origin ~action admitted in
         (match action, origin with
          | `Discard, None when not (List.is_empty lineages) -> Error available
          | `Keep, None -> Error available
          | `Discard, origin ->
            Recovery.prepare_changes
              folder
              ~origin:(Option.value origin ~default:Recovery.Local)
              ~initial:None
              ~lineages
              (`Discard members)
          | `Keep, Some origin ->
            let initial =
              List.find_map retained ~f:(fun entry ->
                Option.some_if entry.selected entry.member)
            in
            let%bind entries =
              List.map retained ~f:(fun entry ->
                let%map record = record entry in
                entry.member, record)
              |> Result.all
            in
            Recovery.prepare_changes folder ~origin ~initial ~lineages (`Keep entries)))
  in
  if not (current () && Review.still_current native)
  then Error changed
  else if
    not
      (List.for_all drafts ~f:(fun entry ->
         List.exists copies ~f:(fun copy -> Int.equal entry.copy copy.id)))
  then Error available
  else (
    let%bind groups = List.map copies ~f:prepare_copy |> Result.all in
    let plan = { changes = List.concat groups; native; current } in
    if still_current plan then Ok plan else Error changed)
;;
