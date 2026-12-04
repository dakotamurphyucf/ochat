open! Core
module Files = Workspace_files
module Path = Source.Portable_path
module Captured = Chatml_source
module Project = Chatml_project
module Local = Chatml_local_capture
module Observed = Files.Observation
module Portable = Workspace_portable_capture

type project =
  { observed : Observed.t
  ; declaration : Project.t
  ; environments : string list
  }

type selection =
  | Standalone of Path.t
  | Project of
      { manifest : Path.t
      ; entry : (string * string) option
      ; requested_environment : string option
      ; effective_environment : string
      }

type t =
  { selection : selection
  ; members : Captured.t list
  ; fingerprint : Captured.Digest.t
  ; portable_lock : Project.Lock.t option
  }

let checkpoint = Eio.Fiber.check
let members t = t.members

let member t id ~digest =
  let open Option.Let_syntax in
  let%bind source =
    List.find t.members ~f:(fun source ->
      Captured.Id.equal (Captured.id source) id
      && Captured.Digest.equal (Captured.digest source) digest)
  in
  let%map path =
    match t.portable_lock with
    | Some lock -> Portable.member_path id ~sources:t.members ~lock
    | None -> Path.create (Captured.Id.relative_path id) |> Result.ok
  in
  path, source
;;

let selection t = t.selection
let fingerprint t = t.fingerprint
let portable_lock t = t.portable_lock
let project_name t = Project.namespace t.declaration
let environments t = t.environments
let declaration t = Observed.member t.observed
let entries t = List.map (Project.entries t.declaration) ~f:Project.Entry.name

let entry_target t entry =
  List.find (Project.entries t.declaration) ~f:(fun candidate ->
    String.equal (Project.Entry.name candidate) entry)
  |> Option.map ~f:Project.Entry.target_name
;;

let file_error error =
  match Files.Error.code error with
  | Changed -> "The file changed while capturing it. Save and retry."
  | Limit_exceeded -> "The selected file exceeds Studio's capture limits."
  | _ -> "An exact saved file could not be read."
;;

let source ~namespace observed =
  let open Result.Let_syntax in
  let%bind id =
    Captured.Id.create
      ~package_namespace:namespace
      ~relative_path:(Path.to_string (Observed.member observed))
  in
  Captured.create
    id
    ~contents:(Observed.contents observed)
    ~expected_digest:(Some (Observed.digest observed))
    ~max_bytes:None
    ~checkpoint
;;

let same a b =
  Path.equal (Observed.member a) (Observed.member b)
  && String.equal (Observed.backing_version a) (Observed.backing_version b)
  && String.equal (Observed.contents a) (Observed.contents b)
;;

let read_project files member =
  let open Result.Let_syntax in
  let%bind observed = Files.observe files member |> Result.map_error ~f:file_error in
  let%bind namespace =
    Project.Namespace.of_contents
      (Observed.contents observed)
      ~limits:Document_schema.Limits.default
      ~checkpoint
    |> Result.map_error ~f:(fun _ -> "The saved project declaration is invalid.")
  in
  let%bind captured =
    source ~namespace observed
    |> Result.map_error ~f:(fun _ -> "The saved project identity is invalid.")
  in
  let%bind declaration =
    Project.decode captured ~limits:Document_schema.Limits.default ~checkpoint
    |> Result.map_error ~f:(fun _ -> "The saved project declaration is invalid.")
  in
  let%map environments =
    Project.Environment_names.list declaration ~max_names:128 ~checkpoint
    |> Result.map_error ~f:(fun _ -> "The saved project lists too many environments.")
  in
  { observed; declaration; environments }
;;

let check_rename files member =
  let open Result.Let_syntax in
  let%bind root =
    Files.list_members files ~directory:None |> Result.map_error ~f:file_error
  in
  List.fold_result root ~init:() ~f:(fun () candidate ->
    if not (String.is_suffix (Path.to_string candidate) ~suffix:".project.json")
    then Ok ()
    else (
      let%bind project = read_project files candidate in
      if
        List.exists (Project.entries project.declaration) ~f:(fun entry ->
          Path.equal member (Project.Entry.source entry))
      then Error "This file is a declared Project entry and cannot be renamed here."
      else Ok ()))
;;

let make ?portable members ~selection =
  let report = Buffer.create 256 in
  let append text =
    Buffer.add_string report (sprintf "%d:%s" (String.length text) text)
  in
  (match selection with
   | Standalone member ->
     append "standalone";
     append (Path.to_string member)
   | Project { manifest; entry; requested_environment; effective_environment } ->
     append "project";
     append (Path.to_string manifest);
     (match entry with
      | None -> append "library"
      | Some (name, target) ->
        append "entry";
        append name;
        append target);
     append
       (Option.value_map requested_environment ~default:"default" ~f:(fun name ->
          "environment:" ^ name));
     append effective_environment);
  List.iter members ~f:(fun source ->
    checkpoint ();
    let id = Captured.id source in
    append (Captured.Id.package_namespace id);
    append (Captured.Id.relative_path id);
    append (Captured.Digest.to_hex (Captured.digest source)));
  Option.iter portable ~f:(fun (portable : Portable.t) ->
    append (Captured.Digest.to_hex (Captured.digest portable.lock_source)));
  let fingerprint = Captured.Digest.of_contents (Buffer.contents report) ~checkpoint in
  { selection
  ; members
  ; fingerprint
  ; portable_lock = Option.map portable ~f:(fun portable -> portable.lock)
  }
;;

let standalone files expected =
  let open Result.Let_syntax in
  let%bind observed =
    Files.observe files (Observed.member expected) |> Result.map_error ~f:file_error
  in
  if not (same observed expected)
  then Error "The active saved file changed. Review it before capturing."
  else (
    let%map source =
      source ~namespace:"studio-saved" observed
      |> Result.map_error ~f:(fun _ -> "The saved file identity is invalid.")
    in
    make [ source ] ~selection:(Standalone (Observed.member observed)))
;;

let capture_limits =
  Local.Limits.create
    ~max_directory_entries:512
    ~max_sources:128
    ~max_source_bytes:262_144
    ~max_total_source_bytes:(8 * 1024 * 1024)
    ~max_path_components:32
    ~max_work_steps:20_000_000
  |> Or_error.ok_exn
;;

let same_source a b =
  Captured.Id.equal (Captured.id a) (Captured.id b)
  && Captured.Digest.equal (Captured.digest a) (Captured.digest b)
  && String.equal (Captured.contents a) (Captured.contents b)
;;

let observe_manifest files project =
  Files.observe files (declaration project)
  |> Result.map_error ~f:file_error
  |> Result.bind ~f:(fun observed ->
    if same observed project.observed
    then Ok ()
    else Error "The project declaration changed. Select it again before capturing.")
;;

let capture files project ~entry ~environment =
  let open Result.Let_syntax in
  let request =
    match entry with
    | Some name -> Project.Selection.Entry { name; environment }
    | None -> Project.Selection.Library { environment }
  in
  let acquire () =
    let%bind () = observe_manifest files project in
    Files.capture_package files project.declaration ~request ~limits:capture_limits
    |> Result.map_error ~f:(fun _ ->
      "Studio could not capture every selected project source.")
  in
  if not (List.is_empty (Project.dependencies project.declaration))
  then Error "Use an authorized runtime to prepare this project's dependencies."
  else (
    let%bind first = acquire () in
    let%bind second = acquire () in
    let first = Local.sources first in
    let selection = Local.selection second in
    let second = Local.sources second in
    let%bind () = observe_manifest files project in
    if List.equal same_source first second
    then (
      let rec verify = function
        | [] -> Ok ()
        | source :: rest ->
          let id = Captured.id source in
          let%bind path =
            Path.create (Captured.Id.relative_path id)
            |> Result.map_error ~f:(fun _ -> "A captured path is unavailable.")
          in
          let%bind current = Files.observe files path |> Result.map_error ~f:file_error in
          if String.equal (Captured.contents source) (Observed.contents current)
          then verify rest
          else Error "A saved project member changed. Review the files and retry."
      in
      let%map () = verify second in
      make
        second
        ~selection:
          (Project
             { manifest = declaration project
             ; entry =
                 Option.map (Project.Selection.entry selection) ~f:(fun entry ->
                   Project.Entry.name entry, Project.Entry.target_name entry)
             ; requested_environment = environment
             ; effective_environment =
                 Project.Selection.environment selection |> Project.Scope_spec.name
             }))
    else Error "Project members changed during capture. Review the files and retry.")
;;

let capture_portable files project ~entry ~environment ~contract ~policy ~limits ~clock =
  let open Result.Let_syntax in
  let manifest = declaration project in
  let take () =
    let%bind () = observe_manifest files project in
    Portable.capture files ~manifest ~entry ~environment ~contract ~policy ~limits ~clock
  in
  let%bind first = take () in
  let%bind second = take () in
  if
    List.equal same_source first.sources second.sources
    && same_source first.lock_source second.lock_source
  then (
    let%bind () = Portable.verify second files in
    let%map () = observe_manifest files project in
    let lock = second.lock in
    make
      ~portable:second
      second.sources
      ~selection:
        (Project
           { manifest
           ; entry = Some (entry, Project.Lock.target_name lock)
           ; requested_environment = environment
           ; effective_environment = Project.Lock.environment lock
           }))
  else Error "Project members changed during capture. Review the files and retry."
;;
