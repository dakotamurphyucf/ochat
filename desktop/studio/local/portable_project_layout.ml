open! Core
module Path = Source.Portable_path
module Captured = Chatml_source
module Id = Captured.Id
module Project = Chatml_project
module Lock = Project.Lock
module Catalog = Lock.Catalog
module Source_entry = Lock.Source_entry
module Roots = Chatml_local_roots
module Directory = Roots.Portable_directory

type error =
  | Unrepresentable
  | Inconsistent_inventory
  | Limit_exceeded

type t =
  { by_source : (Id.t, Path.t, Id.comparator_witness) Map.t
  ; files : (Path.t * Source_entry.t) list
  }

let generated_lock_id =
  Id.create ~package_namespace:"@ochat.authoring.lock" ~relative_path:"authoring.lock"
  |> Or_error.ok_exn
;;

let member_path t id = Map.find t.by_source id
let files t = t.files
let checkpoint = Eio.Fiber.check

let limits =
  Roots.Limits.create
    ~max_locator_bytes:4096
    ~max_locator_components:64
    ~max_anchors:1
    ~max_retained_roots:128
    ~max_work_steps:1_000_000
  |> Or_error.ok_exn
;;

let inconsistent = Error (`Layout Inconsistent_inventory)
let unrepresentable = Error (`Layout Unrepresentable)
let too_large = Error (`Layout Limit_exceeded)

let resolve base locator =
  Directory.resolve base ~locator ~limits ~checkpoint
  |> Result.map_error ~f:(fun error ->
    `Layout
      (match Roots.Error.code error with
       | Limit_exceeded -> Limit_exceeded
       | _ -> Unrepresentable))
;;

let expected_version entry captured =
  Id.equal (Source_entry.id entry) (Captured.id captured)
  && Int.equal (Source_entry.byte_length entry) (Captured.byte_length captured)
  && Captured.Digest.equal (Source_entry.digest entry) (Captured.digest captured)
;;

let decoded_declaration catalog ~declaration =
  let open Result.Let_syntax in
  let id = Catalog.declaration catalog in
  let%bind entry =
    List.find (Catalog.sources catalog) ~f:(fun source ->
      Id.equal (Source_entry.id source) id)
    |> Result.of_option ~error:(`Layout Inconsistent_inventory)
  in
  let%bind captured = declaration id |> Result.map_error ~f:(fun error -> `Read error) in
  if not (expected_version entry captured)
  then inconsistent
  else
    Project.decode captured ~limits:Document_schema.Limits.default ~checkpoint
    |> Result.map_error ~f:(fun _ -> `Layout Inconsistent_inventory)
;;

let dependency_directory base owner dependency =
  let open Result.Let_syntax in
  match Project.Dependency.source dependency with
  | Git _ -> unrepresentable
  | Local { directory } ->
    let%bind parent =
      match String.rsplit2 (Id.relative_path owner) ~on:'/' with
      | None -> Ok base
      | Some (parent, _) -> resolve base parent
    in
    resolve parent directory
;;

let catalog_locations catalogs ~root ~declaration =
  let open Result.Let_syntax in
  let rec visit located id directory =
    checkpoint ();
    match Map.find located id with
    | Some previous ->
      if Directory.equal previous directory then Ok located else unrepresentable
    | None ->
      let%bind catalog =
        Map.find catalogs id |> Result.of_option ~error:(`Layout Inconsistent_inventory)
      in
      (match Catalog.origin catalog with
       | Git _ -> unrepresentable
       | Local ->
         let associations = Catalog.dependencies catalog in
         let located = Map.set located ~key:id ~data:directory in
         if List.is_empty associations
         then Ok located
         else (
           let%bind project = decoded_declaration catalog ~declaration in
           let dependencies =
             Project.dependencies project
             |> List.map ~f:(fun dependency ->
               Project.Dependency.name dependency, dependency)
             |> String.Map.of_alist_exn
           in
           List.fold_result associations ~init:located ~f:(fun located association ->
             checkpoint ();
             let name = Lock.Dependency_selection.name association in
             let child = Lock.Dependency_selection.declaration association in
             let%bind dependency =
               Map.find dependencies name
               |> Result.of_option ~error:(`Layout Inconsistent_inventory)
             in
             if
               not
                 (String.equal
                    (Path.to_string (Project.Dependency.project dependency))
                    (Id.relative_path child))
             then inconsistent
             else (
               let%bind directory = dependency_directory directory id dependency in
               visit located child directory))))
  in
  let%bind located = visit (Map.empty (module Id)) root Directory.root in
  if Map.length located = Map.length catalogs then Ok located else inconsistent
;;

type occupied =
  { path : Path.t
  ; source : Source_entry.t
  ; directory : Directory.t
  ; declaration : Id.t
  }

let same_alias prior current =
  Directory.equal prior.directory current.directory
  && String.equal
       (Id.relative_path prior.declaration)
       (Id.relative_path current.declaration)
  && String.equal
       (Id.relative_path (Source_entry.id prior.source))
       (Id.relative_path (Source_entry.id current.source))
  && Int.equal
       (Source_entry.byte_length prior.source)
       (Source_entry.byte_length current.source)
  && Captured.Digest.equal
       (Source_entry.digest prior.source)
       (Source_entry.digest current.source)
;;

let project_path directory id =
  let components = Directory.components directory in
  let relative = Id.relative_path id in
  let path = String.concat ~sep:"/" (components @ [ relative ]) in
  if List.length (String.split path ~on:'/') > 32
  then too_large
  else Path.create path |> Result.map_error ~f:(fun _ -> `Layout Unrepresentable)
;;

let verify_directory_spelling paths =
  let open Result.Let_syntax in
  let add directories path =
    let rec add_prefix directories prefix = function
      | [] | [ _ ] -> Ok directories
      | part :: rest ->
        let prefix = prefix ^ "/" ^ part in
        let key = String.lowercase prefix in
        (match Map.find directories key with
         | Some prior when not (String.equal prior prefix) -> unrepresentable
         | Some _ -> add_prefix directories prefix rest
         | None -> add_prefix (Map.set directories ~key ~data:prefix) prefix rest)
    in
    add_prefix directories "" (String.split (Path.to_string path) ~on:'/')
  in
  let%map _ = List.fold_result paths ~init:String.Map.empty ~f:add in
  ()
;;

let build catalogs located =
  let open Result.Let_syntax in
  let%bind by_source, occupied =
    Map.fold
      located
      ~init:(Ok (Map.empty (module Id), String.Map.empty))
      ~f:(fun ~key:declaration ~data:directory result ->
        let%bind state = result in
        let catalog = Map.find_exn catalogs declaration in
        List.fold_result
          (Catalog.sources catalog)
          ~init:state
          ~f:(fun (by_source, occupied) source ->
            checkpoint ();
            let id = Source_entry.id source in
            let%bind path = project_path directory id in
            let candidate = { path; source; directory; declaration } in
            let key = Path.to_string path in
            let%bind occupied =
              match Map.find occupied key with
              | None -> Ok (Map.set occupied ~key ~data:candidate)
              | Some prior when same_alias prior candidate -> Ok occupied
              | Some _ -> unrepresentable
            in
            match Map.add by_source ~key:id ~data:path with
            | `Ok by_source -> Ok (by_source, occupied)
            | `Duplicate -> inconsistent))
  in
  let files =
    Map.data occupied |> List.map ~f:(fun member -> member.path, member.source)
  in
  let paths = List.map files ~f:fst in
  let%bind () =
    match Path.first_collision paths ~checkpoint with
    | Some _ -> unrepresentable
    | None -> verify_directory_spelling paths
  in
  Ok { by_source; files }
;;

let create lock ~declaration =
  let open Result.Let_syntax in
  let catalogs = Lock.catalogs lock in
  if List.length catalogs > 128
  then too_large
  else (
    let%bind catalogs =
      List.map catalogs ~f:(fun catalog -> Catalog.declaration catalog, catalog)
      |> Map.of_alist (module Id)
      |> function
      | `Ok catalogs -> Ok catalogs
      | `Duplicate_key _ -> inconsistent
    in
    let%bind located = catalog_locations catalogs ~root:(Lock.root lock) ~declaration in
    build catalogs located)
;;
