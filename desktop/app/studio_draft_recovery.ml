open! Core
module Checkpoint = Desktop_draft_checkpoint
module Files = Studio_workspace_files.Workspace_files
module Member = Source.Portable_path
module P = Agent_protocol
module Selection = P.Authoring.Context.Selection
module Digest = Chatml_source.Digest

type named =
  { profile : Digest.t
  ; server : P.Id.Server.t
  ; root : Digest.t
  ; project : Member.t
  ; selection : Selection.t
  ; inventory : Digest.t
  }
[@@deriving equal]

type origin =
  | Local
  | Named of named
[@@deriving equal]

type placement =
  | Editor
  | Backup
[@@deriving equal]

type member =
  { path : Member.t
  ; placement : placement
  }
[@@deriving equal]

type manifest =
  { source_origin : origin
  ; initial : Member.t option
  ; members : member list
  }

type t =
  { store : Checkpoint.t
  ; directory : string
  ; previous : Checkpoint.revision option
  ; manifest : manifest option
  }

type candidate =
  { folder : t
  ; manifest : manifest
  ; member : member
  ; revision : Checkpoint.revision
  }

let private_error = function
  | Checkpoint.Unavailable -> "Private Studio draft storage is unavailable."
  | Busy -> "Private Studio draft storage is busy. Try again."
  | Corrupt -> "Private Studio draft storage could not be verified."
  | Limit -> "These Studio drafts exceed the private storage limit."
  | Changed | Durability_unknown -> "Private Studio draft storage changed. Review again."
;;

let invalid = "The retained Studio draft list is invalid."
let invalid_field _ = invalid
let unavailable = "The original working copy or Studio runtime is unavailable."
let max_members = 12
let origin (t : t) = Option.map t.manifest ~f:(fun manifest -> manifest.source_origin)

let initial (t : t) =
  Option.bind t.manifest ~f:(fun manifest ->
    Option.bind manifest.initial ~f:(fun path ->
      List.find manifest.members ~f:(fun member -> Member.equal member.path path)))
;;

let has_candidate (t : t) member =
  Option.exists t.manifest ~f:(fun manifest ->
    List.mem manifest.members member ~equal:equal_member)
;;

let digest_json digest = `String (Digest.to_hex digest)

let origin_json = function
  | Local -> `String "local"
  | Named { profile; server; root; project; selection; inventory } ->
    `Array
      [ `String "named"
      ; digest_json profile
      ; P.Id.Server.to_json server
      ; digest_json root
      ; `String (Member.to_string project)
      ; Selection.to_json selection
      ; digest_json inventory
      ]
;;

let digest digest = Digest.of_hex digest |> Result.map_error ~f:invalid_field
let member_path path = Member.create path |> Result.map_error ~f:invalid_field

let origin_of_json = function
  | `String "local" -> Ok Local
  | `Array
      [ `String "named"
      ; `String profile
      ; server
      ; `String root
      ; `String project
      ; selection
      ; `String inventory
      ] ->
    let open Result.Let_syntax in
    let%bind profile = digest profile in
    let%bind server = P.Id.Server.of_json server |> Result.map_error ~f:invalid_field in
    let%bind root = digest root in
    let%bind project = member_path project in
    let%bind selection =
      Selection.of_json selection |> Result.map_error ~f:invalid_field
    in
    let%map inventory = digest inventory in
    Named { profile; server; root; project; selection; inventory }
  | _ -> Error invalid
;;

let placement_json = function
  | Editor -> `String "editor"
  | Backup -> `String "backup"
;;

let member_json member =
  `Array [ `String (Member.to_string member.path); placement_json member.placement ]
;;

let member_of_json = function
  | `Array [ `String path; `String placement ] ->
    let open Result.Let_syntax in
    let%bind path = member_path path in
    let%map placement =
      match placement with
      | "editor" -> Ok Editor
      | "backup" -> Ok Backup
      | _ -> Error invalid
    in
    { path; placement }
  | _ -> Error invalid
;;

let key fields = Checkpoint.Key.studio ~identity:(Jsonaf.to_string (`Array fields))
let manifest_key directory = key [ `String "studio-folder-v1"; `String directory ]

let document_key directory origin member =
  key
    [ `String "studio-member-v1"
    ; `String directory
    ; origin_json origin
    ; member_json member
    ]
;;

let encode manifest =
  Jsonaf.to_string
    (`Array
        [ `String "studio-manifest-v1"
        ; origin_json manifest.source_origin
        ; Option.value_map manifest.initial ~default:`Null ~f:(fun path ->
            `String (Member.to_string path))
        ; `Array (List.map manifest.members ~f:member_json)
        ])
;;

let valid manifest =
  let unique =
    List.dedup_stable manifest.members ~compare:(fun a b ->
      let path = Member.compare a.path b.path in
      if path <> 0
      then path
      else (
        match a.placement, b.placement with
        | Editor, Editor | Backup, Backup -> 0
        | Editor, Backup -> -1
        | Backup, Editor -> 1))
  in
  List.length unique = List.length manifest.members
  && (not (List.is_empty unique))
  && List.length unique <= max_members
  && Option.for_all manifest.initial ~f:(fun path ->
    List.exists unique ~f:(fun member -> Member.equal member.path path))
;;

let decode encoded =
  let open Result.Let_syntax in
  let%bind json =
    Document_schema.Json.decode ~limits:Document_schema.Limits.default encoded
    |> Result.map_error ~f:invalid_field
  in
  match json with
  | `Array [ `String "studio-manifest-v1"; origin; initial; `Array members ]
    when List.length members <= max_members ->
    let%bind source_origin = origin_of_json origin in
    let%bind initial =
      match initial with
      | `Null -> Ok None
      | `String path -> Result.map (member_path path) ~f:Option.some
      | _ -> Error invalid
    in
    let%bind members = List.map members ~f:member_of_json |> Result.all in
    let manifest = { source_origin; initial; members } in
    if valid manifest then Ok manifest else Error invalid
  | _ -> Error invalid
;;

let observe store key = Checkpoint.observe store key |> Result.map_error ~f:private_error

let read_exact store key rev =
  Checkpoint.read store key rev |> Result.map_error ~f:private_error
;;

let check_manifest (t : t) =
  let open Result.Let_syntax in
  let%bind latest = observe t.store (manifest_key t.directory) in
  if Option.equal Checkpoint.equal_revision latest t.previous
  then Ok ()
  else Error "The Studio draft list changed. Open the working copy again."
;;

let read_folder store directory =
  let open Result.Let_syntax in
  let key = manifest_key directory in
  let%bind previous = observe store key in
  let%map manifest =
    match previous with
    | None -> Ok None
    | Some revision ->
      let%bind encoded = read_exact store key revision in
      let%map manifest = decode encoded in
      Some manifest
  in
  { store; directory; previous; manifest }
;;

let open_folder store files =
  match Files.recovery_identity files with
  | None -> Ok None
  | Some directory -> read_folder store directory |> Result.map ~f:Option.some
;;

let candidate (t : t) member =
  let open Result.Let_syntax in
  match t.manifest with
  | Some manifest when List.mem manifest.members member ~equal:equal_member ->
    let%bind () = check_manifest t in
    let key = document_key t.directory manifest.source_origin member in
    let%bind revision = observe t.store key in
    (match revision with
     | None -> Error "The Studio draft list changed. Open the working copy again."
     | Some revision -> Ok (Some { folder = t; manifest; member; revision }))
  | _ -> Ok None
;;

let read candidate ~current =
  let open Result.Let_syntax in
  let { folder; manifest; member; revision } = candidate in
  let key = document_key folder.directory manifest.source_origin member in
  if not (current ())
  then Error unavailable
  else (
    let%bind () = check_manifest folder in
    let%bind encoded = read_exact folder.store key revision in
    let%bind () = check_manifest folder in
    if current () then Studio_draft_record.decode encoded else Error unavailable)
;;

let without members removed =
  List.filter members ~f:(fun member -> not (List.mem removed member ~equal:equal_member))
;;

let manifest_change (t : t) manifest =
  let key = manifest_key t.directory in
  let previous = t.previous in
  match manifest.members with
  | [] -> Ok (Checkpoint.Discard { key; previous })
  | _ when valid manifest ->
    Ok (Checkpoint.Keep { key; previous; contents = encode manifest })
  | _ -> Error "There are too many distinct Studio drafts to retain in this working copy."
;;

let remaining_initial manifest members =
  Option.filter manifest.initial ~f:(fun path ->
    List.exists members ~f:(fun member -> Member.equal member.path path))
;;

let retire saved ~current =
  let open Result.Let_syntax in
  let { folder = former; manifest = former_manifest; member; revision } = saved in
  if not (current ())
  then Error unavailable
  else (
    let%bind review =
      Checkpoint.review former.store |> Result.map_error ~f:private_error
    in
    let%bind folder = read_folder former.store former.directory in
    let%bind latest = candidate folder member in
    match latest with
    | None -> Ok ()
    | Some { manifest; revision = latest_revision; _ }
      when Checkpoint.equal_revision revision latest_revision
           && equal_origin former_manifest.source_origin manifest.source_origin ->
      let members = without manifest.members [ member ] in
      let initial = remaining_initial manifest members in
      let%bind index = manifest_change folder { manifest with members; initial } in
      let key = document_key folder.directory manifest.source_origin member in
      Checkpoint.apply
        ~review
        folder.store
        [ Discard { key; previous = Some revision }; index ]
        ~still_current:current
      |> Result.map_error ~f:private_error
    | Some _ ->
      Error "A newer retained Studio draft is available. Open the working copy again.")
;;

let prepare_changes (t : t) ~origin ~initial request =
  let open Result.Let_syntax in
  let old =
    Option.value_map t.manifest ~default:[] ~f:(fun manifest -> manifest.members)
  in
  if
    Option.exists t.manifest ~f:(fun manifest ->
      not (equal_origin manifest.source_origin origin))
  then Error unavailable
  else (
    let member_change member contents =
      let key = document_key t.directory origin member in
      let%map previous = observe t.store key in
      match contents with
      | Some record ->
        Checkpoint.Keep { key; previous; contents = Studio_draft_record.encode record }
      | None -> Checkpoint.Discard { key; previous }
    in
    let final members initial changes =
      let%bind changes = Result.all changes in
      let%map manifest = manifest_change t { source_origin = origin; members; initial } in
      manifest :: changes
    in
    match request with
    | `Keep entries ->
      let new_members = List.map entries ~f:fst in
      let members = new_members @ without old new_members in
      let initial =
        Option.first_some
          initial
          (Option.bind t.manifest ~f:(fun manifest -> remaining_initial manifest members))
      in
      final
        members
        initial
        (List.map entries ~f:(fun (member, record) -> member_change member (Some record)))
    | `Discard members ->
      let remaining = without old members in
      let initial =
        Option.bind t.manifest ~f:(fun manifest -> remaining_initial manifest remaining)
      in
      (* Include the reviewed keys even if no old checkpoint exists. A prior
         generation must not publish after an explicit Discard. *)
      final
        remaining
        initial
        (List.map members ~f:(fun member -> member_change member None)))
;;
