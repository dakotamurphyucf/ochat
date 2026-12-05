open! Core
module P = Agent_protocol
module A = P.Authoring
module Context = A.Context
module Read = A.Source_read
module Client = Agent_client.Authoring
module Workspace = Studio_workspace_sources.Workspace_sources
module Files = Studio_workspace_files.Workspace_files
module Layout = Studio_workspace_files.Portable_project_layout
module Path = Source.Portable_path
module Captured = Chatml_source
module Id = Captured.Id
module Lock = Chatml_project.Lock

module Provenance = struct
  type t =
    { capture : Context.Expected.t
    ; declaration : Path.t
    ; entry : Path.t
    ; selection : Context.Selection.t
    }

  let capture t = t.capture
  let declaration t = t.declaration
  let entry t = t.entry
  let selection t = t.selection
end

type plan =
  { workspace : Workspace.t
  ; capture : Workspace.Capture.t
  ; provenance : Provenance.t
  ; inventory : A.Source.t list
  ; members : (Path.t * A.Source.t) list
  ; still_selected : unit -> bool
  ; authorize : unit -> (unit, P.Error.t) result
  }

let provenance t = t.provenance
let members t = List.map t.members ~f:fst
let error code message = P.Error.create code ~message ~retryable:false ()

let changed =
  error Conflict "The reviewed Project capture changed. Select its current revision."
;;

let unavailable =
  error
    Invalid_request
    "This Project needs locations outside one portable working copy. Choose a Project \
     whose selected dependencies use relative folders inside its source root."
;;

let too_large = error Resource_limit "This Project exceeds the working-copy size limit."
let lock_id = Layout.generated_lock_id

let current workspace capture ~still_selected ~authorize =
  let open Result.Let_syntax in
  let check () =
    Eio.Fiber.check ();
    if
      still_selected ()
      && Client.is_current_context (Workspace.authoring workspace) capture
    then Ok ()
    else Error changed
  in
  let%bind () = check () in
  let%bind () = authorize () in
  check ()
;;

let compare_source a b = Id.compare (A.Source.id a) (A.Source.id b)

let read_exact workspace capture source =
  let open Result.Let_syntax in
  let id = A.Source.id source in
  let%bind read = Workspace.read_source workspace capture id in
  if not (A.Source.equal source (Workspace.Source.metadata read))
  then Error changed
  else (
    let contents = Workspace.Source.contents read in
    let length = A.Source.byte_length source in
    if String.length contents <> length
    then Error changed
    else
      Captured.create
        id
        ~contents
        ~expected_digest:(Some (A.Source.digest source))
        ~max_bytes:(Some (Int.max 1 length))
        ~checkpoint:Eio.Fiber.check
      |> Result.map_error ~f:(fun _ -> changed))
;;

let expected_source metadata =
  A.Source.create
    ~id:(Lock.Source_entry.id metadata)
    ~digest:(Lock.Source_entry.digest metadata)
    ~byte_length:(Lock.Source_entry.byte_length metadata)
    ~editor_revision:None
;;

let match_inventory lock members =
  let open Result.Let_syntax in
  let%bind expected =
    List.concat_map (Lock.catalogs lock) ~f:Lock.Catalog.sources
    |> List.map ~f:expected_source
    |> Result.all
  in
  let expected = List.sort expected ~compare:compare_source in
  if List.equal A.Source.equal expected members then Ok () else Error changed
;;

let check_bounds members =
  if List.length members > 128
  then Error too_large
  else
    List.fold_result members ~init:0 ~f:(fun bytes source ->
      Eio.Fiber.check ();
      let length = A.Source.byte_length source in
      if length > 262_144 || length > (8 * 1024 * 1024) - bytes
      then Error too_large
      else Ok (bytes + length))
    |> Result.map ~f:ignore
;;

let plan_layout lock members ~read_declaration =
  let open Result.Let_syntax in
  let%bind metadata =
    List.map members ~f:(fun source -> A.Source.id source, source)
    |> Map.of_alist (module Id)
    |> function
    | `Ok metadata -> Ok metadata
    | `Duplicate_key _ -> Error changed
  in
  let%bind layout =
    Layout.create lock ~declaration:(fun id ->
      let%bind source = Map.find metadata id |> Result.of_option ~error:changed in
      read_declaration source)
    |> Result.map_error ~f:(function
      | `Read error -> error
      | `Layout Inconsistent_inventory -> changed
      | `Layout Limit_exceeded -> too_large
      | `Layout Unrepresentable -> unavailable)
  in
  let path id = Layout.member_path layout id |> Result.of_option ~error:changed in
  let%bind declaration = path (Lock.root lock) in
  let%bind entry = path (Lock.entry lock) in
  let%map members =
    List.map (Layout.files layout) ~f:(fun (path, source) ->
      let%map metadata =
        Map.find metadata (Lock.Source_entry.id source) |> Result.of_option ~error:changed
      in
      path, metadata)
    |> Result.all
  in
  declaration, entry, members
;;

let prepare workspace capture ~still_selected ~authorize =
  let open Result.Let_syntax in
  let context = Workspace.Capture.context capture in
  let expected = Context.Expected.of_view context in
  let check () = current workspace expected ~still_selected ~authorize in
  let%bind () = check () in
  let%bind selection, declared, project_member, admitted =
    match Context.origin context, Context.basis context with
    | ( Host_project
          { dependency_roots = []
          ; selection = { target = Entry entry; _ } as selection
          ; project_member
          ; _
          }
      , Project { selection = admitted; _ } )
      when Int.equal expected.generation 0 ->
      Ok (selection, entry, project_member, admitted)
    | _ -> Error unavailable
  in
  let inventory =
    Workspace.Capture.sources capture |> List.sort ~compare:compare_source
  in
  let proofs, members =
    List.partition_tf inventory ~f:(fun source -> Id.equal (A.Source.id source) lock_id)
  in
  let%bind proof =
    match proofs with
    | [ proof ] when Option.is_none (A.Source.editor_revision proof) -> Ok proof
    | _ -> Error changed
  in
  let%bind () = check_bounds members in
  let%bind receipt = read_exact workspace capture proof in
  let%bind () = check () in
  let%bind lock =
    Lock.decode receipt ~limits:Document_schema.Limits.default ~checkpoint:Eio.Fiber.check
    |> Result.map_error ~f:(fun _ -> changed)
  in
  let%bind () =
    match Lock.Entry.selection (Lock.entry_selection lock) with
    | Declared entry
      when String.equal entry declared
           && String.equal (Id.relative_path (Lock.root lock)) project_member
           && String.equal (Lock.environment lock) admitted.environment
           && Captured.Digest.equal
                (Lock.compiler_contract lock)
                admitted.compiler_contract -> match_inventory lock members
    | _ -> Error changed
  in
  let%bind declaration, entry, members =
    plan_layout lock members ~read_declaration:(fun source ->
      let%bind () = check () in
      read_exact workspace capture source)
  in
  let%map () = check () in
  { workspace
  ; capture
  ; provenance = { capture = expected; declaration; entry; selection }
  ; inventory
  ; members
  ; still_selected
  ; authorize
  }
;;

let revalidate_inventory t =
  let open Result.Let_syntax in
  let%bind request =
    Read.List_request.create
      ~context:t.provenance.capture
      ~package_namespace:None
      ~directory:None
  in
  let%bind current = Client.list_sources (Workspace.authoring t.workspace) request in
  let sources = Read.List_result.sources current |> List.sort ~compare:compare_source in
  if
    (not (Read.List_result.truncated current))
    && List.equal A.Source.equal t.inventory sources
  then Ok ()
  else Error changed
;;

let inventory_fingerprint t =
  List.map t.inventory ~f:A.Source.to_json
  |> (fun sources -> Jsonaf.to_string (`Array sources))
  |> Chatml_source.Digest.of_contents ~checkpoint:Eio.Fiber.check
;;

let verify_member t member =
  let open Result.Let_syntax in
  let%bind source =
    List.Assoc.find t.members member ~equal:Path.equal |> Result.of_option ~error:changed
  in
  let%bind () =
    current
      t.workspace
      t.provenance.capture
      ~still_selected:t.still_selected
      ~authorize:t.authorize
  in
  read_exact t.workspace t.capture source |> Result.map ~f:ignore
;;

type error =
  | Remote of P.Error.t
  | Local of Files.Error.t

let install t ~sw ~destination ~name ~still_reviewed =
  let open Result.Let_syntax in
  let still_selected () = t.still_selected () && still_reviewed () in
  let check () =
    current t.workspace t.provenance.capture ~still_selected ~authorize:t.authorize
  in
  let%bind members =
    List.fold_result t.members ~init:[] ~f:(fun copied (path, source) ->
      let%bind () = check () in
      let%map entry = read_exact t.workspace t.capture source in
      { Files.path; contents = Captured.contents entry } :: copied)
    |> Result.map_error ~f:(fun error -> Remote error)
  in
  let authority_error = ref None in
  let authorize_publish () =
    match
      let%bind () = check () in
      let%bind () = revalidate_inventory t in
      check ()
    with
    | Ok () -> true
    | Error error ->
      authority_error := Some error;
      false
  in
  match
    Files.materialize
      destination
      ~sw
      ~name
      ~members
      ~still_current:still_selected
      ~authorize_publish
  with
  | Ok files -> Ok files
  | Error error ->
    (match Files.Error.progress error, !authority_error with
     | Unchanged, Some remote -> Error (Remote remote)
     | _ -> Error (Local error))
;;
