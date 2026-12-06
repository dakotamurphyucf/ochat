open! Core
module Files = Workspace_files
module Layout = Portable_project_layout
module Prepare = Chatml_project_prepare
module Build = Chatml_project_build
module Prepared = Chatml_prepared_program
module Project = Chatml_project
module Captured = Chatml_source
module Id = Captured.Id

type t =
  { sources : Captured.t list
  ; lock : Project.Lock.t
  ; lock_source : Captured.t
  }

let checkpoint = Eio.Fiber.check

let capture files ~manifest ~entry ~environment ~contract ~policy ~limits ~clock =
  let open Result.Let_syntax in
  let%bind locator, anchor =
    let max_path_components =
      Prepare.Policy.local_limits policy |> Chatml_local_capture.Limits.path_components
    in
    Files.project_anchor
      files
      ~max_path_components
      ~limits:(Prepare.Policy.root_limits policy)
      ~checkpoint
    |> Result.map_error ~f:(fun _ -> "The retained working-copy folder is unavailable.")
  in
  let%bind host =
    Prepare.Host.create
      [ anchor ]
      ~git_store:None
      ~git_grants:[]
      ~max_grants:0
      ~max_grant_bytes:0
    |> Result.map_error ~f:(fun _ ->
      "The working-copy folder is not eligible for preparation.")
  in
  let%bind request =
    Prepare.Request.create
      (Prepare.Root.Local { locator; project = manifest })
      ~operation:Build.Operation.Build_without_previous
      ~selection:(Project.Selection.Entry { name = entry; environment })
      ~entry:Build.Entry.Declared
      ~contract
      ~lock_id:Layout.generated_lock_id
      ~max_request_bytes:4096
    |> Result.map_error ~f:(fun _ -> "The selected saved Project entry is unavailable.")
  in
  let%bind batch =
    Prepare.prepare_sources host [ request ] ~policy ~limits ~clock ~checkpoint
    |> Result.map_error ~f:(fun _ ->
      "Studio could not capture the complete saved Project. Check its relative \
       dependency folders and selected entry.")
  in
  match Prepare.Source_batch.preparations batch with
  | [ result ] ->
    let build = Prepare.Source_preparation.build result in
    let lock = Build.lock build in
    let lock_source = Build.lock_source build in
    let sources =
      Build.prepared build
      |> Prepared.sources
      |> List.filter ~f:(fun source ->
        not (Id.equal (Captured.id source) Layout.generated_lock_id))
      |> List.sort ~compare:(fun a b -> Id.compare (Captured.id a) (Captured.id b))
    in
    if List.length sources > 128
    then Error "The saved Project exceeds the working-copy file limit."
    else Ok { sources; lock; lock_source }
  | _ -> Error "The prepared Project did not return a complete saved capture."
;;

let index sources =
  List.map sources ~f:(fun source -> Captured.id source, source)
  |> Map.of_alist_exn (module Id)
;;

let layout lock sources =
  Layout.create lock ~declaration:(fun id ->
    Map.find sources id |> Result.of_option ~error:"A saved Project member is missing.")
;;

let member_path id ~sources ~lock =
  layout lock (index sources)
  |> Result.ok
  |> Option.bind ~f:(fun layout -> Layout.member_path layout id)
;;

let verify t files =
  let open Result.Let_syntax in
  let sources = index t.sources in
  let find id =
    Map.find sources id |> Result.of_option ~error:"A saved Project member is missing."
  in
  let%bind layout =
    layout t.lock sources
    |> Result.map_error ~f:(function
      | `Read message -> message
      | `Layout Limit_exceeded -> "The saved Project exceeds the working-copy limits."
      | `Layout (Unrepresentable | Inconsistent_inventory) ->
        "The saved Project needs dependencies outside one portable working copy.")
  in
  let inventory_complete =
    List.length t.sources
    = List.sum
        (module Int)
        (Project.Lock.catalogs t.lock)
        ~f:(fun catalog -> List.length (Project.Lock.Catalog.sources catalog))
    && List.for_all t.sources ~f:(fun source ->
      Option.is_some (Layout.member_path layout (Captured.id source)))
  in
  if not inventory_complete
  then Error "The complete saved Project inventory could not be verified."
  else
    List.fold_result (Layout.files layout) ~init:() ~f:(fun () (path, entry) ->
      checkpoint ();
      let%bind expected = find (Project.Lock.Source_entry.id entry) in
      let%bind observed =
        Files.observe files path
        |> Result.map_error ~f:(fun _ ->
          "An exact saved Project member could not be read.")
      in
      if String.equal (Captured.contents expected) (Files.Observation.contents observed)
      then Ok ()
      else Error "A saved Project member changed. Review the files and retry.")
;;
