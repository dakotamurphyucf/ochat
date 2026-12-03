open! Core
module Files = Studio_workspace_files.Workspace_files
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect

type t =
  { name : string
  ; files : Files.t
  ; scope : Scope.t
  }

let name t = t.name
let files t = t.files
let scope t = t.scope
let retire t = Scope.cancel t.scope

exception Directory_changed

let directory_stat path =
  let observed = Eio.Path.stat ~follow:false path in
  match observed.kind with
  | `Directory -> observed
  | _ -> raise Directory_changed
;;

let same_directory (before : Eio.File.Stat.t) (after : Eio.File.Stat.t) =
  Int64.equal before.dev after.dev && Int64.equal before.ino after.ino
;;

let verify_directory path opened before =
  let retained = directory_stat Eio.Path.(opened / ".") in
  let now = directory_stat path in
  if not (same_directory before retained && same_directory before now)
  then raise Directory_changed
;;

let selected_directory ~sw env components =
  let rec descend parent = function
    | [] -> raise Directory_changed
    | [ component ] ->
      let path = Eio.Path.(parent / component) in
      let before = directory_stat path in
      let opened = Eio.Path.open_dir ~sw path in
      verify_directory path opened before;
      opened
    | component :: rest ->
      let path = Eio.Path.(parent / component) in
      let before = directory_stat path in
      Eio.Path.with_open_dir path (fun opened ->
        verify_directory path opened before;
        descend opened rest)
  in
  Eio.Path.with_open_dir Eio.Path.(env#fs / "/") (fun parent -> descend parent components)
;;

let start_owned ~parent ~load ~admit ~failed =
  match Scope.child parent ~name:"studio local directory" with
  | Error _ -> failed "The working-copy directory could not be retained."
  | Ok scope ->
    let report message =
      Scope.cancel scope;
      failed message
    in
    let launch =
      Scope.start
        scope
        ~f:(fun () ->
          Eio.Switch.run (fun sw ->
            match load sw with
            | Error _ as refused -> refused
            | Ok (name, files) ->
              let copy = { name; files; scope } in
              if
                Scope.Expert.try_enqueue scope (fun () ->
                  if not (admit copy) then retire copy)
              then Eio.Fiber.await_cancel ()
              else Ok ()))
        ~on_result:(fun result ->
          Effect.of_thunk (fun () ->
            match result with
            | Ok (Error message) -> report message
            | Ok (Ok ()) | Error _ -> report "The working-copy request was interrupted."))
    in
    if Result.is_error launch then report "The working-copy request could not start."
;;

let components path =
  let items =
    Gpuio.File_path.to_string path
    |> String.split ~on:'/'
    |> List.filter ~f:(Fn.non String.is_empty)
  in
  if
    List.length items > 32
    || List.exists items ~f:(fun component ->
      String.equal component "." || String.equal component "..")
  then None
  else Some items
;;

let open_folder ~sw ~env path =
  let unavailable = "The selected folder could not be opened." in
  match components path with
  | None -> Error unavailable
  | Some components ->
    (match selected_directory ~sw env components with
     | directory ->
       Files.create directory ~max_bytes:Gpuio.Editor_document.Limits.max_source_bytes
       |> Result.map_error ~f:(Fn.const unavailable)
     | exception (Directory_changed | Eio.Io _) -> Error unavailable)
;;

let start ~parent ~env path ~admit ~failed =
  let label = Filename.basename (Gpuio.File_path.to_string path) in
  let name = if String.Utf8.is_valid label then label else "Local working copy" in
  start_owned
    ~parent
    ~admit
    ~failed:(fun _ -> failed ())
    ~load:(fun sw ->
      open_folder ~sw ~env path |> Result.map ~f:(fun files -> name, files))
;;

let start_copy ~parent ~env path ~name ~install ~admit ~failed =
  start_owned ~parent ~admit ~failed ~load:(fun sw ->
    let open Result.Let_syntax in
    let%bind destination = open_folder ~sw ~env path in
    let%map files = install ~sw ~destination in
    Files.Copy_name.to_string name, files)
;;
