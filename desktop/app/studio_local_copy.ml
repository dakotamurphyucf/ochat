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

let start ~parent ~env path ~admit ~failed =
  let components =
    Gpuio.File_path.to_string path
    |> String.split ~on:'/'
    |> List.filter ~f:(Fn.non String.is_empty)
  in
  let label = Filename.basename (Gpuio.File_path.to_string path) in
  let label = if String.Utf8.is_valid label then label else "Local working copy" in
  if
    List.length components > 32
    || List.exists components ~f:(fun component ->
      String.equal component "." || String.equal component "..")
  then failed ()
  else (
    match Scope.child parent ~name:"studio local directory" with
    | Error _ -> failed ()
    | Ok scope ->
      let launched =
        Scope.start
          scope
          ~f:(fun () ->
            Eio.Switch.run (fun sw ->
              let directory = selected_directory ~sw env components in
              match
                Files.create
                  directory
                  ~max_bytes:Gpuio.Editor_document.Limits.max_source_bytes
              with
              | Error _ -> raise Directory_changed
              | Ok files ->
                let copy = { name = label; files; scope } in
                if
                  Scope.Expert.try_enqueue scope (fun () ->
                    if not (admit copy) then retire copy)
                then Eio.Fiber.await_cancel ()))
          ~on_result:(fun _ ->
            Effect.of_thunk (fun () ->
              Scope.cancel scope;
              failed ()))
      in
      if Result.is_error launched
      then (
        Scope.cancel scope;
        failed ()))
;;
