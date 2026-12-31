open! Core

module Role = struct
  type t =
    | Stdio
    | Server
  [@@deriving equal, sexp_of]

  let all = [ Stdio; Server ]

  let key = function
    | Stdio -> "stdio"
    | Server -> "server"
  ;;

  let installed_name = function
    | Stdio -> "ochat-agent-stdio"
    | Server -> "ochat-agent-server"
  ;;
end

module Rejection = struct
  (** The role-specific probe classifies failures without retaining child
      output. [Cannot_execute] includes ACL and platform execution denials. *)
  type t =
    | Cannot_execute
    | Wrong_role
    | Incompatible
    | Probe_failed
  [@@deriving equal, sexp_of]
end

module Error = struct
  type t =
    | Invalid_home
    | Invalid_path
    | Settings_unavailable
    | Settings_busy
    | Settings_invalid
    | Save_unconfirmed
    | Preference_changed
    | Not_installed
    | Ambiguous of string list
    | Missing of string
    | Inaccessible of string
    | Not_regular of string
    | Not_executable of string
    | Rejected of string * Rejection.t
    | File_changed
    | Revalidation_required
  [@@deriving equal, sexp_of]

  let message = function
    | Invalid_home -> "Desktop needs a local home folder to use executable settings."
    | Invalid_path -> "Enter an absolute file path starting with /."
    | Settings_unavailable -> "Check access to your private Desktop settings."
    | Settings_busy -> "Another update is in progress. Try again."
    | Settings_invalid ->
      "The saved executable setting could not be read. Check the settings file."
    | Save_unconfirmed -> "Reload this setting to check whether the change was saved."
    | Preference_changed -> "The saved choice changed. Review it before trying again."
    | Not_installed -> "No installation found. Choose the executable file for this tool."
    | Ambiguous _ -> "More than one installation was found. Choose which file to use."
    | Missing _ ->
      "The file is missing. Restore it, choose another file or reset to Automatic."
    | Inaccessible _ | Rejected (_, Cannot_execute) ->
      "Desktop cannot access this file. Check permissions or choose another file."
    | Not_regular _ -> "Choose a regular executable file."
    | Not_executable _ ->
      "The file is not executable. Check permissions or choose another file."
    | Rejected (_, Wrong_role) ->
      "This file is for a different tool. Choose the correct executable."
    | Rejected (_, Incompatible) ->
      "This version is incompatible. Choose a compatible installation."
    | Rejected (_, Probe_failed) ->
      "The tool could not be verified. Check the installation and retry."
    | File_changed -> "The executable changed during the check. Verify the file again."
    | Revalidation_required ->
      "The daemon executable changed. Review and validate it before starting."
  ;;
end

let valid_path path =
  Filename.is_absolute path
  && String.length path <= 4096
  && String.Utf8.is_valid path
  && not (String.contains path '\000')
;;

module Choice = struct
  type t =
    | Automatic
    | Explicit of string
  [@@deriving equal]

  let automatic = Automatic

  let explicit path =
    if valid_path path then Ok (Explicit path) else Error Error.Invalid_path
  ;;
end

type t =
  { fs : Eio.Fs.dir_ty Eio.Path.t
  ; home : string
  ; system_bins : string list
  }

let create ~(env : Eio_unix.Stdenv.base) ~home =
  match home with
  | Some home when valid_path home ->
    Ok { fs = env#fs; home; system_bins = [ "/opt/homebrew/bin"; "/usr/local/bin" ] }
  | None | Some _ -> Error Error.Invalid_home
;;

module For_testing = struct
  let isolated t = { t with system_bins = [] }
end

module Settings = struct
  module Files = Private_storage
  module Document = Document_schema.Document

  let limits = Document_schema.Limits.default
  let max_bytes = 32 * 1024

  let document role choice =
    let kind = "ochat.desktop.executable." ^ Role.key role in
    let path =
      match choice with
      | Choice.Automatic -> `Null
      | Explicit path -> `String path
    in
    Document.create ~limits ~kind ~version:1 ~payload:(`Object [ "path", path ])
    |> Result.map_error ~f:(fun _ -> Error.Settings_invalid)
  ;;

  let decode role bytes =
    let open Result.Let_syntax in
    let%bind stored =
      Document.decode ~limits (Bytes.to_string bytes)
      |> Result.map_error ~f:(fun _ -> Error.Settings_invalid)
    in
    let%bind choice =
      match Document.payload stored with
      | `Object [ ("path", `Null) ] -> Ok Choice.automatic
      | `Object [ ("path", `String path) ] ->
        Choice.explicit path |> Result.map_error ~f:(fun _ -> Error.Settings_invalid)
      | _ -> Error Error.Settings_invalid
    in
    (* Reject another role, version, unknown semantics or extensions that
       a replacement by this writer would silently drop. *)
    let%bind expected = document role choice in
    if Document_schema.Json.equal (Document.json stored) (Document.json expected)
    then Ok choice
    else Error Error.Settings_invalid
  ;;

  let storage_error failure =
    match Files.Error.publication failure with
    | Some Published_durability_unknown -> Error.Save_unconfirmed
    | Some Not_published | None ->
      (match Files.Error.code failure with
       | Busy -> Error.Settings_busy
       | Corrupt | Too_large -> Settings_invalid
       | _ -> Settings_unavailable)
  ;;

  let storage result = Result.map_error result ~f:storage_error
  let name label = storage (Files.Name.create label)

  let read directory file role =
    match Files.Directory.read_bounded directory file ~max_bytes with
    | Ok bytes -> decode role bytes
    | Error failure when Files.Error.equal_code (Files.Error.code failure) Missing ->
      Ok Choice.automatic
    | Error failure -> Error (storage_error failure)
  ;;

  let with_choice t ~role ~mode f =
    Eio.Switch.run (fun sw ->
      let open Result.Let_syntax in
      let%bind components = List.map [ ".ochat"; "desktop" ] ~f:name |> Result.all in
      let%bind directory =
        Files.Directory.open_or_create ~sw ~anchor:Eio.Path.(t.fs / t.home) ~components
        |> storage
      in
      let label = "executable-" ^ Role.key role in
      let%bind file = name (label ^ ".json") in
      let%bind lock = name (label ^ ".lock") in
      let%bind _lease = storage (Files.Lock.acquire directory lock ~sw ~mode) in
      let%bind current = read directory file role in
      f directory file current)
  ;;

  let load t ~role = with_choice t ~role ~mode:Shared (fun _ _ current -> Ok current)

  let replace t ~role ~expected choice =
    let open Result.Let_syntax in
    let%bind next = document role choice in
    let bytes = Bytes.of_string (Document.to_string next) in
    with_choice t ~role ~mode:Exclusive (fun directory file current ->
      if not (Choice.equal expected current)
      then Error Error.Preference_changed
      else storage (Files.Directory.replace_metadata directory file bytes))
  ;;
end

let load = Settings.load

module Identity = struct
  type t = string [@@deriving equal]

  let to_string t = t

  let of_string text =
    Option.some_if
      (String.length text = 64
       && String.for_all text ~f:(function
         | '0' .. '9' | 'a' .. 'f' -> true
         | _ -> false))
      text
  ;;

  let observe role path (stat : Eio.File.Stat.t) =
    let fields =
      [ "ochat.desktop.executable.v1"
      ; Role.key role
      ; path
      ; Int64.to_string stat.dev
      ; Int64.to_string stat.ino
      ; Optint.Int63.to_string stat.size
      ; Int64.to_string (Stdlib.Int64.bits_of_float stat.mtime)
      ; Int64.to_string (Stdlib.Int64.bits_of_float stat.ctime)
      ]
    in
    Digestif.SHA256.(digest_string (String.concat ~sep:"\000" fields) |> to_hex)
  ;;
end

module Verified = struct
  type t =
    { role : Role.t
    ; choice : Choice.t
    ; path : string
    ; identity : Identity.t
    }

  let role t = t.role
  let choice t = t.choice
  let path t = t.path
  let identity t = t.identity
end

let inspect t path =
  match Eio.Path.stat ~follow:true Eio.Path.(t.fs / path) with
  | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> Error (Error.Missing path)
  | exception Eio.Io _ -> Error (Error.Inaccessible path)
  | { kind = `Regular_file; perm; _ } as stat ->
    if perm land 0o111 = 0 then Error (Error.Not_executable path) else Ok (path, stat)
  | _ -> Error (Error.Not_regular path)
;;

let discover t role =
  let bins =
    Filename.concat t.home ".local/bin"
    :: (t.system_bins @ [ Filename.concat t.home ".opam/default/bin" ])
  in
  let results =
    List.map bins ~f:(fun bin ->
      inspect t (Filename.concat bin (Role.installed_name role)))
  in
  let candidates = List.filter_map results ~f:Result.ok in
  match
    List.stable_dedup
      ~compare:(fun (_, (a : Eio.File.Stat.t)) (_, (b : Eio.File.Stat.t)) ->
        match Int64.compare a.dev b.dev with
        | 0 -> Int64.compare a.ino b.ino
        | order -> order)
      candidates
  with
  | [] ->
    let problem =
      List.find_map results ~f:(function
        | Ok _ | Error (Error.Missing _) -> None
        | Error error -> Some error)
    in
    Error (Option.value problem ~default:Error.Not_installed)
  | [ selected ] -> Ok selected
  | several -> Error (Error.Ambiguous (List.map several ~f:fst))
;;

let select t ~role ~choice =
  let open Result.Let_syntax in
  let%map path, stat =
    match choice with
    | Choice.Automatic -> discover t role
    | Explicit path -> inspect t path
  in
  { Verified.role; choice; path; identity = Identity.observe role path stat }
;;

let locate t ~role ~choice = Result.map (select t ~role ~choice) ~f:Verified.path

let recheck t (selected : Verified.t) =
  let open Result.Let_syntax in
  let%bind current = select t ~role:selected.role ~choice:selected.choice in
  if Identity.equal current.identity selected.identity
  then Ok ()
  else Error Error.File_changed
;;

type 'a probe = role:Role.t -> executable:string -> ('a, Rejection.t) result

let check (selected : Verified.t) ~probe =
  probe ~role:selected.role ~executable:selected.path
  |> Result.map_error ~f:(fun reason -> Error.Rejected (selected.path, reason))
;;

let verify t ~role ~choice ~probe =
  let open Result.Let_syntax in
  let%bind selected = select t ~role ~choice in
  let%bind facts = check selected ~probe in
  let%map () = recheck t selected in
  selected, facts
;;

let save t ~expected (verified : Verified.t) =
  let open Result.Let_syntax in
  let%bind () = recheck t verified in
  Settings.replace t ~role:verified.role ~expected verified.choice
;;

let reset t ~role ~expected = Settings.replace t ~role ~expected Choice.automatic

type target =
  | Local_stdio
  | Managed_server of Identity.t

let launch t ~target ~probe ~args ~run =
  let open Result.Let_syntax in
  let role =
    match target with
    | Local_stdio -> Role.Stdio
    | Managed_server _ -> Server
  in
  let%bind choice = load t ~role in
  let%bind selected = select t ~role ~choice in
  let%bind () =
    match target with
    | Managed_server approved when not (Identity.equal approved selected.identity) ->
      Error Error.Revalidation_required
    | Local_stdio | Managed_server _ -> Ok ()
  in
  let%bind facts = check selected ~probe in
  let%bind current = load t ~role in
  if not (Choice.equal choice current)
  then Error Error.Preference_changed
  else (
    let%map () = recheck t selected in
    run ~executable:selected.path ~argv:(selected.path :: args) facts)
;;
