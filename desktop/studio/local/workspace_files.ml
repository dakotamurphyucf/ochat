module Native_unix = Unix
open! Core
module Low = Eio_posix.Low_level
module Fd = Eio_unix.Fd
module Path = Source.Portable_path
module Digest = Chatml_source.Digest
module Local_source = Chatml_local_source

module Error = struct
  type code =
    | Missing
    | Exists
    | Changed
    | Denied
    | Unsupported_kind
    | Unsupported_permissions
    | Unsupported_provider
    | Unsupported_filesystem
    | Invalid_member
    | Invalid_contents
    | Limit_exceeded
    | Unavailable
  [@@deriving equal, sexp_of]

  type progress =
    | Unchanged
    | Commit_unverified
  [@@deriving equal, sexp_of]

  type t =
    { code : code
    ; progress : progress
    ; recovery : Path.t option
    }
  [@@deriving sexp_of]

  let code t = t.code
  let progress t = t.progress
  let recovery t = t.recovery
end

module Name = struct
  type t = string

  let alphanumeric = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
    | _ -> false
  ;;

  let create name =
    match String.chop_suffix name ~suffix:".chatmd" with
    | Some stem
      when String.length stem > 0
           && String.length stem <= 73
           && alphanumeric stem.[0]
           && String.for_all stem ~f:(function
             | '.' | '-' | '_' -> true
             | char -> alphanumeric char) -> Ok name
    | Some _ | None -> Or_error.error_string "Enter a valid .chatmd file name."
  ;;

  let to_string t = t
end

module Metadata = struct
  type t =
    { device : int64
    ; inode : int64
    ; owner : int64
    ; group : int64
    ; mode : int
    }
  [@@deriving equal]

  let of_stat stat =
    { device = Low.dev stat
    ; inode = Low.ino stat
    ; owner = Low.uid stat
    ; group = Low.gid stat
    ; mode = Low.perm stat
    }
  ;;

  let same_identity a b = Int64.equal a.device b.device && Int64.equal a.inode b.inode
end

module Observation = struct
  type t =
    { owner : unit ref
    ; member : Path.t
    ; contents : string
    ; metadata : Metadata.t
    ; digest : Digest.t
    }

  let member t = t.member
  let contents t = t.contents
  let mode t = t.metadata.mode
  let digest t = t.digest

  let backing_version t =
    let metadata = t.metadata in
    sprintf
      "local-v1:%Lx:%Lx:%Lx:%Lx:%o:%s"
      metadata.device
      metadata.inode
      metadata.owner
      metadata.group
      metadata.mode
      (Digest.to_hex t.digest)
  ;;

  let same_backing a b =
    phys_equal a.owner b.owner
    && Metadata.equal a.metadata b.metadata
    && String.equal a.contents b.contents
  ;;
end

type t =
  { root : [ `Close | Eio.Fs.dir_ty ] Eio.Path.t
  ; owner : unit ref
  ; directory : Metadata.t
  ; mutex : Eio.Mutex.t
  ; max_bytes : int
  }

external plain_metadata
  :  Native_unix.file_descr
  -> bool
  = "ochat_workspace_file_plain_metadata"

external open_child_fd
  :  Native_unix.file_descr
  -> string
  -> bool
  -> Native_unix.file_descr
  = "ochat_workspace_file_open_child"

external set_permissions
  :  Native_unix.file_descr
  -> int
  -> int64
  -> int64
  -> unit
  = "ochat_workspace_file_permissions"

external rename_exclusive
  :  Native_unix.file_descr
  -> string
  -> string
  -> unit
  = "ochat_workspace_file_rename_exclusive"

external can_exchange
  :  Native_unix.file_descr
  -> bool
  = "ochat_workspace_file_can_exchange"

external exchange
  :  Native_unix.file_descr
  -> string
  -> Native_unix.file_descr
  -> string
  -> unit
  = "ochat_workspace_file_exchange"

exception Refused of Error.code

let native_error = function
  | Native_unix.ENOENT -> Error.Missing
  | EEXIST -> Exists
  | EACCES | EPERM -> Denied
  | ELOOP | ENOTDIR | EISDIR -> Unsupported_kind
  | ENOSYS | EOPNOTSUPP -> Unsupported_filesystem
  | _ -> Unavailable
;;

let io f =
  try f () with
  | Native_unix.Unix_error (code, _, _) -> raise (Refused (native_error code))
  | Eio.Io (error, _) ->
    let code =
      match error with
      | Eio.Fs.E (Not_found _) -> Error.Missing
      | Eio.Fs.E (Already_exists _) -> Exists
      | Eio.Fs.E (Permission_denied _) -> Denied
      | Eio.Exn.X (Eio_unix.Unix_error (code, _, _)) -> native_error code
      | _ -> Unavailable
    in
    raise (Refused code)
;;

let with_root root ~sw f =
  let resource = io (fun () -> Eio.Path.open_in ~sw Eio.Path.(root / ".")) in
  match Eio_unix.Resource.fd_opt resource with
  | Some fd -> f fd
  | None -> raise (Refused Unsupported_provider)
;;

let in_native_thread fd description f =
  Fd.use_exn description fd (fun descriptor ->
    io (fun () ->
      Eio.Cancel.protect (fun () -> Eio_unix.run_in_systhread (fun () -> f descriptor))))
;;

let create root ~max_bytes =
  let _, path = root in
  try
    if not (String.is_empty path) then raise (Refused Unsupported_provider);
    if max_bytes <= 0 || max_bytes > String.max_length - 1
    then raise (Refused Limit_exceeded);
    Eio.Switch.run (fun sw ->
      with_root root ~sw (fun fd ->
        let stat = Low.create_stat () in
        io (fun () -> Low.fstat ~buf:stat fd);
        match Low.kind stat with
        | `Directory ->
          Ok
            { root
            ; owner = ref ()
            ; directory = Metadata.of_stat stat
            ; mutex = Eio.Mutex.create ()
            ; max_bytes
            }
        | _ -> raise (Refused Unsupported_kind)))
  with
  | Refused problem ->
    Error Error.{ code = problem; progress = Unchanged; recovery = None }
;;

let same_directory t other = Metadata.same_identity t.directory other.directory

let capture_package t project ~request ~limits =
  Chatml_local_capture.capture
    project
    ~root:t.root
    ~request
    ~limits
    ~checkpoint:Eio.Fiber.check
;;

let directory_error failure =
  match Local_source.Error.code failure with
  | Missing -> Error.Missing
  | Denied -> Denied
  | Unsupported_kind | Symlink_or_non_directory -> Unsupported_kind
  | Changed -> Changed
  | Entry_limit | Too_large | Invalid_limit -> Limit_exceeded
  | Unsupported_provider | Not_retained_directory -> Unsupported_provider
  | Closed | Unavailable -> Unavailable
;;

let list_members t ~directory =
  let prefix =
    Option.value_map directory ~default:"" ~f:(fun member -> Path.to_string member ^ "/")
  in
  let checkpoint = Eio.Fiber.check in
  let fold owner =
    match
      Local_source.fold_directory
        owner
        ~directory
        ~max_entries:512
        ~init:[]
        ~checkpoint
        ~f:(fun entries ~name ->
          if String.is_prefix name ~prefix:".ochat-save-"
          then Ok entries
          else (
            match Path.create (prefix ^ name) with
            | Ok member -> Ok (member :: entries)
            | Error _ -> Ok entries))
    with
    | Ok (members, _) -> Ok (List.sort members ~compare:Path.compare)
    | Error (`Filesystem failure) -> Error failure
    | Error (`Callback message) -> Nothing.unreachable_code message
  in
  match Local_source.with_root t.root ~max_path_components:32 ~checkpoint ~f:fold with
  | Ok members -> Ok members
  | Error (`Filesystem failure | `Callback failure) ->
    Error Error.{ code = directory_error failure; progress = Unchanged; recovery = None }
;;

let stat_fd fd =
  let stat = Low.create_stat () in
  io (fun () -> Low.fstat ~buf:stat fd);
  stat
;;

let stat_entry parent name =
  let stat = Low.create_stat () in
  io (fun () -> Low.fstatat ~buf:stat ~follow:false (Fd parent) name);
  stat
;;

let same_entry a b = Metadata.same_identity (Metadata.of_stat a) (Metadata.of_stat b)

let require_directory stat =
  match Low.kind stat with
  | `Directory -> ()
  | _ -> raise (Refused Unsupported_kind)
;;

let require_regular stat =
  (match Low.kind stat with
   | `Regular_file -> ()
   | _ -> raise (Refused Unsupported_kind));
  if not (Int64.equal (Low.nlink stat) 1L) then raise (Refused Unsupported_kind);
  if Low.perm stat land 0o7000 <> 0 then raise (Refused Unsupported_permissions)
;;

let check_metadata descriptor =
  if not (in_native_thread descriptor "check workbench source permissions" plain_metadata)
  then raise (Refused Unsupported_permissions)
;;

let same_read before after =
  Metadata.equal (Metadata.of_stat before) (Metadata.of_stat after)
  && Int64.equal (Low.size before) (Low.size after)
  && Int64.equal (Low.mtime_sec before) (Low.mtime_sec after)
  && Int.equal (Low.mtime_nsec before) (Low.mtime_nsec after)
  && Int64.equal (Low.ctime_sec before) (Low.ctime_sec after)
  && Int.equal (Low.ctime_nsec before) (Low.ctime_nsec after)
;;

type parent =
  { fd : Fd.t
  ; verify : unit -> unit
  }

let split_member member =
  match List.rev (String.split ~on:'/' (Path.to_string member)) with
  | name :: directories when List.length directories <= 32 -> List.rev directories, name
  | _ -> raise (Refused Invalid_member)
;;

let open_child ~sw parent name ~directory =
  Eio.Cancel.protect (fun () ->
    let fd =
      in_native_thread parent.fd "open exact workbench child" (fun descriptor ->
        open_child_fd descriptor name directory)
    in
    Fd.of_unix ~sw ~blocking:false ~close_unix:true fd)
;;

let child_directory ~sw parent name =
  let before = stat_entry parent.fd name in
  require_directory before;
  let descriptor = open_child ~sw parent name ~directory:true in
  let verify () =
    parent.verify ();
    let opened = stat_fd descriptor in
    let current = stat_entry parent.fd name in
    require_directory opened;
    require_directory current;
    if not (same_entry before opened && same_entry before current)
    then raise (Refused Changed)
  in
  verify ();
  { fd = descriptor; verify }
;;

let parent_for ~sw root directories =
  List.fold directories ~init:{ fd = root; verify = ignore } ~f:(child_directory ~sw)
;;

let read_bytes fd length =
  let bytes = Bytes.create (length + 1) in
  let rec next offset =
    if offset > length then raise (Refused Changed);
    let count =
      io (fun () -> Low.read fd bytes offset (Int.min 4096 (length + 1 - offset)))
    in
    if Int.equal count 0
    then (
      if not (Int.equal offset length) then raise (Refused Changed);
      Stdlib.Bytes.sub_string bytes 0 length)
    else next (offset + count)
  in
  next 0
;;

let validate_contents t contents =
  if String.length contents > t.max_bytes then raise (Refused Limit_exceeded);
  if String.contains contents '\000' || not (String.Utf8.is_valid contents)
  then raise (Refused Invalid_contents)
;;

let read_file ?(before_open = ignore) t ~sw parent member name =
  let before = stat_entry parent.fd name in
  require_regular before;
  before_open ();
  let fd = open_child ~sw parent name ~directory:false in
  let opened = stat_fd fd in
  require_regular opened;
  if not (same_read before opened) then raise (Refused Changed);
  check_metadata fd;
  let size = Low.size opened in
  if Int64.compare size 0L < 0 || Int64.compare size (Int64.of_int t.max_bytes) > 0
  then raise (Refused Limit_exceeded);
  let contents = read_bytes fd (Int64.to_int_exn size) in
  let after = stat_fd fd in
  let current = stat_entry parent.fd name in
  parent.verify ();
  require_regular after;
  require_regular current;
  if not (same_read opened after && same_read opened current) then raise (Refused Changed);
  validate_contents t contents;
  { Observation.owner = t.owner
  ; member
  ; contents
  ; metadata = Metadata.of_stat after
  ; digest = Digest.of_contents contents ~checkpoint:Eio.Fiber.check
  }
;;

type mutation =
  { mutable committed : bool
  ; mutable recovery : Path.t option
  }

let run t f =
  Eio.Mutex.lock t.mutex;
  Exn.protect
    ~finally:(fun () -> Eio.Mutex.unlock t.mutex)
    ~f:(fun () ->
      let mutation = { committed = false; recovery = None } in
      try
        Eio.Switch.run (fun sw ->
          with_root t.root ~sw (fun root -> Ok (f ~sw ~root ~mutation)))
      with
      | Refused problem ->
        Error
          Error.
            { code = problem
            ; progress = (if mutation.committed then Commit_unverified else Unchanged)
            ; recovery = mutation.recovery
            })
;;

let observe_at_open t member ~before_open =
  run t (fun ~sw ~root ~mutation:_ ->
    let directories, name = split_member member in
    read_file ~before_open t ~sw (parent_for ~sw root directories) member name)
;;

let observe t member = observe_at_open t member ~before_open:ignore

let compare_expected t ~sw parent ~expected name =
  if not (phys_equal t.owner expected.Observation.owner) then raise (Refused Changed);
  let current = read_file t ~sw parent (Observation.member expected) name in
  if not (Observation.same_backing current expected) then raise (Refused Changed)
;;

let sync_directory parent = io (fun () -> Low.fsync parent.fd)

let publish_exclusive parent from to_ =
  in_native_thread parent.fd "publish workbench source without clobbering" (fun fd ->
    rename_exclusive fd from to_)
;;

let temporary_name () =
  let random = Cstruct.create 16 in
  io (fun () -> Low.getrandom random);
  let digits = "0123456789abcdef" in
  ".ochat-save-"
  ^ String.init 32 ~f:(fun i ->
    let byte = Cstruct.get_uint8 random (i / 2) in
    digits.[if i land 1 = 0 then byte lsr 4 else byte land 15])
;;

let write_bytes fd contents =
  let bytes = Bytes.of_string contents in
  let rec next offset =
    if offset < Bytes.length bytes
    then (
      let written =
        io (fun () ->
          Low.write fd bytes offset (Int.min 4096 (Bytes.length bytes - offset)))
      in
      if written <= 0 then raise (Refused Unavailable);
      next (offset + written))
  in
  next 0
;;

let remove_staging parent name initial =
  try
    let current = stat_entry parent.fd name in
    if same_entry initial current
    then io (fun () -> Low.unlink ~dir:false (Fd parent.fd) name)
  with
  | Refused _ -> ()
;;

let with_staging ?temporary ~sw parent ~contents ~permissions ~mutation publish =
  let temporary = Option.value_or_thunk temporary ~default:temporary_name in
  let fd, initial =
    Eio.Cancel.protect (fun () ->
      let fd =
        io (fun () ->
          Low.openat
            ~sw
            ~mode:0o600
            (Fd parent.fd)
            temporary
            Low.Open_flags.(wronly + creat + excl + nofollow))
      in
      fd, stat_fd fd)
  in
  Exn.protect
    ~finally:(fun () ->
      if not mutation.committed
      then Eio.Cancel.protect (fun () -> remove_staging parent temporary initial))
    ~f:(fun () ->
      require_regular initial;
      write_bytes fd contents;
      Option.iter permissions ~f:(fun (metadata : Metadata.t) ->
        in_native_thread fd "preserve workbench file permissions" (fun descriptor ->
          set_permissions descriptor metadata.mode metadata.owner metadata.group));
      check_metadata fd;
      io (fun () -> Low.fsync fd);
      let staged = stat_fd fd in
      require_regular staged;
      let binding = Metadata.of_stat staged in
      Option.iter permissions ~f:(fun metadata ->
        if
          not
            (Int.equal binding.mode metadata.mode
             && Int64.equal binding.owner metadata.owner
             && Int64.equal binding.group metadata.group)
        then raise (Refused Unsupported_permissions));
      publish temporary binding)
;;

let reobserve t ~sw parent member name ~binding ~contents =
  let result = read_file t ~sw parent member name in
  if not (Metadata.equal result.metadata binding && String.equal result.contents contents)
  then raise (Refused Changed);
  result
;;

let verify_candidate parent name binding =
  let current = stat_entry parent.fd name in
  require_regular current;
  if not (Metadata.equal (Metadata.of_stat current) binding) then raise (Refused Changed)
;;

let remove_empty_directory parent directory name =
  directory.verify ();
  io (fun () -> Low.unlink ~dir:true (Fd parent.fd) name)
;;

let private_staging ~sw parent ~mutation ~name f =
  let directory =
    Eio.Cancel.protect (fun () ->
      io (fun () -> Low.mkdir ~mode:0o700 (Fd parent.fd) name);
      child_directory ~sw parent name)
  in
  Exn.protect
    ~finally:(fun () ->
      if not mutation.committed
      then
        Eio.Cancel.protect (fun () ->
          try remove_empty_directory parent directory name with
          | Refused _ -> ()))
    ~f:(fun () ->
      if not (Int.equal (Low.perm (stat_fd directory.fd)) 0o700)
      then raise (Refused Unsupported_permissions);
      check_metadata directory.fd;
      f directory)
;;

let exchange_names staging temporary parent name =
  Fd.use_exn "retain workbench recovery directory" staging.fd (fun from_fd ->
    in_native_thread parent.fd "exchange workbench file and recovery names" (fun to_fd ->
      exchange from_fd temporary to_fd name))
;;

let recovery_member directories recovery_dir leaf =
  match Path.create (String.concat ~sep:"/" (directories @ [ recovery_dir; leaf ])) with
  | Ok member -> member
  | Error _ -> raise (Refused Invalid_member)
;;

let replace_at_boundary
      t
      ~expected
      ~contents
      ~exchange_allowed
      ~parent_sync_allowed
      ~before_rename
      ~after_rename
  =
  run t (fun ~sw ~root ~mutation ->
    validate_contents t contents;
    let member = Observation.member expected in
    let directories, name = split_member member in
    let parent = parent_for ~sw root directories in
    if
      not
        (exchange_allowed
         && in_native_thread parent.fd "check volume exchange capability" can_exchange)
    then raise (Refused Unsupported_filesystem);
    compare_expected t ~sw parent ~expected name;
    let recovery_dir = temporary_name () in
    let temporary = "previous" in
    let recovery = recovery_member directories recovery_dir temporary in
    private_staging ~sw parent ~mutation ~name:recovery_dir (fun staging ->
      with_staging
        ~temporary
        ~sw
        staging
        ~contents
        ~permissions:(Some expected.metadata)
        ~mutation
        (fun _ binding ->
           verify_candidate staging temporary binding;
           compare_expected t ~sw parent ~expected name;
           staging.verify ();
           before_rename ();
           Eio.Fiber.check ();
           Eio.Cancel.protect (fun () ->
             exchange_names staging temporary parent name;
             mutation.committed <- true;
             mutation.recovery <- Some recovery;
             after_rename ();
             sync_directory staging;
             if not parent_sync_allowed then raise (Refused Unavailable);
             sync_directory parent;
             let result = reobserve t ~sw parent member name ~binding ~contents in
             let displaced = read_file t ~sw staging recovery temporary in
             if not (Observation.same_backing displaced expected)
             then raise (Refused Changed);
             verify_candidate staging temporary displaced.metadata;
             staging.verify ();
             io (fun () -> Low.unlink ~dir:false (Fd staging.fd) temporary);
             mutation.recovery <- None;
             sync_directory staging;
             remove_empty_directory parent staging recovery_dir;
             sync_directory parent;
             result))))
;;

let replace t ~expected ~contents =
  replace_at_boundary
    t
    ~expected
    ~contents
    ~exchange_allowed:true
    ~parent_sync_allowed:true
    ~before_rename:ignore
    ~after_rename:ignore
;;

module For_testing = struct
  let replace_at_boundary = replace_at_boundary
  let observe_at_open = observe_at_open
end

let new_name name =
  let name = Name.to_string name in
  match Path.create name with
  | Ok member -> name, member
  | Error _ -> raise (Refused Invalid_member)
;;

let create_chatmd t name =
  run t (fun ~sw ~root ~mutation ->
    let name, member = new_name name in
    let contents = "<developer>\n\n</developer>\n" in
    validate_contents t contents;
    let parent = parent_for ~sw root [] in
    with_staging
      ~sw
      parent
      ~contents
      ~permissions:None
      ~mutation
      (fun temporary binding ->
         Eio.Cancel.protect (fun () ->
           if
             not
               (Metadata.equal
                  binding
                  (Metadata.of_stat (stat_entry parent.fd temporary)))
           then raise (Refused Changed);
           publish_exclusive parent temporary name;
           mutation.committed <- true;
           sync_directory parent;
           reobserve t ~sw parent member name ~binding ~contents)))
;;

let rename_chatmd t ~expected target =
  run t (fun ~sw ~root ~mutation ->
    let name, member = new_name target in
    let directories, original = split_member (Observation.member expected) in
    if (not (List.is_empty directories)) || Result.is_error (Name.create original)
    then raise (Refused Invalid_member);
    if String.equal original name then raise (Refused Exists);
    let parent = parent_for ~sw root [] in
    compare_expected t ~sw parent ~expected original;
    Eio.Cancel.protect (fun () ->
      publish_exclusive parent original name;
      mutation.committed <- true;
      sync_directory parent;
      reobserve
        t
        ~sw
        parent
        member
        name
        ~binding:expected.metadata
        ~contents:expected.contents))
;;
