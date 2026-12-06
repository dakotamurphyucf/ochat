open! Core
module Storage = Private_storage
module Directory = Storage.Directory
module Index = Draft_checkpoint_index

module Key = struct
  type t = string [@@deriving equal]

  let conversation ~identity = Index.digest ("conversation-v1\000" ^ identity)
  let studio ~identity = Index.digest ("studio-v1\000" ^ identity)
end

type revision = string [@@deriving equal]

type pointer =
  { bank : bool
  ; generation : string
  }
[@@deriving equal]

type review = pointer option [@@deriving equal]

type error =
  | Unavailable
  | Busy
  | Corrupt
  | Limit
  | Changed
  | Durability_unknown
[@@deriving equal, sexp_of]

type change =
  | Keep of
      { key : Key.t
      ; previous : revision option
      ; contents : string
      }
  | Discard of
      { key : Key.t
      ; previous : revision option
      }

type t =
  { env : Eio_unix.Stdenv.base
  ; home : string option
  }

let create ~env ~home = { env; home }

let storage_error e =
  match Storage.Error.publication e with
  | Some Published_durability_unknown -> Durability_unknown
  | None | Some Not_published ->
    (match Storage.Error.code e with
     | Busy -> Busy
     | Corrupt | Invalid_name -> Corrupt
     | Too_large -> Limit
     | Missing | Exists | Denied | Unavailable | Unsupported_filesystem | Closed ->
       Unavailable)
;;

let checked result = Result.map_error result ~f:storage_error
let name s = Storage.Name.create s |> Result.ok |> Option.value_exn
let head = name "current"
let lease_name = name "drafts.lock"
let fence = name "durability-fence-absent"
let staging = name "staged-write"
let manifest_name bank = name (if bank then "index-b" else "index-a")
let slot_name slot = name (sprintf "body-%02d" slot)

let current_revision index key =
  Option.map (Index.find index key) ~f:(fun e -> e.revision)
;;

let with_lease t ~mode f =
  let open Result.Let_syntax in
  match t.home with
  | Some home when Filename.is_absolute home ->
    Eio.Switch.run (fun sw ->
      let%bind dir =
        Directory.open_or_create
          ~sw
          ~anchor:Eio.Path.(Eio.Stdenv.fs t.env / home)
          ~components:(List.map [ ".ochat"; "desktop"; "private-drafts" ] ~f:name)
        |> checked
      in
      let%bind _ = Storage.Lock.acquire dir lease_name ~sw ~mode |> checked in
      f dir)
  | _ -> Error Unavailable
;;

let missing e = Storage.Error.equal_code (Storage.Error.code e) Missing
let encode_pointer p = Bytes.of_string ((if p.bank then "b:" else "a:") ^ p.generation)

let load dir =
  let open Result.Let_syntax in
  match Directory.read_bounded dir head ~max_bytes:66 with
  | Error e when missing e -> Ok (None, [])
  | Error e -> Error (storage_error e)
  | Ok bytes ->
    let%bind pointer =
      match String.lsplit2 (Bytes.to_string bytes) ~on:':' with
      | Some ((("a" | "b") as bank), generation) when Index.is_digest generation ->
        Ok { bank = String.equal bank "b"; generation }
      | _ -> Error Corrupt
    in
    let%bind bytes =
      Directory.read_bounded dir (manifest_name pointer.bank) ~max_bytes:16384 |> checked
    in
    let%map index = Index.decode bytes |> Result.of_option ~error:Corrupt in
    Some pointer, index
;;

let review t = with_lease t ~mode:Shared (fun dir -> Result.map (load dir) ~f:fst)

let observe t key =
  with_lease t ~mode:Shared (fun dir ->
    Result.map (load dir) ~f:(fun (_, index) -> current_revision index key))
;;

let read t key revision =
  with_lease t ~mode:Shared (fun dir ->
    let open Result.Let_syntax in
    let%bind _, index = load dir in
    match Index.find index key with
    | Some e when equal_revision revision e.revision ->
      let%bind bytes =
        Directory.read_bounded dir (slot_name e.slot) ~max_bytes:Directory.maximum_bytes
        |> checked
      in
      let body = Bytes.to_string bytes in
      if String.equal (Index.digest body) e.digest then Ok body else Error Corrupt
    | None | Some _ -> Error Changed)
;;

let remove dir file =
  match Directory.delete dir file with
  | Error e when missing e -> Ok ()
  | result -> checked result
;;

let key_of_change = function
  | Keep r -> r.key
  | Discard r -> r.key
;;

let prepare index changes =
  let key = key_of_change in
  let matches change =
    let current = current_revision index (key change) in
    match change with
    | Discard _ when Option.is_none current -> true
    | Discard r -> Option.equal equal_revision r.previous current
    | Keep r -> Option.equal equal_revision r.previous current
  in
  let retained =
    List.filter index ~f:(fun (e : Index.entry) ->
      not (List.exists changes ~f:(fun c -> Key.equal e.key (key c))))
  in
  let writes =
    List.filter_map changes ~f:(function
      | Keep r -> Some (r.key, r.contents)
      | Discard _ -> None)
  in
  if List.contains_dup changes ~compare:(fun a b -> String.compare (key a) (key b))
  then Error Changed
  else if not (List.for_all changes ~f:matches)
  then Error Changed
  else if
    List.length retained + List.length writes > Index.capacity
    || List.exists writes ~f:(fun (_, s) -> String.length s > Directory.maximum_bytes)
  then Error Limit
  else (
    let free =
      List.init Index.slots ~f:Fn.id
      |> List.filter ~f:(fun slot ->
        not (List.exists index ~f:(fun (e : Index.entry) -> Int.equal slot e.slot)))
    in
    let staged =
      List.map2_exn
        writes
        (List.take free (List.length writes))
        ~f:(fun (key, body) slot ->
          let revision = Index.digest (Mirage_crypto_rng.generate 32) in
          { Index.key; slot; revision; digest = Index.digest body }, body)
    in
    Ok (List.map staged ~f:fst @ retained, staged))
;;

let write_immutable ~create dir file bytes =
  let open Result.Let_syntax in
  let%bind () = remove dir file in
  create dir file bytes |> checked
;;

let create_staged dir = Directory.create_immutable_staged dir ~staging
let publish_staged dir = Directory.replace_metadata_staged dir ~staging

let collect dir ~bank index =
  let open Result.Let_syntax in
  let slots = List.init Index.slots ~f:Fn.id in
  let%bind () =
    List.fold_result slots ~init:() ~f:(fun () slot ->
      if List.exists index ~f:(fun (e : Index.entry) -> Int.equal slot e.slot)
      then Ok ()
      else remove dir (slot_name slot))
  in
  remove dir (manifest_name (not bank))
;;

let apply_with ?(create = create_staged) ~publish ?review t changes ~still_current =
  let open Result.Let_syntax in
  let admitted () = if still_current () then Ok () else Error Changed in
  let%bind () = admitted () in
  if List.is_empty changes
  then (
    match review with
    | None -> Ok ()
    | Some expected ->
      with_lease t ~mode:Shared (fun dir ->
        let%bind actual, _ = load dir in
        if equal_review expected actual then admitted () else Error Changed))
  else if List.length changes > 2 * Index.capacity
  then Error Limit
  else
    with_lease t ~mode:Exclusive (fun dir ->
      (* Stabilize a previous interrupted head publication before reusing any slot. *)
      let%bind () = Directory.confirm_absent dir fence |> checked in
      let%bind current, index = load dir in
      let%bind () =
        match review with
        | Some observed when equal_review observed current -> Ok ()
        | None
          when List.for_all changes ~f:(function
                 | Discard _ -> true
                 | Keep _ -> false) -> Ok ()
        | _ -> Error Changed
      in
      let%bind next, staged = prepare index changes in
      (* A terminated writer may have left its one reserved, unindexed file. *)
      let%bind () = remove dir staging in
      let bank = Option.value_map current ~default:false ~f:(fun p -> not p.bank) in
      let stage () =
        let%bind () =
          List.fold_result staged ~init:() ~f:(fun () ((entry : Index.entry), body) ->
            write_immutable ~create dir (slot_name entry.slot) (Bytes.of_string body))
        in
        let%bind () =
          write_immutable ~create dir (manifest_name bank) (Index.encode next)
        in
        admitted ()
      in
      let%bind () =
        match stage () with
        | Ok () -> Ok ()
        | Error reason ->
          (* The head was never changed. Erase only slots outside its index.
           A failed cleanup remains bounded and is retried on the next edit. *)
          let%bind () = collect dir ~bank:(not bank) index in
          Error reason
      in
      let pointer = { bank; generation = Index.digest (Mirage_crypto_rng.generate 32) } in
      let%bind () =
        match publish dir head (encode_pointer pointer) with
        | Ok () -> Ok ()
        | Error e
          when Option.equal
                 Storage.Error.equal_publication
                 (Storage.Error.publication e)
                 (Some Published_durability_unknown) ->
          (* Visibility after rename alone is insufficient. Under the same lease,
             sync the directory and verify the exact head and manifest before ACK. *)
          (match Directory.confirm_absent dir fence with
           | Error _ -> Error Durability_unknown
           | Ok () ->
             (match load dir with
              | Ok (Some observed, entries)
                when equal_pointer observed pointer
                     && Bytes.equal (Index.encode entries) (Index.encode next) -> Ok ()
              | _ -> Error Durability_unknown))
        | Error e ->
          let%bind () = collect dir ~bank:(not bank) index in
          Error (storage_error e)
      in
      (* Old payloads can be removed only after the new reference is durable. *)
      let%bind () = collect dir ~bank next in
      admitted ())
;;

let apply ?review t changes ~still_current =
  apply_with ~publish:publish_staged ?review t changes ~still_current
;;

module For_testing = struct
  exception Staging_interrupted

  let apply_with_publication_fault ~review t changes ~still_current ~fault =
    let publish dir name contents =
      Directory.For_testing.write_staged_with_fault
        dir
        ~staging
        name
        contents
        ~replace:true
        ~fault:(`Publication fault)
    in
    apply_with ~publish ~review t changes ~still_current
  ;;

  let apply_with_abandoned_staging ~review t changes ~target =
    let abandon ~replace dir name bytes =
      match
        Directory.For_testing.write_staged_with_fault
          dir
          ~staging
          name
          bytes
          ~replace
          ~fault:`Abandon_stage
      with
      | Error e
        when Storage.Error.equal_code (Storage.Error.code e) Unavailable
             && Option.equal
                  Storage.Error.equal_publication
                  (Storage.Error.publication e)
                  (Some Not_published) -> raise Staging_interrupted
      | result -> result
    in
    let create, publish =
      match target with
      | `Body -> abandon ~replace:false, publish_staged
      | `Head -> create_staged, abandon ~replace:true
    in
    apply_with ~create ~publish ~review t changes ~still_current:(fun () -> true)
  ;;
end
