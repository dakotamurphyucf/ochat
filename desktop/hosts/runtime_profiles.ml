open! Core
module P = Agent_protocol
module Files = Private_storage
module Document = Document_schema.Document

type t = { home : string }

let error code ~retryable message = P.Error.create code ~message ~retryable ()

let create ~home =
  match home with
  | Some home when Filename.is_absolute home -> Ok { home }
  | None | Some _ ->
    Error (error Persistence_error ~retryable:false "saved profiles require a local home")
;;

let storage_error failure =
  match Files.Error.publication failure with
  | Some Published_durability_unknown ->
    error
      Interrupted
      ~retryable:false
      "could not verify that the profile update was saved"
  | Some Not_published | None ->
    (match Files.Error.code failure with
     | Busy -> error Store_locked ~retryable:true "saved profiles are being updated"
     | _ -> error Persistence_error ~retryable:false "saved profiles are unavailable")
;;

let invalid_document () =
  error
    Persistence_error
    ~retryable:false
    "the saved runtime profiles document is invalid"
;;

let kind = "ochat.desktop.runtime_hosts"
let max_bytes = 64 * 1024
let limits = Document_schema.Limits.default
let name label = Files.Name.create label |> Result.map_error ~f:storage_error

let with_directory t ~env f =
  Eio.Switch.run (fun sw ->
    let open Result.Let_syntax in
    let%bind components = List.map [ ".ochat"; "desktop" ] ~f:name |> Result.all in
    let%bind directory =
      Files.Directory.open_or_create
        ~sw
        ~anchor:Eio.Path.(Eio.Stdenv.fs env / t.home)
        ~components
      |> Result.map_error ~f:storage_error
    in
    f directory sw)
;;

let decode t bytes =
  let open Result.Let_syntax in
  let%bind document =
    Document.decode ~limits (Bytes.to_string bytes)
    |> Result.map_error ~f:(fun _ -> invalid_document ())
  in
  if
    (not
       (String.equal (Document.kind document) kind
        && Int.equal (Document.version document) 1))
    || not (List.is_empty (Document.required_semantics document))
  then Error (invalid_document ())
  else
    let module J = P.Json_codec in
    let%bind fields = J.fields (Document.payload document) in
    let%bind profiles =
      J.required_as
        fields
        "profiles"
        (J.list (Runtime_profile.of_json ~home:(Some t.home)))
    in
    let names = List.map profiles ~f:Runtime_profile.name in
    if List.contains_dup names ~compare:String.compare
    then Error (invalid_document ())
    else Ok profiles
;;

let read t directory file =
  match Files.Directory.read_bounded directory file ~max_bytes with
  | Ok bytes -> decode t bytes
  | Error failure when Files.Error.equal_code (Files.Error.code failure) Missing -> Ok []
  | Error failure -> Error (storage_error failure)
;;

let with_profile_file t ~env f =
  with_directory t ~env (fun directory sw ->
    let%bind.Result file = name "runtime-hosts.json" in
    f directory file sw)
;;

let superseded () = error Interrupted ~retryable:false "the selected runtime changed"

let acquire_lease directory lock ~env ~sw ~mode ?still_current () =
  let acquire () = Files.Lock.acquire directory lock ~sw ~mode in
  match still_current with
  | None -> acquire () |> Result.map_error ~f:storage_error
  | Some still_current ->
    let clock = Eio.Stdenv.mono_clock env in
    (* Each wait follows a failed nonblocking acquisition. The writer can
       back off for up to half a second before reading or admitting any rows. *)
    let rec attempt delays =
      if not (still_current ())
      then Error (superseded ())
      else (
        match acquire (), delays with
        | Error failure, delay :: remaining
          when Files.Error.equal_code (Files.Error.code failure) Busy ->
          Eio.Time.Mono.sleep clock delay;
          attempt remaining
        | result, _ -> Result.map_error result ~f:storage_error)
    in
    attempt [ 0.025; 0.050; 0.100; 0.125; 0.200 ]
;;

let with_lock t ~env ~mode ?still_current f =
  with_profile_file t ~env (fun directory file sw ->
    let open Result.Let_syntax in
    let%bind lock = name "runtime-hosts.lock" in
    let%bind _lease = acquire_lease directory lock ~env ~sw ~mode ?still_current () in
    let%bind profiles = read t directory file in
    f directory file profiles)
;;

let with_snapshot t ~env f =
  with_lock t ~env ~mode:Shared (fun _directory _file profiles -> Ok (f profiles))
;;

let load t ~env = with_snapshot t ~env Fn.id

type update =
  | Pair of
      { previous : Runtime_profile.t option
      ; paired : Runtime_profile.proposal
      }
  | Forget of Runtime_profile.t

let lookup profiles name =
  List.find profiles ~f:(fun profile -> String.equal (Runtime_profile.name profile) name)
;;

let changed () = error Conflict ~retryable:false "the saved runtime profile changed"

let check_current t ~env expected =
  with_lock t ~env ~mode:Shared (fun _directory _file profiles ->
    match lookup profiles (Runtime_profile.name expected) with
    | None -> Error (changed ())
    | Some current ->
      let%bind.Result same = Runtime_profile.same_approval current expected in
      if same then Ok () else Error (changed ()))
;;

let remove profiles previous =
  match lookup profiles (Runtime_profile.name previous) with
  | None -> Error (changed ())
  | Some current ->
    let%bind.Result matches = Runtime_profile.same_approval current previous in
    if matches
    then Ok (List.filter profiles ~f:(fun profile -> not (phys_equal profile current)))
    else Error (changed ())
;;

let apply profiles ~env = function
  | Forget previous -> Result.map (remove profiles previous) ~f:(fun all -> all, None)
  | Pair { previous; paired } ->
    let%bind.Result profiles =
      Option.value_map previous ~default:(Ok profiles) ~f:(remove profiles)
    in
    let paired = Runtime_profile.approve paired ~env in
    if Option.is_some (lookup profiles (Runtime_profile.name paired))
    then
      Error (error Conflict ~retryable:false "this runtime profile name is already used")
    else (
      let next =
        List.sort
          (paired :: profiles)
          ~compare:(Comparable.lift String.compare ~f:Runtime_profile.name)
      in
      Ok (next, Some paired))
;;

let encode profiles =
  let open Result.Let_syntax in
  let%bind entries = List.map profiles ~f:Runtime_profile.to_json |> Result.all in
  let%bind document =
    Document.create
      ~limits
      ~kind
      ~version:1
      ~payload:(`Object [ "profiles", `Array entries ])
    |> Result.map_error ~f:(fun _ -> invalid_document ())
  in
  let encoded = Document.to_string document in
  if String.length encoded <= max_bytes
  then Ok (Bytes.of_string encoded)
  else
    Error
      (error
         Resource_limit
         ~retryable:false
         "the saved profiles exceed their storage bound")
;;

type durability =
  | Durable
  | Unconfirmed

type publication =
  { paired : Runtime_profile.t option
  ; durability : durability
  }

type settlement =
  { profiles : Runtime_profile.t list
  ; result : (publication, P.Error.t) result
  }

let exact_readback planned observed =
  match List.zip planned observed with
  | Unequal_lengths -> Ok false
  | Ok pairs ->
    let%map.Result matches =
      List.map pairs ~f:(fun (left, right) -> Runtime_profile.same_approval left right)
      |> Result.all
    in
    List.for_all matches ~f:Fn.id
;;

let replace_and_read t directory file ~replace ~planned ~encoded ~paired =
  let result = replace directory file encoded in
  let open Result.Let_syntax in
  let%bind profiles = read t directory file in
  let%map exact = exact_readback planned profiles in
  let paired =
    Option.bind paired ~f:(fun profile -> lookup profiles (Runtime_profile.name profile))
  in
  let result =
    match result with
    | Ok () when exact -> Ok { paired; durability = Durable }
    | Error failure
      when exact
           &&
           match Files.Error.publication failure with
           | Some Published_durability_unknown -> true
           | _ -> false -> Ok { paired; durability = Unconfirmed }
    | Error failure -> Error (storage_error failure)
    | Ok () -> Error (changed ())
  in
  { profiles; result }
;;

let update_with t ~env ?still_current ~admit ~replace update =
  with_lock t ~env ~mode:Exclusive ?still_current (fun directory file profiles ->
    match apply profiles ~env update with
    | Error error -> Ok { profiles; result = Error error }
    | Ok (planned, paired) ->
      let%bind.Result encoded = encode planned in
      if not (admit ())
      then Error (superseded ())
      else
        (* The intentional operation has been admitted. Cancellation cannot
           separate publication from its exact locked readback. *)
        Eio.Cancel.protect (fun () ->
          replace_and_read t directory file ~replace ~planned ~encoded ~paired))
;;

let update t ~env ?still_current ~admit change =
  update_with
    t
    ~env
    ?still_current
    ~admit
    ~replace:Files.Directory.replace_metadata
    change
;;

module For_testing = struct
  let update t ~env ~admit ?fault ~after_native change =
    let replace directory file bytes =
      Files.Directory.For_testing.replace_with_fault
        directory
        file
        bytes
        ?fault
        ~after_native
        ()
    in
    update_with t ~env ~admit ~replace change
  ;;
end
