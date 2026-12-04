open! Core
module P = Agent_protocol
module Profile = Ochat_desktop_hosts.Runtime_profile
module Files = Private_storage
module Document = Document_schema.Document
module J = P.Json_codec

let invalid () = P.Error.invalid_request "Invalid Workbench checkpoint."

module Session = struct
  type origin =
    | Embedded of P.Id.Principal.t
    | Named of string
  [@@deriving equal]

  type t =
    { reference : P.Session_ref.t
    ; generation : int
    ; origin : origin
    }
  [@@deriving equal]

  let create reference ~generation ~origin =
    Option.some_if (generation >= 0) { reference; generation; origin }
  ;;

  let embedded reference ~generation ~principal =
    create reference ~generation ~origin:(Embedded principal)
  ;;

  let fingerprint profile =
    let open Result.Let_syntax in
    let%bind json = Profile.to_json profile in
    let%map canonical = J.canonical_string json in
    Digestif.SHA256.(
      to_hex (digest_string ("ochat.desktop.route.profile.v1\000" ^ canonical)))
  ;;

  let profile_server_matches reference profile =
    P.Id.Server.equal
      (Profile.authority profile).server
      (P.Session_ref.server_id reference)
  ;;

  let named reference ~generation ~profile =
    if not (profile_server_matches reference profile)
    then None
    else
      Option.bind
        (Result.ok (fingerprint profile))
        ~f:(fun digest -> create reference ~generation ~origin:(Named digest))
  ;;

  let reference t = t.reference
  let generation t = t.generation

  let embedded_principal t =
    match t.origin with
    | Embedded principal -> Some principal
    | Named _ -> None
  ;;

  let matches_profile t profile =
    match t.origin with
    | Embedded _ -> false
    | Named expected ->
      profile_server_matches t.reference profile
      && Option.exists (Result.ok (fingerprint profile)) ~f:(String.equal expected)
  ;;

  let matches_embedded t ~server_id ~principal =
    match t.origin with
    | Named _ -> false
    | Embedded expected ->
      P.Id.Server.equal (P.Session_ref.server_id t.reference) server_id
      && P.Id.Principal.equal expected principal
  ;;

  let to_json t =
    let origin =
      match t.origin with
      | Embedded principal -> "embedded", P.Id.Principal.to_json principal
      | Named digest -> "named", `String digest
    in
    let kind, identity = origin in
    `Object
      [ "reference", P.Session_ref.to_json t.reference
      ; "generation", `Number (Int.to_string t.generation)
      ; "origin", `String kind
      ; "identity", identity
      ]
  ;;

  let of_json json =
    let open Result.Let_syntax in
    let%bind fields = J.fields json in
    let%bind () =
      J.check_allowed_fields
        fields
        ~allowed:[ "reference"; "generation"; "origin"; "identity" ]
    in
    let%bind reference = J.required_as fields "reference" P.Session_ref.of_json in
    let%bind generation =
      J.required_as fields "generation" (J.bounded_int ~min:0 ~max:Int.max_value)
    in
    let%bind kind = J.required_as fields "origin" J.string in
    let%bind identity = J.required fields "identity" in
    let%map origin =
      match kind with
      | "embedded" ->
        Result.map (P.Id.Principal.of_json identity) ~f:(fun id -> Embedded id)
      | "named" ->
        let%bind digest = J.string identity in
        if
          String.length digest = 64
          && String.for_all digest ~f:(function
            | '0' .. '9' | 'a' .. 'f' -> true
            | _ -> false)
        then Ok (Named digest)
        else Error (invalid ())
      | _ -> Error (invalid ())
    in
    { reference; generation; origin }
  ;;
end

type t =
  | Sessions
  | Runtime_hosts
  | Studio of Session.t option
  | Conversation of Session.t
[@@deriving equal]

let kind = "ochat.desktop.workbench_route"
let max_bytes = 2048

let limits =
  Document_schema.Limits.create ~max_bytes ~max_depth:8 ~max_fields:24 ~max_nodes:32
  |> Result.map_error ~f:(fun _ -> "Invalid Workbench checkpoint limits")
  |> Result.ok_or_failwith
;;

let document route =
  let tag, fields =
    match route with
    | Sessions -> "sessions", []
    | Runtime_hosts -> "runtime_hosts", []
    | Studio None -> "studio", []
    | Studio (Some session) -> "studio", [ "origin", Session.to_json session ]
    | Conversation session -> "conversation", [ "session", Session.to_json session ]
  in
  let payload = `Object (("route", `String tag) :: fields) in
  Document.create ~limits ~kind ~version:1 ~payload
;;

let decode bytes =
  let open Result.Let_syntax in
  let%bind doc =
    Document.decode ~limits (Bytes.to_string bytes)
    |> Result.map_error ~f:(fun _ -> invalid ())
  in
  if
    (not (String.equal (Document.kind doc) kind))
    || Document.version doc <> 1
    || not (List.is_empty (Document.required_semantics doc))
  then Error (invalid ())
  else (
    let%bind fields = J.fields (Document.payload doc) in
    let%bind tag = J.required_as fields "route" J.string in
    match tag with
    | "sessions" | "runtime_hosts" ->
      let%map () = J.check_allowed_fields fields ~allowed:[ "route" ] in
      if String.equal tag "sessions" then Sessions else Runtime_hosts
    | "studio" ->
      let%bind () = J.check_allowed_fields fields ~allowed:[ "route"; "origin" ] in
      let%map origin = J.optional_as fields "origin" Session.of_json in
      Studio origin
    | "conversation" ->
      let%bind () = J.check_allowed_fields fields ~allowed:[ "route"; "session" ] in
      let%map session = J.required_as fields "session" Session.of_json in
      Conversation session
    | _ -> Error (invalid ()))
;;

let with_file ~env ~home ~mode f =
  let open Option.Let_syntax in
  let%bind home = Option.filter home ~f:Filename.is_absolute in
  Eio.Switch.run (fun sw ->
    let%bind components =
      List.map [ ".ochat"; "desktop" ] ~f:Files.Name.create |> Result.all |> Result.ok
    in
    let%bind directory =
      Files.Directory.open_or_create
        ~sw
        ~anchor:Eio.Path.(Eio.Stdenv.fs env / home)
        ~components
      |> Result.ok
    in
    let%bind file = Files.Name.create "workbench-route.json" |> Result.ok in
    let%bind lock = Files.Name.create "workbench-route.lock" |> Result.ok in
    let%bind _lease = Files.Lock.acquire directory lock ~sw ~mode |> Result.ok in
    f directory file)
;;

let load ~env ~home =
  with_file ~env ~home ~mode:Shared (fun directory file ->
    Option.bind
      (Result.ok (Files.Directory.read_bounded directory file ~max_bytes))
      ~f:(fun bytes -> Result.ok (decode bytes)))
  |> Option.value ~default:Sessions
;;

let save route ~env ~home =
  Option.is_some
    (with_file ~env ~home ~mode:Exclusive (fun directory file ->
       let open Option.Let_syntax in
       let%bind document = Result.ok (document route) in
       let bytes = Bytes.of_string (Document.to_string document) in
       Files.Directory.replace_metadata directory file bytes |> Result.ok))
;;

type restoration =
  | Sessions_route
  | Runtime_hosts_route
  | Studio_route of Session.t option
  | Saved_history of Session.t * P.Public.Snapshot.t
  | Recover_session of Session.t

let restore t ~env ~home =
  match t with
  | Sessions -> Sessions_route
  | Runtime_hosts -> Runtime_hosts_route
  | Studio origin -> Studio_route origin
  | Conversation target ->
    let snapshot =
      let open Option.Let_syntax in
      let%bind home = home in
      let%bind principal = Session.embedded_principal target in
      Eio.Time.with_timeout (Eio.Stdenv.clock env) 2. (fun () ->
        Local_host.read_retained_history
          ~env
          ~home
          ~reference:(Session.reference target)
          ~principal
          ~generation:(Session.generation target)
        |> Result.map_error ~f:(fun _ -> `Unavailable))
      |> Result.ok
    in
    (match snapshot with
     | Some snapshot -> Saved_history (target, snapshot)
     | None -> Recover_session target)
;;
