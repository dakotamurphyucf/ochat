open! Core
module P = Agent_protocol
module Connection = Agent_client.Connection
module Hosts = Desktop_hosts
module Profile = Hosts.Profile
module Runtime = Ochat_desktop_session.Session_runtime

type t =
  | Local of Local_host.t * (unit -> bool)
  | Named of Hosts.verified

let selected ~hosts ~local ~selected_local =
  match Hosts.selection hosts with
  | This_mac ->
    Option.map selected_local ~f:(fun host ->
      Local
        ( host
        , fun () ->
            (match Hosts.selection hosts with
             | This_mac -> true
             | Named _ -> false)
            && Option.exists (local ()) ~f:(phys_equal host) ))
  | Named _ -> Option.map (Hosts.verified hosts) ~f:(fun verified -> Named verified)
;;

let current = function
  | Local (_, current) -> current ()
  | Named verified -> Hosts.verified_current verified
;;

let equal a b =
  match a, b with
  | Local (a, _), Local (b, _) -> phys_equal a b
  | Named a, Named b ->
    Hosts.verified_current a
    && Hosts.verified_current b
    && phys_equal (Hosts.verified_profile a) (Hosts.verified_profile b)
  | Local _, Named _ | Named _, Local _ -> false
;;

let authority = function
  | Local (host, _) ->
    let authority = Runtime.authority (Local_host.runtime host) in
    Profile.Authority.of_identity
      ~server:(Runtime.Authority.server_id authority)
      ~principal:(Runtime.Authority.principal authority)
  | Named verified -> Profile.authority (Hosts.verified_profile verified)
;;

let name = function
  | Local _ -> "This Mac"
  | Named verified -> Profile.name (Hosts.verified_profile verified)
;;

let local = function
  | Local _ -> true
  | Named _ -> false
;;

let denied message = P.Error.create Permission_denied ~message ~retryable:false ()

let validate = function
  | Local (_, current) ->
    if current () then Ok () else Error (denied "The selected runtime changed.")
  | Named verified -> Hosts.validate_verified verified
;;

let connect t ~sw =
  match t with
  | Local (host, _) ->
    Runtime.connect_provider (Local_host.runtime host)
    |> Result.map_error ~f:(function Unavailable error | Authority_changed error -> error)
  | Named verified ->
    (match
       Hosts.connect_verified
         verified
         ~sw
         ~notification_capacity:8
         ~features:[ P.Provider_operator.observed_feature ]
         ()
     with
     | Ok (Verified { connection; initialized }) -> Ok (connection, initialized)
     | Ok (Mismatch _) -> Error (denied "The selected runtime identity changed.")
     | Error _ as error -> error)
;;

let with_client t ~f =
  Eio.Switch.run (fun sw ->
    let open Result.Let_syntax in
    let%bind () = validate t in
    let%bind connection, initialized = connect t ~sw in
    Exn.protect
      ~finally:(fun () -> Eio.Cancel.protect (fun () -> Connection.close connection))
      ~f:(fun () ->
        let%bind () = validate t in
        if not (P.Principal.has_scope initialized.principal Provider_view)
        then Error (denied "This account cannot view provider status.")
        else if
          not
            (List.mem
               initialized.enabled_features
               P.Provider_operator.observed_feature
               ~equal:String.equal)
        then
          Error
            (P.Error.create
               Incompatible_protocol
               ~message:"Update this runtime to manage provider access."
               ~retryable:false
               ())
        else f connection initialized))
;;
