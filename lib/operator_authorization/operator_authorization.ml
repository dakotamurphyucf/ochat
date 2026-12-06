open! Core

module Durable_local_host = struct
  type t = unit ref

  let create () = ref ()
end

module Local_recovery_host = struct
  type t =
    | Transient
    | Durable of Durable_local_host.t
end

type t =
  { principal : Agent_protocol.Principal.t
  ; origin : int
  ; durable_local : (Durable_local_host.t * Agent_protocol.Id.Server.t) option
  ; recovery_credential : Chatml_source.Digest.t option
  ; is_current : unit -> bool
  }

let principal t = t.principal
let is_current t = t.is_current ()

(* Process-local identities only discriminate cursor bindings. Each actor still
   checks its own original authentication and any intervening restrictions. *)
let next_origin = Atomic.make 0

let rec fresh_origin () =
  let current = Atomic.get next_origin in
  if current = Int.max_value then failwith "authentication origin space exhausted";
  if Atomic.compare_and_set next_origin current (current + 1)
  then current
  else fresh_origin ()
;;

let origin t = t.origin

let guarded ~principal ~is_current =
  { principal
  ; origin = fresh_origin ()
  ; durable_local = None
  ; recovery_credential = None
  ; is_current
  }
;;

let durable_local ~host ~server_id ~principal ~is_current =
  { (guarded ~principal ~is_current) with durable_local = Some (host, server_id) }
;;

let is_durable_local t = Option.is_some t.durable_local

let current_durable_local t ~host ~server_id =
  is_current t
  && Option.exists t.durable_local ~f:(fun (actual, server) ->
    phys_equal actual host && Agent_protocol.Id.Server.equal server server_id)
;;

let restrict ?(original_first = false) t ~is_current:allowed =
  let is_current =
    if original_first
    then fun () -> t.is_current () && allowed ()
    else fun () -> allowed () && t.is_current ()
  in
  { t with is_current }
;;

let trusted_local principal = guarded ~principal ~is_current:(fun () -> true)
let nonexpiring_static principal = guarded ~principal ~is_current:(fun () -> true)
let recovery_credential t = if is_current t then t.recovery_credential else None

let with_recovery_credential t evidence =
  let fingerprint =
    `Array [ `String "ochat.authoring.recovery-credential.v1"; evidence ]
    |> Jsonaf.to_string
    |> Chatml_source.Digest.of_contents ~checkpoint:Fn.ignore
  in
  { t with recovery_credential = Some fingerprint }
;;

let static_bearer ~principal ~token_digest ~expires_at =
  let evidence =
    `Array
      [ `String "static_bearer"
      ; `String (Base64.encode_exn token_digest)
      ; Agent_protocol.Principal.to_json principal
      ; Option.value_map expires_at ~default:`Null ~f:Agent_protocol.Timestamp.to_json
      ]
  in
  with_recovery_credential (nonexpiring_static principal) evidence
;;

let unix_peer ~principal ~uid ~gid =
  let evidence =
    `Array
      [ `String "unix_peer"
      ; Agent_protocol.Id.Principal.to_json principal.Agent_protocol.Principal.id
      ; Agent_protocol.Scope.set_to_json principal.scopes
      ; `Number (Int.to_string uid)
      ; `Number (Int.to_string gid)
      ]
  in
  with_recovery_credential (trusted_local principal) evidence
;;

let bounded ~principal ~now ~expires_at =
  let is_current () = Agent_protocol.Timestamp.compare (now ()) expires_at < 0 in
  if is_current ()
  then Ok (guarded ~principal ~is_current)
  else
    Error
      (Agent_protocol.Error.create
         Unauthenticated
         ~message:"original authentication expired"
         ~retryable:false
         ())
;;
