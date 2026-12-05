(** The host's private comparison issuer. Only a live, exclusive Session_store
    owner may load it. The key and unsalted comparison inputs stay host-local. *)
type t

val load_or_create
  :  env:Eio_unix.Stdenv.base
  -> root:Data_root.t
  -> (t, Store_error.t) result

val bind
  :  t
  -> server_id:Agent_protocol.Id.Server.t
  -> credential:Chatml_source.Digest.t
  -> configured_root:string
  -> directory:string
  -> Chatml_source.Digest.t
