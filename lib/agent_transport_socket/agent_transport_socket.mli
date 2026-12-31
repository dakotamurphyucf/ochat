(** Unix socket listener, peer authentication and client.
    For client-only linkage use [ochat.agent_transport_socket_client]. The aliases
    below preserve the original client API and type identities. *)

module Client = Agent_transport_socket_client.Client
module Peer_credentials = Peer_credentials
module Server = Server
