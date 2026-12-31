(** HTTP listener and client.
    For client-only linkage use [ochat.agent_transport_http_client]. The aliases
    below preserve the original client API and type identities. *)

module Client = Agent_transport_http_client.Client
module Client_lifetime = Agent_transport_http_client.Client_lifetime
module Request_contract = Request_contract
module Rpc_body = Rpc_body
module Server = Server
