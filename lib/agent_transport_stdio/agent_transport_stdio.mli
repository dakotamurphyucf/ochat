(** Stdio server, daemon gateway and child client.
    For client-only linkage use [ochat.agent_transport_stdio_client]. The aliases
    below preserve the original client API and type identities. *)

module Client = Agent_transport_stdio_client.Client
module Gateway = Gateway
module Server = Server
