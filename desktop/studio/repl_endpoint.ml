open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_repl_wire
module Developer = Protocol.Developer_common
module Connection = Agent_client.Connection
module Client = Agent_client.Developer_repl_connection

type t =
  { connection : Connection.t
  ; initialization : Protocol.Initialize.Response.t
  ; client : Client.t
  ; authoring : Agent_client.Authoring.t
  ; developer_limits : Developer.Limits.t
  }

let initialized connection =
  Connection.initialization connection
  |> Result.of_option
       ~error:
         (Protocol.Error.create
            Invalid_state
            ~message:"REPL requires an initialized Developer endpoint"
            ~retryable:false
            ())
;;

let has_repl_grant (initialization : Protocol.Initialize.Response.t) =
  Protocol.Principal.has_scope initialization.principal Developer_repl
;;

let current t =
  Option.exists (Connection.initialization t.connection) ~f:(phys_equal t.initialization)
;;

let create connection =
  let open Result.Let_syntax in
  let%bind initialization = initialized connection in
  let%bind client = Client.create connection in
  let%bind authoring = Agent_client.Authoring.create connection in
  let%bind developer = Connection.developer_capabilities connection in
  let endpoint =
    { connection
    ; initialization
    ; client
    ; authoring
    ; developer_limits = Developer.Capabilities.limits developer
    }
  in
  if current endpoint
  then Ok endpoint
  else
    Error
      (Protocol.Error.create
         Lease_stale
         ~message:"Developer initialization changed during admission"
         ~retryable:false
         ())
;;

let same_origin t (other : Protocol.Initialize.Response.t) =
  let original = t.initialization in
  Protocol.Id.Server.equal original.server_id other.server_id
  && Protocol.Id.Principal.equal original.principal.id other.principal.id
  && String.equal
       original.principal.authentication_kind
       other.principal.authentication_kind
;;

let key () =
  Protocol.Id.Transaction.create ()
  |> Protocol.Id.Transaction.to_string
  |> Protocol.Idempotency_key.of_string
;;

let authorize_instance t view =
  let open Result.Let_syntax in
  let%bind key = key () in
  let%map _ =
    Wire.Lookup.create ~instance:(Wire.View.instance view) ~key |> Client.observe t.client
  in
  ()
;;

let verify_revision t ~view ~revision =
  let open Result.Let_syntax in
  let limits = Wire.Capabilities.limits (Client.capabilities t.client) in
  let%bind request =
    Wire.Completion_request.create
      ~limits
      ~instance:(Wire.View.instance view)
      ~epoch:(Wire.View.epoch view)
      ~expected_revision:revision
      ~path:[]
      ~prefix:""
      ~limit:1
  in
  let%map _ = Client.complete t.client request in
  ()
;;
