open! Core
module P = Agent_protocol
module C = Agent_client

module Authority = struct
  type t =
    { server_id : P.Id.Server.t
    ; principal : P.Principal.t
    }

  let of_initialized (response : P.Initialize.Response.t) =
    { server_id = response.server_id; principal = response.principal }
  ;;

  let server_id t = t.server_id
  let principal t = t.principal
  let principal_id t = t.principal.id

  let matches t (response : P.Initialize.Response.t) =
    P.Id.Server.equal t.server_id response.server_id
    && P.Id.Principal.equal (principal_id t) response.principal.id
    && String.equal t.principal.authentication_kind response.principal.authentication_kind
  ;;
end

type t =
  { authority : Authority.t
  ; domain : Stdlib.Domain.id
  ; sw : Eio.Switch.t
  ; quitting : unit Eio.Promise.t
  ; verify : unit -> (unit, P.Error.t) result
  ; guarded_attachment : bool
  ; embedded : bool
  ; open_client :
      sw:Eio.Switch.t
      -> max_inbound_event_bytes:int option
      -> (C.Connection.t, P.Error.t) result
  ; select_retained : (P.Session_lifecycle.Expected.t -> (unit, P.Error.t) result) option
  }

let authority t = t.authority
let verify t = t.verify ()
let guarded_attachment t = t.guarded_attachment
let is_local t = t.embedded

let closing () =
  P.Error.create
    Interrupted
    ~message:"the application runtime is closing"
    ~retryable:false
    ()
;;

let with_clients
      ~authority
      ~verify
      ~guarded_attachment
      ~embedded
      ~open_client
      ~select_retained
      ~f
  =
  Eio.Switch.run (fun sw ->
    let quitting, quit = Eio.Promise.create () in
    let domain = Stdlib.Domain.self () in
    let t =
      { authority
      ; domain
      ; sw
      ; quitting
      ; verify
      ; guarded_attachment
      ; embedded
      ; open_client
      ; select_retained
      }
    in
    Exn.protect ~f:(fun () -> f t) ~finally:(fun () -> Eio.Promise.resolve quit ()))
;;

let with_embedded_clients host ~f =
  match C.Connection.initialization (Agent_server.Embedded.host_connection host) with
  | None ->
    Error
      (P.Error.create
         Internal_error
         ~message:"the embedded host has no initialized local authority"
         ~retryable:false
         ())
  | Some initialized ->
    with_clients
      ~authority:(Authority.of_initialized initialized)
      ~verify:(fun () -> Ok ())
      ~guarded_attachment:false
      ~embedded:true
      ~open_client:(fun ~sw:_ ~max_inbound_event_bytes:_ ->
        Agent_server.Embedded.connect_host host)
      ~select_retained:(Some (Agent_server.Embedded.select_session host))
      ~f
;;

let with_local ~sw ~env ?daemon_options ?local_policy options ~f =
  Agent_server.Embedded.with_local_host
    ~sw
    ~env
    ?daemon_options
    ?local_policy
    options
    ~f:(fun host -> with_embedded_clients host ~f)
;;

let with_local_catalog ~sw ~env ?daemon_options ?local_policy catalog ~f =
  Agent_server.Embedded.Local_catalog.with_host
    catalog
    ~sw
    ~env
    ?daemon_options
    ?local_policy
    ~f:(fun host -> with_embedded_clients host ~f)
    ()
;;

let with_borrowed ~authority ~connect ~f =
  with_clients
    ~authority
    ~verify:(fun () -> Ok ())
    ~guarded_attachment:false
    ~embedded:false
    ~open_client:(fun ~sw:_ ~max_inbound_event_bytes:_ -> connect ())
    ~select_retained:None
    ~f
;;

let with_borrowed_scoped ~authority ~verify ~connect ~f =
  with_clients
    ~authority
    ~verify
    ~guarded_attachment:true
    ~embedded:false
    ~open_client:connect
    ~select_retained:None
    ~f
;;

let check_domain t =
  if not (phys_equal t.domain (Stdlib.Domain.self ()))
  then invalid_arg "session runtime belongs to another Eio domain"
;;

let supervise t f =
  check_domain t;
  if Eio.Promise.is_resolved t.quitting
  then Error (closing ())
  else (
    Eio.Switch.check t.sw;
    Eio.Fiber.fork ~sw:t.sw (fun () -> f ~quitting:t.quitting);
    Ok ())
;;

type connection_failure =
  | Unavailable of P.Error.t
  | Authority_changed of P.Error.t

let connect_initialized
      t
      ~max_inbound_event_bytes
      ~reuse_initialized
      ~initialize
      ~validate
  =
  check_domain t;
  let classify_error (failure : P.Error.t) =
    match failure.code with
    | Permission_denied | Unauthenticated -> Authority_changed failure
    | _ -> Unavailable failure
  in
  let require_authority initialized =
    if Authority.matches t.authority initialized
    then Ok ()
    else
      Error
        (Authority_changed
           (P.Error.create
              Permission_denied
              ~message:"the initialized host or authenticated account changed"
              ~retryable:false
              ()))
  in
  let open Result.Let_syntax in
  let%bind connection =
    if Eio.Promise.is_resolved t.quitting
    then Error (Unavailable (closing ()))
    else
      Result.map_error (t.open_client ~sw:t.sw ~max_inbound_event_bytes) ~f:classify_error
  in
  let transferred = ref false in
  Exn.protect
    ~finally:(fun () ->
      if not !transferred
      then Eio.Cancel.protect (fun () -> C.Connection.close connection))
    ~f:(fun () ->
      let%bind initialized =
        match C.Connection.initialization connection with
        | Some initialized when reuse_initialized -> Ok initialized
        | existing ->
          let%bind () = Option.value_map existing ~default:(Ok ()) ~f:require_authority in
          let%bind _ = initialize connection |> Result.map_error ~f:classify_error in
          Result.of_option
            (C.Connection.initialization connection)
            ~error:(Unavailable (closing ()))
      in
      let%bind () = require_authority initialized in
      if Eio.Promise.is_resolved t.quitting
      then Error (Unavailable (closing ()))
      else (
        let%map () = validate initialized in
        transferred := true;
        connection, initialized))
;;

let connect_with_initializer
      ?(require_observed_attachment = false)
      t
      ~initialize
      ~max_inbound_event_bytes
  =
  let validate (initialized : P.Initialize.Response.t) =
    let incompatible message =
      Error
        (Unavailable (P.Error.create Incompatible_protocol ~message ~retryable:false ()))
    in
    if
      not
        (List.mem
           initialized.enabled_features
           P.History_budget.feature
           ~equal:String.equal)
    then incompatible "the host did not negotiate bounded session history"
    else if
      (t.guarded_attachment || require_observed_attachment)
      && not
           (List.mem
              initialized.enabled_features
              P.Session_lifecycle.Observed_attach.feature
              ~equal:String.equal)
    then incompatible "the host did not negotiate observed session attachment"
    else if
      Option.exists max_inbound_event_bytes ~f:(fun limit ->
        initialized.limits.max_event_bytes > limit)
    then incompatible "the initialized client exceeds the requested event byte ceiling"
    else Ok ()
  in
  connect_initialized
    t
    ~max_inbound_event_bytes
    ~reuse_initialized:true
    ~initialize:(fun connection ->
      initialize
        ?max_inbound_event_bytes
        connection
        ~implementation_name:"ochat-desktop"
        ~implementation_version:"dev")
    ~validate
;;

let connect ?(observed_attachment = false) t ~max_inbound_event_bytes =
  connect_with_initializer
    t
    ~require_observed_attachment:observed_attachment
    ~initialize:(C.Session_handle.initialize ~bounded_history:true ~observed_attachment)
    ~max_inbound_event_bytes
;;

let connect_with_features t ~features ~max_inbound_event_bytes =
  connect_with_initializer
    t
    ~initialize:(C.Session_handle.initialize_with_features ~features)
    ~max_inbound_event_bytes
;;

let authoring_features =
  [ P.Authoring.Features.core
  ; P.Authoring.Features.root_recovery
  ; P.Authoring.Features.semantic
  ; P.Authoring.Features.lexical
  ; P.Authoring.Features.assistance
  ; P.Authoring.Features.binding_navigation
  ; P.Authoring.Features.authored_type_at
  ; P.Authoring.Features.diagnostic_repairs
  ; P.Authoring.Features.configured_exports
  ]
;;

let connect_studio_services t ~features =
  connect_initialized
    t
    ~max_inbound_event_bytes:None
    ~reuse_initialized:false
    ~initialize:(fun connection ->
      C.Session_handle.initialize_with_features
        connection
        ~implementation_name:"ochat-desktop-studio"
        ~implementation_version:"dev"
        ~features)
    ~validate:(fun _ -> Ok ())
;;

let connect_studio t =
  let features =
    authoring_features
    @ [ P.Authoring.Features.root_recovery
      ; P.Authoring.Features.bundle
      ; P.Developer_common.Features.run
      ; P.Developer_common.Features.approvals
      ; P.Developer_common.Features.events
      ; P.Developer_repl_wire.Features.repl
      ; P.Developer_repl_wire.Features.events
      ; P.Developer_repl_wire.Features.close_observed_epoch
      ; P.Developer_trace_wire.Features.trace
      ]
  in
  connect_studio_services t ~features
;;

let connect_local_analysis t =
  if is_local t
  then connect_studio_services t ~features:authoring_features
  else
    Error
      (Authority_changed
         (P.Error.create
            Permission_denied
            ~message:"Local working-copy drafts are available to the embedded host only."
            ~retryable:false
            ()))
;;

let connect_provider t =
  connect_initialized
    t
    ~max_inbound_event_bytes:None
    ~reuse_initialized:false
    ~initialize:(fun connection ->
      C.Session_handle.initialize_with_features
        connection
        ~implementation_name:"ochat-desktop-provider"
        ~implementation_version:"dev"
        ~features:[ P.Provider_operator.observed_feature ])
    ~validate:(fun _ -> Ok ())
;;

let select_retained t expected =
  check_domain t;
  match t.select_retained with
  | Some select ->
    let reference = P.Session_lifecycle.Expected.reference expected in
    if
      P.Id.Server.equal
        (P.Session_ref.server_id reference)
        (Authority.server_id t.authority)
    then select expected
    else Error (P.Error.invalid_request "retained session belongs to another host")
  | None ->
    Error (P.Error.invalid_request "retained local selection requires an embedded host")
;;
