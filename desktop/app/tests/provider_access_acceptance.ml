(** Real native provider panel, isolated Embedded and loopback runtimes.
    The synthetic OAuth transport is the only replaced service boundary. *)
open! Core

module P = Agent_protocol
module Dto = P.Provider_operator
module Oauth = Provider_oauth
module Credentials = Credential_registry_model
module Host = Agent_server.Daemon
module Admin = Provider_operator.Profile_admin
module Bridge = Inference_host.Credential_bridge
module Client = Agent_client
module App = Gpuio_eio.App
module UI = Ochat_desktop_ui

let or_fail name = function
  | Ok value -> value
  | Error _ -> failwith name
;;

let ok = function
  | Ok value -> value
  | Error error -> raise_s [%sexp (error : P.Error.t)]
;;

let profile name = Dto.Profile_id.of_string name |> ok
let key name = P.Idempotency_key.of_string name |> ok
let id name = Credentials.Id.create name |> or_fail "fixture id"

let synthetic_tokens env =
  let now = Eio.Time.now (Eio.Stdenv.clock env) |> Int64.of_float in
  let time value = `Number (Int64.to_string value) in
  let jwt audience =
    let encode json =
      Base64.encode_exn
        ~pad:false
        ~alphabet:Base64.uri_safe_alphabet
        (Jsonaf.to_string json)
    in
    encode (`Object [ "alg", `String "RS256" ])
    ^ "."
    ^ encode
        (`Object
            [ "iss", `String "https://auth.openai.com"
            ; "sub", `String "synthetic-subject"
            ; "aud", `String audience
            ; "iat", time now
            ; "exp", time Int64.(now + 3600L)
            ; ( "https://api.openai.com/auth"
              , `Object [ "chatgpt_account_id", `String "synthetic-build-account" ] )
            ])
    ^ ".synthetic"
  in
  Jsonaf.to_string
    (`Object
        [ "token_type", `String "Bearer"
        ; "access_token", `String (jwt "synthetic-provider")
        ; "id_token", `String (jwt "app_EMoamEEZ73f0CkXaXp7hrann")
        ; "scope", `String "openid profile email offline_access"
        ; "expires_in", `Number "3600"
        ; "refresh_token", `String "synthetic-refresh"
        ])
;;

let counter path =
  let count = ref 0 in
  fun () ->
    incr count;
    Eio.Path.save ~create:(`Or_truncate 0o600) path (Int.to_string !count)
;;

let options env root ~local =
  let tag = if local then "local" else "named" in
  let store = Eio.Path.(root / ("provider-" ^ tag)) in
  Eio.Path.mkdir store ~perm:0o700;
  let host = id ("host-" ^ tag) in
  let policy =
    Oauth.Policy.direct_codex ~expected_account:None ~callback_port:1457 ()
    |> or_fail "fixture OAuth policy"
  in
  let wall = Eio.Stdenv.clock env in
  let mono = Eio.Stdenv.mono_clock env in
  let exchanges = counter Eio.Path.(root / ("exchanges-" ^ tag)) in
  let login_starts = counter Eio.Path.(root / ("starts-" ^ tag)) in
  let transport =
    Oauth.For_testing.scripted_transport
      ~clock:mono
      (fun endpoint ~body:_ ~on_possible_submission ->
         match endpoint with
         | User_code ->
           Ok
             ( 200
             , {|{"device_auth_id":"synthetic-device","user_code":"TEST-ONLY","interval":"1"}|}
             )
         | Device_poll ->
           if Eio.Path.is_file Eio.Path.(root / "complete-device")
           then
             Ok
               ( 200
               , {|{"authorization_code":"synthetic-code","code_verifier":"dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk","code_challenge":"E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"}|}
               )
           else Ok (403, {|{"error":"authorization_pending"}|})
         | Token ->
           on_possible_submission ();
           exchanges ();
           Ok (200, synthetic_tokens env))
  in
  let oauth = Provider_oauth_registry.create ~transport ~policy ~wall_clock:wall in
  let template name =
    let binding = id ("credential-" ^ name) in
    let expectation =
      Credentials.Expectation.oauth_acquisition
        ~host
        ~provider:"openai"
        ~billing:"subscription"
        ~issuer:(Oauth.Policy.issuer policy)
        ~client_registration:(Oauth.Policy.client_registration policy)
        ~resource:(Oauth.Policy.resource policy)
        ~account:None
        ~required_scopes:[ "openid"; "profile"; "email"; "offline_access" ]
      |> or_fail "authorization expectation"
    in
    let mapping identity =
      let target =
        Openai.Responses_driver.Profile.create
          ~id:name
          ~account:(Credentials.Identity.account identity)
          ~endpoint:"https://chatgpt.com/backend-api/codex/responses"
          ~capabilities:
            (Openai.Responses_driver.Capability.create
               ~baseline:[ Text_input, Supported ]
               ~models:[]
             |> Or_error.ok_exn)
          ~defaults:[]
        |> Or_error.ok_exn
      in
      Bridge.Mapping.create target ~revision:"desktop-fixture" ~binding ~identity
    in
    Admin.Template.create
      ~profile:(profile name)
      ~binding
      ~revision:(Dto.Revision.of_string "desktop-fixture" |> ok)
      ~authentication:Direct_codex
      ~expectation
      ~expected_account:None
      ~mapping
    |> or_fail "fixture provider template"
  in
  let sequence = ref 0 in
  let token prefix =
    incr sequence;
    prefix ^ Int.to_string !sequence
  in
  let provider_operator_factory ~sw ~server_id =
    let driver =
      Openai.Responses_driver.create ~net:env#net ~clock:wall () |> Or_error.ok_exn
    in
    Provider_runtime_host.create
      ~compatible_profiles:[]
      ~sw
      ~env
      ~server_id
      ~anchor:store
      ~components:
        [ Private_storage.Name.create "authority" |> or_fail "fixture authority" ]
      ~host
      ~secret_namespace:
        (Provider_secret_store.Namespace.create tag |> or_fail "secret namespace")
      ~driver
      ~templates:[ template "work-subscription"; template "build-subscription" ]
      ~mappings:[]
      ~default_profile:(profile "work-subscription")
      ~environment:None
      ~environment_sources:[]
      ~oauth
      ~oauth_lease:
        (Some
           (Bridge.OAuth.create
              ~lease:(Provider_oauth_registry.lease oauth)
              ~renewal:(Provider_oauth_registry.renewal oauth)))
      ~login_modes:(fun _ -> if local then [ Browser; Device ] else [ Device ])
      ~start_login:(fun ~sw ~template:_ ~mode ->
        login_starts ();
        let maximum_wait = Time_ns.Span.of_sec 18. in
        match mode with
        | Browser ->
          Oauth.Login.start_browser
            ~sw
            ~net:env#net
            ~secure_random:env#secure_random
            ~transport
            ~policy
            ~clock:mono
            ~wall_clock:wall
            ~maximum_wait
        | Device ->
          Oauth.Login.start_device
            ~sw
            ~transport
            ~policy
            ~clock:mono
            ~wall_clock:wall
            ~maximum_wait)
      ~inference_principal:"unused-fixture-inference"
      ~authorize_bridge:(fun ~principal:_ ~profile:_ ~operation:_ -> true)
      ~authorize:(fun _ ~operation:_ ~profile:_ -> true)
      ~authorize_setup:(fun _ -> true)
      ~authorize_status:(fun _ -> true)
      ~new_operation:(fun () -> id (token "operation-"))
      ~new_revision:(fun () -> Dto.Revision.of_string (token "revision-") |> ok)
      ~maximum_wait:(Time_ns.Span.of_sec 3.)
      ~limits:(Dto.Limits.create ~max_flows:8 ~max_profiles:8 ~max_flow_seconds:18 |> ok)
      ~inference_limits:Inference_runtime.Limits.default
      ~transport_policy:Http_sse
    |> Result.map ~f:Provider_runtime.operator_port
    |> Result.map_error ~f:Agent_server.Provider_operator_port.protocol_error
  in
  let inference_policy =
    Agent_server_test_support.inference_policy
      ~default_model:"unused-fixture-model"
      ~post_stream:(fun ~sw:_ ~inputs:_ -> failwith "unexpected fixture inference")
  in
  ( { Host.default_options with
      provider_operator_factory = Some provider_operator_factory
    ; inference_policy
    }
  , fun () -> Oauth.Transport.close transport )
;;

let setup connection =
  let open Client.Provider_login in
  Client.Connection.request
    connection
    (Provider_setup { idempotency_key = key "native-fixture-setup" })
  |> ok
  |> ignore;
  let initialized_as = Client.Connection.initialization connection |> Option.value_exn in
  let status = Observed.status connection ~initialized_as { profile = None } |> ok in
  assert (List.length status.profiles = 2);
  assert (not status.setup_required);
  assert (
    List.for_all status.profiles ~f:(fun row ->
      Dto.Status_result.equal_availability row.availability Missing
      && Option.is_some row.access))
;;

let seed_local host =
  let connection, _ =
    Ochat_desktop_session.Session_runtime.connect_provider (Local_host.runtime host)
    |> or_fail "local runtime verification"
  in
  Exn.protect
    ~finally:(fun () -> Client.Connection.close connection)
    ~f:(fun () -> setup connection)
;;

let with_remote env root f =
  let directory = Eio.Path.(root / "named") in
  Eio.Path.mkdir directory ~perm:0o700;
  let anchor = Eio.Path.native_exn directory in
  let prompt = Eio.Path.(directory / "fixture.chatmd") in
  Eio.Path.save
    ~create:(`Exclusive 0o600)
    prompt
    "<developer>Provider fixture.</developer>";
  let options, close = options env root ~local:false in
  Exn.protect ~finally:close ~f:(fun () ->
    Eio.Switch.run (fun sw ->
      let host =
        Host.start
          ~options
          ~sw
          ~env
          ~config:
            (Agent_server_test_support.config anchor anchor (Eio.Path.native_exn prompt))
          ~tool_dir:anchor
          ~home:anchor
          ~process_start_identity:None
          ()
        |> ok
      in
      Exn.protect
        ~finally:(fun () -> Host.shutdown host |> ok)
        ~f:(fun () ->
          let requested = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0) in
          let address =
            Eio.Switch.run (fun lease ->
              Eio.Net.listen ~sw:lease ~backlog:1 env#net requested
              |> Eio.Net.listening_addr)
          in
          let credential = "synthetic-provider-owner" in
          let actor ~viewer =
            P.Principal.create
              ~id:
                (P.Id.Principal.of_string
                   (if viewer then "pri_provider_viewer" else "pri_provider_owner")
                 |> ok)
              ~authentication_kind:"synthetic.provider"
              ~scopes:
                (P.Scope.Set.of_list
                   (if viewer
                    then [ Provider_view ]
                    else [ Provider_view; Provider_manage; Provider_select ]))
              ~attributes:[]
            |> ok
            |> Operator_authorization.trusted_local
          in
          let owner = actor ~viewer:false
          and viewer = actor ~viewer:true in
          Eio.Fiber.fork_daemon ~sw (fun () ->
            Eio.Switch.run (fun sw ->
              Agent_transport_http.Server.run
                ~sw
                ~env
                ~address
                ~dispatcher:(Host.dispatcher host)
                ~registry:(Host.registry host)
                ~blob_store:(Host.blob_store host)
                ~health:(Host.health host)
                ~close_connection:(Host.close_connection host)
                ~authenticate:(fun _ token ->
                  match token with
                  | Some token when String.equal token credential -> Ok owner
                  | Some "synthetic-provider-viewer" -> Ok viewer
                  | _ ->
                    Error
                      (P.Error.create
                         Unauthenticated
                         ~message:"Synthetic credential missing."
                         ~retryable:false
                         ()))
                ~max_body_bytes:1048576
                ~max_batch_size:8
                ~batch_concurrency:2
                ~outgoing_capacity:16
                ~max_connections:16
                ~max_attachments:4
                ~idle_connection_timeout:30.
                ~on_error:raise);
            `Stop_daemon);
          let rec ready () =
            match
              Eio.Switch.run (fun sw ->
                Eio.Net.connect ~sw env#net address |> Eio.Flow.close)
            with
            | () -> ()
            | exception Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _) ->
              Eio.Fiber.yield ();
              ready ()
          in
          Eio.Time.with_timeout_exn env#clock 5. ready;
          Eio.traceln "fixture loopback HTTP listening";
          let port =
            match address with
            | `Tcp (_, port) -> port
            | `Unix _ -> assert false
          in
          let uri = sprintf "http://127.0.0.1:%d" port in
          let connection =
            Agent_transport_http.Client.connect
              ~sw
              ~env
              ~uri:(Uri.of_string uri)
              ~bearer_token:(Some credential)
              ~notification_capacity:8
            |> ok
          in
          Exn.protect
            ~finally:(fun () -> Client.Connection.close connection)
            ~f:(fun () ->
              Client.Session_handle.initialize_with_features
                connection
                ~implementation_name:"provider-acceptance"
                ~implementation_version:"1"
                ~features:[ Dto.observed_feature ]
              |> ok
              |> ignore;
              setup connection);
          let save filename value =
            Eio.Path.save ~create:(`Exclusive 0o600) Eio.Path.(root / filename) value
          in
          Eio.traceln "fixture named provider configured";
          save "named-endpoint" uri;
          save "owner.bearer" credential;
          save "viewer.bearer" "synthetic-provider-viewer";
          f ())))
;;

let window ~app ~env ~root ~resources ~width ~height local =
  let receipts = Provider_receipts.create () in
  let open_browser uri =
    (* Verify only the intended outbound launch, without opening a web browser
       or recording the protected authorization URI. *)
    let valid =
      Option.equal String.equal (Uri.scheme uri) (Some "https")
      && Option.equal String.equal (Uri.host uri) (Some "auth.openai.com")
    in
    if valid
    then
      Eio.Path.save
        ~create:(`Or_truncate 0o600)
        Eio.Path.(root / "browser-invoked")
        "verified";
    valid
  in
  App.open_window
    app
    ~focus:true
    ~chrome:Custom
    ~title:"OChat Desktop"
    ~width
    ~height
    (fun window graph ->
       let open Bonsai.Cont.Let_syntax in
       let scope = App.scope app in
       let approvals = Borrowed_runtimes.create ~env ~scope () in
       let catalog_hosts = Library_hosts.create ~env () in
       Borrowed_runtimes.watch
         approvals
         ~revoked:ignore
         ~confirmed:ignore
         ~unavailable:ignore
         ~failed:(fun _ _ -> ());
       let catalog_peers =
         Library_read_peers.create
           ~env
           ~scope
           ~authority:(Library_hosts.authority catalog_hosts)
           ~observe:(fun profile -> Borrowed_runtimes.observe_approval approvals ~profile)
           ~changed:ignore
       in
       let mounts =
         Desktop_runtime_hosts.create
           ~run_recovery:(Bonsai.Cont.return [])
           ~env
           ~hosts:
             (Desktop_hosts.create
                ~env
                ~app
                ~window
                ~catalog_peers
                ~approval_changed:ignore)
           ~window
           ~receipts
           ~selected_local:(Bonsai.Cont.Expert.Var.value local)
           ~local:(fun () -> Bonsai.Cont.Expert.Var.get local)
           ~open_browser
           graph
       in
       let slots =
         let%arr content = mounts.content in
         fun ~layout:_ ~resources ->
           { UI.Workbench.library =
               (fun _ ->
                 { title = "Session Library"
                 ; body = Gpuio.View.text "Session Library"
                 ; inspector = None
                 ; developer_dock = None
                 })
           ; conversation = None
           ; studio = None
           ; runtime_hosts =
               Some
                 (fun context ->
                   content
                     ~layout:context.layout
                     ~resources
                     ~browse:(fun _ -> context.navigate Library)
                     ~setup_local:(fun () -> Bonsai.Effect.Ignore))
           ; sidebar = None
           ; status = "Synthetic provider fixture"
           }
       in
       UI.Workbench.component
         ~app
         ~window
         ~resources
         ~initial_route:Runtime_hosts
         ~on_visit:(fun arrival ~open_library_scope:_ -> mounts.visit arrival.route)
         ~initial_width:width
         ~initial_height:height
         ~slots
         ~overlay:mounts.overlay
         graph)
  |> Or_error.ok_exn
  |> ignore
;;

let () =
  match Sys.get_argv () with
  | [| _; scratch; resource_dir; width; height |] ->
    if
      not
        (Filename.is_absolute scratch
         && Option.equal String.equal (Sys.getenv "HOME") (Some scratch))
    then failwith "fixture requires an absolute private root matching HOME";
    Mirage_crypto_rng_unix.use_default ();
    ignore
      (UI.Desktop_theme.configure_mono ~resource_directory:resource_dir
       : UI.Desktop_theme.mono_face);
    let desktop =
      Gpuio.Desktop.Identity.create
        ~identifier:"com.ochatlabs.provider-acceptance"
        ~name:"OChat"
        ()
      |> Or_error.ok_exn
    in
    App.run ~desktop ~motion:Reduce (fun env app ->
      let root = Eio.Path.(env#fs / scratch) in
      let workspace = Eio.Path.(root / "working") in
      Eio.Path.mkdir workspace ~perm:0o700;
      let prompt = Eio.Path.(workspace / "fixture.chatmd") in
      Eio.Path.save
        ~create:(`Exclusive 0o600)
        prompt
        "<developer>Provider fixture.</developer>";
      let source =
        Local_host.Source.create
          ~env
          ~workspace:(Eio.Path.native_exn workspace)
          ~prompt_file:(Eio.Path.native_exn prompt)
        |> or_fail "fixture workspace"
      in
      let resources = UI.Resources.load Eio.Path.(env#fs / resource_dir) in
      let width = Float.of_string width
      and height = Float.of_string height in
      let local = Bonsai.Cont.Expert.Var.create None in
      window ~app ~env ~root ~resources ~width ~height local;
      let stopping, stop = Eio.Promise.create () in
      let scope = App.scope app in
      let (_ : unit -> unit) =
        Gpuio_eio.Scope.on_cancel scope (fun () -> Eio.Promise.resolve stop ())
        |> Or_error.ok_exn
      in
      let _ =
        Gpuio_eio.Scope.start
          scope
          ~f:(fun () ->
            Eio.Cancel.protect (fun () ->
              with_remote env root (fun () ->
                let daemon_options, close = options env root ~local:true in
                Exn.protect ~finally:close ~f:(fun () ->
                  Local_host.with_open
                    ~daemon_options
                    ~env
                    { catalog_path = None; developer_policy_path = None }
                    source
                    ~f:(fun host ->
                      seed_local host;
                      Eio.traceln "fixture Embedded provider configured";
                      Gpuio_eio.Scope.Expert.enqueue scope (fun () ->
                        Bonsai.Cont.Expert.Var.set local (Some host));
                      Eio.Promise.await stopping;
                      Ok ())
                  |> ok))))
          ~on_result:(function
            | Ok () -> Bonsai.Effect.Ignore
            | Error exn -> Bonsai.Effect.of_thunk (fun () -> Error.raise exn))
        |> Or_error.ok_exn
      in
      ())
  | _ -> failwith "provider_access_acceptance PRIVATE_ROOT RESOURCES WIDTH HEIGHT"
;;
