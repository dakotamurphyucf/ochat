open! Core
module P = Agent_protocol
module Options = P.Session_configuration_options
module Config_fixture = Support.Config_fixture
module Temporary_environment = Support.Temporary_environment

(** Reuse the cross-transport scenario's real daemon and Embedded setup. *)
module type Harness = sig
  type client

  val fixture
    :  Eio_unix.Stdenv.base
    -> Temporary_environment.t
    -> string
    -> Config_fixture.t

  val with_daemon
    :  ?environment_overrides:(string * string) list
    -> sw:Eio.Switch.t
    -> Eio_unix.Stdenv.base
    -> Config_fixture.t
    -> (Support.Daemon_process.t -> P.Health.Response.t -> unit)
    -> unit

  val embedded_options
    :  Temporary_environment.t
    -> Config_fixture.t
    -> string
    -> Agent_server.Embedded.options

  val embedded_daemon_options
    :  ?transport_policy:Inference.Observation.Transport_policy.t
    -> ?default_model:string
    -> sw:Eio.Switch.t
    -> Eio_unix.Stdenv.base
    -> home:string
    -> Agent_server.Daemon.options

  val http_connection
    :  sw:Eio.Switch.t
    -> Eio_unix.Stdenv.base
    -> Config_fixture.t
    -> token:string
    -> Agent_client.Connection.t

  val client_of_connection : Agent_client.Connection.t -> client
  val catalog_ids : client -> P.Id.Prompt_definition.t * P.Id.Workspace_definition.t

  val create_session
    :  client
    -> key:string
    -> P.Public.Result.Create.t * P.Public.Result.Create.t

  val attach_replay : client -> P.Id.Session.t -> key:string -> P.Public.Result.Attach.t
  val history_snapshot : client -> P.Id.Session.t -> P.Public.Snapshot.Fields.t
  val initialize : ?features:string list -> client -> P.Initialize.Response.t
  val request_public : client -> P.Command.t -> P.Public.Result.t
  val request : client -> P.Command.t -> P.Method_result.t
  val request_error : client -> P.Command.t -> P.Error.t
  val protocol_ok : ('a, P.Error.t) result -> 'a
  val fail : string -> 'a
  val idempotency_key : string -> P.Idempotency_key.t
end

module Make (Harness : Harness) = struct
  open Harness

  let test_embedded_options env environment fixture =
    let module Embedded = Agent_server.Embedded in
    let roots = Temporary_environment.roots environment in
    let data_root = Filename.concat roots.data "configuration-options-embedded" in
    let path = Filename.concat roots.data "configuration-options-local-catalog.sexp" in
    Eio.Path.save
      ~create:(`Exclusive 0o600)
      Eio.Path.(Eio.Stdenv.fs env / path)
      {|(configuration_choices
           (((adapter openai.responses) (profile first-party-openai-responses)
             (choices (((model fixture-no-websocket))
                       ((model gpt-6-luna)))))))|};
    let legacy = embedded_options environment fixture data_root in
    let catalog = Embedded.Local_catalog.load ~env ~legacy ~path () |> protocol_ok in
    Eio.Switch.run (fun sw ->
      let daemon_options =
        embedded_daemon_options
          ~transport_policy:Require_websocket
          ~default_model:"gpt-6-luna"
          ~sw
          env
          ~home:roots.home
      in
      Embedded.Local_catalog.with_host
        catalog
        ~sw
        ~env
        ~daemon_options
        ~f:(fun host ->
          let client = Embedded.host_connection host |> client_of_connection in
          let prompt, workspace = catalog_ids client in
          let spec =
            P.Session.Spec.create
              ~execution_host:Embedded
              ~prompt:(Catalog prompt)
              ~workspace:(Configured workspace)
              ~liveness:Process_bound
              ~persistence:Durable
              ~start_immediately:false
              ~labels:[]
              ()
            |> protocol_ok
          in
          let created =
            match
              request_public
                client
                (Session_create
                   { spec
                   ; requested_mode = Some Read_write
                   ; subscribe = false
                   ; idempotency_key = idempotency_key "embedded-options:create"
                   })
            with
            | Session_create created -> created
            | _ -> fail "unexpected Embedded create response"
          in
          let session_id = created.session.id in
          let attachment = (Option.value_exn created.attachment).attachment in
          let revision =
            match request client (Session_configuration_get { session_id }) with
            | Session_configuration_get view -> view.revision
            | _ -> fail "unexpected Embedded configuration response"
          in
          (match
             request
               client
               (Session_configuration_options
                  { session_id
                  ; attachment_id = attachment.id
                  ; generation = created.session.generation
                  ; revision
                  })
           with
           | Session_configuration_options { choices = Some [ choice ]; _ }
             when String.equal (Options.Choice.model choice) "gpt-6-luna" -> ()
           | _ ->
             fail
               "ordinary Embedded options did not filter the model disallowed by actual \
                transport preparation");
          Ok ())
        ()
      |> protocol_ok)
  ;;

  let run env environment =
    let fixture = fixture env environment "conformance-configuration-options" in
    Config_fixture.grant_public_scopes
      fixture
      [ List_prompts
      ; List_workspaces
      ; Create_sessions
      ; View_session_transcript
      ; Send_messages
      ; Own_sessions
      ];
    let configuration =
      Config_fixture.configuration fixture ()
      |> String.substr_replace_first
           ~pattern:"((data_dir"
           ~with_:
             {|((configuration_choices
             (((adapter openai.responses) (profile first-party-openai-responses)
               (choices (((model fixture-alpha))
                         ((model fixture-beta) (reasoning_effort high)))))
              ((adapter openai.responses) (profile author-config)
               (choices (((model fixture-bound)))))))
            (data_dir|}
    in
    Eio.Path.save
      ~create:(`Or_truncate 0o600)
      Eio.Path.(Eio.Stdenv.fs env / Config_fixture.config_path fixture)
      configuration;
    let choices_path =
      Filename.concat
        (Temporary_environment.roots environment).data
        "configuration-options-profiles.json"
    in
    Eio.Path.save
      ~create:(`Exclusive 0o600)
      Eio.Path.(Eio.Stdenv.fs env / choices_path)
      {|[{"id":"author-config","credential_owner":"first-party-openai-responses","revision":"author-v1","defaults":{}}]|};
    Support.Provider_fixture.provision ~env fixture;
    test_embedded_options env environment fixture;
    Eio.Switch.run (fun sw ->
      with_daemon
        ~environment_overrides:[ "OCHAT_PROVIDER_PROFILE_CHOICES", choices_path ]
        ~sw
        env
        fixture
        (fun _daemon _ ->
           let with_client token f =
             let connection = http_connection ~sw env fixture ~token in
             Exn.protect
               ~f:(fun () -> f connection)
               ~finally:(fun () -> Agent_client.Connection.close connection)
           in
           let admin = Config_fixture.admin_token fixture in
           with_client admin (fun admin_connection ->
             let connection = client_of_connection admin_connection in
             let initialized =
               initialize ~features:[ Options.feature; "provider.operator" ] connection
             in
             if
               not
                 (List.mem
                    initialized.enabled_features
                    Options.feature
                    ~equal:String.equal)
             then fail "configured options feature was not negotiated";
             let created, _ =
               create_session connection ~key:"configured-options:create"
             in
             let session_id = created.session.id in
             let attachment = (Option.value_exn created.attachment).attachment in
             let get client session_id =
               match request client (Session_configuration_get { session_id }) with
               | Session_configuration_get config -> config
               | _ -> fail "wrong configuration read result"
             in
             let before = get connection session_id in
             let observed : Options.Request.t =
               { session_id
               ; attachment_id = attachment.id
               ; generation = created.session.generation
               ; revision = before.revision
               }
             in
             let read client observed =
               match request client (Session_configuration_options observed) with
               | Session_configuration_options options -> options
               | _ -> fail "wrong configuration options result"
             in
             let selected = read connection observed in
             let choices = Option.value_exn selected.choices in
             if
               not
                 (List.equal
                    String.equal
                    (List.map choices ~f:Options.Choice.model)
                    [ "fixture-alpha"; "fixture-beta" ]
                  && Options.equal_readiness selected.readiness Configured)
             then
               raise_s
                 [%sexp
                   "prepared declared choices or authorized readiness differed"
                 , (selected : Options.t)];
             let encoded = Options.to_json selected |> Jsonaf.to_string in
             if
               List.exists
                 [ "credential"; "endpoint"; "account"; "first-party"; "openai" ]
                 ~f:(fun value -> String.is_substring encoded ~substring:value)
             then fail "the options result contained private binding details";
             let check_error client observed code =
               let actual =
                 request_error client (Session_configuration_options observed)
               in
               if not (P.Error.equal_code actual.code code)
               then
                 raise_s
                   [%sexp
                     "unexpected configuration options refusal", (actual : P.Error.t)]
             in
             let reader =
               (attach_replay connection session_id ~key:"configured-options:reader")
                 .attachment
             in
             if
               Option.is_some
                 (read connection { observed with attachment_id = reader.id }).choices
             then fail "read-only attachment received editable model choices";
             with_client admin (fun other_connection ->
               let other = client_of_connection other_connection in
               ignore (initialize other : P.Initialize.Response.t);
               ignore (get other session_id : P.Session_configuration.t);
               check_error other observed Incompatible_protocol;
               ignore
                 (initialize ~features:[ Options.feature ] other
                  : P.Initialize.Response.t);
               check_error other observed Permission_denied);
             check_error
               connection
               { observed with generation = observed.generation + 1 }
               Conflict;
             let update (observed : Options.Request.t) ~key patch =
               match
                 request
                   connection
                   (Session_configuration_update
                      { session_id
                      ; attachment_id = attachment.id
                      ; expected_generation = observed.generation
                      ; expected_revision = observed.revision
                      ; patch
                      ; idempotency_key = idempotency_key key
                      })
               with
               | Session_configuration_update view -> view
               | _ ->
                 fail "advertised choice did not use the existing configuration update"
             in
             let patch = Options.Choice.patch (List.last_exn choices) |> protocol_ok in
             let updated = update observed ~key:"configured-options:update" patch in
             check_error connection observed Conflict;
             let observed = { observed with revision = updated.revision } in
             let profile_patch =
               P.Session_configuration.Patch.create
                 ~profile:"author-config"
                 ~settings:[]
                 ()
               |> protocol_ok
             in
             let updated =
               update observed ~key:"configured-options:binding" profile_patch
             in
             check_error connection observed Conflict;
             let observed = { observed with revision = updated.revision } in
             let rebound = read connection observed in
             if
               not
                 (List.equal
                    String.equal
                    (List.map (Option.value_exn rebound.choices) ~f:Options.Choice.model)
                    [ "fixture-bound" ]
                  && Options.equal_readiness rebound.readiness Configured)
             then
               raise_s
                 [%sexp
                   "configuration choices did not follow the new binding"
                 , (rebound : Options.t)];
             with_client (Config_fixture.public_token fixture) (fun public_connection ->
               let public = client_of_connection public_connection in
               ignore
                 (initialize ~features:[ Options.feature ] public
                  : P.Initialize.Response.t);
               let public_proof =
                 Agent_client.Connection.initialization public_connection
                 |> Option.value_exn
               in
               check_error public observed Permission_denied;
               let public_created, _ =
                 create_session public ~key:"configured-options:public"
               in
               let public_id = public_created.session.id in
               let handle =
                 Agent_client.Session_handle.attach
                   ~sw
                   ~clock:(Eio.Stdenv.clock env)
                   ~connection:public_connection
                   ~initialized_as:public_proof
                   ~session_id:public_id
                   ~mode:Read_write
                   ~subscribe:false
                   ()
                 |> protocol_ok
               in
               let still_selected = ref true in
               let selected =
                 Agent_client.Session_handle.Selected.create
                   handle
                   ~still_selected:(fun () -> !still_selected)
                 |> protocol_ok
               in
               let public_basis : Options.Request.t =
                 { session_id = public_id
                 ; attachment_id = (Agent_client.Session_handle.attachment handle).id
                 ; revision = (get public public_id).revision
                 ; generation = public_created.session.generation
                 }
               in
               let public_read =
                 Agent_client.Session_handle.Selected.Configuration_options
                   { generation = public_basis.generation
                   ; revision = public_basis.revision
                   }
               in
               let scoped =
                 Agent_client.Session_handle.Selected.read selected public_read
                 |> protocol_ok
               in
               if
                 Option.is_none scoped.choices
                 || not (Options.equal_readiness scoped.readiness Unknown)
               then
                 fail
                   "selected scoped writer did not receive choices with concealed \
                    readiness";
               still_selected := false;
               if
                 Result.is_ok
                   (Agent_client.Session_handle.Selected.read selected public_read)
               then fail "retired selection received a configuration options result";
               Agent_client.Session_handle.close handle);
             let profile =
               P.Provider_operator.Profile_id.of_string "first-party-openai-responses"
               |> protocol_ok
             in
             (match
                request
                  connection
                  (Provider_logout
                     { profile
                     ; idempotency_key = idempotency_key "configured-options:logout"
                     })
              with
              | Provider_logout _ -> ()
              | _ -> fail "synthetic provider binding was not disabled");
             let unavailable = read connection observed in
             if not (Options.equal_readiness unavailable.readiness Unavailable)
             then fail "disabled synthetic provider metadata did not become unavailable";
             let snapshot = history_snapshot connection session_id in
             if Option.is_some snapshot.session.active_operation
             then fail "options read activated an operation")))
  ;;
end
