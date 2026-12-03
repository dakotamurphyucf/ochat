open! Core
open Agent_server_test_support
module P = Agent_protocol
module C = Agent_client
module D = Agent_server.Daemon

let status = function
  | Ok _ -> "ok"
  | Error (error : P.Error.t) -> P.Error.code_to_string error.code
;;

let%expect_test "archived retained export survives missing workspace without activation" =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let root = temporary_root env in
    Exn.protect
      ~finally:(fun () ->
        Eio.Path.rmtree ~missing_ok:true Eio.Path.(Eio.Stdenv.fs env / root))
      ~f:(fun () ->
        let workspace = Filename.concat root "workspace" in
        Eio.Path.mkdir ~perm:0o700 Eio.Path.(Eio.Stdenv.fs env / workspace);
        let prompt = Filename.concat root "root.chatmd" in
        Eio.Path.save
          ~create:(`Exclusive 0o600)
          Eio.Path.(Eio.Stdenv.fs env / prompt)
          "<developer>Retained export fixture.</developer>";
        let configuration = config root workspace prompt in
        let calls = ref 0 in
        let start sw mode =
          D.start
            ~sw
            ~env
            ~config:configuration
            ~tool_dir:root
            ~home:root
            ~process_start_identity:None
            ~options:
              { D.default_options with
                startup_mode = mode
              ; inference_policy =
                  inference_policy
                    ~default_model:"fixture-model"
                    ~post_stream:(fun ~sw:_ ~inputs:_ ->
                      Int.incr calls;
                      failwith "retained export activated provider")
              }
            ()
          |> protocol_ok
        in
        let original, stale_attachment =
          Eio.Switch.run (fun sw ->
            let daemon = start sw Execute in
            let client = connection daemon (principal ()) in
            Exn.protect
              ~finally:(fun () ->
                C.Connection.close client;
                D.shutdown daemon |> protocol_ok)
              ~f:(fun () ->
                initialize client;
                let session, attachment = create_session client in
                let current =
                  C.Admin.get_session client session.id
                  |> protocol_ok
                  |> P.Public.Snapshot.fields
                in
                C.Connection.request_without_history
                  client
                  (Session_delete
                     { session_id = session.id
                     ; attachment_id = attachment.id
                     ; expected_revision = current.revision
                     ; policy = Archive
                     ; confirmation = P.Id.Session.to_string session.id
                     ; idempotency_key =
                         P.Idempotency_key.of_string "retained-export-archive"
                         |> protocol_ok
                     })
                |> protocol_ok
                |> ignore;
                session, attachment.id))
        in
        let session_id = original.P.Session.id in
        Eio.Path.rmtree Eio.Path.(Eio.Stdenv.fs env / workspace);
        Eio.Switch.run (fun sw ->
          let daemon = start sw On_demand in
          let client = connection daemon (principal ()) in
          let reader =
            connection
              daemon
              (principal_with_scopes
                 (P.Id.Principal.to_string (principal ()).id)
                 (P.Scope.Set.of_list [ View_session_transcript; Own_sessions ]))
          in
          let foreign =
            connection
              daemon
              (principal_with_scopes
                 "pri_retained_foreign"
                 (P.Scope.Set.of_list [ View_session_transcript; Own_sessions ]))
          in
          Exn.protect
            ~finally:(fun () ->
              C.Connection.close reader;
              C.Connection.close foreign;
              C.Connection.close client;
              D.shutdown daemon |> protocol_ok)
            ~f:(fun () ->
              initialize client;
              initialize foreign;
              initialize reader;
              let export connection session_id =
                C.Admin.export_session
                  connection
                  ~session_id
                  ~format:Json
                  ~revision:None
                  ~history:None
              in
              let result = export client session_id |> protocol_ok in
              let initialized = C.Connection.initialization client |> Option.value_exn in
              let reference =
                P.Session_ref.create ~server_id:initialized.server_id ~session_id
              in
              let checked connection generation =
                let expected =
                  P.Session_lifecycle.Expected.create
                    ~reference
                    ~generation
                    ~session_revision:result.session_revision
                    ~lifecycle_revision:P.Session_lifecycle.Revision.one
                  |> protocol_ok
                in
                C.Canonical_export.read_retained_view
                  connection
                  ~expected
                  ~limits:Document_schema.Limits.default
                  ~checkpoint:Eio.Fiber.check
              in
              let snapshot =
                checked client original.generation
                |> protocol_ok
                |> P.Public.Snapshot.fields
              in
              let projected =
                checked reader original.generation
                |> protocol_ok
                |> P.Public.Snapshot.fields
              in
              let visible_entries =
                List.map projected.canonical_history.entries ~f:(fun entry ->
                  match entry.body with
                  | Visible _ -> "visible"
                  | Redacted _ -> "redacted"
                  | Full _ -> "full"
                  | Oversized _ -> "oversized")
              in
              let stale =
                C.Connection.request_without_history
                  client
                  (Session_export
                     { session_id
                     ; attachment_id = Some stale_attachment
                     ; format = Json
                     ; revision = None
                     ; history = None
                     })
              in
              let hidden = export foreign session_id in
              let absent = export client (P.Id.Session.create ()) in
              print_s
                [%sexp
                  (( P.Id.Session.equal snapshot.session.id session_id
                   , visible_entries
                   , status (checked client (original.generation + 1))
                   , status stale
                   , status hidden
                   , status absent
                   , (Agent_server.Session_registry.stats (D.registry daemon)).loaded
                   , !calls )
                   : bool * string list * string * string * string * string * int * int)]))));
  [%expect
    {|
    (true (visible) conflict permission_denied permission_denied
     session_not_found 0 0)
    |}]
;;

let%expect_test "losing export approval after staging preserves the destination" =
  Eio_main.run (fun env ->
    Mirage_crypto_rng_unix.use_default ();
    let parent = Eio.Path.(Eio.Stdenv.fs env / temporary_root env) in
    Exn.protect
      ~finally:(fun () -> Eio.Path.rmtree parent)
      ~f:(fun () ->
        let path = Eio.Path.(parent / "session.chatmd") in
        Eio.Path.save ~create:(`Exclusive 0o600) path "previous";
        let result =
          C.Blob_download.install_atomic_guarded
            ~path
            ~download:(fun output ->
              Eio.Flow.copy_string "new transcript" output;
              Ok ())
            ~publish:(fun ~temporary ~path ->
              print_s
                [%sexp (Eio.Path.load temporary : string), (Eio.Path.load path : string)];
              Or_error.error_string "authority revoked")
        in
        print_s
          [%sexp
            (Result.is_error result : bool)
          , (Eio.Path.read_dir parent : string list)
          , (Eio.Path.load path : string)]));
  [%expect
    {|
    ("new transcript" previous)
    (true (session.chatmd) previous) |}]
;;
