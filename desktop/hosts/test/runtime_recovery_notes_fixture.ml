open! Core
module P = Agent_protocol
module C = Agent_client
module Support = Agent_server_test_support
module Daemon = Agent_server.Daemon
module Share = P.Recovery_note_share_control
module Delivery = P.Recovery_note_delivery_control
module R = Openai.Responses
module Stream = R.Response_stream

let ok = Support.protocol_ok
let recipient_name = "Borrowed recovery note recipient"
let private_text = "Only this selected borrowed conversation can read the fixture note."
let path = "named-host-review"

let prompt =
  {|<developer>Write the isolated fixture recovery note.</developer>
<tool name="recovery_note_write"/>|}
;;

let post_stream ~confirm_written =
  let count = ref 0 in
  fun ~sw:_ ~inputs ->
    Int.incr count;
    eprintf "recovery fixture provider request %d\n%!" !count;
    let event_item item =
      [ Stream.Output_item_added
          { item; output_index = 0; type_ = "response.output_item.added" }
      ; Output_item_done { item; output_index = 0; type_ = "response.output_item.done" }
      ]
    in
    let events =
      match !count with
      | 1 ->
        let id = "fixture-note-write" in
        let arguments =
          Jsonaf.to_string
            (`Object
                [ "kind", `String "create"
                ; "expected", `Null
                ; "expected_catalog_revision", `String "0"
                ; "path", `String path
                ; "content", `String private_text
                ])
        in
        let call : R.Function_call.t =
          { name = "recovery_note_write"
          ; arguments = ""
          ; call_id = id
          ; _type = "function_call"
          ; id = Some id
          ; status = Some "in_progress"
          }
        in
        [ Stream.Output_item_added
            { item = Function_call call
            ; output_index = 0
            ; type_ = "response.output_item.added"
            }
        ; Function_call_arguments_done
            { arguments
            ; item_id = id
            ; output_index = 0
            ; type_ = "response.function_call_arguments.done"
            }
        ; Output_item_done
            { item = Function_call { call with arguments; status = Some "completed" }
            ; output_index = 0
            ; type_ = "response.output_item.done"
            }
        ]
      | 2 ->
        let confirmed =
          List.exists inputs ~f:(fun item ->
            let json = R.Item.jsonaf_of_t item in
            match Jsonaf.member "call_id" json, Jsonaf.member "output" json with
            | Some (`String "fixture-note-write"), Some (`String output) ->
              (match Jsonaf.of_string output |> P.Invocation.outcome_of_json |> ok with
               | Complete `Null -> true
               | Fail failure ->
                 failwith ("The fixture note write was refused: " ^ failure.code)
               | _ -> false)
            | _ -> false)
        in
        assert confirmed;
        Eio.Promise.resolve confirm_written ();
        let message : R.Output_message.t =
          { role = Assistant
          ; id = "fixture-note-written"
          ; status = "completed"
          ; content =
              [ { annotations = []; text = "Fixture note saved."; _type = "output_text" }
              ]
          ; phase = None
          ; _type = "message"
          }
        in
        event_item (Output_message message)
      | _ -> failwith "An operator note access triggered inference"
    in
    Stdlib.List.to_seq events
;;

let prepare ~sw env daemon ~written =
  let clock = Eio.Stdenv.clock env in
  let principal =
    P.Principal.create
      ~id:(P.Id.Principal.of_string "pri_named_fixture" |> ok)
      ~authentication_kind:"synthetic.bearer"
      ~scopes:
        (P.Scope.Set.of_list
           [ List_prompts
           ; List_workspaces
           ; Create_sessions
           ; View_session_transcript
           ; Send_messages
           ; Own_sessions
           ; Manage_grants
           ])
      ~attributes:[]
    |> ok
  in
  let notifications = Eio.Stream.create 128 in
  let context =
    Agent_server.Connection_context.create_authenticated
      ~actor:(Operator_authorization.trusted_local principal)
      ~connection_id:"recovery-notes-fixture-owner"
      ~transport:In_memory
      ~publish_notification:(Eio.Stream.add notifications)
      ~max_attachments:4
  in
  let connection =
    C.In_memory.create
      ~notifications
      ~request:
        (Agent_server.Dispatcher.dispatch_command (Daemon.dispatcher daemon) ~context)
      ~close:(fun () -> Daemon.close_connection daemon context)
  in
  Exn.protect
    ~finally:(fun () -> C.Connection.close connection)
    ~f:(fun () ->
      let initialized =
        C.Session_handle.initialize
          connection
          ~implementation_name:"recovery-notes-fixture"
          ~implementation_version:"1"
        |> ok
      in
      let prompt = C.Catalog.resolve_prompt connection ~name:"restart.prompt" |> ok in
      let workspace =
        C.Catalog.resolve_workspace connection ~name:"restart.workspace" |> ok
      in
      let create name mode =
        let spec =
          P.Session.Spec.create
            ~execution_host:Daemon
            ~prompt:(Catalog prompt.id)
            ~workspace:(Configured workspace.id)
            ~liveness:Detached
            ~persistence:Durable
            ~display_name:name
            ~start_immediately:false
            ~labels:[]
            ()
          |> ok
        in
        C.Session_handle.create ~sw ~clock ~connection ~spec ~mode ~subscribe:false ()
        |> ok
      in
      let owner = create "Borrowed recovery note source" Owner_read_write in
      let recipient = create recipient_name Read_only in
      let source_id = C.Session_handle.session_id owner in
      let recipient_id = C.Session_handle.session_id recipient in
      let snapshot id =
        C.Admin.get_session connection id |> ok |> P.Public.Snapshot.fields
      in
      let reference id =
        P.Session_ref.create ~server_id:initialized.server_id ~session_id:id
      in
      let _ : P.Session.t = C.Session_handle.start owner ~queue_if_limited:false |> ok in
      let await_source predicate =
        Eio.Time.with_timeout_exn clock 8. (fun () ->
          let rec wait () =
            let row = snapshot source_id in
            if predicate row
            then row
            else (
              Eio.Time.sleep clock 0.020;
              wait ())
          in
          wait ())
      in
      let first =
        await_source (fun row -> Support.observed_idle row.session.observed_state)
      in
      let selected =
        Share.Source.create
          (reference source_id)
          ~attachment_id:(C.Session_handle.attachment owner).id
          ~expected_generation:first.session.generation
        |> ok
      in
      let message : P.Session.Message_content.t =
        { kind = Plain_text; text = "Write the isolated named note."; attachments = [] }
      in
      let admitted = C.Session_handle.send_message owner message |> ok in
      assert (Option.is_some admitted.operation_id);
      Eio.Time.with_timeout_exn clock 8. (fun () -> Eio.Promise.await written);
      ignore
        (await_source (fun row -> Support.observed_idle row.session.observed_state)
         : P.Public.Snapshot.Fields.t);
      let note_path = Share.Path.of_string path |> ok in
      let metadata =
        C.Recovery_windows.Note_shares.inspect connection selected ~path:note_path ()
        |> ok
      in
      let expected =
        Option.value_exn (snapshot recipient_id).lifecycle
        |> P.Session_lifecycle.Observation.expected
      in
      let target =
        match
          C.Recovery_windows.Note_delivery.request
            connection
            (Observe_recipient { source = selected; recipient = expected })
          |> ok
        with
        | Observed_recipient value -> value
        | _ -> failwith "Recovery recipient observation did not settle"
      in
      let basis = metadata.basis in
      let selection = Option.value_exn metadata.selection in
      let request =
        Delivery.Request.Share_and_deliver
          { source = selected
          ; recipient = target
          ; expected = basis
          ; selection
          ; expires_at = P.Timestamp.add_ms (P.Timestamp.now ()) 120_000 |> ok
          ; key = P.Idempotency_key.of_string "named-recovery-note-fixture" |> ok
          }
      in
      match C.Recovery_windows.Note_delivery.request connection request |> ok with
      | Delivered _ -> ()
      | _ -> failwith "Recovery delivery did not produce a receipt")
;;
