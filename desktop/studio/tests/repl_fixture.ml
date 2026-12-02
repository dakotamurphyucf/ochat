open! Core
module P = Agent_protocol
module C = Agent_client
module R = P.Developer_repl_wire
module D = P.Developer_common
module Service = Studio_repl.Repl_service
module F = Testing_fixture

let source =
  F.source
  ^ (List.init 36 ~f:(fun line -> sprintf "(* Saved source line %02d *)\n" (line + 1))
     |> String.concat)
;;

let unchanged _ result = result

let connect ?after_request ?initialize ?(close_observed_epoch = true) host =
  let inner = Agent_server.Embedded.connect_host host |> F.ok in
  let connection =
    match after_request, initialize with
    | None, None -> inner
    | _ ->
      let after_request = Option.value after_request ~default:unchanged in
      let initialize = Option.value initialize ~default:Fn.id in
      let request command =
        let open Result.Let_syntax in
        let%bind response = C.Connection.request inner command in
        match response with
        | P.Public.Result.Non_history receipt ->
          (match P.Public.Result.Non_history.value receipt with
           | P.Method_result.Protocol_initialize received ->
             let%map receipt =
               P.Public.Result.Non_history.of_internal
                 (Protocol_initialize (initialize received))
             in
             P.Public.Result.Non_history receipt
           | _ -> Ok response)
        | _ -> Ok response
      in
      let repl_capabilities = ref None in
      let request_developer ~bound:_ request =
        let open Result.Let_syntax in
        let%bind capabilities = C.Connection.developer_capabilities inner in
        let limits = D.Capabilities.limits capabilities in
        let%bind result = C.Connection.request_developer inner ~limits request in
        P.Developer_wire.Response.to_json result ~limits
      in
      let request_repl ~max_request_bytes:_ ~bound:_ request =
        let open Result.Let_syntax in
        let%bind capabilities =
          match !repl_capabilities with
          | Some capabilities -> Ok capabilities
          | None ->
            let%map capabilities = C.Connection.repl_capabilities inner in
            repl_capabilities := Some capabilities;
            capabilities
        in
        let limits = R.Capabilities.limits capabilities in
        let response =
          match (request : R.Request.t) with
          | Cancel_submission lookup ->
            let initialized_as = C.Connection.initialization inner |> Option.value_exn in
            C.Connection.request_repl_control
              inner
              ~initialized_as
              ~limits
              (Cancel_submission lookup)
          | Task_cancel_and_wait lookup ->
            let initialized_as = C.Connection.initialization inner |> Option.value_exn in
            C.Connection.request_repl_control
              inner
              ~initialized_as
              ~limits
              (Task_cancel_and_wait lookup)
          | Capabilities -> Ok (R.Response.Capabilities capabilities)
          | request -> C.Connection.request_repl inner ~limits request
        in
        let%bind result = after_request request response in
        R.Response.to_json result ~limits
      in
      C.Transport.create_with_developer_repl
        ~request
        ~request_developer
        ~request_repl
        ~next_notification:(fun () -> C.Connection.next_notification inner)
        ~close:(fun () -> C.Connection.close inner)
      |> C.Connection.create
  in
  C.Session_handle.initialize_with_features
    connection
    ~implementation_name:"ochat Studio REPL acceptance"
    ~implementation_version:"1"
    ~features:
      ([ P.Authoring.Features.core
       ; P.Authoring.Features.semantic
       ; D.Features.run
       ; R.Features.repl
       ; R.Features.events
       ]
       @ if close_observed_epoch then [ R.Features.close_observed_epoch ] else [])
  |> F.ok
  |> ignore;
  connection
;;

let open_capture service connection =
  let authoring = C.Authoring.create connection |> F.ok in
  let capture =
    Service.open_capture
      service
      ~request:(F.open_request authoring)
      ~selection:Project
      ~target:One_off_v1
      ~entrypoint:"main"
    |> F.ok
  in
  let selection =
    Service.Selection.create
      capture
      ~prompt:(Agent_server.Catalog_identity.prompt_definition "embedded.prompt")
      ~workspace:(Agent_server.Catalog_identity.workspace_definition "embedded.workspace")
  in
  capture, selection
;;

let revise_saved ~env ~root =
  let member = Filename.concat root "project/src/main.chatml" in
  Eio.Path.save
    ~create:(`Or_truncate 0o600)
    Eio.Path.(Eio.Stdenv.fs env / member)
    (source ^ "\nlet second_capture = 809\n")
;;

let with_observer ~clock connection service f =
  let receive () =
    let lease = C.Connection.claim_notifications connection |> F.ok in
    Exn.protect
      ~finally:(fun () -> C.Connection.release_notifications lease)
      ~f:(fun () ->
        let rec loop () =
          match C.Connection.next_owned_notification lease |> F.ok with
          | None -> Service.disconnected service ~connection
          | Some envelope ->
            Service.notify service ~connection envelope |> F.ok;
            loop ()
        in
        loop ())
  in
  Eio.Fiber.first
    (fun () -> Eio.Fiber.both receive (fun () -> Service.run_observer service ~clock))
    f
;;

let instance service =
  Service.Snapshot.instance (Service.snapshot service) |> Option.value_exn
;;

let submit service source =
  Service.perform service (Submit { instance = instance service; source })
;;

let task service =
  let transcript = Service.Snapshot.transcript (Service.snapshot service) in
  Studio_repl.Repl_transcript.entries transcript
  |> List.last_exn
  |> Studio_repl.Repl_transcript.Entry.tasks
  |> List.hd_exn
;;

let await_task ~clock service =
  Eio.Time.with_timeout_exn clock 6. (fun () ->
    let rec loop () =
      let snapshot = Service.snapshot service in
      match Service.Snapshot.tasks snapshot with
      | task :: _ when not (Service.Task.active task) -> Service.Task.view task
      | _ ->
        Service.await_after service snapshot;
        loop ()
    in
    loop ())
;;
