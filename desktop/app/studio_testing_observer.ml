open! Core
module Connection = Agent_client.Connection
module Testing = Studio_testing.Testing_service

let run testing ~connection ~lease ~clock ~changed ~until =
  let rec receive () =
    let open Result.Let_syntax in
    match%bind Connection.next_owned_notification lease with
    | None -> Ok ()
    | Some envelope ->
      let%bind () = Testing.notify testing ~connection envelope in
      receive ()
  in
  let rec observe snapshot =
    Testing.await_after testing snapshot;
    changed ();
    observe (Testing.snapshot testing)
  in
  Exn.protect
    ~finally:(fun () ->
      Connection.release_notifications lease;
      Testing.disconnected testing ~connection;
      changed ())
    ~f:(fun () ->
      Eio.Switch.run (fun sw ->
        Eio.Fiber.fork_daemon ~sw (fun () ->
          Testing.run_observer testing ~clock;
          `Stop_daemon);
        Eio.Fiber.fork_daemon ~sw (fun () -> observe (Testing.snapshot testing));
        Eio.Fiber.first receive (fun () ->
          Eio.Promise.await until;
          Ok ())))
;;
