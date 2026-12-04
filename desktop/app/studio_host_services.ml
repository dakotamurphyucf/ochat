open! Core
module Connection = Agent_client.Connection
module Authoring = Agent_client.Authoring
module Testing = Studio_testing.Testing_service
module Repl = Studio_repl.Repl_service
module Capture = Studio_testing.Run_capture

type t =
  { connection : Connection.t
  ; authoring : Authoring.t
  ; mutable testing : Testing.t option
  ; mutable repl : Repl.t option
  ; mutable retained_testing : Testing.t option
  ; mutable retained_repl : Repl.t option
  ; stopping : unit Eio.Promise.t
  ; stop : unit Eio.Promise.u
  ; retired : unit Eio.Promise.t
  ; mutable observing : bool
  ; mutable lease : Connection.notification_lease option
  }

let connection t = t.connection
let authoring t = t.authoring

let is_current t =
  (not (Eio.Promise.is_resolved t.stopping || Eio.Promise.is_resolved t.retired))
  && Authoring.is_on_connection t.authoring t.connection
;;

let retire t = ignore (Eio.Promise.try_resolve t.stop () : bool)
let await_retired t = Eio.Promise.await t.retired
let testing t = Option.filter t.testing ~f:(fun _ -> is_current t)
let repl t = Option.filter t.repl ~f:(fun _ -> is_current t)

let can_prepare t =
  Option.exists (testing t) ~f:Studio_saved_project.can_prepare
  || Option.exists (repl t) ~f:Repl.can_create
;;

let blocks_replacement t =
  Option.exists t.retained_testing ~f:(fun service ->
    Testing.Snapshot.activity (Testing.snapshot service)
    |> Testing.Activity.blocks_submission)
  || Option.exists t.retained_repl ~f:Repl.blocks_replacement
;;

let prepare_saved t ~root saved =
  if can_prepare t
  then Studio_saved_project.prepare_checked t.authoring ~root saved
  else Error (Agent_protocol.Error.invalid_request "No authorized saved Project service.")
;;

let rec retire_saved t capture =
  match testing t, repl t with
  | Some service, _ when Testing.retains_capture service capture ->
    Testing.await_after service (Testing.snapshot service);
    retire_saved t capture
  | _, Some service when Repl.retains_capture service capture ->
    Repl.await_after service (Repl.snapshot service);
    retire_saved t capture
  | _ -> ignore (Capture.close capture : (_, _) result)
;;

let admit prior ~create ~reconnect =
  match prior with
  | None -> Result.ok (create ())
  | Some service -> Result.map (reconnect service) ~f:(fun () -> service) |> Result.ok
;;

let with_connection ?previous connection ~f =
  let open Result.Let_syntax in
  if Option.exists previous ~f:(fun prior -> not (Eio.Promise.is_resolved prior.retired))
  then
    Error
      (Agent_protocol.Error.invalid_request "Retire the original Studio binding first.")
  else (
    let%bind authoring = Authoring.create connection in
    let prior_testing = Option.bind previous ~f:(fun prior -> prior.retained_testing) in
    let prior_repl = Option.bind previous ~f:(fun prior -> prior.retained_repl) in
    let stopping, stop = Eio.Promise.create () in
    let retired, finish = Eio.Promise.create () in
    let t =
      { connection
      ; authoring
      ; testing = None
      ; repl = None
      ; retained_testing = prior_testing
      ; retained_repl = prior_repl
      ; stopping
      ; stop
      ; retired
      ; observing = false
      ; lease = None
      }
    in
    Exn.protect
      ~finally:(fun () ->
        retire t;
        Option.iter t.lease ~f:Connection.release_notifications;
        Option.iter t.testing ~f:(fun service -> Testing.disconnected service ~connection);
        Option.iter t.repl ~f:(fun service -> Repl.disconnected service ~connection);
        Eio.Promise.resolve finish ())
      ~f:(fun () ->
        t.testing
        <- admit
             prior_testing
             ~create:(fun () -> Testing.create ~authoring connection)
             ~reconnect:(fun testing -> Testing.reconnect ~authoring testing ~connection);
        t.retained_testing <- Option.first_some t.testing prior_testing;
        t.repl
        <- admit
             prior_repl
             ~create:(fun () -> Repl.create ~authoring connection)
             ~reconnect:(fun repl -> Repl.reconnect ~authoring repl ~connection);
        t.retained_repl <- Option.first_some t.repl prior_repl;
        let%bind lease =
          if not (is_current t)
          then
            Error
              (Agent_protocol.Error.invalid_request "The Studio initialization changed.")
          else if Option.is_some t.testing || Option.is_some t.repl
          then Result.map (Connection.claim_notifications connection) ~f:Option.some
          else Ok None
        in
        t.lease <- lease;
        f t))
;;

let observe t ~clock ~changed =
  let wait () =
    Eio.Promise.await t.stopping;
    Ok ()
  in
  if Eio.Promise.is_resolved t.retired || t.observing
  then invalid_arg "Studio observation has already ended or started";
  t.observing <- true;
  match t.lease with
  | None -> wait ()
  | Some lease ->
    let rec receive () =
      let open Result.Let_syntax in
      match%bind Connection.next_owned_notification lease with
      | None -> Ok ()
      | Some envelope ->
        (* Hints can accelerate each service's own authoritative read. A disallowed
           or malformed hint must not stop the other service's observation. *)
        Option.iter t.testing ~f:(fun service ->
          ignore
            (Testing.notify service ~connection:t.connection envelope : (_, _) result));
        Option.iter t.repl ~f:(fun service ->
          ignore (Repl.notify service ~connection:t.connection envelope : (_, _) result));
        receive ()
    in
    let rec observe_changes snapshot await_after previous =
      await_after previous;
      changed ();
      observe_changes snapshot await_after (snapshot ())
    in
    Eio.Switch.run (fun sw ->
      let watch ~snapshot ~await_after ~run =
        Eio.Fiber.fork_daemon ~sw (fun () ->
          run ();
          `Stop_daemon);
        Eio.Fiber.fork_daemon ~sw (fun () ->
          observe_changes snapshot await_after (snapshot ()))
      in
      Option.iter t.testing ~f:(fun service ->
        watch
          ~snapshot:(fun () -> Testing.snapshot service)
          ~await_after:(Testing.await_after service)
          ~run:(fun () -> Testing.run_observer service ~clock));
      Option.iter t.repl ~f:(fun service ->
        watch
          ~snapshot:(fun () -> Repl.snapshot service)
          ~await_after:(Repl.await_after service)
          ~run:(fun () -> Repl.run_observer service ~clock));
      Eio.Fiber.first receive wait)
;;
