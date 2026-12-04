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
  ; mutable retrying : bool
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
let error code message = Agent_protocol.Error.create code ~message ~retryable:true ()
let interrupted = error Interrupted "The Studio binding was retired."

let within_binding t f =
  if not (is_current t)
  then Error interrupted
  else
    Eio.Fiber.first
      (fun () ->
         Eio.Promise.await t.stopping;
         Error interrupted)
      f
;;

let perform_repl t ~service ~current ~admit ~verify action =
  let still_current () = Option.exists (repl t) ~f:(phys_equal service) && current () in
  within_binding t (fun () ->
    let open Result.Let_syntax in
    let%bind () = if still_current () then Ok () else Error interrupted in
    let%bind () = verify () in
    Repl.perform ~admit:(fun () -> still_current () && admit ()) service action)
;;

let needs_recovery service retained = Option.is_none service && Option.is_some retained
let can_retry_testing t = is_current t && needs_recovery t.testing t.retained_testing
let can_retry_repl t = is_current t && needs_recovery t.repl t.retained_repl
let can_retry_admission t = can_retry_testing t || can_retry_repl t
let owns_repl t = Option.exists t.retained_repl ~f:Repl.owns_console

let can_prepare t =
  Option.exists (testing t) ~f:Studio_saved_project.can_prepare
  || Option.exists (repl t) ~f:Repl.can_create
;;

let testing_blocks_replacement t =
  Option.exists t.retained_testing ~f:(fun service ->
    Testing.Snapshot.activity (Testing.snapshot service)
    |> Testing.Activity.blocks_submission)
;;

let prepare_saved t ~root saved =
  if can_prepare t
  then Studio_saved_project.prepare_checked t.authoring ~root saved
  else Error (Agent_protocol.Error.invalid_request "No authorized saved Project service.")
;;

let retire_saved t capture =
  let rec wait () =
    match testing t, repl t with
    | Some service, _ when Testing.retains_capture service capture ->
      Testing.await_after service (Testing.snapshot service);
      wait ()
    | _, Some service when Repl.retains_capture service capture ->
      Repl.await_after service (Repl.snapshot service);
      wait ()
    | _ -> ()
  in
  Exn.protect
    ~finally:(fun () ->
      Eio.Cancel.protect (fun () -> ignore (Capture.close capture : (_, _) result)))
    ~f:(fun () -> Eio.Fiber.first wait (fun () -> Eio.Promise.await t.stopping))
;;

let recover t =
  let open Result.Let_syntax in
  let testing =
    if can_retry_testing t
    then
      Option.value_map t.retained_testing ~default:(Ok ()) ~f:(fun testing ->
        let%map () =
          Testing.reconnect ~authoring:t.authoring testing ~connection:t.connection
        in
        t.testing <- Some testing)
    else Ok ()
  in
  let repl =
    if can_retry_repl t
    then
      Option.value_map t.retained_repl ~default:(Ok ()) ~f:(fun repl ->
        let%bind () = Repl.await_retired_request repl in
        let%map () =
          Repl.reconnect ~authoring:t.authoring repl ~connection:t.connection
        in
        t.repl <- Some repl)
    else Ok ()
  in
  Result.bind testing ~f:(fun () -> repl)
;;

let retry_admission t =
  within_binding t (fun () ->
    if t.retrying
    then Error (error Invalid_state "Studio service recovery is already running.")
    else (
      t.retrying <- true;
      Exn.protect ~finally:(fun () -> t.retrying <- false) ~f:(fun () -> recover t)))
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
      ; retrying = false
      ; lease = None
      }
    in
    Exn.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
          retire t;
          Option.iter t.lease ~f:Connection.release_notifications;
          Option.iter t.testing ~f:(fun service ->
            Testing.disconnected service ~connection);
          Option.iter t.repl ~f:(fun service -> Repl.disconnected service ~connection);
          Eio.Promise.resolve finish ()))
      ~f:(fun () ->
        if Option.is_none prior_testing
        then (
          t.testing <- Result.ok (Testing.create ~authoring connection);
          t.retained_testing <- t.testing);
        if Option.is_none prior_repl
        then (
          t.repl <- Result.ok (Repl.create ~authoring connection);
          t.retained_repl <- t.repl);
        ignore (recover t : (unit, Agent_protocol.Error.t) result);
        let%bind lease =
          if not (is_current t)
          then
            Error
              (Agent_protocol.Error.invalid_request "The Studio initialization changed.")
          else if Option.is_some t.retained_testing || Option.is_some t.retained_repl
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
      Option.iter t.retained_testing ~f:(fun service ->
        watch
          ~snapshot:(fun () -> Testing.snapshot service)
          ~await_after:(Testing.await_after service)
          ~run:(fun () -> Testing.run_observer service ~clock));
      Option.iter t.retained_repl ~f:(fun service ->
        watch
          ~snapshot:(fun () -> Repl.snapshot service)
          ~await_after:(Repl.await_after service)
          ~run:(fun () -> Repl.run_observer service ~clock));
      Eio.Fiber.first receive wait)
;;
