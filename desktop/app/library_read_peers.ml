open! Core
module P = Agent_protocol
module C = Agent_client.Connection
module Profile = Ochat_desktop_hosts.Runtime_profile
module Observation = Ochat_desktop_hosts.Profile_observation
module Scope = Gpuio_eio.Scope
module Authority = Library_service.Scope
module Var = Bonsai.Cont.Expert.Var

type connected =
  { authority : Authority.t
  ; initialized : P.Initialize.Response.t
  }

type connection_result =
  (P.Initialize.Response.t Profile.verification, P.Error.t) Result.t

type entry =
  { profile : Profile.t
  ; ready : connection_result Eio.Promise.t
  ; deliver : connection_result Eio.Promise.u
  ; stopping : unit Eio.Promise.t
  ; stop : unit Eio.Promise.u
  ; mutable release_observer : unit -> unit
  ; mutable connected : connected option
  }

type t =
  { env : Eio_unix.Stdenv.base
  ; scope : Scope.t
  ; authority : Profile.t -> current:(unit -> bool) -> Authority.t
  ; observe :
      Profile.t
      -> still_visible:(unit -> bool)
      -> notify:(Observation.update -> unit)
      -> unit
      -> unit
  ; changed : unit -> unit
  ; revision : int Var.t
  ; mutable peers : entry String.Map.t
  }

let create ~env ~scope ~authority ~observe ~changed =
  { env
  ; scope
  ; authority
  ; observe
  ; changed
  ; revision = Var.create 0
  ; peers = String.Map.empty
  }
;;

let changes t = Var.value t.revision

let publish t =
  Var.set t.revision (Var.get t.revision + 1);
  t.changed ()
;;

let retired () =
  P.Error.create
    Interrupted
    ~message:"This runtime's catalog is disconnected. Reconnect in Runtime hosts."
    ~retryable:true
    ()
;;

let current t entry =
  Option.exists (Map.find t.peers (Profile.name entry.profile)) ~f:(phys_equal entry)
  && Scope.is_active t.scope
;;

let settle entry result =
  if not (Eio.Promise.is_resolved entry.ready)
  then Eio.Promise.resolve entry.deliver result
;;

let retire t entry error =
  let name = Profile.name entry.profile in
  if Option.exists (Map.find t.peers name) ~f:(phys_equal entry)
  then (
    t.peers <- Map.remove t.peers name;
    entry.release_observer ();
    settle entry (Error error);
    Eio.Promise.resolve entry.stop ();
    publish t)
;;

let selected_entry t profile =
  Option.bind
    (Map.find t.peers (Profile.name profile))
    ~f:(fun entry ->
      match Profile.same_approval entry.profile profile with
      | Ok true when current t entry -> Some entry
      | Ok _ | Error _ -> None)
;;

let connected t profile =
  Option.bind (selected_entry t profile) ~f:(fun entry -> entry.connected)
;;

let authority t profile = Option.map (connected t profile) ~f:(fun c -> c.authority)

let initialization t profile =
  Option.map (connected t profile) ~f:(fun c -> c.initialized)
;;

let profiles t =
  Map.data t.peers
  |> List.filter_map ~f:(fun entry ->
    Option.some_if (current t entry && Option.is_some entry.connected) entry.profile)
;;

let disconnect t profile initialized ~still_selecting =
  match selected_entry t profile with
  | Some ({ connected = Some connected; _ } as entry)
    when phys_equal initialized connected.initialized && still_selecting () ->
    Authority.publish
      (Authority.restrict connected.authority ~current:still_selecting)
      (fun () -> retire t entry (retired ()))
  | _ -> Error (retired ())
;;

let rec await_disconnect notifications =
  match C.next_owned_notification notifications with
  | Ok (Some _) -> await_disconnect notifications
  | Ok None -> retired ()
  | Error error -> error
;;

let timeout () =
  P.Error.create
    Interrupted
    ~message:"Could not connect to this runtime."
    ~retryable:true
    ()
;;

let connect_peer t entry ~sw ~still_selecting =
  let open Result.Let_syntax in
  let authority = t.authority entry.profile ~current:(fun () -> current t entry) in
  let selecting () = current t entry && still_selecting () in
  let recheck () = Authority.check authority in
  let clock = Eio.Stdenv.clock t.env in
  let%bind connected =
    Eio.Time.with_timeout clock 10. (fun () ->
      Ok
        (Profile.connect
           entry.profile
           ~sw
           ~env:t.env
           ~still_current:selecting
           ~recheck
           ~notification_capacity:16
           ~features:Library_service.features
           ()))
    |> Result.map_error ~f:(fun `Timeout -> timeout ())
    |> Result.join
  in
  match connected with
  | Mismatch mismatch ->
    settle entry (Ok (Mismatch mismatch));
    Ok ()
  | Verified { connection; initialized } ->
    Exn.protect
      ~finally:(fun () -> Eio.Cancel.protect (fun () -> C.close connection))
      ~f:(fun () ->
        let%bind authority = Authority.with_read_peer authority ~clock connection in
        let%bind notifications = C.claim_notifications connection in
        Exn.protect
          ~finally:(fun () -> C.release_notifications notifications)
          ~f:(fun () ->
            let%bind () =
              Authority.publish
                (Authority.restrict authority ~current:selecting)
                (fun () ->
                   entry.connected <- Some { authority; initialized };
                   settle entry (Ok (Verified initialized));
                   publish t)
            in
            let error = await_disconnect notifications in
            retire t entry error;
            Error error))
;;

let maximum_peers = 8

let connect t profile ~still_selecting =
  if not (still_selecting () && Scope.is_active t.scope)
  then Error (retired ())
  else (
    let name = Profile.name profile in
    Option.iter (Map.find t.peers name) ~f:(fun previous ->
      retire t previous (retired ()));
    if Map.length t.peers >= maximum_peers
    then
      Error
        (P.Error.create
           Resource_limit
           ~message:"This app has reached its limit for connected named catalogs."
           ~retryable:true
           ())
    else (
      let ready, deliver = Eio.Promise.create () in
      let stopping, stop = Eio.Promise.create () in
      let entry =
        { profile
        ; ready
        ; deliver
        ; stopping
        ; stop
        ; release_observer = ignore
        ; connected = None
        }
      in
      t.peers <- Map.set t.peers ~key:name ~data:entry;
      let release =
        t.observe
          profile
          ~still_visible:(fun () -> current t entry)
          ~notify:(function
            | Current -> ()
            | Changed _ -> retire t entry (retired ())
            | Unavailable error | Monitoring_failed error -> retire t entry error)
      in
      if current t entry
      then (
        entry.release_observer <- release;
        let f () =
          Exn.protect
            ~finally:(fun () -> retire t entry (retired ()))
            ~f:(fun () ->
              let outcome =
                Eio.Switch.run (fun sw ->
                  Eio.Fiber.first
                    (fun () ->
                       Eio.Promise.await entry.stopping;
                       Ok ())
                    (fun () -> connect_peer t entry ~sw ~still_selecting))
              in
              Result.iter_error outcome ~f:(retire t entry))
        in
        match Scope.start t.scope ~f ~on_result:(fun _ -> Bonsai.Effect.Ignore) with
        | Ok _ -> ()
        | Error _ -> retire t entry (retired ()))
      else release ();
      match Eio.Promise.await ready with
      | result -> result
      | exception exn ->
        retire t entry (retired ());
        raise exn))
;;
