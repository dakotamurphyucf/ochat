open! Core
module P = Agent_protocol
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Delivery = Ochat_desktop_hosts.Profile_delivery
module Observation = Ochat_desktop_hosts.Profile_observation
module Watch = Ochat_desktop_hosts.Approval_watch

type opened = (Borrowed_host.t, P.Error.t) result
type approval_update = Observation.update

type t =
  { env : Eio_unix.Stdenv.base
  ; scope : Scope.t
  ; store : (Borrowed_host.Profiles.t, P.Error.t) result
  ; mutable runtimes : Borrowed_host.t list
  ; mutable revoked : Borrowed_host.t -> unit
  ; mutable observers : Observation.t list
  ; watch : Watch.t
  ; wake : Eio.Condition.t
  ; mutable refresh_requested : bool
  }

let create ?(home = Sys.getenv "HOME") ~env ~scope () =
  let store = Borrowed_host.Profiles.create ~home in
  { env
  ; scope
  ; store
  ; runtimes = []
  ; revoked = ignore
  ; observers = []
  ; watch = Watch.create ()
  ; wake = Eio.Condition.create ()
  ; refresh_requested = false
  }
;;

let watching t () = Watch.available t.watch

let request_refresh t =
  if watching t ()
  then (
    t.refresh_requested <- true;
    Eio.Condition.broadcast t.wake)
;;

let observe_approval t ~profile ~still_visible ~notify =
  let observer = Observation.create ~profile ~still_visible ~notify in
  t.observers <- observer :: t.observers;
  if watching t ()
  then request_refresh t
  else Observation.failed observer (Borrowed_host.watch_unavailable ());
  fun () ->
    t.observers
    <- List.filter t.observers ~f:(fun current -> not (phys_equal current observer))
;;

let needs_observation t =
  (not (List.is_empty t.runtimes)) || List.exists t.observers ~f:Observation.visible
;;

let reconcile t rows =
  let obsolete, current =
    List.partition_tf t.runtimes ~f:(fun owner ->
      match Delivery.resolve rows ~still_current:true (Borrowed_host.profile owner) with
      | Replaced _ | Forgotten -> true
      | Current _ | Retired -> false)
  in
  t.runtimes <- current;
  List.iter obsolete ~f:(fun owner ->
    Borrowed_host.retire owner;
    t.revoked owner)
;;

let watch t ~revoked ~confirmed ~unavailable ~failed =
  let watch_approvals () =
    let clock = Eio.Stdenv.clock t.env in
    while true do
      if not t.refresh_requested
      then
        if not (needs_observation t)
        then Eio.Condition.await_no_mutex t.wake
        else
          Eio.Fiber.first
            (fun () -> Eio.Condition.await_no_mutex t.wake)
            (fun () -> Eio.Time.sleep clock 1.);
      t.refresh_requested <- false;
      if needs_observation t
      then (
        let observers_at_read = t.observers in
        Delivery.reconcile t.store ~env:t.env ~allowed:(watching t) ~apply:(fun current ->
          (match current with
           | Error error when not (List.is_empty t.runtimes) -> unavailable error
           | Error _ -> ()
           | Ok rows ->
             reconcile t rows;
             List.iter t.runtimes ~f:confirmed);
          List.iter observers_at_read ~f:(fun observer ->
            if List.mem t.observers observer ~equal:phys_equal
            then Observation.checked observer current)))
    done
  in
  let register ~on_exit =
    t.revoked <- revoked;
    let%bind.Or_error unregister = Scope.on_cancel t.scope on_exit in
    let finish () = Exn.protect ~f:unregister ~finally:on_exit in
    match
      Scope.start
        t.scope
        ~f:(fun () -> Exn.protect ~f:watch_approvals ~finally:finish)
        ~on_result:(fun _ -> Effect.of_thunk finish)
    with
    | Ok _ -> Ok ()
    | Error error ->
      unregister ();
      Error error
    | exception exn ->
      let backtrace = Stdlib.Printexc.get_raw_backtrace () in
      (match unregister () with
       | () | (exception _) -> ());
      Stdlib.Printexc.raise_with_backtrace exn backtrace
  in
  Watch.start t.watch ~register ~on_failure:(fun () ->
    let owners = t.runtimes in
    t.runtimes <- [];
    let observers = t.observers in
    t.observers <- [];
    let error = Borrowed_host.watch_unavailable () in
    List.iter owners ~f:(fun owner ->
      Borrowed_host.retire owner;
      failed owner error);
    List.iter observers ~f:(fun observer -> Observation.failed observer error))
;;

let interrupted () =
  P.Error.create
    Interrupted
    ~message:"The originating runtime selection is no longer active."
    ~retryable:false
    ()
;;

let find t profile =
  List.find_map t.runtimes ~f:(fun owner ->
    match Borrowed_host.Profile.same_approval (Borrowed_host.profile owner) profile with
    | Ok false -> None
    | Ok true -> Some (Ok owner)
    | Error failure -> Some (Error failure))
;;

let current t profile =
  if watching t () then Option.bind (find t profile) ~f:Result.ok else None
;;

let open_ t profile ~features ~still_selecting =
  if not (watching t ())
  then Error (Borrowed_host.watch_unavailable ())
  else (
    match find t profile with
    | Some (Error failure) -> Error failure
    | Some (Ok owner) ->
      let%bind.Result () = Borrowed_host.check_approval owner in
      if still_selecting () then Ok owner else Error (interrupted ())
    | None ->
      let%bind.Result store = t.store in
      let ready, deliver = Eio.Promise.create () in
      let complete (result : opened) =
        if not (Eio.Promise.is_resolved ready) then Eio.Promise.resolve deliver result
      in
      let reject owner error =
        Borrowed_host.retire owner;
        complete (Error error)
      in
      let on_open owner =
        Delivery.reconcile
          t.store
          ~env:t.env
          ~allowed:(fun () -> true)
          ~apply:(function
            | Error error -> reject owner error
            | Ok rows ->
              reconcile t rows;
              if not (watching t ())
              then reject owner (Borrowed_host.watch_unavailable ())
              else (
                match
                  Delivery.resolve rows ~still_current:(still_selecting ()) profile
                with
                | Retired -> reject owner (interrupted ())
                | Replaced _ | Forgotten -> reject owner (Borrowed_host.changed ())
                | Current _ ->
                  (match find t profile with
                   | None ->
                     t.runtimes <- owner :: t.runtimes;
                     request_refresh t;
                     complete (Ok owner)
                   | Some result ->
                     Borrowed_host.retire owner;
                     complete result)))
      in
      let on_result result =
        Effect.of_thunk (fun () ->
          match result with
          | Ok (Error failure) -> complete (Error failure)
          | Ok (Ok ()) | Error _ -> complete (Error (interrupted ())))
      in
      (match
         Scope.start
           t.scope
           ~f:(fun () ->
             Borrowed_host.run_scoped
               ~scope:t.scope
               ~env:t.env
               ~store
               profile
               ~features
               ~watching:(watching t)
               ~still_selecting
               ~on_open)
           ~on_result
       with
       | Ok _ -> Eio.Promise.await ready
       | Error _ -> Error (interrupted ())))
;;
