open! Core
module P = Agent_protocol
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Delivery = Ochat_desktop_hosts.Profile_delivery

type opened = (Borrowed_host.t, P.Error.t) result

type t =
  { env : Eio_unix.Stdenv.base
  ; scope : Scope.t
  ; store : (Borrowed_host.Profiles.t, P.Error.t) result
  ; mutable runtimes : Borrowed_host.t list
  ; wake : Eio.Condition.t
  ; mutable refresh_requested : bool
  }

let create ~env ~scope =
  let store = Borrowed_host.Profiles.create ~home:(Sys.getenv "HOME") in
  { env
  ; scope
  ; store
  ; runtimes = []
  ; wake = Eio.Condition.create ()
  ; refresh_requested = false
  }
;;

let request_refresh t =
  t.refresh_requested <- true;
  Eio.Condition.broadcast t.wake
;;

let reconcile t rows ~revoked =
  let obsolete, current =
    List.partition_tf t.runtimes ~f:(fun owner ->
      match Delivery.resolve rows ~still_current:true (Borrowed_host.profile owner) with
      | Replaced _ | Forgotten -> true
      | Current _ | Retired -> false)
  in
  t.runtimes <- current;
  List.iter obsolete ~f:(fun owner ->
    Borrowed_host.retire owner;
    revoked owner)
;;

let watch t ~revoked ~confirmed ~unavailable =
  Scope.start
    t.scope
    ~f:(fun () ->
      let clock = Eio.Stdenv.clock t.env in
      while true do
        if not t.refresh_requested
        then
          if List.is_empty t.runtimes
          then Eio.Condition.await_no_mutex t.wake
          else
            Eio.Fiber.first
              (fun () -> Eio.Condition.await_no_mutex t.wake)
              (fun () -> Eio.Time.sleep clock 1.);
        t.refresh_requested <- false;
        if not (List.is_empty t.runtimes)
        then
          Delivery.reconcile
            t.store
            ~env:t.env
            ~allowed:(fun () -> true)
            ~apply:(function
              | Error error -> unavailable error
              | Ok rows ->
                reconcile t rows ~revoked;
                List.iter t.runtimes ~f:confirmed)
      done)
    ~on_result:(fun _ -> Effect.Ignore)
  |> ignore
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

let open_ t profile ~features ~still_selecting =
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
    let on_open owner =
      match find t profile with
      | None ->
        t.runtimes <- owner :: t.runtimes;
        request_refresh t;
        complete (Ok owner)
      | Some result ->
        Borrowed_host.retire owner;
        complete result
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
             ~still_selecting
             ~on_open)
         ~on_result
     with
     | Ok _ -> Eio.Promise.await ready
     | Error _ -> Error (interrupted ()))
;;
