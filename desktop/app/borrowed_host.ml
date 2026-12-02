open! Core
module P = Agent_protocol
module Scope = Gpuio_eio.Scope
module Profile = Ochat_desktop_hosts.Runtime_profile
module Profiles = Ochat_desktop_hosts.Runtime_profiles
module Runtime = Ochat_desktop_session.Session_runtime

type t =
  { env : Eio_unix.Stdenv.base
  ; store : Profiles.t
  ; profile : Profile.t
  ; origin : Desktop_session_pool.Origin.t
  ; runtime : Runtime.t
  ; retire : unit -> unit
  }

let profile t = t.profile
let origin t = t.origin
let runtime t = t.runtime
let retire t = t.retire ()
let check_approval t = Profiles.check_current t.store ~env:t.env t.profile

let closing () =
  P.Error.create
    Interrupted
    ~message:"The runtime selection is no longer active."
    ~retryable:false
    ()
;;

let changed () =
  P.Error.create
    Permission_denied
    ~message:"The verified host or account no longer matches this pairing."
    ~retryable:false
    ()
;;

let publish_current t ~still_selecting ~apply =
  let module Delivery = Ochat_desktop_hosts.Profile_delivery in
  Delivery.reconcile
    (Ok t.store)
    ~env:t.env
    ~allowed:still_selecting
    ~apply:(fun profiles ->
      let result =
        let%bind.Result profiles = profiles in
        match Delivery.resolve profiles ~still_current:(still_selecting ()) t.profile with
        | Current _ -> Ok ()
        | Replaced _ | Forgotten -> Error (changed ())
        | Retired -> Error (closing ())
      in
      apply result)
;;

let run_scoped ~scope ~env ~store profile ~features ~still_selecting ~on_open =
  let open Result.Let_syntax in
  let stopping, stop = Eio.Promise.create () in
  let still_running () = not (Eio.Promise.is_resolved stopping) in
  let still_opening () = still_running () && still_selecting () in
  let retire () = if still_running () then Eio.Promise.resolve stop () in
  let recheck () =
    if still_running ()
    then Profiles.check_current store ~env profile
    else Error (changed ())
  in
  let%bind unregister =
    Scope.on_cancel scope retire |> Result.map_error ~f:(fun _ -> closing ())
  in
  Exn.protect ~finally:unregister ~f:(fun () ->
    let%bind initialized =
      Eio.Switch.run (fun sw ->
        let%bind verified =
          Profile.probe
            (Profile.descriptor profile)
            ~sw
            ~env
            ~still_current:still_opening
            ~recheck
            ~expected:(Profile.authority profile)
            ()
        in
        match verified with
        | Profile.Verified initialized -> Ok initialized
        | Mismatch _ -> Error (changed ()))
    in
    let connect ~sw ~max_inbound_event_bytes =
      let%bind verified =
        Profile.connect
          profile
          ~sw
          ~env
          ~still_current:still_running
          ~recheck
          ~notification_capacity:64
          ?max_inbound_event_bytes
          ~features
          ()
      in
      match verified with
      | Profile.Verified owned -> Ok owned.connection
      | Mismatch _ -> Error (changed ())
    in
    (* The application signals the owner to join its controllers. Keep their
       connection fibers available for exact Detach and logical-client close. *)
    Eio.Cancel.protect (fun () ->
      Runtime.with_borrowed_scoped
        ~authority:(Runtime.Authority.of_initialized initialized)
        ~verify:recheck
        ~connect
        ~f:(fun runtime ->
          let origin = Desktop_session_pool.Origin.named_approval () in
          let owner = { env; store; profile; origin; runtime; retire } in
          Scope.Expert.enqueue scope (fun () ->
            if still_opening () then on_open owner else retire ());
          Eio.Promise.await stopping;
          Ok ())))
;;
