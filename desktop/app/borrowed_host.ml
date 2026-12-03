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
  ; approval_id : Ochat_desktop_ui.Workbench.Route.Approval_id.t
  ; runtime : Runtime.t
  ; watching : unit -> bool
  ; current : unit -> bool
  ; retire : unit -> unit
  }

let profile t = t.profile
let origin t = t.origin
let approval_id t = t.approval_id
let runtime t = t.runtime
let current t = t.current ()
let retire t = t.retire ()

let watch_unavailable () =
  P.Error.create
    Interrupted
    ~message:
      "Named runtime monitoring is unavailable. Reopen OChat before using a named \
       runtime."
    ~retryable:false
    ()
;;

let check_approval t =
  if not (t.watching ())
  then Error (watch_unavailable ())
  else (
    let%bind.Result () = Profiles.check_current t.store ~env:t.env t.profile in
    if t.watching () then Ok () else Error (watch_unavailable ()))
;;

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

type approval_check =
  | Confirmed
  | Approval_changed
  | Unavailable of P.Error.t

let reconcile_approval t ~still_selecting ~apply =
  let module Delivery = Ochat_desktop_hosts.Profile_delivery in
  let store = if t.watching () then Ok t.store else Error (watch_unavailable ()) in
  Delivery.reconcile store ~env:t.env ~allowed:still_selecting ~apply:(fun profiles ->
    let result =
      let%bind.Result () =
        if t.watching () then Ok () else Error (watch_unavailable ())
      in
      let%map.Result profiles = profiles in
      Delivery.resolve profiles ~still_current:(still_selecting ()) t.profile
    in
    apply
      (match result with
       | Ok (Current _) -> Confirmed
       | Ok (Replaced _ | Forgotten) -> Approval_changed
       | Ok Retired -> Unavailable (closing ())
       | Error error -> Unavailable error))
;;

let publish_current t ~still_selecting ~apply =
  reconcile_approval t ~still_selecting ~apply:(function
    | Confirmed -> apply (Ok ())
    | Approval_changed -> apply (Error (changed ()))
    | Unavailable error -> apply (Error error))
;;

let run_scoped ~scope ~env ~store profile ~features ~watching ~still_selecting ~on_open =
  let open Result.Let_syntax in
  let stopping, stop = Eio.Promise.create () in
  let still_running () = not (Eio.Promise.is_resolved stopping) in
  let still_opening () = still_running () && watching () && still_selecting () in
  let retire () = if still_running () then Eio.Promise.resolve stop () in
  let recheck () =
    if not (watching ())
    then Error (watch_unavailable ())
    else if still_running ()
    then (
      let%bind () = Profiles.check_current store ~env profile in
      if watching () then Ok () else Error (watch_unavailable ()))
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
          let approval_id = Ochat_desktop_ui.Workbench.Route.Approval_id.create () in
          let owner =
            { env
            ; store
            ; profile
            ; origin
            ; approval_id
            ; runtime
            ; watching
            ; current = (fun () -> still_running () && watching ())
            ; retire
            }
          in
          Scope.Expert.enqueue scope (fun () ->
            if still_opening () then on_open owner else retire ());
          Eio.Promise.await stopping;
          Ok ())))
;;
