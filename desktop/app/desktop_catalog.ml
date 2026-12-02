open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect

type t =
  { mutable page : (Local_host.Retained.t P.Page.t, P.Error.t) Result.t option
  ; mutable epoch : int
  }

let create () = { page = None; epoch = 0 }

let clear t =
  t.epoch <- t.epoch + 1;
  t.page <- None
;;

let refresh t ~scope host ~is_current ~changed =
  t.epoch <- t.epoch + 1;
  let epoch = t.epoch in
  let f () = Local_host.sessions host in
  let on_result result =
    Effect.of_thunk (fun () ->
      if Int.equal epoch t.epoch && is_current ()
      then (
        t.page
        <- Some
             (Result.join
                (Result.map_error result ~f:(fun _ ->
                   P.Error.create
                     Internal_error
                     ~message:"Could not read the session catalog."
                     ~retryable:true
                     ())));
        changed ()))
  in
  Scope.start scope ~f ~on_result |> ignore
;;

let session_name (session : P.Session.t) =
  Option.value session.spec.display_name ~default:(P.Id.Session.to_string session.id)
;;

let session_status (session : P.Session.t) =
  match session.observed_state with
  | Stopped -> "Stopped"
  | Queued_for_slot -> "Queued"
  | Starting | Recovering -> "Starting"
  | Idle -> "Ready"
  | Running_turn _ -> "Running"
  | Compacting _ -> "Compacting"
  | Waiting_for_permission _ -> "Needs permission"
  | Stopping -> "Stopping"
  | Failed _ -> "Failed"
;;

let view t ~connected ~opening ~describe_error ~open_session =
  match t.page with
  | Some (Ok page) ->
    let rows =
      List.map page.items ~f:(fun retained ->
        let session = retained.Local_host.Retained.session in
        let reference = P.Session_lifecycle.Expected.reference retained.expected in
        { Session_library.key =
            Gpuio.Key.of_string_exn (P.Id.Session.to_string session.id)
        ; name = session_name session
        ; status = session_status session ^ " · This Mac"
        ; open_session = (fun () -> open_session reference)
        })
    in
    Session_library.Ready { rows; more = Option.is_some page.next_cursor }
  | Some (Error error) -> Unavailable (describe_error error)
  | None when opening || connected -> Loading
  | None ->
    Unavailable "Choose a local workspace and a ChatMD agent definition to open This Mac."
;;
