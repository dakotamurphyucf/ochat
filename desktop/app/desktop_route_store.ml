open! Core
module P = Agent_protocol
module Files = Private_storage
module Checkpoint = Desktop_route_checkpoint
module Session = Checkpoint.Session

let with_file ~env ~home ~mode f =
  let open Option.Let_syntax in
  let%bind home = Option.filter home ~f:Filename.is_absolute in
  Eio.Switch.run (fun sw ->
    let%bind components =
      List.map [ ".ochat"; "desktop" ] ~f:Files.Name.create |> Result.all |> Result.ok
    in
    let%bind directory =
      Files.Directory.open_or_create
        ~sw
        ~anchor:Eio.Path.(Eio.Stdenv.fs env / home)
        ~components
      |> Result.ok
    in
    let%bind file = Files.Name.create "workbench-route.json" |> Result.ok in
    let%bind lock = Files.Name.create "workbench-route.lock" |> Result.ok in
    let%bind _lease = Files.Lock.acquire directory lock ~sw ~mode |> Result.ok in
    f directory file)
;;

let load ~env ~home =
  with_file ~env ~home ~mode:Shared (fun directory file ->
    Option.bind
      (Result.ok
         (Files.Directory.read_bounded directory file ~max_bytes:Checkpoint.max_bytes))
      ~f:(fun bytes -> Result.ok (Checkpoint.decode bytes)))
  |> Option.value ~default:Sessions
;;

let save route ~env ~home =
  Option.is_some
    (with_file ~env ~home ~mode:Exclusive (fun directory file ->
       let open Option.Let_syntax in
       let%bind bytes = Result.ok (Checkpoint.encode route) in
       Files.Directory.replace_metadata directory file bytes |> Result.ok))
;;

type restoration =
  | Sessions_route
  | Runtime_hosts_route
  | Studio_route of Session.t option
  | Saved_history of Session.t * Agent_client.Projection.t
  | Recover_session of Session.t

let history_budget =
  P.History_budget.create ~max_entries:24 ~max_bytes:(512 * 1024)
  |> Result.map_error ~f:(fun (error : P.Error.t) -> error.message)
  |> Result.ok_or_failwith
;;

let restore (t : Checkpoint.t) ~env ~home =
  match t with
  | Sessions -> Sessions_route
  | Runtime_hosts -> Runtime_hosts_route
  | Studio origin -> Studio_route origin
  | Conversation target ->
    let snapshot =
      let open Option.Let_syntax in
      let%bind home = home in
      let%bind principal = Session.embedded_principal target in
      Eio.Time.with_timeout (Eio.Stdenv.clock env) 2. (fun () ->
        Local_host.read_retained_history
          ~env
          ~home
          ~reference:(Session.reference target)
          ~principal
          ~generation:(Session.generation target)
        |> Result.bind
             ~f:(Agent_client.Projection.install_bounded_snapshot history_budget)
        |> Result.map_error ~f:(fun _ -> `Unavailable))
      |> Result.ok
    in
    (match snapshot with
     | Some projection -> Saved_history (target, projection)
     | None -> Recover_session target)
;;

module Writer = struct
  type t =
    { env : Eio_unix.Stdenv.base
    ; home : string option
    ; lock : Eio.Mutex.t
    ; mutable requested : Checkpoint.t
    }

  let create ~env ~home requested = { env; home; lock = Eio.Mutex.create (); requested }

  let write t requested =
    Eio.Mutex.use_rw ~protect:true t.lock (fun () ->
      if Checkpoint.equal requested t.requested
      then ignore (save requested ~env:t.env ~home:t.home : bool))
  ;;

  let update t ~scope checkpoint =
    if not (Checkpoint.equal checkpoint t.requested)
    then (
      t.requested <- checkpoint;
      ignore
        (Gpuio_eio.Scope.start
           scope
           ~f:(fun () -> write t checkpoint)
           ~on_result:(fun _ -> Bonsai.Effect.Ignore)
         : Gpuio_eio.Scope.Task.t Or_error.t))
  ;;

  let flush t =
    Eio.Mutex.use_rw ~protect:true t.lock (fun () ->
      let rec save_latest () =
        let checkpoint = t.requested in
        ignore (save checkpoint ~env:t.env ~home:t.home : bool);
        if not (Checkpoint.equal checkpoint t.requested) then save_latest ()
      in
      save_latest ())
  ;;
end
