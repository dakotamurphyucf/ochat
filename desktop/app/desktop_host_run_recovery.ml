open! Core
module Request = Desktop_host_run_request
module P = Agent_protocol
module Hosts = Desktop_hosts
module Library = Library_service.Scope
module Task_scope = Gpuio_eio.Scope
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect

type access =
  { authority : Hosts.Profile.t -> current:(unit -> bool) -> Library.t
  ; pending : Hosts.Profile.t -> Request.t list
  ; owns : Hosts.Profile.t -> Request.t -> bool
  }

type status =
  | Unknown
  | Checking
  | Observed of Request.outcome

type row =
  { key : P.Idempotency_key.t
  ; status : status
  ; check : (unit -> Ochat_desktop_ui.Workbench.action) option
  }

type entry =
  { request : Request.t
  ; scope : Library.t
  ; mutable visible : bool
  ; mutable status : status
  }

type t =
  { tasks : Task_scope.t
  ; access : access
  ; changes : int Cont.Expert.Var.t
  ; mutable serial : int
  ; mutable owner : Hosts.verified option
  ; mutable entries : entry list
  }

let publish t =
  t.serial <- t.serial + 1;
  Cont.Expert.Var.set t.changes t.serial
;;

let selected t entry =
  Request.current entry.request
  && Library.is_current entry.scope
  && List.exists t.entries ~f:(phys_equal entry)
;;

let observe t entry ~f =
  let finish observation =
    if List.exists t.entries ~f:(phys_equal entry)
    then (
      let observation = Option.filter observation ~f:(fun _ -> selected t entry) in
      entry.visible <- Option.is_some observation;
      Option.iter observation ~f:(fun status -> entry.status <- status);
      publish t)
  in
  let run () =
    let%bind.Result status = f () in
    let%bind.Result () = Request.verify entry.request entry.scope in
    Library.publish entry.scope (fun () -> finish (Some status))
  in
  match
    Task_scope.start t.tasks ~f:run ~on_result:(function
      | Ok (Ok ()) -> Effect.Ignore
      | _ -> Effect.of_thunk (fun () -> finish None))
  with
  | Ok _ -> ()
  | Error _ -> finish None
;;

let check t entry () =
  Effect.of_thunk (fun () ->
    if selected t entry && entry.visible
    then (
      match entry.status with
      | Checking | Observed (Failed _ | Committed _) -> ()
      | Unknown | Observed (Pending | Missing | Unavailable) ->
        entry.status <- Checking;
        publish t;
        observe t entry ~f:(fun () ->
          match Request.check entry.request entry.scope with
          | Ok outcome -> Ok (Observed outcome)
          | Error _ -> Ok (Observed Unavailable))))
;;

let same_owner left right =
  Hosts.verified_current left
  && Hosts.verified_current right
  && phys_equal (Hosts.verified_profile left) (Hosts.verified_profile right)
;;

let install t (owner, requests) =
  Effect.of_thunk (fun () ->
    if not (Option.equal same_owner t.owner owner) then t.entries <- [];
    t.owner <- owner;
    Option.iter owner ~f:(fun verified ->
      if Hosts.verified_current verified
      then (
        let profile = Hosts.verified_profile verified in
        let keep entry =
          selected t entry
          && (List.exists requests ~f:(Request.equal entry.request)
              ||
              match entry.status with
              | Checking | Observed (Failed _ | Committed _) -> true
              | _ -> false)
        in
        t.entries <- List.filter t.entries ~f:keep;
        List.iter requests ~f:(fun request ->
          if
            not
              (List.exists t.entries ~f:(fun entry -> Request.equal entry.request request))
          then (
            let current () =
              Hosts.verified_current verified && t.access.owns profile request
            in
            let scope = t.access.authority profile ~current in
            let entry = { request; scope; visible = false; status = Unknown } in
            t.entries <- entry :: t.entries;
            observe t entry ~f:(fun () -> Ok Unknown)))));
    publish t)
;;

let component ~hosts ~window ~model_changes ~access graph =
  let open Cont.Let_syntax in
  let t =
    { tasks = Gpuio_eio.App.Window.scope window
    ; access
    ; changes = Cont.Expert.Var.create 0
    ; serial = 0
    ; owner = None
    ; entries = []
    }
  in
  let selection =
    let%arr _model = model_changes
    and _host = Hosts.changes hosts in
    match Hosts.selection hosts, Hosts.verified hosts with
    | Named (_, Verified initialized), Some verified
      when P.Principal.has_scope initialized.principal Send_messages
           && P.Principal.has_scope initialized.principal View_session_transcript ->
      Some verified, access.pending (Hosts.verified_profile verified)
    | _ -> None, []
  in
  Cont.Edge.on_change
    selection
    ~equal:(fun (a, x) (b, y) ->
      Option.equal same_owner a b && List.equal Request.equal x y)
    ~callback:(Cont.return (install t))
    graph;
  let%arr owner, _ = selection
  and _revision = Cont.Expert.Var.value t.changes in
  if not (Option.equal same_owner t.owner owner)
  then []
  else
    List.filter_map t.entries ~f:(fun entry ->
      if entry.visible && selected t entry
      then (
        let actionable =
          match entry.status with
          | Unknown | Observed (Pending | Missing | Unavailable) -> true
          | Checking | Observed (Failed _ | Committed _) -> false
        in
        Some
          { key = Request.key entry.request
          ; status = entry.status
          ; check = Option.some_if actionable (check t entry)
          })
      else None)
;;
