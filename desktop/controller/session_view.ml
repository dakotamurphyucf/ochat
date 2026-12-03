open! Core
module P = Agent_protocol
module C = Agent_client
module Pending = Session_intent.Pending

module State = struct
  type revision = int64

  type view =
    | Opening
    | Unattached of P.Session_ref.t * P.Error.t option
    | Created_unattached of P.Session_ref.t * P.Error.t option
    | Ready of
        { projection : C.Projection.t
        ; mode : P.Session.attachment_mode
        }
    | Recovering of C.Projection.t option * C.Reconnect.status
    | Failed of P.Error.t
    | Access_fenced of P.Error.t
    | Detached

  type t =
    { revision : revision
    ; session : P.Session_ref.t option
    ; view : view
    ; pending : Pending.t list
    ; observed_work : bool
    ; fenced_command : bool
    ; can_reconnect_verified : bool
    }

  let revision t = t.revision
  let compare_revision = Int64.compare
  let session t = t.session
  let view t = t.view
  let pending t = t.pending
  let observed_work t = t.observed_work
  let fenced_command t = t.fenced_command
  let can_reconnect_verified t = t.can_reconnect_verified
end

module Signal = struct
  type t =
    { promise : unit Eio.Promise.t
    ; resolve : unit Eio.Promise.u
    }

  let create () =
    let promise, resolve = Eio.Promise.create () in
    { promise; resolve }
  ;;

  let await t = Eio.Promise.await t.promise
  let resolved t = Eio.Promise.is_resolved t.promise
  let resolve t = if not (resolved t) then Eio.Promise.resolve t.resolve ()
end

type t =
  { domain : Stdlib.Domain.id
  ; stopping : Signal.t
  ; authority_epoch : Signal.t
  ; mutable fenced : bool
  ; mutable changed : Signal.t
  ; mutable latest : State.t
  }

let create () =
  { domain = Stdlib.Domain.self ()
  ; stopping = Signal.create ()
  ; authority_epoch = Signal.create ()
  ; fenced = false
  ; changed = Signal.create ()
  ; latest =
      { revision = 0L
      ; session = None
      ; view = Opening
      ; pending = []
      ; observed_work = false
      ; fenced_command = false
      ; can_reconnect_verified = false
      }
  }
;;

let check_domain t =
  if not (phys_equal t.domain (Stdlib.Domain.self ()))
  then invalid_arg "session observation belongs to another Eio domain"
;;

let stopping t = t.stopping.promise
let is_stopping t = Signal.resolved t.stopping
let current t = State.view t.latest
let is_fenced t = t.fenced
let has_fenced_command t = State.fenced_command t.latest
let can_reconnect_verified t = State.can_reconnect_verified t.latest

let reports_work (session : P.Session.t) =
  Option.is_some session.active_operation
  ||
  match session.observed_state with
  | Queued_for_slot
  | Starting
  | Recovering
  | Waiting_for_permission _
  | Stopping
  | Running_turn _
  | Compacting _ -> true
  | Stopped | Idle | Failed _ -> false
;;

let replace t ~session ~pending ~fenced_command ?(can_reconnect_verified = false) view =
  let current = State.revision t.latest in
  if Int64.equal current Int64.max_value
  then failwith "session observation revision exhausted";
  let observed_work =
    match view with
    | State.Ready { projection; _ } ->
      reports_work (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
    | _ -> State.observed_work t.latest
  in
  t.latest
  <- { revision = Int64.succ current
     ; session
     ; pending
     ; view
     ; observed_work
     ; fenced_command
     ; can_reconnect_verified
     };
  let changed = t.changed in
  t.changed <- Signal.create ();
  Signal.resolve changed
;;

let publish t ~session ~pending ~fenced_command view =
  if not (is_stopping t || is_fenced t)
  then replace t ~session ~pending ~fenced_command view
;;

let fence t ~command_in_flight ?(can_reconnect_verified = false) failure =
  if not (is_stopping t || is_fenced t)
  then (
    t.fenced <- true;
    Signal.resolve t.authority_epoch;
    let fenced_command =
      command_in_flight || not (List.is_empty (State.pending t.latest))
    in
    replace
      t
      ~session:None
      ~pending:[]
      ~fenced_command
      ~can_reconnect_verified
      (Access_fenced failure))
  else if
    (not (is_stopping t))
    && State.can_reconnect_verified t.latest
    && not can_reconnect_verified
  then
    replace
      t
      ~session:None
      ~pending:[]
      ~fenced_command:(command_in_flight || State.fenced_command t.latest)
      (Access_fenced failure)
;;

let clear_fenced_command t =
  if State.fenced_command t.latest
  then
    replace
      t
      ~session:None
      ~pending:[]
      ~fenced_command:false
      ~can_reconnect_verified:(State.can_reconnect_verified t.latest)
      (current t)
;;

let stop t =
  if not (is_stopping t)
  then (
    Signal.resolve t.stopping;
    Signal.resolve t.authority_epoch;
    replace t ~session:None ~pending:[] ~fenced_command:false Detached)
;;

module Binding = struct
  type source = t

  type t =
    { source : source
    ; closed : Signal.t
    }

  let create source = { source; closed = Signal.create () }
  let belongs_to t source = phys_equal t.source source

  let active t =
    check_domain t.source;
    not (Signal.resolved t.closed || is_stopping t.source)
  ;;

  let read t = if active t then Some t.source.latest else None

  let rec await_after t revision =
    match read t with
    | None -> None
    | Some latest when State.compare_revision (State.revision latest) revision > 0 ->
      Some latest
    | Some _ ->
      let changed = t.source.changed in
      Eio.Fiber.any
        [ (fun () -> Signal.await changed)
        ; (fun () -> Signal.await t.closed)
        ; (fun () -> Signal.await t.source.stopping)
        ];
      await_after t revision
  ;;

  let close t =
    check_domain t.source;
    Signal.resolve t.closed
  ;;
end

module Request = struct
  type 'a t =
    { binding : Binding.t
    ; authority_epoch : Signal.t
    ; response : 'a Eio.Promise.t
    ; still_current : unit -> bool
    }

  let create ?(still_current = fun () -> true) (binding : Binding.t) response =
    { binding; authority_epoch = binding.source.authority_epoch; response; still_current }
  ;;

  let is_current t ~for_binding =
    phys_equal t.binding for_binding
    && Binding.active for_binding
    && (not (Signal.resolved t.authority_epoch))
    && t.still_current ()
  ;;

  let await_custody t ~for_binding =
    let active () = phys_equal t.binding for_binding && Binding.active for_binding in
    if active ()
    then (
      let result =
        Eio.Fiber.any
          [ (fun () -> Some (Eio.Promise.await t.response))
          ; (fun () ->
              Signal.await t.binding.closed;
              None)
          ; (fun () ->
              stopping t.binding.source |> Eio.Promise.await;
              None)
          ]
      in
      if active () then result else None)
    else None
  ;;

  let await t ~for_binding =
    if is_current t ~for_binding
    then (
      let result =
        Eio.Fiber.any
          [ (fun () -> Some (Eio.Promise.await t.response))
          ; (fun () ->
              Signal.await t.binding.closed;
              None)
          ; (fun () ->
              Signal.await t.authority_epoch;
              None)
          ]
      in
      if is_current t ~for_binding then result else None)
    else None
  ;;
end
