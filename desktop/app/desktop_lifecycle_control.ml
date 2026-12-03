open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module Access = Desktop_conversation_input
module Effect = Bonsai.Effect

type target =
  { session : P.Id.Session.t
  ; generation : int
  ; revision : int64
  ; active : P.Id.Operation.t option
  }
[@@deriving equal]

type t = { mutable review : target option }

let create () = { review = None }
let stop target = C.Reconnect.Selected.Stop_gracefully { generation = target.generation }

let offered (access : Access.access) =
  let open Option.Let_syntax in
  let%bind projection = access.projection () in
  let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
  let session = fields.session in
  let target =
    { session = session.id
    ; generation = session.generation
    ; revision = fields.revision
    ; active = Option.map session.active_operation ~f:(fun active -> active.id)
    }
  in
  Option.some_if
    (access.can_show_draft ()
     && P.Session.equal_desired_state session.desired_state Running
     && access.can_write (stop target))
    target
;;

let still_offered access target = Option.exists (offered access) ~f:(equal_target target)

let action t access =
  Option.map (offered access) ~f:(fun target () ->
    Effect.of_thunk (fun () ->
      if still_offered access target
      then (
        t.review <- Some target;
        access.changed ())))
;;

let close t (access : Access.access) =
  t.review <- None;
  access.changed ()
;;

let review t (access : Access.access) ~compact =
  Option.bind t.review ~f:(fun target ->
    if not (still_offered access target)
    then (
      t.review <- None;
      None)
    else (
      let confirm () =
        Effect.of_thunk (fun () ->
          if
            Option.exists t.review ~f:(equal_target target) && still_offered access target
          then (
            close t access;
            access.write
              (stop target)
              ~on_accept:(fun session ->
                access.note_mutation
                  { revision = session.revision
                  ; latest_event_sequence = session.latest_event_sequence
                  })
              ~record:ignore
              ~apply:(function
                | Ok (Controller.Outcome.Accepted _) ->
                  access.notice
                    ~title:"Stop requested"
                    Attention
                    "The host stopped admitting work for this session."
                | Ok (Uncertain _) ->
                  access.notice
                    ~title:"Stop outcome unknown"
                    Attention
                    "Check the original receipt before requesting another stop."
                | Error error | Ok (Rejected error) ->
                  access.notice
                    ~title:"Could not stop the session"
                    Attention
                    error.message)))
      in
      Some
        (Confirmation_sheet.create_with_content
           ~key:(Gpuio.Key.of_string_exn "confirm-session-stop")
           ~title:"Stop session?"
           ~width:460.
           ~content:
             (Desktop_theme.text
                ~tone:Secondary
                (if Option.is_some target.active
                 then
                   "The current operation can finish. New work will stop and enabled \
                    schedules will pause."
                 else
                   "New work will stop and enabled schedules will pause. You can start \
                    the session again from its controls."))
           ~cancel:(fun () -> Effect.of_thunk (fun () -> close t access))
           ~confirm_label:"Confirm stop"
           ~confirm
           ~confirm_enabled:true
           ~destructive:true
           ~compact
           ())))
;;
