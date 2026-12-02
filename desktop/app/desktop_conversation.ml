open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module C = Agent_client
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Editor = Gpuio_eio.Text_input
module Effect = Bonsai.Effect
module Input = Gpuio.Text_input
module Controller = Local_session.Controller
module D = Desktop_drafts
module Reading = Ochat_desktop_conversation.Conversation_view.Reading

type t =
  { local : Local_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  ; draft : D.Entry.t
  ; scope : Scope.t
  ; callbacks : callbacks
  ; mutable submitting : D.Stamp.t option
  ; mutable uncertain_submission : (Controller.Pending.t * D.Stamp.t) option
  ; mutable cancelling : bool
  ; mutable history_page : C.Session_handle.history_page option
  ; mutable history_pending : bool
  }

and callbacks =
  { changed : unit -> unit
  ; is_current : t -> bool
  ; owns_window : App.Window.t -> bool
  ; notice : title:string -> tone:Desktop_theme.tone -> string -> unit
  ; clear_notice : unit -> unit
  ; describe_error : P.Error.t -> string
  }

type clear = D.Stamp.t -> (Input.Snapshot.t, Input.Command_error.t) result Effect.t

let create ~scope ~session ~reference ~agent ~workspace ~draft ~callbacks =
  { local = session
  ; reference
  ; agent
  ; workspace
  ; draft
  ; scope
  ; callbacks
  ; submitting = None
  ; uncertain_submission = None
  ; cancelling = false
  ; history_page = None
  ; history_pending = false
  }
;;

let publish t = t.callbacks.changed ()
let current t = t.callbacks.is_current t
let set_notice t = t.callbacks.notice

let failed t ~title error =
  set_notice t ~title ~tone:Danger (t.callbacks.describe_error error)
;;

let run t ~f ~deliver =
  match Scope.start t.scope ~f ~on_result:deliver with
  | Ok _ -> ()
  | Error _ ->
    set_notice t ~title:"Operation unavailable" ~tone:Danger "The application is closing."
;;

let local t = t.local
let state t = if current t then Local_session.state t.local else None
let reference t = t.reference
let agent t = t.agent
let workspace t = t.workspace
let may_own_work t = Option.is_some t.submitting || Local_session.may_own_work t.local

let can_show_draft t =
  current t
  && Option.exists (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready _ | Recovering (Some _, _) -> true
    | Opening | Unattached _ | Created_unattached _
    | Recovering (None, _)
    | Failed _ | Access_fenced _ | Detached -> false)
;;

let draft t = if can_show_draft t then D.Entry.text t.draft else ""
let restore_reading t = Reading.restore (D.Entry.reading t.draft)
let reading_presentation t = Reading.current (D.Entry.reading t.draft)
let has_draft t = not (String.is_empty (String.strip (draft t)))
let is_submitting mounted = Option.is_some mounted.submitting
let is_cancelling mounted = mounted.cancelling

let history_page mounted =
  if current mounted
  then
    Option.filter mounted.history_page ~f:(fun page ->
      match Local_session.history_page_status mounted.local page with
      | Some Current -> true
      | Some (Awaiting_projection | Stale) | None -> false)
  else None
;;

let retire_stale_history t =
  Option.iter t.history_page ~f:(fun page ->
    match Local_session.history_page_status t.local page with
    | Some Stale -> t.history_page <- None
    | Some (Current | Awaiting_projection) | None -> ())
;;

let can_send mounted =
  (not (is_submitting mounted))
  && Option.is_none mounted.uncertain_submission
  && Local_session.may_send mounted.local
;;

let can_start mounted =
  (not (is_submitting mounted)) && Local_session.may_start mounted.local
;;

let active_operation mounted =
  Option.bind (state mounted) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { projection; mode = Owner_read_write | Read_write } ->
      let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
      Option.map fields.session.active_operation ~f:(fun (operation : P.Operation.t) ->
        operation.generation, operation.id)
    | _ -> None)
;;

let can_cancel mounted =
  (not mounted.cancelling) && Option.is_some (active_operation mounted)
;;

let can_reattach mounted =
  Option.exists (state mounted) ~f:(fun state ->
    match Controller.State.view state with
    | Created_unattached _ | Unattached _ -> true
    | _ -> false)
;;

let can_reconcile mounted =
  Option.exists (state mounted) ~f:(fun state ->
    not (List.is_empty (Controller.State.pending state)))
;;

let can_read_older mounted =
  (not mounted.history_pending)
  && Option.is_some (Local_session.older_position mounted.local mounted.history_page)
;;

let clear_editor editor expected =
  match Editor.snapshot editor with
  | Some snapshot when D.Stamp.equal expected (D.Stamp.of_snapshot snapshot) ->
    Editor.replace_if_unchanged editor snapshot ~selection:Start ~undo:Record ""
  | _ -> Effect.return (Error Input.Command_error.Stale_editor)
;;

let observe_draft t ~window ~editor event =
  let open Effect.Let_syntax in
  let%bind restore =
    Effect.of_thunk (fun () ->
      if current t && t.callbacks.owns_window window && can_show_draft t
      then (
        match event with
        | Input.Event.Changed snapshot ->
          let saved = D.Entry.selection t.draft in
          let same_text =
            String.equal (Input.Snapshot.text snapshot) (D.Entry.text t.draft)
          in
          let restore =
            Option.filter saved ~f:(fun selection ->
              same_text
              && (not
                    (Input.Selection.equal selection (Input.Snapshot.selection snapshot)))
              && Option.exists (D.Entry.stamp t.draft) ~f:(fun prior ->
                not (D.Stamp.same_editor prior (D.Stamp.of_snapshot snapshot))))
          in
          D.Entry.update t.draft snapshot;
          publish t;
          Option.map restore ~f:(fun selection -> snapshot, selection)
        | Submitted _ | Search_changed _ -> None)
      else None)
  in
  match restore with
  | None -> Effect.Ignore
  | Some (snapshot, selection) ->
    Effect.map
      (Editor.replace_if_unchanged
         editor
         snapshot
         ~selection:(Select selection)
         ~undo:Reset
         (Input.Snapshot.text snapshot))
      ~f:ignore
;;

let clear_submission t stamp clear =
  D.Entry.clear_if_unchanged t.draft stamp;
  let open Effect.Let_syntax in
  let%map result = clear stamp in
  if current t
  then (
    (match result with
     | Ok snapshot when Option.exists (D.Entry.stamp t.draft) ~f:(D.Stamp.equal stamp) ->
       D.Entry.update t.draft snapshot
     | Ok _ | Error _ -> ());
    publish t)
;;

let submit t submission ~window ~clear =
  Effect.of_thunk (fun () ->
    if current t && t.callbacks.owns_window window && can_send t
    then (
      let text = Input.Submission.text submission in
      if not (String.is_empty (String.strip text))
      then (
        let snapshot = Input.Expert.submission_snapshot submission in
        let stamp = D.Stamp.of_snapshot snapshot in
        t.submitting <- Some stamp;
        D.Entry.update t.draft snapshot;
        t.callbacks.clear_notice ();
        publish t;
        run
          t
          ~f:(fun () -> Local_session.submit t.local text)
          ~deliver:(fun result ->
            t.submitting <- None;
            if not (current t)
            then Effect.Ignore
            else (
              publish t;
              match result with
              | Ok (Submitted (Accepted _, is_current)) when is_current () ->
                clear_submission t stamp clear
              | Ok (Submitted (Uncertain pending, is_current)) when is_current () ->
                t.uncertain_submission <- Some (pending, stamp);
                set_notice
                  t
                  ~title:"Message outcome unknown"
                  ~tone:Attention
                  "Check the original receipt before sending again.";
                Effect.Ignore
              | Ok (Start_uncertain _) ->
                set_notice
                  t
                  ~title:"Start outcome unknown"
                  ~tone:Attention
                  "The draft remains. Check the original start receipt.";
                Effect.Ignore
              | Ok (Submitted (Rejected error, _) | Start_failed error) ->
                failed t ~title:"Message was not sent" error;
                Effect.Ignore
              | Ok (Retired | Submitted _) | Error _ ->
                set_notice
                  t
                  ~title:"Message outcome unavailable"
                  ~tone:Attention
                  "The draft remains. Reopen this session to check the latest history.";
                Effect.Ignore)))))
;;

let offer t ~request ~deliver =
  let binding = Local_session.binding t.local in
  match request (Local_session.controller t.local) ~binding with
  | Error error -> deliver (Error error)
  | Ok request ->
    run
      t
      ~f:(fun () -> Controller.Request.await request ~for_binding:binding)
      ~deliver:(function
        | Ok (Some value)
          when current t && Controller.Request.is_current request ~for_binding:binding ->
          deliver (Ok value)
        | _ when current t ->
          deliver
            (Error
               (P.Error.create
                  Interrupted
                  ~message:"The connection changed before the result was verified."
                  ~retryable:true
                  ()))
        | _ -> Effect.Ignore);
    Effect.Ignore
;;

let handle_outcome t ~title = function
  | Ok (Controller.Outcome.Accepted _) ->
    publish t;
    Effect.Ignore
  | Ok (Uncertain _) ->
    set_notice t ~title ~tone:Attention "Check the original request receipt.";
    Effect.Ignore
  | Ok (Rejected error) | Error error ->
    failed t ~title error;
    Effect.Ignore
;;

let start t =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if current t && can_start t
       then
         offer
           t
           ~request:(Controller.start ~queue_if_limited:false)
           ~deliver:(handle_outcome t ~title:"Session start")
       else Effect.Ignore))
    ~f:Fn.id
;;

let cancel t =
  let exact = active_operation t in
  Effect.bind
    (Effect.of_thunk (fun () ->
       match exact with
       | Some (generation, operation_id) when current t && not t.cancelling ->
         t.cancelling <- true;
         publish t;
         offer
           t
           ~request:(Controller.cancel ~generation ~operation_id)
           ~deliver:(fun result ->
             t.cancelling <- false;
             handle_outcome t ~title:"Cancellation outcome" result)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let reattach t =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if current t && can_reattach t
       then
         offer
           t
           ~request:Controller.retry_attachment
           ~deliver:(handle_outcome t ~title:"Session attachment")
       else Effect.Ignore))
    ~f:Fn.id
;;

let reconcile t ~clear =
  Effect.bind
    (Effect.of_thunk (fun () ->
       let pending =
         match t.uncertain_submission with
         | Some (pending, _) -> Some pending
         | None ->
           Option.bind (state t) ~f:(fun state ->
             List.hd (Controller.State.pending state))
       in
       match pending with
       | Some pending when current t ->
         offer
           t
           ~request:(fun controller ~binding ->
             Controller.reconcile controller ~binding pending)
           ~deliver:(fun result ->
             match Result.join result with
             | Error error ->
               failed t ~title:"Receipt unavailable" error;
               Effect.Ignore
             | Ok (Committed (Sent_message { session_id; _ }))
               when P.Id.Session.equal session_id (P.Session_ref.session_id t.reference)
               ->
               let unresolved = t.uncertain_submission in
               t.uncertain_submission <- None;
               set_notice
                 t
                 ~title:"Message accepted"
                 ~tone:Success
                 "The host confirmed the original message.";
               (match unresolved with
                | Some (_, original) -> clear_submission t original clear
                | None -> Effect.Ignore)
             | Ok (Committed _) ->
               set_notice
                 t
                 ~title:"Request accepted"
                 ~tone:Success
                 "The host confirmed the original request.";
               Effect.Ignore
             | Ok (Failed error) ->
               t.uncertain_submission <- None;
               failed t ~title:"Original request failed" error;
               Effect.Ignore
             | Ok (Pending _) ->
               set_notice
                 t
                 ~title:"Request still pending"
                 ~tone:Attention
                 "Check this receipt again after the host settles.";
               Effect.Ignore
             | Ok Missing ->
               set_notice
                 t
                 ~title:"No receipt found"
                 ~tone:Attention
                 "The original outcome remains unknown.";
               Effect.Ignore
             | Ok Unavailable ->
               set_notice
                 t
                 ~title:"Receipt unavailable"
                 ~tone:Attention
                 "The original outcome remains unknown.";
               Effect.Ignore)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let read_older t =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match Local_session.older_position t.local t.history_page with
       | Some position when current t && not t.history_pending ->
         t.history_pending <- true;
         publish t;
         offer t ~request:(Controller.history_page ~position) ~deliver:(fun result ->
           t.history_pending <- false;
           (match Result.join result with
            | Ok page ->
              t.history_page <- Some page;
              retire_stale_history t;
              publish t
            | Error error -> failed t ~title:"Earlier history unavailable" error);
           Effect.Ignore)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let latest t =
  Effect.of_thunk (fun () ->
    if (not t.history_pending) && Option.is_some (history_page t)
    then (
      t.history_page <- None;
      Reading.latest (D.Entry.reading t.draft)))
;;
