open! Core
open Ochat_desktop_ui
module P = Agent_protocol
module C = Agent_client
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Editor = Gpuio_eio.Text_input
module Effect = Bonsai.Effect
module Input = Gpuio.Text_input
module Controller = Desktop_session.Controller
module D = Desktop_drafts
module Mount_id = Unique_id.Int ()
module Reading = Ochat_desktop_conversation.Conversation_view.Reading
module Details = Ochat_desktop_conversation.Conversation_details
module Inspector = Ochat_desktop_conversation.Conversation_inspector
module Input_workflow = Desktop_conversation_input
module Context_windows = Desktop_context_windows
module Instructions = Desktop_instructions
module Runs = Desktop_runs
module Goals = Desktop_goals
module Schedules = Desktop_schedules
module Notes = Desktop_recovery_notes
module Find = Desktop_conversation_find
module Input_model = Ochat_desktop_conversation.Conversation_input
module Inspector_state = Ochat_desktop_conversation.Conversation_inspector_state
module Draft_checkpoint = Desktop_conversation_draft

type verify_read =
  still_selected:(unit -> bool) -> apply:((unit, P.Error.t) result -> unit) -> unit

type notice =
  { title : string
  ; detail : string
  ; tone : Desktop_theme.tone
  }

type feedback =
  | General of notice
  | Deferred of P.Method_result.Send_message.t

module Send_recovery = Desktop_send_recovery
module Attempt = Send_recovery.Attempt

type owned =
  { mutable local : Desktop_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  ; host_name : string
  ; inspector_labels : Details.labels
  ; scope : Scope.t
  ; changed : unit -> unit
  ; describe_error : P.Error.t -> string
  ; mutable view : t option
  ; mutable notice : feedback option
  ; mutable submitting : bool
  ; recovery : Send_recovery.t
  ; mutable last_settled : (Attempt.t * Send_recovery.settlement) option
  ; mutable commands : int
  ; mutable cancelling : (int * P.Id.Operation.t) option
  ; configuration_owner : Desktop_configuration.owner
  ; prompt_upgrade_owner : Desktop_prompt_upgrade.owner
  ; context_windows_owner : Context_windows.owner
  ; instructions_owner : Instructions.owner
  ; runs_owner : Runs.owner
  ; goals_owner : Goals.owner
  ; schedules_owner : Schedules.owner
  ; notes_owner : Notes.owner
  }

and observation =
  | Live
  | Borrowed of
      { state : Controller.State.t option ref
      ; verify_read : verify_read
      }

and t =
  { owned : owned
  ; id : Mount_id.t
  ; binding : Controller.Binding.t
  ; expected_generation : int option
  ; editable : bool
  ; draft : D.Entry.t
  ; window : App.Window.t
  ; observation : observation
  ; mutable focus_draft : bool
  ; inline_commands : Desktop_inline_commands.t
  ; command_epoch : C.Session_commands.Epoch.t
  ; mutable editor : Editor.t option
  ; mutable draft_checkpoint : Desktop_draft_checkpoint.t option
  ; mutable loading_draft : bool
  ; mutable restored_reading : D.Entry.bookmark option
  ; mutable capture_reading : unit -> unit
  ; mutable pending_clear : Attempt.t option
  ; mutable history_page : C.Session_handle.history_page option
  ; mutable history_reveal : (P.History.Window_request.anchor * float option) option
  ; mutable history_pending : bool
  ; find : Find.t
  ; delivery : Desktop_delivery.t
  ; lifecycle : Desktop_lifecycle_control.t
  ; input_workflow : Input_workflow.t
  ; configuration : Desktop_configuration.t
  ; prompt_upgrade : Desktop_prompt_upgrade.t
  ; context_windows : Context_windows.t
  ; instructions : Instructions.t
  ; runs : Runs.t
  ; goals : Goals.t
  ; schedules : Schedules.t
  ; notes : Notes.t
  ; note_clock : Eio.Time.Mono.ty Eio.Time.Mono.t
  ; sleep : float -> unit
  }

let own
      ~scope
      ~session
      ~reference
      ~principal
      ~agent
      ~workspace
      ~host_name
      ~changed
      ~describe_error
  =
  { local = session
  ; reference
  ; agent
  ; workspace
  ; host_name
  ; inspector_labels =
      Details.labels ~reference ~agent ~workspace (Desktop_session.state session)
  ; scope
  ; changed
  ; describe_error
  ; view = None
  ; notice = None
  ; submitting = false
  ; recovery = Send_recovery.create ()
  ; last_settled = None
  ; commands = 0
  ; cancelling = None
  ; configuration_owner = Desktop_configuration.own ()
  ; prompt_upgrade_owner = Desktop_prompt_upgrade.own ()
  ; context_windows_owner = Context_windows.own ~reference
  ; instructions_owner = Instructions.own ~principal ~reference
  ; runs_owner = Runs.own ~reference
  ; goals_owner = Goals.own ~reference
  ; schedules_owner = Schedules.own ~reference
  ; notes_owner = Notes.own ()
  }
;;

let mount owned ~window ~sleep ~note_clock ~verify_read ~draft ~expected_generation =
  let open Result.Let_syntax in
  let%map binding = Controller.bind (Desktop_session.controller owned.local) in
  let editable, draft =
    match draft with
    | Some draft -> true, draft
    | None -> false, D.Entry.create ~on_change:owned.changed
  in
  Inspector_state.remount (D.Entry.inspector draft);
  let view =
    { owned
    ; id = Mount_id.create ()
    ; binding
    ; expected_generation
    ; editable
    ; draft
    ; window
    ; observation =
        (match verify_read with
         | None -> Live
         | Some verify_read ->
           Borrowed { state = ref (Desktop_session.state owned.local); verify_read })
    ; focus_draft = false
    ; inline_commands = Desktop_inline_commands.create ~changed:owned.changed
    ; command_epoch = C.Session_commands.Epoch.create ()
    ; editor = None
    ; draft_checkpoint = None
    ; loading_draft = false
    ; restored_reading = None
    ; capture_reading = ignore
    ; pending_clear = None
    ; history_page = None
    ; history_reveal = None
    ; history_pending = false
    ; find = Find.create ()
    ; delivery = Desktop_delivery.create ()
    ; lifecycle = Desktop_lifecycle_control.create ()
    ; input_workflow = Input_workflow.create ()
    ; configuration = Desktop_configuration.mount owned.configuration_owner
    ; prompt_upgrade = Desktop_prompt_upgrade.mount owned.prompt_upgrade_owner
    ; context_windows = Context_windows.mount owned.context_windows_owner
    ; instructions = Instructions.mount owned.instructions_owner
    ; runs = Runs.mount owned.runs_owner
    ; goals = Goals.mount owned.goals_owner
    ; schedules = Schedules.mount owned.schedules_owner
    ; notes = Notes.mount owned.notes_owner
    ; note_clock
    ; sleep
    }
  in
  owned.view <- Some view;
  view
;;

let is_mounted t = Option.exists t.owned.view ~f:(phys_equal t)

let current t =
  is_mounted t
  && not
       (Option.exists t.expected_generation ~f:(fun expected ->
          Option.exists (Desktop_session.current t.owned.local) ~f:(fun (shown, _) ->
            not (Int.equal expected shown.P.Session.generation))))
;;

let clear_saved original =
  let draft = Attempt.draft original in
  let edit = Attempt.edit original in
  if D.Entry.matches_edit draft edit
  then Option.iter (D.Entry.stamp draft) ~f:(D.Entry.clear_if_unchanged draft)
;;

let retire t =
  if is_mounted t
  then (
    t.capture_reading ();
    D.Entry.finish_editor t.draft;
    t.owned.view <- None;
    Controller.Binding.close t.binding;
    Option.iter t.pending_clear ~f:clear_saved);
  Desktop_delivery.suspend t.delivery;
  Context_windows.hide t.context_windows;
  Instructions.hide t.instructions;
  Runs.hide t.runs;
  Goals.hide t.goals;
  Schedules.hide t.schedules;
  Notes.hide t.notes;
  Find.discard t.find;
  Reading.end_find (D.Entry.reading t.draft);
  t.focus_draft <- false;
  t.editor <- None;
  t.capture_reading <- ignore;
  t.pending_clear <- None;
  t.history_page <- None;
  t.history_reveal <- None
;;

let publish t = t.owned.changed ()
let id t = t.id

let set_notice owned ~title ~tone detail =
  owned.notice <- Some (General { title; detail; tone });
  owned.changed ()
;;

let failed owned ~title error =
  set_notice owned ~title ~tone:Danger (owned.describe_error error)
;;

let run ?on_refused owned ~f ~deliver =
  match Scope.start owned.scope ~f ~on_result:deliver with
  | Ok _ -> ()
  | Error _ ->
    Option.iter on_refused ~f:(fun f -> f ());
    set_notice
      owned
      ~title:"Operation unavailable"
      ~tone:Danger
      "The application is closing."
;;

let remember_run owned = Runs.remember owned.runs_owner
let owner t = t.owned
let session owned = owned.local
let local t = t.owned.local

let state t =
  if not (current t)
  then None
  else (
    match t.observation with
    | Live -> Desktop_session.state (local t)
    | Borrowed { state; _ } -> !state)
;;

let refresh_observation t =
  match t.observation with
  | Live -> ()
  | Borrowed { state; _ } -> state := Desktop_session.state (local t)
;;

let suspend_observation t =
  t.focus_draft <- false;
  D.Entry.finish_editor t.draft;
  Desktop_delivery.suspend t.delivery;
  Desktop_configuration.hide t.configuration;
  Context_windows.hide t.context_windows;
  Instructions.hide t.instructions;
  Runs.hide t.runs;
  Goals.hide t.goals;
  Schedules.hide t.schedules;
  Notes.hide t.notes;
  Find.discard t.find;
  Reading.end_find (D.Entry.reading t.draft);
  match t.observation with
  | Live -> ()
  | Borrowed { state; _ } -> state := None
;;

let publish_read t ~apply =
  match t.observation with
  | Live -> apply (Ok ())
  | Borrowed { verify_read; _ } ->
    verify_read ~still_selected:(fun () -> current t) ~apply
;;

let find_access t : Find.access =
  let projection () =
    Option.bind (state t) ~f:(fun state ->
      match Controller.State.view state with
      | Ready { projection; _ } ->
        Option.map (C.Projection.history_budget projection) ~f:(fun _ -> projection)
      | Opening
      | Unattached _
      | Created_unattached _
      | Recovering _
      | Failed _
      | Access_fenced _
      | Detached -> None)
  in
  let unavailable () =
    P.Error.create Interrupted ~message:"Find was interrupted." ~retryable:true ()
  in
  let request ~still_current action ~deliver =
    let read position =
      if still_current ()
      then
        Result.bind
          (Controller.history_page
             (Desktop_session.controller (local t))
             ~binding:t.binding
             ~position)
          ~f:(fun request ->
            Option.value
              (Controller.Request.await request ~for_binding:t.binding)
              ~default:(Error (unavailable ())))
      else Error (unavailable ())
    in
    let invoke () =
      let timeout = Eio.Time.Timeout.seconds t.note_clock 4. in
      try Eio.Time.Timeout.run_exn timeout (fun () -> action read) with
      | Eio.Time.Timeout -> Error (unavailable ())
    in
    let finish reply =
      if not (still_current ())
      then deliver (Error (unavailable ()))
      else
        publish_read t ~apply:(fun verified ->
          if still_current ()
          then deliver (Result.bind verified ~f:(fun () -> reply))
          else deliver (Error (unavailable ())))
    in
    run
      t.owned
      ~f:invoke
      ~deliver:(fun result ->
        finish (Result.map_error result ~f:(fun _ -> unavailable ()) |> Result.join);
        Effect.Ignore)
      ~on_refused:(fun () -> finish (Error (unavailable ())))
  in
  let reading = D.Entry.reading t.draft in
  { projection
  ; request
  ; reveal = Reading.reveal reading
  ; begin_reading_find = (fun () -> Reading.begin_find reading)
  ; restore_reading = (fun () -> Reading.restore reading)
  ; end_reading_find = (fun () -> Reading.end_find reading)
  ; focus_composer = (fun () -> t.focus_draft <- true)
  ; changed = (fun () -> publish t)
  }
;;

let find t = t.find, find_access t

let generation t =
  Option.bind (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { projection; _ } | Recovering (Some projection, _) ->
      let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
      Some fields.session.generation
    | _ -> None)
;;

let reference t = t.owned.reference
let agent t = t.owned.agent
let workspace t = t.owned.workspace
let host_name t = t.owned.host_name
let close owned = Desktop_session.close owned.local

let has_unresolved_operator_request owned =
  Goals.has_receipt_custody owned.goals_owner
  || Schedules.has_receipt owned.schedules_owner
  || Runs.has_fresh_receipt_custody owned.runs_owner
;;

let may_own_work owned =
  owned.submitting
  || owned.commands <> 0
  || (not (List.is_empty (Send_recovery.originals owned.recovery)))
  || has_unresolved_operator_request owned
  || Desktop_session.may_own_work owned.local
;;

let has_conversation_receipts owned =
  owned.submitting
  || owned.commands <> 0
  || (not (List.is_empty (Send_recovery.originals owned.recovery)))
  || Context_windows.has_receipt_custody owned.context_windows_owner
  || Instructions.has_receipt_custody owned.instructions_owner
  || Notes.has_receipt owned.notes_owner
  || has_unresolved_operator_request owned
;;

let has_receipt_custody owned =
  has_conversation_receipts owned
  || Controller.has_receipt_custody (Desktop_session.controller owned.local)
;;

let has_receipt_custody_after_revocation owned =
  has_conversation_receipts owned
  || Controller.has_receipt_custody_after_revocation
       (Desktop_session.controller owned.local)
;;

let blocks_reclaim owned ~preserve_mount =
  (preserve_mount && Option.is_some owned.view)
  || may_own_work owned
  || has_receipt_custody owned
;;

let has_active_turn owned =
  Option.exists (Desktop_session.current owned.local) ~f:(fun (session, _) ->
    match session.observed_state with
    | Running_turn _ | Waiting_for_permission _ -> true
    | _ -> false)
;;

let needs_reopen owned =
  (not owned.submitting) && owned.commands = 0 && Desktop_session.needs_reopen owned.local
;;

let take_receipts owned session =
  Controller.take_receipts
    (Desktop_session.controller session)
    ~from:(Desktop_session.controller owned.local)
;;

let renew owned session =
  let previous = owned.local in
  Desktop_session.carry_work session ~from:previous;
  owned.local <- session;
  owned.notice <- None;
  List.iter (Send_recovery.originals owned.recovery) ~f:(fun retained ->
    let original = Send_recovery.attempt retained in
    if Attempt.sent original
    then (
      clear_saved original;
      Send_recovery.retire owned.recovery retained));
  previous
;;

let feedback t view =
  match t.owned.notice, view with
  | Some (General notice), _ -> Some notice
  | Some (Deferred receipt), Controller.State.Ready { projection; _ } ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    let awaiting_queue =
      Input_model.Timing.for_session fields.session
      && (not (Input_workflow.has_current_queue t.input_workflow projection))
      && List.exists fields.deferred_entries ~f:(fun entry ->
        P.History.Id.equal entry.id receipt.history_id)
    in
    Option.some_if
      (awaiting_queue
       || Int64.(fields.latest_event_sequence < receipt.mutation.latest_event_sequence))
      { title = "Message queued"
      ; detail = "The host accepted this message into its queue."
      ; tone = Secondary
      }
  | Some (Deferred _), _ | None, _ -> None
;;

let notice t =
  match state t with
  | None -> None
  | Some state ->
    (match Controller.State.view state with
     | Access_fenced _ | Ready { mode = Read_only; _ } -> None
     | _ when not t.editable ->
       Some
         { title = "Draft storage is full"
         ; detail =
             "To write here, send or clear an unsent draft in another conversation."
         ; tone = Attention
         }
     | view ->
       (match feedback t view, List.hd (Send_recovery.originals t.owned.recovery) with
        | None, Some _ ->
          let detail =
            if List.exists (Controller.State.pending state) ~f:Controller.Pending.is_send
            then "Check the original receipt before sending again."
            else "The original receipt is unavailable. The draft remains protected."
          in
          Some { title = "Message outcome unknown"; detail; tone = Attention }
        | None, None when Controller.State.fenced_command state ->
          Some
            { title = "Original request outcome unknown"
            ; detail = "The host has not confirmed the original request."
            ; tone = Attention
            }
        | notice, _ -> notice))
;;

let can_show_draft t =
  (not t.loading_draft)
  && t.editable
  && current t
  && Option.exists (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { mode = Owner_read_write | Read_write; _ } | Recovering (Some _, _) -> true
    | Ready { mode = Read_only; _ } -> false
    | Opening | Unattached _ | Created_unattached _
    | Recovering (None, _)
    | Failed _ | Access_fenced _ | Detached -> false)
;;

let draft t = if can_show_draft t then D.Entry.text t.draft else ""
let reading_presentation t = Reading.current (D.Entry.reading t.draft)
let draft_restored t = can_show_draft t && D.Entry.restored t.draft
let has_draft t = not (String.is_empty (String.strip (draft t)))
let is_submitting mounted = mounted.owned.submitting
let is_cancelling mounted = Option.is_some mounted.owned.cancelling

let history_page mounted =
  if Option.is_some (state mounted)
  then
    Option.filter mounted.history_page ~f:(fun page ->
      match Desktop_session.history_page_status (local mounted) page with
      | Some Current -> true
      | Some (Awaiting_projection | Stale) | None -> false)
  else None
;;

let reconcile_history_page t =
  Option.iter t.history_page ~f:(fun page ->
    match Desktop_session.history_page_status (local t) page with
    | Some Stale ->
      t.history_page <- None;
      t.history_reveal <- None
    | Some Current ->
      Option.iter t.history_reveal ~f:(fun (anchor, offset) ->
        t.history_reveal <- None;
        let reading = D.Entry.reading t.draft in
        match offset with
        | None -> Reading.reveal reading anchor.id
        | Some offset -> Reading.reveal_at_offset reading anchor.id ~offset)
    | Some Awaiting_projection | None -> ())
;;

let retire_stale_history t =
  reconcile_history_page t;
  Find.observe t.find (find_access t)
;;

let queueing t =
  can_show_draft t
  && Option.exists (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { projection; mode = Owner_read_write | Read_write } ->
      let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
      Input_model.Timing.for_session fields.session
    | _ -> false)
;;

let reviewed_sends t =
  Option.bind (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { mode = Owner_read_write | Read_write; _ } ->
      Send_recovery.reviewed t.owned.recovery (Controller.State.pending state)
    | _ -> None)
;;

let can_send mounted =
  mounted.editable
  && can_show_draft mounted
  && (not (is_submitting mounted))
  && Option.is_none mounted.pending_clear
  &&
  if List.is_empty (Send_recovery.originals mounted.owned.recovery)
  then Desktop_session.may_send (local mounted)
  else
    Option.exists (reviewed_sends mounted) ~f:(fun reviewed ->
      Desktop_session.may_send_separately (local mounted) ~reviewed)
;;

let can_start mounted =
  current mounted
  && Option.is_some (state mounted)
  && (not (is_submitting mounted))
  && Desktop_session.may_start (local mounted)
  && Desktop_session.can_select
       (local mounted)
       ~view:mounted.binding
       (Start { queue_if_limited = false })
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
  (not (is_cancelling mounted))
  && Option.exists (active_operation mounted) ~f:(fun (generation, operation_id) ->
    Desktop_session.can_select
      (local mounted)
      ~view:mounted.binding
      (Cancel_operation { generation; operation_id }))
;;

let can_reattach mounted =
  Option.exists (state mounted) ~f:(fun state ->
    match Controller.State.view state with
    | Created_unattached _ | Unattached _ -> true
    | _ -> false)
;;

let general_receipts mounted state =
  List.filter (Controller.State.pending state) ~f:(fun token ->
    (not (Controller.Pending.is_configuration_update token))
    && (not (Controller.Pending.is_start_run token))
    && not
         (Option.exists (D.Entry.pending_edit mounted.draft) ~f:(fun saved ->
            match saved.status with
            | Uncertain original -> phys_equal original token
            | Review
            | Issuing
            | Conflict _
            | Rejected _
            | Unconfirmed
            | Check_committed_item
            | Adopted _
            | Gone _ -> false)))
;;

let can_reconcile mounted =
  Option.exists (state mounted) ~f:(fun state ->
    not (List.is_empty (general_receipts mounted state)))
;;

let can_read_older mounted =
  (not mounted.history_pending)
  && Option.is_some (state mounted)
  && Option.is_some (Desktop_session.older_position (local mounted) mounted.history_page)
;;

let clear_editor editor expected =
  match Editor.snapshot editor with
  | Some snapshot when D.Stamp.equal expected (D.Stamp.of_snapshot snapshot) ->
    Editor.replace_if_unchanged editor snapshot ~selection:Start ~undo:Record ""
  | _ -> Effect.return (Error Input.Command_error.Stale_editor)
;;

let settle_pending_clear t =
  match t.pending_clear with
  | Some original when current t ->
    let matches () = D.Entry.matches_edit t.draft (Attempt.edit original) in
    if not (matches ())
    then (
      t.pending_clear <- None;
      publish t;
      Effect.Ignore)
    else (
      match t.editor, D.Entry.stamp t.draft with
      | Some editor, Some stamp ->
        let open Effect.Let_syntax in
        let%map result = clear_editor editor stamp in
        (match result with
         | Ok snapshot when current t && matches () ->
           t.pending_clear <- None;
           D.Entry.update t.draft snapshot;
           publish t
         | Ok _ | Error _ -> ())
      | None, _ ->
        (* Before the editor mounts, its initial value still comes from the draft. *)
        t.pending_clear <- None;
        clear_saved original;
        publish t;
        Effect.Ignore
      | Some _, None -> Effect.Ignore)
  | Some _ | None -> Effect.Ignore
;;

let observe_draft t ~window event =
  let open Effect.Let_syntax in
  let%bind restore =
    Effect.of_thunk (fun () ->
      if
        current t
        && phys_equal window t.window
        && (not (App.Window.is_closed window))
        && can_show_draft t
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
              && Option.is_none (Input.Snapshot.composition snapshot)
              && Option.for_all (D.Entry.stamp t.draft) ~f:(fun prior ->
                not (D.Stamp.same_editor prior (D.Stamp.of_snapshot snapshot))))
          in
          D.Entry.update t.draft snapshot;
          if Option.is_none (Input.Snapshot.composition snapshot)
          then
            Desktop_inline_commands.changed
              t.inline_commands
              ~text:(Input.Snapshot.text snapshot);
          publish t;
          Option.map restore ~f:(fun selection -> snapshot, selection)
        | Submitted _ | Search_changed _ -> None)
      else None)
  in
  let%bind () =
    match restore with
    | None -> Effect.Ignore
    | Some (snapshot, selection) ->
      (* A new native placement publishes its lease before the Bonsai
         controller has incorporated that first snapshot. Capture the lease
         directly and require the matching revision, just as the Studio name
         field does for its first selection. *)
      let replace =
        Input.Command.Replace
          { text = Input.Snapshot.text snapshot
          ; selection = Select selection
          ; undo = Reset
          ; if_revision = Some (Input.Snapshot.revision snapshot)
          }
      in
      Effect.map (App.Window.Expert.editor_command window snapshot replace) ~f:ignore
  in
  settle_pending_clear t
;;

let set_editor t editor = if current t then t.editor <- Some editor

let prepare_draft_quit t =
  let open Effect.Let_syntax in
  match t.editor with
  | Some editor when can_show_draft t && Option.is_some (Editor.snapshot editor) ->
    let%map result = Editor.read_snapshot editor in
    (match result with
     | Ok snapshot
       when current t && can_show_draft t && Option.exists t.editor ~f:(phys_equal editor)
       ->
       D.Entry.update t.draft snapshot;
       if D.Entry.preedit t.draft
       then Error Draft_checkpoint.composing
       else (
         t.capture_reading ();
         Ok ())
     | Ok _ | Error _ -> Error Draft_checkpoint.unavailable)
  | _ -> Effect.return (Ok ())
;;

let copy_history_action t ~editor projection =
  let basis = C.Projection.history_basis projection in
  let available () =
    can_show_draft t
    && (not (App.Window.is_closed t.window))
    && Option.exists (state t) ~f:(fun state ->
      match Controller.State.view state with
      | Ready { projection; _ } ->
        C.Projection.same_history_basis projection basis
        &&
          (match C.Projection.synchronization projection with
          | Current -> true
          | Snapshot_required _ -> false)
      | _ -> false)
    && Result.is_ok
         (Controller.Selected.acquire
            (Desktop_session.controller (local t))
            ~binding:t.binding)
  in
  let stamp =
    Option.some_if (available ()) ()
    |> Option.bind ~f:(fun () ->
      Option.map (Editor.snapshot editor) ~f:D.Stamp.of_snapshot)
  in
  let authorized () =
    Effect.Expert.of_fun ~f:(fun ~callback ->
      if available ()
      then publish_read t ~apply:(fun read -> callback (Result.is_ok read))
      else callback false)
  in
  let append latest text =
    let open Effect.Let_syntax in
    let%bind allowed = authorized () in
    if not (allowed && available ())
    then Effect.Ignore
    else (
      let draft = Input.Snapshot.text latest in
      let next = if String.is_empty draft then text else draft ^ "\n\n" ^ text in
      match Input.validate_text ~mode:Multiline next with
      | Error _ ->
        Effect.of_thunk (fun () ->
          set_notice
            t.owned
            ~title:"Message could not be copied"
            ~tone:Attention
            "The combined text exceeds the composer limit.")
      | Ok () ->
        let%bind result =
          Editor.replace_if_unchanged editor latest ~selection:End ~undo:Record next
        in
        (match result with
         | Ok _ when can_show_draft t -> Effect.map (Editor.focus editor) ~f:ignore
         | Ok _ | Error _ -> Effect.Ignore))
  in
  fun entry ->
    let open Option.Let_syntax in
    let%bind stamp = stamp in
    let%map text = Ochat_desktop_conversation.Transcript_view.saved_user_text entry in
    fun () ->
      let open Effect.Let_syntax in
      if not (available ())
      then Effect.Ignore
      else (
        let%bind latest = Editor.read_snapshot editor in
        match latest with
        | Ok latest
          when Option.is_none (Input.Snapshot.composition latest)
               && D.Stamp.equal stamp (D.Stamp.of_snapshot latest) -> append latest text
        | Ok _ | Error _ -> Effect.Ignore)
;;

let focus_draft_after_display t editor =
  let composer_focus = Inspector_state.composer_focus (D.Entry.inspector t.draft) in
  if not (t.focus_draft || composer_focus)
  then Effect.Ignore
  else
    Effect.bind
      (Effect.of_thunk (fun () ->
         if
           (t.focus_draft || Inspector_state.composer_focus (D.Entry.inspector t.draft))
           && current t
           && can_show_draft t
           && Option.is_some (Editor.snapshot editor)
         then (
           t.focus_draft <- false;
           Inspector_state.clear_composer_focus (D.Entry.inspector t.draft);
           Effect.map (Editor.focus editor) ~f:ignore)
         else Effect.Ignore))
      ~f:Fn.id
;;

let clear_submission owned (original : Attempt.t) =
  match owned.view with
  | Some view when phys_equal view.draft (Attempt.draft original) ->
    view.pending_clear <- Some original;
    settle_pending_clear view
  | _ ->
    clear_saved original;
    owned.changed ();
    Effect.Ignore
;;

let submit_with_observation t submission ~window ~deferred =
  Effect.of_thunk (fun () ->
    if
      current t
      && phys_equal window t.window
      && (not (App.Window.is_closed window))
      && can_send t
    then (
      let owned = t.owned in
      let text = Input.Submission.text submission in
      if not (String.is_empty (String.strip text))
      then (
        let snapshot = Input.Expert.submission_snapshot submission in
        D.Entry.update t.draft snapshot;
        let original = Attempt.create t.draft ~text in
        let timing =
          if queueing t
          then D.Entry.timing t.draft
          else P.Pending_input.Timing.Safe_boundary
        in
        let reviewed = reviewed_sends t in
        let history_basis () =
          Option.bind (state t) ~f:(fun state ->
            match Controller.State.view state with
            | Ready { projection; mode = Owner_read_write | Read_write } ->
              Some projection
            | _ -> None)
        in
        let basis =
          Option.bind reviewed ~f:(fun _ ->
            Option.map (history_basis ()) ~f:C.Projection.history_basis)
        in
        let current_draft () =
          current t
          && (not (App.Window.is_closed window))
          && D.Entry.matches_edit t.draft (Attempt.edit original)
          && Option.equal (List.equal phys_equal) reviewed (reviewed_sends t)
          && (Option.is_none reviewed
              || Option.exists basis ~f:(fun basis ->
                Option.exists (history_basis ()) ~f:(fun projection ->
                  C.Projection.same_history_basis projection basis)))
        in
        let dispatch () =
          if current_draft () && can_send t
          then (
            owned.submitting <- true;
            owned.notice <- None;
            publish t;
            run
              owned
              ~f:(fun () ->
                (* The native submit event is queued. A retired view has not
               admitted an action until this fiber starts. *)
                if current_draft ()
                then (
                  let retired =
                    match t.draft_checkpoint with
                    | None -> Ok ()
                    | Some store ->
                      Draft_checkpoint.retire_before_send
                        store
                        t.draft
                        ~still_current:current_draft
                  in
                  Result.map retired ~f:(fun () ->
                    if current_draft ()
                    then
                      Some
                        (Desktop_session.submit
                           owned.local
                           ~view:t.binding
                           ~timing
                           ?separate:
                             (Option.map reviewed ~f:(fun tokens -> tokens, current_draft))
                           ~on_prepare:(Attempt.prepared original)
                           ~on_sent:(fun () -> Attempt.mark_sent original)
                           text)
                    else None))
                else Ok None)
              ~deliver:(fun result ->
                owned.submitting <- false;
                owned.changed ();
                match result with
                | Ok (Error detail) ->
                  set_notice owned ~title:"Message was not sent" ~tone:Attention detail;
                  Effect.Ignore
                | Ok (Ok None) -> Effect.Ignore
                | Ok (Ok (Some (Submitted (Accepted receipt)))) when Attempt.sent original
                  ->
                  (match receipt.disposition with
                   | Started -> ()
                   | Deferred ->
                     owned.notice <- Some (Deferred receipt);
                     deferred ();
                     owned.changed ());
                  clear_submission owned original
                | Ok (Ok (Some Send_unverified)) when Attempt.sent original ->
                  clear_submission owned original
                | Ok (Ok (Some (Submitted (Uncertain _) | Send_unverified))) ->
                  Send_recovery.retain owned.recovery original;
                  set_notice
                    owned
                    ~title:"Message outcome unknown"
                    ~tone:Attention
                    "Check the original receipt before sending again.";
                  Effect.Ignore
                | Ok (Ok (Some (Start_uncertain _))) ->
                  set_notice
                    owned
                    ~title:"Start outcome unknown"
                    ~tone:Attention
                    "The draft remains. Check the original start receipt.";
                  Effect.Ignore
                | Ok (Ok (Some (Submitted (Rejected error) | Start_failed error))) ->
                  failed owned ~title:"Message was not sent" error;
                  Effect.Ignore
                | Ok (Ok (Some (Retired | Submitted _))) | Error _ ->
                  set_notice
                    owned
                    ~title:"Message outcome unavailable"
                    ~tone:Attention
                    "The draft remains. Reopen this session to check the latest history.";
                  Effect.Ignore))
        in
        if
          Option.is_some reviewed
          && List.exists (Send_recovery.originals owned.recovery) ~f:(fun o ->
            String.equal
              (String.strip (Attempt.text (Send_recovery.attempt o)))
              (String.strip text))
        then
          Desktop_delivery.separate
            t.delivery
            ~current:current_draft
            ~confirm:(fun () -> Effect.of_thunk dispatch)
            ~changed:owned.changed
        else dispatch ())))
;;

let offer t ~retain ~request ~deliver =
  let owned = t.owned in
  let binding = if retain then Desktop_session.binding owned.local else t.binding in
  match request owned.local ~view:t.binding with
  | Error error -> deliver (Error error)
  | Ok request ->
    if retain then owned.commands <- owned.commands + 1;
    let finished () = if retain then owned.commands <- owned.commands - 1 in
    let unavailable () =
      Error
        (P.Error.create
           Interrupted
           ~message:"The connection changed before the result was verified."
           ~retryable:true
           ())
    in
    run
      owned
      ~on_refused:(fun () ->
        finished ();
        Effect.Expert.handle (deliver (unavailable ())))
      ~f:(fun () -> Controller.Request.await request ~for_binding:binding)
      ~deliver:(fun result ->
        finished ();
        if not (retain || current t)
        then Effect.Ignore
        else (
          match result with
          | Ok (Some value)
            when Controller.Request.is_current request ~for_binding:binding ->
            deliver (Ok value)
          | _ -> deliver (unavailable ())));
    Effect.Ignore
;;

let handle_outcome owned ~title ~accepted = function
  | Ok (Controller.Outcome.Accepted value) ->
    accepted value;
    owned.changed ();
    Effect.Ignore
  | Ok (Uncertain _) ->
    set_notice owned ~title ~tone:Attention "Check the original request receipt.";
    Effect.Ignore
  | Ok (Rejected error) | Error error ->
    failed owned ~title error;
    Effect.Ignore
;;

let start t =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if current t && can_start t
       then
         offer
           t
           ~retain:true
           ~request:(fun local ~view ->
             Desktop_session.selected
               local
               ~view
               (C.Reconnect.Selected.Start { queue_if_limited = false }))
           ~deliver:
             (handle_outcome
                t.owned
                ~title:"Session start"
                ~accepted:(Desktop_session.note_session (local t)))
       else Effect.Ignore))
    ~f:Fn.id
;;

let cancel_observed_operation t ~generation operation_id =
  let still_current () =
    current t
    && can_cancel t
    && Option.exists (active_operation t) ~f:(fun (now, id) ->
      Int.equal now generation && P.Id.Operation.equal id operation_id)
  in
  Option.some_if (still_current ()) (fun () ->
    Effect.bind
      (Effect.of_thunk (fun () ->
         if not (still_current ())
         then Effect.Ignore
         else (
           t.owned.cancelling <- Some (generation, operation_id);
           publish t;
           offer
             t
             ~retain:true
             ~request:(fun local ~view ->
               Desktop_session.selected
                 local
                 ~view
                 (C.Reconnect.Selected.Cancel_operation { generation; operation_id }))
             ~deliver:(fun result ->
               t.owned.cancelling <- None;
               handle_outcome
                 t.owned
                 ~title:"Cancellation outcome"
                 ~accepted:(Desktop_session.note_session (local t))
                 result))))
      ~f:Fn.id)
;;

let cancel_action t =
  Option.bind (active_operation t) ~f:(fun (generation, operation_id) ->
    cancel_observed_operation t ~generation operation_id)
;;

let reattach t =
  Effect.bind
    (Effect.of_thunk (fun () ->
       if current t && can_reattach t
       then
         offer
           t
           ~retain:true
           ~request:(fun local ~view ->
             Controller.retry_selected_attachment
               (Desktop_session.controller local)
               ~receipt_binding:(Desktop_session.binding local)
               ~view)
           ~deliver:(handle_outcome t.owned ~title:"Session attachment" ~accepted:ignore)
       else Effect.Ignore))
    ~f:Fn.id
;;

let reconcile_original t original =
  Effect.bind
    (Effect.of_thunk (fun () ->
       let pending =
         Option.bind (state t) ~f:(fun state ->
           let pending = general_receipts t state in
           match original with
           | Some selected ->
             List.find pending ~f:(Attempt.matches (Send_recovery.attempt selected))
           | None ->
             Option.first_some
               (List.find pending ~f:Controller.Pending.is_send)
               (List.hd pending))
       in
       match pending with
       | Some pending when current t ->
         offer
           t
           ~retain:true
           ~request:(fun local ~view:_ ->
             Controller.reconcile
               (Desktop_session.controller local)
               ~binding:(Desktop_session.binding local)
               pending)
           ~deliver:(fun result ->
             let observe observed =
               Option.iter
                 (Send_recovery.find t.owned.recovery pending)
                 ~f:(fun original -> Send_recovery.observe original observed)
             in
             match Result.join result with
             | Error error ->
               observe Unavailable;
               failed t.owned ~title:"Receipt unavailable" error;
               Effect.Ignore
             | Ok (Committed (Sent_message { session_id; mutation; history_id; _ }))
               when P.Id.Session.equal
                      session_id
                      (P.Session_ref.session_id t.owned.reference) ->
               Desktop_session.note_mutation (local t) mutation;
               let unresolved = Send_recovery.find t.owned.recovery pending in
               Option.iter unresolved ~f:(fun original ->
                 t.owned.last_settled
                 <- Some (Send_recovery.attempt original, Accepted history_id);
                 Send_recovery.retire t.owned.recovery original);
               set_notice
                 t.owned
                 ~title:"Message accepted"
                 ~tone:Success
                 "The host confirmed the original message.";
               (match unresolved with
                | Some original when not (Send_recovery.is_aside original) ->
                  clear_submission t.owned (Send_recovery.attempt original)
                | Some _ | None -> Effect.Ignore)
             | Ok (Committed committed) ->
               (match committed with
                | Session_mutation { session_id; mutation }
                  when P.Id.Session.equal
                         session_id
                         (P.Session_ref.session_id t.owned.reference) ->
                  Desktop_session.note_mutation (local t) mutation
                | _ -> ());
               set_notice
                 t.owned
                 ~title:"Request accepted"
                 ~tone:Success
                 "The host confirmed the original request.";
               Effect.Ignore
             | Ok (Failed error) ->
               Option.iter
                 (Send_recovery.find t.owned.recovery pending)
                 ~f:(fun original ->
                   t.owned.last_settled
                   <- Some
                        ( Send_recovery.attempt original
                        , Rejected (t.owned.describe_error error) );
                   Send_recovery.retire t.owned.recovery original);
               failed t.owned ~title:"Original request failed" error;
               Effect.Ignore
             | Ok (Pending _) ->
               observe Processing;
               set_notice
                 t.owned
                 ~title:"Request still pending"
                 ~tone:Attention
                 "Check this receipt again after the host settles.";
               Effect.Ignore
             | Ok Missing ->
               observe Missing;
               set_notice
                 t.owned
                 ~title:"No receipt found"
                 ~tone:Attention
                 "The original outcome remains unknown.";
               Effect.Ignore
             | Ok Unavailable ->
               observe Unavailable;
               set_notice
                 t.owned
                 ~title:"Receipt unavailable"
                 ~tone:Attention
                 "The original outcome remains unknown.";
               Effect.Ignore)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let reconcile t = reconcile_original t None

let history_matches ~generation (anchor : P.History.Window_request.anchor) entry =
  let entry : P.Public.History.t = entry in
  Int.equal generation anchor.generation
  && P.History.Id.equal entry.id anchor.id
  && P.History.Content_revision.equal entry.content_revision anchor.content_revision
;;

let history_contains (page : C.Session_handle.history_page) anchor =
  List.exists page.window.entries ~f:(history_matches ~generation:page.generation anchor)
;;

let rec read_history
          ?(on_read = ignore)
          ?offset
          ?(quiet = false)
          ?fallback
          t
          ~position
          ~reveal
          ~failure
  =
  Effect.bind
    (Effect.of_thunk (fun () ->
       match position () with
       | Some position when Option.is_some (state t) && not t.history_pending ->
         t.history_pending <- true;
         publish t;
         offer
           t
           ~retain:false
           ~request:(fun local ~view ->
             Controller.history_page
               (Desktop_session.controller local)
               ~binding:view
               ~position)
           ~deliver:(fun result ->
             publish_read t ~apply:(fun allowed ->
               t.history_pending <- false;
               let result = Result.bind allowed ~f:(fun () -> Result.join result) in
               let matched page = Option.for_all reveal ~f:(history_contains page) in
               let retry = function
                 | Ok page -> not (matched page)
                 | Error { P.Error.code = Cursor_expired; _ } -> Result.is_ok allowed
                 | Error _ -> false
               in
               match fallback, result with
               | Some fallback, result when retry result ->
                 Effect.Expert.handle
                   (read_history
                      ~on_read
                      ?offset
                      ~quiet
                      t
                      ~position:(fun () -> Some fallback)
                      ~reveal
                      ~failure)
               | _, Ok page when matched page ->
                 t.history_page <- Some page;
                 t.history_reveal <- Option.map reveal ~f:(fun anchor -> anchor, offset);
                 on_read page;
                 reconcile_history_page t;
                 publish t
               | _, (Ok _ | Error _) when quiet -> publish t
               | _, Ok _ ->
                 failed
                   t.owned
                   ~title:failure
                   (P.Error.invalid_request
                      "The exact search result is no longer available.")
               | _, Error error -> failed t.owned ~title:failure error);
             Effect.Ignore)
       | _ -> Effect.Ignore))
    ~f:Fn.id
;;

let read_older t =
  read_history
    t
    ~position:(fun () -> Desktop_session.older_position (local t) t.history_page)
    ~reveal:None
    ~failure:"Earlier history unavailable"
;;

let read_anchor ?on_read t anchor ~failure =
  read_history
    ?on_read
    t
    ~position:(fun () -> Some (P.History.Window_request.At anchor))
    ~reveal:(Some anchor)
    ~failure
;;

let read_at t anchor = read_anchor t anchor ~failure:"Search result unavailable"

let latest t =
  Effect.of_thunk (fun () ->
    if (not t.history_pending) && Option.is_some (history_page t)
    then (
      t.history_page <- None;
      Reading.latest (D.Entry.reading t.draft)))
;;

let receipt_writer_state t =
  Option.filter (state t) ~f:(fun state ->
    t.editable
    &&
    match Controller.State.view state with
    | Ready { mode = Owner_read_write | Read_write; _ } -> true
    | _ -> false)
;;

let recovery_session t =
  Option.bind (receipt_writer_state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { projection; _ } ->
      let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
      Some fields.session
    | _ -> None)
;;

let active_history t =
  let open Option.Let_syntax in
  let%bind state = state t in
  match Controller.State.view state with
  | Ready { projection; _ } ->
    (match C.Projection.synchronization projection with
     | Current ->
       let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
       Some (fields.canonical_history.entries, fields.session.generation)
     | Snapshot_required _ -> None)
  | _ -> None
;;

let sample_reading t =
  let open Option.Let_syntax in
  let earlier = history_page t in
  let%bind row, offset =
    Reading.bookmark (D.Entry.reading t.draft) ~earlier:(Option.is_some earlier)
  in
  let%bind entries, generation =
    match earlier with
    | Some page -> Some (page.window.entries, page.generation)
    | None -> active_history t
  in
  let after =
    List.drop_while entries ~f:(fun (entry : P.Public.History.t) ->
      not
        (String.equal
           (Gpuio.Key.to_string row)
           (Ochat_desktop_conversation.Transcript_view.history_key entry.id)))
  in
  let occurrence (entry : P.Public.History.t) : P.History.Window_request.anchor =
    { id = entry.id; content_revision = entry.content_revision; generation }
  in
  match after with
  | [] -> None
  | first :: rest ->
    let trailing = Option.map (List.last rest) ~f:occurrence in
    Draft_checkpoint.Bookmark.create ?trailing (occurrence first) ~offset
;;

let restore_draft_reading t =
  match t.restored_reading with
  | Some { anchor; offset; trailing } when not t.history_pending ->
    t.restored_reading <- None;
    let live_matches =
      Option.exists (active_history t) ~f:(fun (entries, generation) ->
        match
          List.drop_while entries ~f:(fun row ->
            not (history_matches ~generation anchor row))
        with
        | [] -> false
        | _ :: following ->
          Option.for_all trailing ~f:(fun last ->
            List.exists following ~f:(history_matches ~generation last)))
    in
    if live_matches
    then (
      Reading.restore_latest (D.Entry.reading t.draft) anchor.id ~offset;
      Effect.Ignore)
    else (
      (* At ends with the requested occurrence. Read through the previously
         seen trailing boundary to leave room below the focal row. *)
      let fallback =
        Option.map trailing ~f:(fun _ -> P.History.Window_request.At anchor)
      in
      read_history
        t
        ~position:(fun () ->
          Some (P.History.Window_request.At (Option.value trailing ~default:anchor)))
        ~reveal:(Some anchor)
        ?fallback
        ~offset
        ~quiet:true
        ~failure:"Reading place unavailable")
  | Some _ | None -> Effect.Ignore
;;

let observe_draft_checkpoint t store ~target ~authority_current ~check_authority =
  if t.editable && current t && not t.loading_draft
  then (
    let ready_generation () =
      Option.bind
        (Desktop_session.state (local t))
        ~f:(fun state ->
          match Controller.State.view state with
          | Ready { projection; mode = Owner_read_write | Read_write } ->
            let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
            Option.some_if
              (P.Id.Session.equal
                 (P.Session_ref.session_id t.owned.reference)
                 fields.session.id)
              fields.session.generation
          | _ -> None)
    in
    (* Borrowed observations must have passed their current named-approval lease. *)
    match receipt_writer_state t, ready_generation () with
    | Some _, Some generation ->
      Option.iter (target generation) ~f:(fun target ->
        Result.iter (Draft_checkpoint.key target) ~f:(fun key ->
          let admitted () =
            authority_current ()
            && Option.equal Int.equal (ready_generation ()) (Some generation)
          in
          let mounted () = current t && not (App.Window.is_closed t.window) in
          let unsent () =
            let same (attempt : Attempt.t) =
              phys_equal t.draft (Attempt.draft attempt)
              && (D.Entry.matches_edit t.draft (Attempt.edit attempt)
                  || String.equal (D.Entry.text t.draft) (Attempt.text attempt))
            in
            (not t.owned.submitting)
            && (not (Option.exists t.pending_clear ~f:same))
            && not
                 (List.exists
                    (Send_recovery.originals t.owned.recovery)
                    ~f:(fun original -> same (Send_recovery.attempt original)))
          in
          let owner : D.Entry.authority =
            { key; current = admitted; check = check_authority; unsent }
          in
          let current_authority = D.Entry.authority t.draft in
          if
            mounted ()
            && admitted ()
            && (Option.is_none t.draft_checkpoint
                || not
                     (Option.exists current_authority ~f:(fun prior ->
                        Desktop_draft_checkpoint.Key.equal prior.key key)))
          then (
            t.draft_checkpoint <- Some store;
            D.Entry.bind t.draft owner;
            t.capture_reading
            <- (fun () ->
                 if mounted () && admitted () && not t.history_pending
                 then D.Entry.set_bookmark t.draft (sample_reading t));
            match D.Entry.checkpoint t.draft with
            | Known _ | Unavailable -> ()
            | Pending ->
              t.loading_draft <- true;
              let unchanged = D.Entry.editor_unchanged t.draft in
              let can_install =
                String.is_empty (D.Entry.text t.draft)
                && Option.is_none (D.Entry.stamp t.draft)
              in
              let done_loading () =
                t.loading_draft <- false;
                publish t
              in
              run
                t.owned
                ~f:(fun () ->
                  Draft_checkpoint.load store owner t.draft ~still_mounted:mounted)
                ~on_refused:(fun () ->
                  D.Entry.set_checkpoint t.draft Unavailable;
                  done_loading ())
                ~deliver:(fun result ->
                  if mounted ()
                  then (
                    (match result with
                     | Ok (Some (checkpoint, payload)) when admitted () && unchanged () ->
                       D.Entry.set_checkpoint t.draft checkpoint;
                       Option.iter
                         (Option.filter payload ~f:(fun _ -> can_install))
                         ~f:(fun payload ->
                           let module Payload = Draft_checkpoint.Payload in
                           let bookmark = Payload.bookmark payload in
                           D.Entry.restore
                             t.draft
                             ~text:(Payload.text payload)
                             ~selection:(Payload.selection payload)
                             ~bookmark;
                           t.restored_reading <- bookmark)
                     | Ok None | Error _ | Ok (Some _) ->
                       D.Entry.set_checkpoint t.draft Unavailable);
                    done_loading ();
                    restore_draft_reading t)
                  else Effect.Ignore))))
    | _ -> ())
;;

let delivery_access t ~width ~new_session : Desktop_delivery.access =
  let reveal_track () =
    match Inspector.placement ~width with
    | Docked -> ()
    | Overlay | Full_track ->
      let inspector = D.Entry.inspector t.draft in
      if Inspector_state.is_open inspector ~width
      then Inspector_state.close ~restore_opener:false inspector
  in
  { state = (fun () -> receipt_writer_state t)
  ; host = host_name t
  ; recovery = t.owned.recovery
  ; last_settled = (fun () -> t.owned.last_settled)
  ; history_status = Desktop_session.history_page_status (local t)
  ; read_latest =
      (fun ~current ~on_read ->
        read_history
          t
          ~position:(fun () ->
            Option.some_if (current ()) P.History.Window_request.Latest)
          ~reveal:None
          ~failure:"Latest history unavailable"
          ~on_read)
  ; read_at =
      (fun anchor ->
        read_anchor t anchor ~failure:"Original message unavailable" ~on_read:(fun _ ->
          reveal_track ()))
  ; reveal_latest =
      (fun () ->
        reveal_track ();
        t.history_page <- None;
        Reading.latest (D.Entry.reading t.draft))
  ; publish_read = (fun ~apply -> publish_read t ~apply)
  ; reconcile = (fun original -> reconcile_original t (Some original))
  ; new_session
  ; after_aside =
      (fun () ->
        reveal_track ();
        t.focus_draft <- true;
        set_notice
          t.owned
          ~title:"Original message set aside"
          ~tone:Attention
          "The original outcome is unknown. Its receipt remains available in Recovery.")
  ; changed = t.owned.changed
  }
;;

let send_review t ~compact =
  Desktop_delivery.sheet t.delivery ~compact ~changed:t.owned.changed
;;

let send_receipt_rows t ~width ~new_session =
  Desktop_delivery.rows t.delivery (delivery_access t ~width ~new_session)
;;

let send_shelf_actions t ~width ~new_session =
  Desktop_delivery.shelf_actions t.delivery (delivery_access t ~width ~new_session)
;;

let input_access t : Input_workflow.access =
  let current_projection () =
    Option.bind (state t) ~f:(fun state ->
      match Controller.State.view state with
      | Ready { projection; _ } -> Some projection
      | Opening
      | Unattached _
      | Created_unattached _
      | Recovering _
      | Failed _
      | Access_fenced _
      | Detached -> None)
  in
  let dispatch ~retain ~request ~record ~apply =
    if Option.is_none (current_projection ())
    then (
      let unavailable =
        Error
          (P.Error.invalid_request "The original conversation is no longer available.")
      in
      record unavailable;
      apply unavailable)
    else
      Effect.Expert.handle
        (offer t ~retain ~request ~deliver:(fun result ->
           record result;
           publish_read t ~apply:(fun allowed ->
             if current t then apply (Result.bind allowed ~f:(fun () -> result)));
           Effect.Ignore))
  in
  { projection = current_projection
  ; changed = (fun () -> publish t)
  ; draft = t.draft
  ; can_show_draft = (fun () -> can_show_draft t)
  ; can_inspect_full_history =
      (fun () ->
        match
          Controller.Selected.acquire
            (Desktop_session.controller (local t))
            ~binding:t.binding
        with
        | Ok selected -> Controller.Selected.can_inspect_full_history selected
        | Error _ -> false)
  ; has_permission_receipt =
      (fun id ->
        Option.exists (state t) ~f:(fun observed ->
          List.exists (Controller.State.pending observed) ~f:(fun receipt ->
            Controller.Pending.is_permission_response receipt ~id)))
  ; can_write =
      (fun command -> Desktop_session.can_select (local t) ~view:t.binding command)
  ; read =
      (fun command ~apply ->
        dispatch
          ~retain:false
          ~record:ignore
          ~request:(fun session ~view ->
            let%bind.Result selected =
              Controller.Selected.acquire
                (Desktop_session.controller session)
                ~binding:view
            in
            Controller.Selected.read selected command)
          ~apply:(fun result -> apply (Result.join result)))
  ; write =
      (fun command ~on_accept ~record ~apply ->
        dispatch
          ~retain:true
          ~record
          ~request:(fun session ~view ->
            Desktop_session.selected session ~view ~on_accept command)
          ~apply)
  ; reconcile =
      (fun token ~record ~apply ->
        dispatch
          ~retain:true
          ~record:(fun result -> record (Result.join result))
          ~request:(fun session ~view:_ ->
            Controller.reconcile
              (Desktop_session.controller session)
              ~binding:(Desktop_session.binding session)
              token)
          ~apply:(fun result -> apply (Result.join result)))
  ; note_mutation = Desktop_session.note_mutation (local t)
  ; reveal = read_at t
  ; reveal_approval =
      (fun id ->
        t.history_page <- None;
        t.history_reveal <- None;
        Reading.reveal_latest
          (D.Entry.reading t.draft)
          (Ochat_desktop_conversation.Conversation_input_view.approval_key id))
  ; notice = (fun ~title tone detail -> set_notice t.owned ~title ~tone detail)
  }
;;

let observe_input t = Input_workflow.observe t.input_workflow (input_access t)

let read_only_attachment t =
  Option.exists (state t) ~f:(fun state ->
    match Controller.State.view state with
    | Ready { mode = Read_only; _ } -> true
    | _ -> false)
;;

let input_presentation t =
  Input_workflow.present t.input_workflow (input_access t) ~timing:(queueing t)
;;

let rec prompt_upgrade_access t : Desktop_prompt_upgrade.access =
  let actions = input_access t in
  let refresh_configuration () =
    Desktop_configuration.refresh_visible t.configuration (configuration_access t)
  in
  { projection = actions.projection
  ; visible = (fun () -> Inspector_state.details_visible (D.Entry.inspector t.draft))
  ; can_review =
      (fun () ->
        match
          Controller.Selected.acquire
            (Desktop_session.controller (local t))
            ~binding:t.binding
        with
        | Ok selected -> Controller.Selected.can_review_prompt_upgrade selected
        | Error _ -> false)
  ; can_write = actions.can_write
  ; pending =
      (fun () ->
        Option.bind (state t) ~f:(fun state ->
          List.find_map (Controller.State.pending state) ~f:(fun pending ->
            Option.map (Controller.Pending.prompt_upgrade pending) ~f:(fun target ->
              pending, target))))
  ; changed = (fun () -> publish t)
  ; read = (fun id ~apply -> actions.read (Prompt_upgrade_target id) ~apply)
  ; write =
      (fun command ~record ~apply ->
        actions.write command ~on_accept:ignore ~record ~apply:(fun result ->
          apply result;
          match result with
          | Ok (Accepted _) -> refresh_configuration ()
          | _ -> ()))
  ; reconcile =
      (fun token ~record ~apply ->
        actions.reconcile token ~record ~apply:(fun result ->
          apply result;
          match result with
          | Ok (Committed (Session_mutation _)) -> refresh_configuration ()
          | _ -> ()))
  }

and observe_prompt_upgrade t =
  if not (Desktop_configuration.is_reading t.configuration)
  then Desktop_prompt_upgrade.observe t.prompt_upgrade (prompt_upgrade_access t)

and configuration_access t : Desktop_configuration.access =
  let selected_actions = input_access t in
  let fail () =
    P.Error.invalid_request "Configuration observation is no longer current."
  in
  let read ~apply =
    let apply result =
      apply result;
      (* Both Details observations use the same controller admission lane. *)
      observe_prompt_upgrade t
    in
    let f () =
      Desktop_configuration.read_selected
        (Desktop_session.controller (local t))
        ~binding:t.binding
        ~wait_for_lane:(read_only_attachment t)
    in
    let deliver = function
      | Ok (Ok (selected, observed)) ->
        publish_read t ~apply:(fun verified ->
          if current t
          then
            apply
              (Result.bind verified ~f:(fun () ->
                 if Controller.Selected.is_current selected
                 then Ok observed
                 else Error (fail ()))));
        Effect.Ignore
      | Ok (Error error) ->
        if current t then apply (Error error);
        Effect.Ignore
      | Error _ ->
        if current t then apply (Error (fail ()));
        Effect.Ignore
    in
    run t.owned ~f ~deliver ~on_refused:(fun () -> apply (Error (fail ())))
  in
  { projection = selected_actions.projection
  ; visible = (fun () -> Inspector_state.details_visible (D.Entry.inspector t.draft))
  ; changed = (fun () -> publish t)
  ; pending =
      (fun () ->
        Option.bind (state t) ~f:(fun state ->
          List.find
            (Controller.State.pending state)
            ~f:Controller.Pending.is_configuration_update))
  ; can_write = selected_actions.can_write
  ; read
  ; write =
      (fun command ~on_accept ~finish ->
        selected_actions.write command ~on_accept ~record:finish ~apply:ignore)
  ; reconcile =
      (fun token ~finish -> selected_actions.reconcile token ~record:finish ~apply:ignore)
  ; reference = reference t
  }
;;

let observe_configuration ?refresh_on_open t =
  Desktop_configuration.observe t.configuration ?refresh_on_open (configuration_access t)
;;

let observe_initial_read_only_configuration t =
  if read_only_attachment t then observe_configuration t
;;

let configuration t =
  Desktop_configuration.present t.configuration (configuration_access t)
;;

let prompt_upgrade t =
  Desktop_prompt_upgrade.row t.prompt_upgrade (prompt_upgrade_access t)
;;

let prompt_upgrade_form t =
  Desktop_prompt_upgrade.form t.prompt_upgrade (prompt_upgrade_access t)
;;

let prompt_upgrade_action t action =
  Effect.of_thunk (fun () -> action t.prompt_upgrade (prompt_upgrade_access t))
;;

let review_prompt_upgrade t = prompt_upgrade_action t Desktop_prompt_upgrade.open_review

let dismiss_prompt_upgrade t form =
  prompt_upgrade_action t (fun model access ->
    Desktop_prompt_upgrade.dismiss model access form)
;;

let consent_prompt_upgrade t form =
  prompt_upgrade_action t (fun model access ->
    Desktop_prompt_upgrade.toggle_consent model access form)
;;

let confirm_prompt_upgrade t form =
  prompt_upgrade_action t (fun model access ->
    Desktop_prompt_upgrade.confirm model access form)
;;

let advanced_projection t =
  Option.bind (state t) ~f:(fun observation ->
    match Controller.State.view observation with
    | Ready { projection; mode } ->
      (match C.Projection.synchronization projection with
       | Current ->
         Some (P.Public.Snapshot.fields (C.Projection.snapshot projection), mode)
       | Snapshot_required _ -> None)
    | Opening
    | Unattached _
    | Created_unattached _
    | Recovering _
    | Failed _
    | Access_fenced _
    | Detached -> None)
;;

let instruction_basis t : Instructions.basis option =
  Option.bind (advanced_projection t) ~f:(fun (fields, _) ->
    Controller.Selected.acquire (Desktop_session.controller (local t)) ~binding:t.binding
    |> Result.ok
    |> Option.filter ~f:Controller.Selected.is_current
    |> Option.map ~f:(fun selected ->
      { Instructions.generation = Controller.Selected.generation selected
      ; attachment = Controller.Selected.attachment_id selected
      ; selection_revision =
          Option.map fields.instruction_status ~f:(fun status -> status.revision)
      }))
;;

let instruction_access t : Instructions.access =
  let retired () =
    P.Error.create
      Interrupted
      ~message:"The instruction view is no longer selected."
      ~retryable:false
      ()
  in
  let unavailable () =
    P.Error.create
      Interrupted
      ~message:"The instruction operation was interrupted."
      ~retryable:true
      ()
  in
  let invoke ~still_selected action () =
    let open Result.Let_syntax in
    let%bind selected =
      Controller.Selected.acquire_current
        (Desktop_session.controller (local t))
        ~binding:t.binding
        ~still_selected
    in
    let%bind controls = Controller.Selected.instructions selected in
    action controls
  in
  let deliver_current ~still_selected ~apply result =
    if not (still_selected ())
    then apply (Error (retired ()))
    else
      publish_read t ~apply:(fun verified ->
        if still_selected ()
        then apply (Result.bind verified ~f:(fun () -> result))
        else apply (Error (retired ())))
  in
  let read ~still_selected action ~apply =
    let deliver result =
      deliver_current
        ~still_selected
        ~apply
        (Result.map_error result ~f:(fun _ -> unavailable ()) |> Result.join);
      Effect.Ignore
    in
    run t.owned ~f:(invoke ~still_selected action) ~deliver ~on_refused:(fun () ->
      apply (Error (retired ())))
  in
  let write ~still_selected action ~record ~apply =
    t.owned.commands <- t.owned.commands + 1;
    let finish result =
      t.owned.commands <- t.owned.commands - 1;
      record result;
      deliver_current ~still_selected ~apply (Result.map result ~f:ignore)
    in
    let deliver result =
      finish (Result.map_error result ~f:(fun _ -> unavailable ()) |> Result.join);
      Effect.Ignore
    in
    run t.owned ~f:(invoke ~still_selected action) ~deliver ~on_refused:(fun () ->
      finish (Error (retired ())))
  in
  { basis = (fun () -> instruction_basis t)
  ; visible =
      (fun () ->
        current t && Inspector_state.section_visible (D.Entry.inspector t.draft) Skills)
  ; writer =
      (fun () ->
        match advanced_projection t with
        | Some (_, (Read_write | Owner_read_write)) -> true
        | None | Some (_, Read_only) -> false)
  ; idle =
      (fun () ->
        (not t.owned.submitting)
        && Option.exists (advanced_projection t) ~f:(fun (fields, _) ->
          (not
             (List.exists fields.permissions ~f:(fun permission ->
                P.Permission.equal_state permission.state Pending)))
          &&
          match fields.session.observed_state with
          | Running_turn _ | Waiting_for_permission _ -> false
          | _ -> true))
  ; changed = (fun () -> publish t)
  ; read
  ; write
  }
;;

let observe_instructions t = Instructions.observe t.instructions (instruction_access t)
let instructions t = t.instructions, instruction_access t

let runs_access t : Runs.access =
  let controller () = Desktop_session.controller (local t) in
  let retired () =
    P.Error.create
      Interrupted
      ~message:"The managed runs view is no longer selected."
      ~retryable:false
      ()
  in
  let input = input_access t in
  let inspector = D.Entry.inspector t.draft in
  let visible () = current t && Inspector_state.section_visible inspector Runs in
  let attachment () =
    Controller.Selected.acquire (controller ()) ~binding:t.binding
    |> Result.ok
    |> Option.map ~f:Controller.Selected.attachment_id
  in
  let authored =
    let module Fresh = Desktop_fresh_runs in
    let current () =
      let open Option.Let_syntax in
      let%bind () = Option.some_if (visible ()) () in
      let%bind projection = input.projection () in
      let%bind selected =
        Controller.Selected.acquire (controller ()) ~binding:t.binding |> Result.ok
      in
      let%bind (_ : C.Fresh_runs.t) =
        Controller.Selected.fresh_runs selected |> Result.ok
      in
      let attachment = Controller.Selected.attachment_id selected in
      let%bind () =
        match C.Projection.synchronization projection with
        | Current -> Some ()
        | Snapshot_required _ -> None
      in
      let session =
        (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session
      in
      let%bind () =
        Option.some_if
          (P.Id.Session.equal session.id (P.Session_ref.session_id (reference t)))
          ()
      in
      let%map parent =
        P.Fresh_run.Parent.create ~session:(reference t) ~generation:session.generation
        |> Result.ok
      in
      { Fresh.parent; attachment; revision = session.prompt_revision }
    in
    let dispatch ~write ~still_selected action ~record ~apply =
      if write then t.owned.commands <- t.owned.commands + 1;
      let select () =
        let%bind.Result selected =
          Controller.Selected.acquire_current
            (controller ())
            ~binding:t.binding
            ~still_selected
        in
        Controller.Selected.fresh_runs selected
      in
      let finish outcome =
        if write then t.owned.commands <- t.owned.commands - 1;
        record outcome;
        if still_selected ()
        then
          publish_read t ~apply:(fun verified ->
            if still_selected ()
            then apply (if Result.is_ok verified then outcome else Fresh.Interrupted))
      in
      run
        t.owned
        ~f:(fun () ->
          match select () with
          | Ok fresh -> Fresh.Response (action fresh)
          | Error _ -> Fresh.Unsent)
        ~deliver:(fun result ->
          finish (Result.ok result |> Option.value ~default:Fresh.Interrupted);
          Effect.Ignore)
        ~on_refused:(fun () -> finish Fresh.Unsent)
    in
    { Fresh.current
    ; can_offer = input.can_show_draft
    ; can_start =
        (fun () ->
          input.can_show_draft ()
          && (not t.owned.submitting)
          && Int.equal t.owned.commands 0)
    ; changed = input.changed
    ; dispatch
    }
  in
  let run_read ~still_selected action request ~apply =
    let read () =
      let open Result.Let_syntax in
      let%bind selected =
        Controller.Selected.acquire_current
          (controller ())
          ~binding:t.binding
          ~still_selected
      in
      let%bind views = Controller.Selected.runs selected in
      action views request
    in
    let deliver result =
      if not (still_selected ())
      then apply (Error (retired ()))
      else
        publish_read t ~apply:(fun verified ->
          if still_selected ()
          then apply (Result.bind verified ~f:(fun () -> Result.join result))
          else apply (Error (retired ())));
      Effect.Ignore
    in
    let deliver result = deliver (Result.map_error result ~f:(fun _ -> retired ())) in
    run t.owned ~f:read ~deliver ~on_refused:(fun () -> apply (Error (retired ())))
  in
  { input
  ; visible
  ; writer =
      (fun () ->
        input.can_show_draft ()
        && (not (Desktop_session.awaiting_work (local t)))
        && (not t.owned.submitting)
        && Int.equal t.owned.commands 0)
  ; authored
  ; attachment
  ; pending =
      (fun () ->
        Option.bind (state t) ~f:(fun state ->
          List.find (Controller.State.pending state) ~f:Controller.Pending.is_start_run))
  ; read =
      (fun ~still_selected request ~apply ->
        run_read ~still_selected C.Run_views.page request ~apply)
  ; lookup =
      (fun ~still_selected request ~apply ->
        run_read ~still_selected C.Run_views.lookup request ~apply)
  ; write =
      (fun ~still_selected command ~on_accept ~apply ->
        let request session ~view =
          let%bind.Result selected =
            Controller.Selected.acquire_current
              (controller ())
              ~binding:view
              ~still_selected
          in
          Controller.Selected.write
            selected
            ~receipt_binding:(Desktop_session.binding session)
            ~on_accept
            command
        in
        Effect.Expert.handle
          (offer t ~retain:true ~request ~deliver:(fun result ->
             publish_read t ~apply:(fun allowed ->
               if current t then apply (Result.bind allowed ~f:(fun () -> result)));
             Effect.Ignore)))
  ; note_admission = Desktop_session.note_run_admission (local t)
  ; cancellation_pending =
      (fun ~generation operation ->
        Option.exists t.owned.cancelling ~f:(fun (requested_generation, requested_id) ->
          Int.equal generation requested_generation
          && P.Id.Operation.equal operation requested_id))
  ; cancel = cancel_observed_operation t
  ; reveal_approval =
      (fun ~compact permission ->
        if compact then Inspector_state.close ~restore_opener:false inspector;
        input.reveal_approval permission;
        publish t)
  }
;;

let observe_runs t = Runs.observe t.runs (runs_access t)
let runs t = t.runs, runs_access t

let pending_approval t id =
  let module Approval = Ochat_desktop_conversation.Conversation_input.Approval in
  Option.exists ((input_access t).projection ()) ~f:(fun projection ->
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    List.exists (Approval.current fields) ~f:(fun (offer : P.Permission.t) ->
      P.Id.Permission.equal offer.id id && P.Permission.equal_state offer.state Pending))
;;

let reveal_pending_approval t id ~compact =
  if pending_approval t id then (runs_access t).reveal_approval ~compact id
;;

let reveal_run t ~origin id =
  Inspector_state.open_section (D.Entry.inspector t.draft) Runs ~from_draft:false;
  Runs.reveal t.runs (runs_access t) ~origin id
;;

let reveal_fresh_run t id = reveal_run t ~origin:Fresh_session id

let verify_fresh_run t original ~still_selected =
  let open Result.Let_syntax in
  let%bind selected =
    Controller.Selected.acquire_current
      (Desktop_session.controller (local t))
      ~binding:t.binding
      ~still_selected
  in
  let%bind fresh = Controller.Selected.fresh_runs selected in
  C.Fresh_runs.receipt fresh original
;;

let goals_access t : Goals.access =
  let inspector = D.Entry.inspector t.draft in
  let visible () = current t && Inspector_state.section_visible inspector Goals in
  let controller () = Desktop_session.controller (local t) in
  let retired () =
    P.Error.create
      Interrupted
      ~message:"The Goals view is no longer selected."
      ~retryable:false
      ()
  in
  let select ~still_selected =
    let%bind.Result selected =
      Controller.Selected.acquire_current
        (controller ())
        ~binding:t.binding
        ~still_selected
    in
    Controller.Selected.goals selected
  in
  let input = input_access t in
  { projection = input.projection
  ; attachment =
      (fun () ->
        Controller.Selected.acquire (controller ()) ~binding:t.binding
        |> Result.ok
        |> Option.map ~f:Controller.Selected.attachment_id)
  ; visible
  ; writer =
      (fun () ->
        input.can_show_draft ()
        && (not t.owned.submitting)
        && Int.equal t.owned.commands 0)
  ; can_review_original = input.can_show_draft
  ; changed = input.changed
  ; reveal_run =
      (fun id ->
        Goals.hide t.goals;
        reveal_run t ~origin:Goal_episode id)
  ; read =
      (fun ~still_selected action ~apply ->
        let invoke () = Result.bind (select ~still_selected) ~f:action in
        let finish result =
          if still_selected ()
          then
            publish_read t ~apply:(fun verified ->
              if still_selected ()
              then apply (Result.bind verified ~f:(fun () -> result))
              else apply (Error (retired ())))
          else apply (Error (retired ()))
        in
        run
          t.owned
          ~f:invoke
          ~deliver:(fun result ->
            finish (Result.map_error result ~f:(fun _ -> retired ()) |> Result.join);
            Effect.Ignore)
          ~on_refused:(fun () -> finish (Error (retired ()))))
  ; write =
      (fun ~still_selected action ~record ~apply ->
        t.owned.commands <- t.owned.commands + 1;
        let invoke () =
          match select ~still_selected with
          | Ok controls -> action controls
          | Error failure -> Desktop_goal_intent.Refused failure
        in
        let finish result =
          t.owned.commands <- t.owned.commands - 1;
          let result = record result in
          input.changed ();
          if visible ()
          then
            publish_read t ~apply:(fun verified ->
              if visible () && Result.is_ok verified && input.can_show_draft ()
              then apply result)
        in
        run
          t.owned
          ~f:invoke
          ~deliver:(fun result ->
            let outcome =
              match result with
              | Ok value -> value
              | Error _ ->
                Desktop_goal_intent.Uncertain
                  "The runtime did not confirm the original Goal decision."
            in
            finish outcome;
            Effect.Ignore)
          ~on_refused:(fun () -> finish (Refused (retired ()))))
  }
;;

let observe_goals t = Goals.observe t.goals (goals_access t)
let goals t = t.goals, goals_access t

let can_inspect_goals t =
  match
    Controller.Selected.acquire (Desktop_session.controller (local t)) ~binding:t.binding
    |> Result.bind ~f:Controller.Selected.goals
  with
  | Ok controls -> C.Goal_controls.supports_inspection controls
  | Error _ -> false
;;

let schedules_access t : Schedules.access =
  let controller () = Desktop_session.controller (local t) in
  let selection () =
    let open Option.Let_syntax in
    let%bind _ = advanced_projection t in
    let%map selected =
      Controller.Selected.acquire (controller ()) ~binding:t.binding |> Result.ok
    in
    let control =
      Controller.Selected.recurrences selected
      |> Result.ok
      |> Option.exists ~f:Schedules.Client.supports_recoverable_control
    in
    { Schedules.generation = Controller.Selected.generation selected
    ; attachment = Controller.Selected.attachment_id selected
    ; control
    }
  in
  let invoke ~still_selected f () =
    let open Result.Let_syntax in
    let%bind selected =
      Controller.Selected.acquire_current
        (controller ())
        ~binding:t.binding
        ~still_selected
    in
    let%bind controls = Controller.Selected.recurrences selected in
    f controls
  in
  let interrupted () =
    P.Error.create
      Interrupted
      ~message:"The schedule request was interrupted."
      ~retryable:true
      ()
  in
  let process result =
    Result.map_error result ~f:(fun _ -> interrupted ()) |> Result.join
  in
  let deliver_current ~still_selected ~apply result =
    if still_selected ()
    then
      publish_read t ~apply:(fun authorized ->
        if still_selected () then apply (Result.bind authorized ~f:(fun () -> result)))
  in
  let read ~still_selected f ~apply =
    run
      t.owned
      ~f:(invoke ~still_selected f)
      ~deliver:(fun result ->
        deliver_current ~still_selected ~apply (process result);
        Effect.Ignore)
      ~on_refused:(fun () ->
        deliver_current ~still_selected ~apply (Error (interrupted ())))
  in
  let write ~still_selected intent ~record ~apply =
    t.owned.commands <- t.owned.commands + 1;
    let finish result =
      t.owned.commands <- t.owned.commands - 1;
      record result;
      publish t;
      deliver_current ~still_selected ~apply result
    in
    run
      t.owned
      ~f:(invoke ~still_selected (fun client -> Schedules.Client.command client intent))
      ~deliver:(fun result ->
        finish (process result);
        Effect.Ignore)
      ~on_refused:(fun () -> finish (Error (interrupted ())))
  in
  { selection
  ; visible =
      (fun () ->
        current t && Inspector_state.section_visible (D.Entry.inspector t.draft) Schedules)
  ; writer =
      (fun () ->
        t.editable
        && can_show_draft t
        && (not (Desktop_session.awaiting_work (local t)))
        && (not t.owned.submitting)
        && Int.equal t.owned.commands 0)
  ; changed = (fun () -> publish t)
  ; read
  ; write
  }
;;

let observe_schedules t = Schedules.observe t.schedules (schedules_access t)
let schedules t = t.schedules, schedules_access t

let can_inspect_schedules t =
  match
    Controller.Selected.acquire (Desktop_session.controller (local t)) ~binding:t.binding
    |> Result.bind ~f:Controller.Selected.recurrences
  with
  | Ok controls -> Schedules.Client.supports_inspection controls
  | Error _ -> false
;;

let note_access t : Notes.access =
  let open Result.Let_syntax in
  let selected ~still_selected =
    Controller.Selected.acquire_current
      (Desktop_session.controller (local t))
      ~binding:t.binding
      ~still_selected
  in
  let selection_basis () =
    let%bind selected =
      Controller.Selected.acquire
        (Desktop_session.controller (local t))
        ~binding:t.binding
    in
    let%bind controls = Controller.Selected.recovery_windows selected in
    let%map source =
      P.Recovery_note_share_control.Source.create
        (Controller.Selected.reference selected)
        ~attachment_id:(Controller.Selected.attachment_id selected)
        ~expected_generation:(Controller.Selected.generation selected)
    in
    { Notes.source; permissions = Notes.Client.note_access controls }
  in
  let invoke ~still_selected f () =
    let%bind selected = selected ~still_selected in
    let%bind controls = Controller.Selected.recovery_windows selected in
    f controls
  in
  let interrupted () =
    P.Error.create
      Interrupted
      ~message:"The recovery note request was interrupted."
      ~retryable:true
      ()
  in
  let process result =
    Result.map_error result ~f:(fun _ -> interrupted ()) |> Result.join
  in
  let deliver_current ~still_selected ~apply result =
    if still_selected ()
    then
      publish_read t ~apply:(fun verified ->
        if still_selected () then apply (Result.bind verified ~f:(fun () -> result)))
  in
  let read ~still_selected f ~apply =
    run
      t.owned
      ~f:(invoke ~still_selected f)
      ~deliver:(fun result ->
        deliver_current ~still_selected ~apply (process result);
        Effect.Ignore)
      ~on_refused:(fun () ->
        deliver_current ~still_selected ~apply (Error (interrupted ())))
  in
  let write ~still_selected f ~record ~apply =
    t.owned.commands <- t.owned.commands + 1;
    let finish result =
      t.owned.commands <- t.owned.commands - 1;
      record result;
      t.owned.changed ();
      deliver_current ~still_selected ~apply (Result.map result ~f:ignore)
    in
    run
      t.owned
      ~f:(invoke ~still_selected f)
      ~deliver:(fun result ->
        finish (process result);
        Effect.Ignore)
      ~on_refused:(fun () -> finish (Error (interrupted ())))
  in
  { basis = (fun () -> selection_basis () |> Result.ok)
  ; visible =
      (fun () ->
        current t && Inspector_state.section_visible (D.Entry.inspector t.draft) Recovery)
  ; changed = (fun () -> publish t)
  ; now = (fun () -> Eio.Time.Mono.now t.note_clock)
  ; after =
      (fun delay f ->
        run
          t.owned
          ~f:(fun () -> Eio.Time.Mono.sleep t.note_clock delay)
          ~deliver:(fun _ ->
            f ();
            Effect.Ignore)
          ~on_refused:(fun () ->
            Notes.hide t.notes;
            publish t))
  ; read
  ; write
  }
;;

let observe_recovery_notes t = Notes.observe t.notes (note_access t)
let recovery_notes t = t.notes, note_access t

let context_windows_access t : Context_windows.access =
  let visible () =
    current t && Inspector_state.section_visible (D.Entry.inspector t.draft) Recovery
  in
  let basis () =
    Option.bind (advanced_projection t) ~f:(fun (fields, mode) ->
      Controller.Selected.acquire
        (Desktop_session.controller (local t))
        ~binding:t.binding
      |> Result.ok
      |> Option.filter ~f:Controller.Selected.is_current
      |> Option.map ~f:(fun selected ->
        let writer =
          t.editable && P.Session.equal_attachment_mode mode Owner_read_write
        in
        let can_enable =
          writer
          && (not t.owned.submitting)
          && (not
                (List.exists fields.permissions ~f:(fun permission ->
                   P.Permission.equal_state permission.state Pending)))
          &&
          match fields.session.observed_state with
          | Idle | Stopped -> true
          | _ -> false
        in
        { Context_windows.generation = Controller.Selected.generation selected
        ; attachment = Controller.Selected.attachment_id selected
        ; revision = fields.revision
        ; writer
        ; can_enable
        }))
  in
  let unavailable () =
    P.Error.create
      Interrupted
      ~message:"Recovery window observation was interrupted."
      ~retryable:true
      ()
  in
  let request ~still_selected action ~deliver =
    let invoke () =
      let open Result.Let_syntax in
      let%bind selected =
        Controller.Selected.acquire_current
          (Desktop_session.controller (local t))
          ~binding:t.binding
          ~still_selected
      in
      let%bind controls = Controller.Selected.recovery_windows selected in
      action controls
    in
    let finish result =
      if not (still_selected ())
      then deliver (Error (unavailable ()))
      else
        publish_read t ~apply:(fun authorized ->
          if still_selected ()
          then deliver (Result.bind authorized ~f:(fun () -> result))
          else deliver (Error (unavailable ())))
    in
    run
      t.owned
      ~f:invoke
      ~deliver:(fun result ->
        finish (Result.map_error result ~f:(fun _ -> unavailable ()) |> Result.join);
        Effect.Ignore)
      ~on_refused:(fun () -> finish (Error (unavailable ())))
  in
  { visible
  ; basis
  ; changed = (fun () -> publish t)
  ; open_history =
      (fun ~close_inspector ->
        if close_inspector
        then (
          Inspector_state.close ~restore_opener:false (D.Entry.inspector t.draft);
          observe_recovery_notes t))
  ; restore_history =
      (fun () ->
        Reading.restore (D.Entry.reading t.draft);
        if can_show_draft t then t.focus_draft <- true)
  ; request
  }
;;

let observe_context_windows t =
  Context_windows.observe t.context_windows (context_windows_access t)
;;

let context_windows t = t.context_windows, context_windows_access t

let open_find ?return_to_composer t ~close_inspector =
  let open Effect.Let_syntax in
  let access = find_access t in
  let%bind () =
    Effect.of_thunk (fun () ->
      if close_inspector && Find.available access && current t
      then (
        Inspector_state.close ~restore_opener:false (D.Entry.inspector t.draft);
        observe_recovery_notes t;
        observe_context_windows t))
  in
  Find.open_ t.find access ?return_to_composer ()
;;

let inspector t observation =
  let details =
    Details.observe
      ~reference:(reference t)
      ~labels:t.owned.inspector_labels
      ?pin_label:
        (Desktop_prompt_upgrade.pin_label t.prompt_upgrade (prompt_upgrade_access t))
      ~host_name:(P.Session_ref.server_id (reference t), host_name t)
      observation
  in
  Inspector.create
    ~state:(D.Entry.inspector t.draft)
    ~details
    ~current:(fun () -> current t)
    ~changed:(fun () ->
      observe_configuration ~refresh_on_open:true t;
      observe_prompt_upgrade t;
      observe_instructions t;
      observe_runs t;
      observe_goals t;
      observe_schedules t;
      observe_recovery_notes t;
      observe_context_windows t;
      publish t)
;;

module Commands = C.Session_commands

let commands t = t.inline_commands

let has_saved_user_history fields =
  List.exists fields.P.Public.Snapshot.Fields.canonical_history.entries ~f:(fun entry ->
    match P.Public.History.full_payload entry with
    | Some payload ->
      Option.is_some
        (P.History_edit.plain_user_parts payload ~provenance:entry.provenance)
    | None -> false)
;;

let command_context t =
  let controller = Desktop_session.controller (local t) in
  let observation =
    let open Option.Let_syntax in
    let%bind state = state t in
    let%bind projection =
      match Controller.State.view state with
      | Ready { projection; _ } -> Some projection
      | _ -> None
    in
    let%map command = Controller.command_observation controller ~binding:t.binding in
    let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
    let sections = Commands.Section.Set.of_list [ Details; Runs; Skills; Recovery ] in
    let sections = if can_inspect_goals t then Set.add sections Goals else sections in
    let sections =
      if can_inspect_schedules t then Set.add sections Schedules else sections
    in
    let has_saved_user_history = has_saved_user_history fields in
    let provider_ready =
      P.Session_configuration_options.equal_readiness
        (Desktop_configuration.readiness t.configuration (configuration_access t))
        Configured
    in
    let admission_resolved =
      List.is_empty fields.deferred_entries
      && List.is_empty (Controller.State.pending state)
      && (not (Controller.State.fenced_command state))
      && Desktop_session.observed_accepted_work (local t) projection
    in
    ( command.initialized_as
    , { Commands.Selection.session_ref = reference t
      ; session = fields.session
      ; attachment = Some command.attachment
      ; sections
      ; source = None
      ; has_saved_user_history
      ; provider_ready
      ; admission_resolved
      } )
  in
  Commands.Context.create
    ~epoch:t.command_epoch
    ~initialized_as:(Option.map observation ~f:fst)
    ~selection:(Option.map observation ~f:snd)
;;

type command_result =
  | Navigation of Commands.Navigation.t
  | Control of Commands.Control.Outcome.t Controller.Outcome.t

let run_session_command t invocation ~apply =
  Effect.of_thunk (fun () ->
    if current t
    then (
      let local = local t in
      let controller = Desktop_session.controller local in
      let current_context () = command_context t in
      let run_action = function
        | Commands.Action.Navigate navigation ->
          let%map.Result () =
            Controller.verify_command_navigation controller ~binding:t.binding
          in
          Navigation navigation
        | Control control ->
          let open Result.Let_syntax in
          let receipt_binding = Desktop_session.binding local in
          let%bind request =
            Controller.dispatch_desktop_control
              controller
              ~view:t.binding
              ~receipt_binding
              control
          in
          let%map outcome =
            Result.of_option
              (Controller.Request.await request ~for_binding:receipt_binding)
              ~error:
                (P.Error.create
                   Interrupted
                   ~message:"Check the original command receipt."
                   ~retryable:true
                   ())
          in
          (match outcome with
           | Accepted (Continued result) ->
             Desktop_session.note_mutation local result.mutation
           | Accepted (Cancellation_requested session | Compacted session) ->
             Desktop_session.note_session local session
           | Uncertain _ | Rejected _ -> ());
          Control outcome
      in
      let f () = Commands.dispatch invocation ~current:current_context ~run:run_action in
      let retain = Commands.Invocation.is_control invocation in
      if retain then t.owned.commands <- t.owned.commands + 1;
      let finished () = if retain then t.owned.commands <- t.owned.commands - 1 in
      let deliver outcome =
        finished ();
        match outcome with
        | Ok (Ok (Commands.Delivery.Current result))
          when Commands.Invocation.is_current invocation (current_context ()) ->
          apply (Ok result)
        | Ok (Error Commands.Error.Context_changed) when current t ->
          apply (Error (Commands.Error.message Context_changed))
        | Ok (Error error)
          when Commands.Invocation.is_current invocation (current_context ()) ->
          apply (Error (Commands.Error.message error))
        | Error _ when current t ->
          apply (Error "The original command outcome is unavailable.")
        | _ -> Effect.Ignore
      in
      run t.owned ~f ~deliver ~on_refused:finished))
;;

let open_command_section t section ~from_draft =
  Effect.of_thunk (fun () ->
    if current t
    then (
      Inspector_state.open_section (D.Entry.inspector t.draft) section ~from_draft;
      observe_configuration ~refresh_on_open:true t;
      observe_prompt_upgrade t;
      observe_instructions t;
      observe_runs t;
      observe_goals t;
      observe_schedules t;
      observe_recovery_notes t;
      observe_context_windows t;
      publish t))
;;

let command_notice t message =
  Effect.of_thunk (fun () ->
    if current t
    then set_notice t.owned ~title:"Command unavailable" ~tone:Attention message)
;;

let clear_command_text t editor snapshot =
  let open Effect.Let_syntax in
  let%map result =
    Editor.replace_if_unchanged editor snapshot ~selection:Start ~undo:Record ""
  in
  match result with
  | Ok cleared when current t ->
    D.Entry.update t.draft cleared;
    Desktop_inline_commands.changed t.inline_commands ~text:(Input.Snapshot.text cleared);
    publish t
  | Ok _ | Error _ -> ()
;;

let pending_form t = Input_workflow.form t.input_workflow (input_access t)
let edit_pending t = Input_workflow.edit t.input_workflow (input_access t)
let dismiss_pending t = Input_workflow.dismiss t.input_workflow (input_access t)
let submit_pending t = Input_workflow.submit t.input_workflow (input_access t)

let check_pending_receipt t =
  Input_workflow.check_receipt t.input_workflow (input_access t)
;;

let reveal_pending t = Input_workflow.reveal t.input_workflow (input_access t)
let review_pending_queue t = Input_workflow.review_queue t.input_workflow (input_access t)
let check_pending_item t = Input_workflow.check_item t.input_workflow (input_access t)

let submit t submission ~window =
  submit_with_observation t submission ~window ~deferred:(fun () ->
    if current t
    then Input_workflow.acknowledged_deferred t.input_workflow (input_access t))
;;

let history_edit_action t = Desktop_history_workflow.show (input_access t)
let history_form t = Desktop_history_workflow.form (input_access t)
let edit_history_text t = Desktop_history_workflow.edit (input_access t)
let dismiss_history t = Desktop_history_workflow.dismiss (input_access t)
let save_history t = Desktop_history_workflow.save (input_access t)
let check_history_receipt t = Desktop_history_workflow.check (input_access t)
let continue_history t = Desktop_history_workflow.continuation (input_access t)
let stop_action t = Desktop_lifecycle_control.action t.lifecycle (input_access t)
let stop_review t = Desktop_lifecycle_control.review t.lifecycle (input_access t)
