open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Effect = Bonsai.Effect
module Model = Desktop_runs
module Mounted = Desktop_conversation
module P = Agent_protocol
module Theme = Desktop_theme

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn
let gap n = style [ Gap (px n); Min_width (px 0.) ]
let muted text = Theme.text ~size:12. ~tone:Muted text

let mode = function
  | P.Run.Mode.Single_turn -> "Single turn"
  | Workflow -> "Workflow"
;;

let time at = P.Timestamp.to_string at

let terminal = function
  | P.Run.Terminal.Completed _ -> "Completed", Theme.Success
  | Failed _ -> "Failed", Danger
  | Cancelled -> "Cancelled", Muted
  | Limited -> "Limited", Attention
  | Interrupted -> "Interrupted", Attention
;;

let pending_approval actions =
  List.exists actions ~f:(function
    | Model.Approval _ -> true
    | Cancel_work _ -> false)
;;

let status (card : Model.card) =
  match card.view.run.lifecycle with
  | (Admitted | Active | Waiting _) when card.cancellation_requested ->
    "Cancelling", Theme.Attention
  | (Admitted | Active | Waiting _) when pending_approval card.actions ->
    "Waiting for permission", Attention
  | Admitted -> "Admitted", Secondary
  | Active -> "Active", Accent
  | Waiting wake ->
    (match wake.occurrence with
     | Job_completion _ -> "Waiting for job", Attention
     | Delivered_timer _ -> "Waiting for timer", Attention
     | Subscription_delivery _ -> "Waiting for subscription", Attention
     | Operator_input _ -> "Waiting for your input", Attention)
  | Terminal result -> terminal result
;;

let fact ~mono label value =
  let render = if mono then Theme.mono else Theme.text in
  View.row
    ~style:
      (style [ Align_items Start; Gap (px 8.); Wrap Wrap; Justify_content Space_between ])
    [ muted label; render ~size:12. ~tone:Secondary value ]
;;

let long_code label value =
  let length = String.length value in
  View.column
    ~style:(gap 2.)
    (muted label
     :: List.init
          ((length + 31) / 32)
          ~f:(fun index ->
            let pos = index * 32 in
            Theme.mono
              ~size:11.
              ~tone:Secondary
              (String.sub value ~pos ~len:(Int.min 32 (length - pos)))))
;;

let digest value = long_code "Source digest" value

let wait_detail (run : P.Run.t) =
  match run.lifecycle with
  | Waiting wake ->
    (match wake.occurrence with
     | Job_completion { job_id; attempt } ->
       Some (sprintf "%s · attempt %d" (P.Id.Job.to_string job_id) attempt)
     | Delivered_timer { schedule_id; delivery_count; _ } ->
       Some
         (sprintf "%s · delivery %d" (P.Id.Schedule.to_string schedule_id) delivery_count)
     | Subscription_delivery { subscription_id; epoch; _ } ->
       Some (sprintf "%s · epoch %d" (P.Id.Subscription.to_string subscription_id) epoch)
     | Operator_input input -> Some (P.Goal_text.Reason.to_string input.reason))
  | Admitted | Active | Terminal _ -> None
;;

let receipt ~host (view : P.Run_query.View.t) =
  let run = view.run in
  let field label = fact ~mono:false label in
  let code label = fact ~mono:true label in
  let module Timestamp = P.Timestamp in
  let receipt_time label (receipt : P.Run_receipt.t) =
    field label (Timestamp.to_string receipt.committed_at)
  in
  let admission =
    Option.map view.admission_receipt ~f:(receipt_time "Admission committed")
  in
  let result =
    match run.lifecycle with
    | Terminal value ->
      let label, _ = terminal value in
      [ Some (field "Outcome" label)
      ; Option.map view.terminal_receipt ~f:(receipt_time "Terminal result committed")
      ]
    | Admitted | Active | Waiting _ -> []
  in
  View.column
    ~style:(gap 6.)
    (List.filter_opt
       ([ Some (code "Run" (P.Id.Run.to_string run.id))
        ; Some (field "Host" host)
        ; Some
            (code
               "Target session"
               (P.Session_ref.session_id run.session |> P.Id.Session.to_string))
        ; Some (code "Pinned source" run.source.observer.script_id)
        ; Some (digest run.source.observer.source_sha256)
        ; Some
            (field "Source installation" (Int64.to_string run.source.installation_epoch))
        ; Some (field "Run revision" (Int64.to_string run.revision))
        ; admission
        ; Option.map (wait_detail run) ~f:(code "Waiting on")
        ]
        @ result))
;;

let card mounted model access ~compact ~name (card : Model.card) =
  let run = card.view.run in
  let status, tone = status card in
  let controls =
    List.map card.actions ~f:(fun action ->
      let label =
        match action with
        | Model.Approval _ -> "Go to approval"
        | Cancel_work _ -> "Cancel work"
      in
      Theme.button
        ~compact
        ~label
        ~on_press:(fun () -> Model.act model access ~compact run.id action)
        ())
  in
  let button =
    Theme.button
      ~kind:Quiet
      ~compact
      ~label:(if card.expanded then "Hide Run receipt" else "Run receipt")
      ~on_press:(fun () ->
        Effect.of_thunk (fun () -> Model.toggle_receipt model access run.id))
      ()
  in
  let button =
    if Option.is_some card.link_origin
    then
      View.focus_scope
        ~key:(key ("linked-run-" ^ P.Id.Run.to_string run.id))
        ~config:(Focus_scope.create ~auto_focus:true ~restore_focus:false ())
        [ button ]
    else button
  in
  let target, origin =
    match card.link_origin with
    | Some Goal_episode -> "Existing session", "Goal episode · admitted "
    | Some Fresh_session -> "Fresh run", "Manual run · admitted "
    | None when card.manual -> "Existing session", "Manual run · admitted "
    | None -> "Target session", "Admitted "
  in
  let identity =
    View.row
      ~style:
        (style
           [ Gap (px 6.); Align_items Center; Wrap Wrap; Justify_content Space_between ])
      [ Theme.text ~size:13. ~weight:650 (mode run.mode)
      ; Theme.text ~size:11. ~tone status
      ]
  in
  View.column
    ~style:
      (style
         [ Gap (px 7.)
         ; Padding (px 10.)
         ; Min_width (px 0.)
         ; Radius 7.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (Background.solid Theme.canvas)
         ])
    ([ identity
     ; muted (target ^ " · " ^ name)
     ; muted (origin ^ time run.created_at)
     ]
     @ (match run.lifecycle with
        | Terminal _ -> [ muted ("Ended " ^ time run.updated_at) ]
        | Admitted | Active | Waiting _ -> [])
     @ (if List.is_empty controls
        then []
        else [ View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) controls ])
     @ [ button ]
     @
     if card.expanded then [ receipt ~host:(Mounted.host_name mounted) card.view ] else []
    )
;;

let name mounted =
  Option.bind (Mounted.state mounted) ~f:(fun state ->
    match Model.Controller.State.view state with
    | Ready { projection; _ } ->
      let fields = P.Public.Snapshot.fields (Model.C.Projection.snapshot projection) in
      fields.session.spec.display_name
    | _ -> None)
  |> Option.value ~default:"Conversation"
;;

let fresh_row mounted model access ~compact ~open_fresh =
  let record (offer : P.Fresh_run.Offer.t) (receipt : P.Fresh_run.Receipt.t) =
    let code = fact ~mono:true in
    let id reference = P.Session_ref.session_id reference |> P.Id.Session.to_string in
    let status, details =
      match receipt.phase with
      | Reserved -> "Child identity reserved", []
      | Child_created -> "Child created", []
      | Run_admitted { admission; terminal } ->
        let status = if Option.is_some terminal then "Settled" else "Admitted" in
        let details =
          [ code "Run" (P.Id.Run.to_string admission.run_id)
          ; fact ~mono:false "Admission committed" (time admission.committed_at)
          ]
          @ List.map (Option.to_list terminal) ~f:(fun value ->
            fact ~mono:false "Terminal result committed" (time value.committed_at))
          @ [ Theme.button
                ~compact
                ~label:"Open child Run"
                ~on_press:(fun () -> open_fresh receipt)
                ()
            ]
        in
        status, details
    in
    [ View.row
        ~style:(style [ Gap (px 6.); Wrap Wrap; Justify_content Space_between ])
        [ Theme.text ~size:13. ~weight:650 (mode offer.mode)
        ; Theme.text ~size:11. ~tone:Accent status
        ]
    ; muted ("Fresh session · " ^ offer.worker)
    ; fact ~mono:false "Host" (Mounted.host_name mounted)
    ; code "Parent session" (id receipt.original.parent.session)
    ; code "Child session" (id receipt.child)
    ; long_code "Capture revision" (P.Id.Prompt_revision.to_string offer.capture_revision)
    ; long_code "Capture SHA-256" offer.capture_sha256
    ; code "Original command" (P.Idempotency_key.to_string receipt.original.key)
    ]
    @ details
  in
  Option.map (Model.fresh_receipt model access) ~f:(fun shown ->
    let details =
      match shown.record with
      | Some (offer, receipt) -> record offer receipt
      | None -> [ Theme.text ~size:13. ~weight:650 "Original fresh Run" ]
    in
    let feedback =
      List.filter_opt
        [ Option.map shown.issue ~f:muted
        ; Option.some_if shown.busy (muted "Checking the runtime…")
        ; Option.some_if
            shown.check
            (Theme.button
               ~compact
               ~label:"Check fresh Run receipt"
               ~on_press:(fun () ->
                 Effect.of_thunk (fun () -> Model.check_fresh_receipt model access))
               ())
        ]
    in
    ( key "fresh-run-receipt"
    , View.column
        ~style:
          (style
             [ Gap (px 7.)
             ; Padding (px 10.)
             ; Min_width (px 0.)
             ; Radius 7.
             ; Border_width 1.
             ; Border_color Theme.line
             ; Background (Background.solid Theme.canvas)
             ])
        (details @ feedback) ))
;;

let rows mounted ~compact ~open_fresh =
  let model, access = Mounted.runs mounted in
  let presentation = Model.present model access in
  let button ~label ?(enabled = true) action =
    Theme.button ~compact ~enabled ~label ~on_press:(fun () -> Effect.of_thunk action) ()
  in
  let refresh () = button ~label:"Refresh runs" (fun () -> Model.refresh model access) in
  let heading =
    ( key "managed-runs-heading"
    , View.row
        ~style:(style [ Gap (px 8.); Align_items Center; Justify_content Space_between ])
        [ Theme.text ~size:13. ~weight:650 "Managed runs"
        ; button ~label:"New run" ~enabled:presentation.can_start (fun () ->
            Model.show model access)
        ] )
  in
  let feedback =
    let offer_issue =
      if Model.fresh_offers_unavailable model access
      then (
        let message = muted "Could not load fresh targets." in
        Some
          ( key "run-fresh-offer-issue"
          , View.column
              ~style:(gap 7.)
              (match presentation.page with
               | Unavailable _ -> [ message ]
               | Checking | Rows _ -> [ message; refresh () ]) ))
      else None
    in
    List.filter_opt
      [ Option.map presentation.issue ~f:(fun issue -> key "run-issue", muted issue)
      ; offer_issue
      ; Option.some_if
          presentation.check_original
          ( key "run-original-receipt"
          , button
              ~label:
                (if presentation.reconciling then "Checking receipt…" else "Check receipt")
              ~enabled:(not presentation.reconciling)
              (fun () -> Model.check_receipt model access) )
      ]
  in
  let rows =
    match presentation.page with
    | Checking -> [ key "run-loading", muted "Reading managed runs…" ]
    | Unavailable message ->
      [ key "run-unavailable", View.column ~style:(gap 7.) [ muted message; refresh () ] ]
    | Rows { cards = []; has_latest = false; _ } ->
      [ ( key "run-empty"
        , muted (Option.value presentation.start_block ~default:"No managed Runs yet.") )
      ]
    | Rows { cards; has_older; has_latest } ->
      let name = name mounted in
      Option.to_list
        (Option.map
           (Option.filter presentation.start_block ~f:(fun _ ->
              not presentation.check_original))
           ~f:(fun message -> key "run-start-block", muted message))
      @ List.map cards ~f:(fun item ->
        ( key ("run-" ^ P.Id.Run.to_string item.view.run.id)
        , card mounted model access ~compact ~name item ))
      @ List.filter_opt
          [ Option.some_if
              has_older
              ( key "run-older"
              , button ~label:"Older runs" (fun () -> Model.older model access) )
          ; Option.some_if
              has_latest
              ( key "run-latest"
              , button ~label:"Latest runs" (fun () -> Model.latest model access) )
          ]
  in
  (heading :: feedback)
  @ Option.to_list (fresh_row mounted model access ~compact ~open_fresh)
  @ rows
;;
