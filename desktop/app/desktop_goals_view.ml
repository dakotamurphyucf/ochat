open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Model = Desktop_goals
module P = Agent_protocol
module Q = P.Goal_query
module Theme = Desktop_theme
module Effect = Bonsai.Effect

let px = Length.px_exn
let style = Style.create_exn
let key = Key.of_string_exn

let wrapped ?(size = 12.) ?(weight = 500) ~tone text =
  View.text
    ~style:
      (style
         (Theme.text_style ~size ~weight ~tone
          @ [ Min_width (px 0.); Shrink 1.; White_space Normal ]))
    text
;;

let muted text = wrapped ~tone:Muted text
let warm text = wrapped ~tone:Attention text

let state (goal : Q.Goal_summary.t) =
  match goal.state with
  | Open Enabled -> "Enabled", Theme.Accent, None
  | Open (Held reason) ->
    let reason =
      match reason with
      | Operator_pause -> "Held by operator. The existing Run keeps its own state."
      | Needs_input reason -> P.Goal.Reason.to_string reason
      | Budget_gate Admitted_turns -> "Admitted turn budget reached."
      | Budget_gate Admitted_attempts -> "Admitted attempt budget reached."
      | Budget_gate Observed_tokens -> "Observed token ceiling reached."
      | Usage_uncertain _ -> "The host cannot verify usage against this Goal’s budget."
      | Deadline_reached -> "The Goal deadline has passed."
      | Source_review -> "The pinned source requires review before admitting work."
    in
    "Held", Attention, Some reason
  | Achieved -> "Achieved", Success, None
  | Abandoned reason -> "Abandoned", Muted, Some (P.Goal.Reason.to_string reason)
;;

let budget (row : Q.View.row) =
  let admitted = Option.map row.accounting ~f:(fun account -> account.admitted.turns) in
  let ceiling = P.Goal.Budget.admitted_turns row.goal.budget in
  let turns =
    match admitted, ceiling with
    | Some used, Some total -> sprintf "%Ld of %Ld admitted turns" used total
    | Some used, None -> sprintf "%Ld admitted turns · no turn limit" used
    | None, Some total -> sprintf "%Ld maximum admitted turns" total
    | None, None -> "No turn limit"
  in
  let accounting =
    match row.accounting with
    | None -> Some "Goal accounting is unavailable."
    | Some accounting
      when accounting.physical_unknown || accounting.historical_causal_unknown ->
      Some "Some usage is untracked or unavailable."
    | Some _ -> None
  in
  let depleted =
    match admitted, ceiling with
    | _, Some total when Int64.equal total 0L ->
      Some "No turns can be admitted on this budget."
    | Some used, Some total when Int64.(used >= total) ->
      Some "Admitted turn budget reached."
    | _ -> None
  in
  muted (sprintf "%s · goal r%Ld" turns row.goal.revision), accounting, depleted
;;

let run_status (row : Q.View.row) offer =
  match row.run with
  | No_episode -> None
  | Unavailable -> Some "Associated Run unavailable"
  | Observed { status; _ } ->
    Some
      (match status with
       | Admitted -> "Run admitted"
       | Active -> "Run active"
       | Waiting when Option.is_some offer -> "Run waiting for your input"
       | Waiting -> "Run waiting"
       | Retained -> "Run retained"
       | Terminal -> "Run settled")
;;

let blocker (row : Q.View.row) =
  List.find_map row.execution_blockers ~f:(function
    | Stopped -> Some "The session is stopped."
    | Source_unavailable -> Some "The pinned source is unavailable."
    | Source_changed -> Some "The pinned source changed. Review it before continuing."
    | Accounting_unavailable -> Some "The runtime cannot verify this Goal’s accounting."
    | Usage_uncertain -> Some "Usage cannot be verified against this budget."
    | Policy_hold -> Some "The host’s Goal admission policy is holding work."
    | Active_run | No_current_run | Unavailable -> None)
;;

let card model access ~compact (card : Model.card) =
  let row = card.row in
  let status, tone, reason = state row.goal in
  let turns, accounting, depleted = budget row in
  let title, criteria = Desktop_goal_intent.objective_parts row.goal.objective in
  let create_button label f =
    Theme.button ~compact ~kind:Quiet ~label ~on_press:(fun () -> Effect.of_thunk f) ()
  in
  let actions =
    List.map card.actions ~f:(fun action ->
      let perform () = Model.act model access card action in
      match action with
      | Start ->
        let label = "Start goal work" in
        View.button
          ~style:(Theme.button_style ~kind:Default ~compact)
          ~accessible_name:label
          ~on_click:(fun () -> Effect.of_thunk perform)
          ("▷  " ^ label)
      | Hold -> create_button "Hold goal" perform
      | Resume -> create_button "Resume goal" perform
      | Supply_input -> create_button "Resume goal work" perform)
    @
    match row.run with
    | Observed _ ->
      [ create_button "View goal run" (fun () -> Model.reveal_run model access card) ]
    | No_episode | Unavailable -> []
  in
  let progress = P.Goal.Progress.to_string row.goal.progress in
  let description =
    List.filter_opt
      [ Option.map reason ~f:muted
      ; Option.some_if (not (String.is_empty progress)) (wrapped ~tone:Primary progress)
      ; Option.map accounting ~f:muted
      ; Option.map (run_status row card.offer) ~f:muted
      ; Option.map card.offer ~f:(fun offer ->
          warm (P.Goal.Reason.to_string offer.reason))
      ; Option.map
          (if Option.is_some depleted
           then depleted
           else if List.is_empty card.actions
           then blocker row
           else None)
          ~f:warm
      ]
  in
  let criteria =
    Option.to_list
      (Option.map criteria ~f:(fun body ->
         View.column
           ~style:(style [ Min_width (px 0.); Gap (px 2.) ])
           [ Theme.text
               ~size:11.
               ~weight:600
               ~tone:Secondary
               Desktop_goal_intent.criteria_label
           ; wrapped ~tone:Secondary body
           ]))
  in
  View.column
    ~style:
      (style
         [ Gap (px 8.)
         ; Padding (px 10.)
         ; Min_width (px 0.)
         ; Radius 8.
         ; Border_width 1.
         ; Border_color Theme.line
         ; Background (Background.solid Theme.canvas)
         ])
    ([ View.row
         ~style:(style [ Min_width (px 0.); Gap (px 8.); Align_items Start ])
         [ View.column
             ~style:(style [ Min_width (px 0.); Grow 1.; Shrink 1. ])
             [ wrapped ~size:13. ~weight:650 ~tone:Primary title ]
         ; View.row
             ~style:
               (style
                  [ Shrink 0.
                  ; Padding_left (px 5.)
                  ; Padding_right (px 5.)
                  ; Padding_top (px 1.)
                  ; Padding_bottom (px 1.)
                  ; Radius 4.
                  ; Border_width 1.
                  ; Border_color Theme.line
                  ])
             [ Theme.text ~size:11. ~weight:600 ~tone status ]
         ]
     ]
     @ criteria
     @ [ turns ]
     @ description
     @
     if List.is_empty actions
     then []
     else [ View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) actions ])
;;

let rows mounted ~compact =
  let model, access = Desktop_conversation.goals mounted in
  let presentation = Model.present model access in
  let button ?(enabled = true) label f =
    Theme.button ~compact ~enabled ~label ~on_press:(fun () -> Effect.of_thunk f) ()
  in
  let heading = key "session-goals", Theme.text ~size:13.5 ~weight:660 "Session goals" in
  let feedback =
    List.filter_opt
      [ Option.map presentation.issue ~f:(fun issue -> key "goal-issue", warm issue)
      ; (match presentation.pending with
         | Idle -> None
         | Submitting ->
           Some (key "goal-command", muted "Waiting for the host’s Goal response…")
         | Original { receipt_only; action; original_text } ->
           Some
             ( key "goal-reconcile"
             , View.column
                 ~style:(style [ Gap (px 7.); Min_width (px 0.) ])
                 ([ Theme.text ~size:13. ~weight:650 ("Original decision · " ^ action) ]
                  @ List.map (Option.to_list original_text) ~f:(fun text ->
                    wrapped ~tone:Secondary text)
                  @ [ button
                        (if receipt_only
                         then "Check original Goal input receipt"
                         else "Retry original Goal decision")
                        (fun () -> Model.reconcile model access)
                    ]) ))
      ]
  in
  let content =
    match presentation.page with
    | Checking -> [ key "goals-loading", muted "Reading session Goals…" ]
    | Unavailable message ->
      [ ( key "goals-unavailable"
        , View.column
            ~style:(style [ Gap (px 7.) ])
            [ muted message
            ; button "Refresh goals" (fun () -> Model.refresh model access)
            ] )
      ]
    | Goals { cards; can_create; create_block } ->
      [ ( key "goal-create"
        , button ~enabled:can_create "Create goal" (fun () ->
            Model.create_goal model access) )
      ]
      @ Option.to_list
          (Option.map create_block ~f:(fun reason ->
             key "goal-create-reason", muted reason))
      @ List.map cards ~f:(fun item ->
        ( key ("goal:" ^ P.Id.Goal.to_string item.row.goal.id)
        , card model access ~compact item ))
  in
  (heading :: feedback) @ content
;;
