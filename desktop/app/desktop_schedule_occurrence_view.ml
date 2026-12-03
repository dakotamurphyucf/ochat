open! Core
open Gpuio
open Gpuio.Style.Property
open Ochat_desktop_ui
module Effect = Bonsai.Effect
module P = Agent_protocol
module Q = P.Recurrence_query
module Model = Desktop_schedules
module Theme = Desktop_theme
open Desktop_schedule_card
module Occurrences = Desktop_schedule_occurrences

let outcome = function
  | Q.Outcome.Completed -> "Completed", Theme.Success
  | Failed _ -> "Failed", Danger
  | Cancelled -> "Cancelled", Muted
  | Limited -> "Limited", Attention
  | Interrupted -> "Interrupted", Attention
;;

let attempt_status (attempt : Q.Attempt.t) =
  match attempt.target with
  | Visible { run = Some run; _ } ->
    (match run.status with
     | Admitted -> "Admitted", Theme.Accent
     | Active -> "Active", Accent
     | Waiting -> "Waiting", Attention
     | Terminal result -> outcome result)
  | Visible { run = None; _ } | Denied | Unavailable ->
    if attempt.terminal_recorded
    then "Terminal", Theme.Muted
    else if attempt.admission_recorded
    then "Admitted", Accent
    else if Option.is_some attempt.uncertainty
    then "Unconfirmed", Attention
    else if Option.is_some attempt.rejection
    then "Rejected", Danger
    else "Pending", Muted
;;

let target_identity = function
  | Q.Target.Denied -> "Target details withheld"
  | Unavailable -> "Target unavailable"
  | Visible { session; _ } -> P.Session_ref.session_id session |> P.Id.Session.to_string
;;

let occurrence_key (id : Q.Occurrence_id.t) =
  sprintf
    "%s-%Ld-%Ld"
    (P.Id.Recurrence.to_string id.definition.recurrence_id)
    id.definition.revision
    id.slot
;;

let attempt model access ~host ~compact id (attempt : Q.Attempt.t) =
  let caption, tone = attempt_status attempt in
  let target =
    match attempt.target with
    | Visible { run = Some _; _ } ->
      let evidence = Model.run_evidence model access id ~attempt:attempt.number in
      let label, enabled, details =
        match evidence with
        | Not_requested -> "View run receipt", true, []
        | Reading_run -> "Verifying Run receipt…", false, []
        | Run_unavailable ->
          ( "Close receipt notice"
          , true
          , [ muted "The exact Run receipt is unavailable with current access." ] )
        | Run_receipt view ->
          "Hide Run receipt", true, [ Desktop_runs_view.receipt ~host view ]
      in
      btn ~compact ~enabled ~kind:Quiet label (fun () ->
        Model.inspect_run model access id ~attempt:attempt.number)
      :: details
    | Visible { run = None; _ } | Denied | Unavailable -> []
  in
  let disposition =
    match attempt.rejection, attempt.uncertainty with
    | Some reason, _ -> [ fact "Host rejected" (P.Error.code_to_string reason) ]
    | None, Some reason ->
      [ fact "Host outcome unconfirmed" (P.Error.code_to_string reason) ]
    | None, None -> []
  in
  [ View.row
      ~style:row_style
      [ heading (sprintf "Attempt %d" attempt.number); badge tone caption ]
  ; fact "Target" (target_identity attempt.target)
  ]
  @ disposition
  @ target
;;

let disclosure model access ~compact ~name stable_key row details =
  let expanded = Model.row_expanded model access row in
  let disclosure = "Occurrence details" in
  let trigger =
    View.button_with_content
      ~style:
        (Style.merge
           [ Theme.button_style ~kind:Quiet ~compact
           ; style [ Min_height (px 25.); Justify_content Start; Padding_left (px 0.) ]
           ])
      ~accessible_name:name
      ~on_click:(fun () -> Effect.of_thunk (fun () -> Model.toggle_row model access row))
      (View.row
         ~style:(gap 5.)
         [ muted (if expanded then "▾" else "▸"); muted disclosure ])
    |> Or_error.ok_exn
  in
  View.disclosure_with_header
    ~key:(key ("schedule-occurrence-" ^ stable_key))
    ~style:(gap 5.)
    ~header_style:(style [ Direction Row_reverse ])
    ~label:name
    ~expanded
    ~hidden:Unmount
    ~header:[]
    ~trigger
    details
  |> Or_error.ok_exn
;;

let occurrence
      model
      access
      ~host
      ~compact
      (nominal : Q.Nominal.t)
      (attempts : Q.Attempt.t list)
  =
  let id = nominal.occurrence in
  let latest =
    List.max_elt attempts ~compare:(fun (a : Q.Attempt.t) b ->
      Int.compare a.number b.number)
  in
  let caption, tone =
    Option.value_map latest ~default:("Due", Theme.Accent) ~f:attempt_status
  in
  let title = sprintf "Slot %Ld" id.slot in
  let details =
    [ fact "Definition" (P.Id.Recurrence.to_string id.definition.recurrence_id)
    ; fact "Revision" (Int64.to_string id.definition.revision)
    ]
    @
    if List.is_empty attempts
    then [ muted "The execution host recorded this slot as ready for admission." ]
    else List.concat_map attempts ~f:(attempt model access ~host ~compact id)
  in
  card
    ([ View.row ~style:row_style [ heading title; badge tone caption ]
     ; muted (P.Timestamp.to_string nominal.at)
     ]
     @ Option.to_list
         (Option.map latest ~f:(fun (item : Q.Attempt.t) ->
            muted (target_identity item.target)))
     @ [ disclosure
           model
           access
           ~compact
           ~name:"Occurrence details"
           (occurrence_key id)
           (Nominal id)
           details
       ])
;;

let missed model access ~compact ~stable_key (range : Q.History.range) =
  let label, tone =
    match range.kind with
    | Skipped -> "Missed", Theme.Attention
    | Withdrawn -> "Withdrawn", Muted
  in
  let reason =
    match range.reason with
    | Expired -> "Grace period expired"
    | Policy_skip -> "Host policy skipped overdue slots"
    | Superseded -> "Host policy coalesced overdue slots"
    | Pending_capacity -> "Pending occurrence limit reached"
    | Control_withdrawal -> "Future admission withdrawn"
  in
  let title =
    if Int64.equal range.first_slot range.last_slot
    then sprintf "Slot %Ld" range.first_slot
    else sprintf "Slots %Ld–%Ld" range.first_slot range.last_slot
  in
  card
    [ View.row ~style:row_style [ heading title; badge tone label ]
    ; muted reason
    ; disclosure
        model
        access
        ~compact
        ~name:(label ^ " occurrence details")
        stable_key
        (Occurrences.range range)
        [ fact "Definition" (P.Id.Recurrence.to_string range.definition.recurrence_id)
        ; fact "Definition revision" (Int64.to_string range.definition.revision)
        ]
    ]
;;

let rows model access ~host ~compact ~zone (status : Q.Status.t) (history : Q.History.t) =
  let rows = Occurrences.rows status history in
  let order (id : Q.Occurrence_id.t) = id.definition.revision, id.slot in
  let history_rows =
    List.map rows ~f:(fun ((nominal : Q.Nominal.t), attempts) ->
      ( order nominal.occurrence
      , ( key ("occurrence-" ^ occurrence_key nominal.occurrence)
        , occurrence model access ~host ~compact nominal attempts ) ))
  in
  let range_rows =
    List.map history.retained_ranges ~f:(fun range ->
      let id =
        { Q.Occurrence_id.definition = range.definition; slot = range.first_slot }
      in
      let stable_key = sprintf "range-%s-%Ld" (occurrence_key id) range.last_slot in
      order id, (key stable_key, missed model access ~compact ~stable_key range))
  in
  let ordered =
    List.sort (history_rows @ range_rows) ~compare:(fun (left, _) (right, _) ->
      [%compare: int64 * int64] right left)
    |> List.map ~f:snd
  in
  [ key "schedule-occurrences", heading "Occurrences"
  ; ( key "schedule-occurrence-zone"
    , muted ("Host timestamps in UTC · Rule time zone " ^ zone) )
  ; ( key "schedule-pending-count"
    , muted
        (sprintf
           "%d pending · %d unresolved"
           status.pending_count
           status.unresolved_count) )
  ]
  @
  if List.is_empty ordered
  then [ key "schedule-no-occurrences", muted "No retained occurrences." ]
  else ordered
;;
