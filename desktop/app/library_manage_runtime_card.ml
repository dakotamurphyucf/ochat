open! Core
open Gpuio
open Ochat_desktop_ui
module P = Agent_protocol
module Activity = Library_service.Catalog_activity
module Theme = Desktop_theme
module Runtime = Library_manage_runtime
module Status = Library_manage_status
open Library_manage_card

let px = Length.px_exn
let style = Style.create_exn
let solid value = Background.solid (Color.rgb_exn value)
let mint = 0x9ad8cb

let runtime_action
      ~appearance
      resources
      runtime
      ~compact
      ~enabled
      (action : Status.action)
  =
  let label, token =
    match action with
    | Attach -> "Attach to edit", Resources.Icon.Link
    | Detach -> "Detach", Unplug
    | Start -> "Start session", Power
    | Stop -> "Stop session", Power
    | Reload -> "Check status", Refresh_cw
    | Check_receipt -> "Check original receipt", Refresh_cw
  in
  button ~appearance resources ~compact ~enabled ~token ~label ~on_press:(fun () ->
    Runtime.act runtime action)
;;

let connection_text = function
  | Status.Attached -> "Attached", Theme.Success
  | Read_only -> "Attached · read only", Secondary
  | Detached -> "Detached", Secondary
  | Disconnected -> "Disconnected", Attention
  | Unavailable -> "Unavailable", Attention
  | Checking -> "Checking…", Secondary
;;

let session_text (row : P.Session_catalog.t) =
  if row.archived
  then "Archived", Theme.Attention
  else if
    P.Session_lifecycle.Result.Admission.equal row.admission Explicit_resume_required
  then "Resume required", Attention
  else (
    match row.session.desired_state with
    | Running -> "Running", Success
    | Stopped -> "Stopped", Secondary)
;;

let activity_text (session : P.Session.t) ~view_security_state =
  match Activity.project ~view_security_state session with
  | Activity.Active -> "Work active", Theme.Success
  | Observed (Waiting_for_permission _) -> "Waiting for approval", Theme.Attention
  | Observed (Running_turn _) -> "Turn running", Success
  | Observed (Compacting _) -> "Compacting", Success
  | Observed Queued_for_slot -> "Queued for capacity", Attention
  | Observed Starting -> "Starting", Attention
  | Observed Recovering -> "Recovering", Attention
  | Observed Stopping -> "Stopping", Attention
  | Observed (Failed _) -> "Needs attention", Attention
  | Observed (Idle | Stopped) ->
    if Option.is_some session.active_operation
    then "Turn running", Success
    else "Idle", Primary
;;

let fact ~line label (value, tone) ~last =
  View.row
    ~style:
      (style
         ([ Style.Property.Padding_top (px 5.)
          ; Padding_bottom (px 5.)
          ; Gap (px 5.)
          ; Align_items Center
          ; Justify_content Space_between
          ]
          @ if last then [] else [ Border_bottom_width 1.; Border_color line ]))
    [ Theme.text ~size:11. ~tone:Secondary label
    ; View.row
        ~style:(style [ Align_items Center; Gap (px 5.) ])
        [ View.row
            ~style:
              (style
                 [ Width (px 5.)
                 ; Height (px 5.)
                 ; Radius 3.
                 ; Background (Background.solid (Theme.color tone))
                 ])
            []
        ; Theme.text ~size:12. ~weight:600 ~tone value
        ]
    ]
;;

let view
      resources
      runtime
      (state : Status.presentation)
      ~appearance
      ~compact
      ~local
      ~view_security_state
  =
  let message =
    match state.connection with
    | Disconnected -> "Reconnect to edit these details."
    | Read_only -> "Browsing only on this host."
    | _ when state.browse_only -> "Browsing only on this host."
    | _ when state.row.archived -> "Restore the session to allow resume."
    | _
      when P.Session_lifecycle.Result.Admission.equal
             state.row.admission
             Explicit_resume_required ->
      "Allow resume before attaching or starting this session."
    | _ when local ->
      "Quitting ends local work. Saved sessions remain available when you reopen the app."
    | _ -> "This session runs on its named host. Quitting disconnects this app."
  in
  let actions =
    state.actions
    |> List.filter ~f:(function
      | Status.Attach -> false
      | _ -> true)
    |> List.sort ~compare:(fun a b ->
      Int.compare
        (match a with
         | Status.Detach -> 1
         | _ -> 0)
        (match b with
         | Status.Detach -> 1
         | _ -> 0))
    |> List.map ~f:(fun action ->
      let button =
        runtime_action
          ~appearance
          resources
          runtime
          ~compact
          ~enabled:(not state.busy)
          action
      in
      match action, state.error with
      | Status.Detach, Some { code = Conflict; retryable = true; message; _ }
        when String.equal message "Your attachment is still open. Retry detach." ->
        focus_on_mount button
      | _ -> button)
  in
  let line = Library_appearance.compact_line appearance ~compact ~normal:Theme.line in
  let fact = fact ~line in
  panel
    ([ heading resources Activity mint "Runtime"
     ; View.column
         ~style:
           (style
              [ Padding_top (px 3.)
              ; Padding_bottom (px 3.)
              ; Padding_left (px 9.)
              ; Padding_right (px 9.)
              ; Radius 8.
              ; Border_width 1.
              ; Border_color line
              ; Background (solid 0x16171f)
              ])
         [ fact "Connection" (connection_text state.connection) ~last:false
         ; fact "Session" (session_text state.row) ~last:false
         ; fact
             "Activity"
             (activity_text state.row.session ~view_security_state)
             ~last:true
         ]
     ; copy message
     ]
     @ Option.to_list
         (Option.map state.error ~f:(fun error -> copy ~tone:Attention error.message))
     @ [ View.row ~style:(style [ Gap (px 6.); Wrap Wrap ]) actions ])
;;
