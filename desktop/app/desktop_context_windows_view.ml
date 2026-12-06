open! Core
open Gpuio
open Ochat_desktop_ui
open Style.Property
module Context = Desktop_context_windows
module P = Context.P
module W = Context.W
module Theme = Desktop_theme
module Scope = P.Recovery_window.Scope

let key = Key.of_string_exn
let style = Style.create_exn
let px = Length.px_exn
let information = Theme.text ~size:12. ~tone:Muted
let heading = Theme.text ~size:13. ~weight:650
let window_id scope = Scope.window scope |> P.Id.Context_window.to_string

let message_count = function
  | None -> "Message count unavailable"
  | Some 1 -> "1 message"
  | Some count -> Printf.sprintf "%d messages" count
;;

let actions items =
  View.row
    ~style:(style [ Min_width (px 0.); Align_items Center; Gap (px 7.); Wrap Wrap ])
    items
;;

let control ?(kind = Theme.Default) ?(enabled = true) ~label on_press =
  let button_style =
    Style.merge
      [ Theme.button_style ~kind ~compact:false
      ; style
          [ Min_height (px 30.)
          ; Padding_top (px 3.)
          ; Padding_bottom (px 3.)
          ; Padding_left (px 8.)
          ; Padding_right (px 8.)
          ; Radius 6.
          ]
      ]
  in
  View.button
    ~key:(key label)
    ~style:button_style
    ~disabled:(not enabled)
    ~on_click:(fun () -> on_press)
    label
;;

let active_badge =
  View.row
    ~style:
      (style
         [ Background (Background.solid Theme.raised)
         ; Border_color Theme.line
         ; Border_width 1.
         ; Radius 5.
         ; Padding_left (px 5.)
         ; Padding_right (px 5.)
         ; Shrink 0.
         ])
    [ Theme.text ~size:10. ~weight:610 ~tone:Success "Active" ]
;;

let committed_detail ~label (commit : Context.Facts.commit) =
  match commit.receipt.outcome with
  | Committed { cut_revision; quality; _ } ->
    let result =
      match quality with
      | Checkpointed -> label
      | Archive_only_missing_checkpoint | Archive_only_unavailable_checkpoint ->
        label ^ " with archive only"
    in
    Some (information (Printf.sprintf "%s · cut r%Ld" result cut_revision))
  | Pending | Failed _ -> None
;;

let previous
      t
      access
      ~checkpoint
      ({ index; summary; expanded; facts; commit } : Context.window)
  =
  let scope = summary.scope in
  let label = Printf.sprintf "Previous window %d" index in
  let count =
    match summary.state with
    | Expired -> "This recovery window has expired."
    | Sealed | Open ->
      message_count (Option.bind facts ~f:(fun previous -> previous.message_count))
  in
  let details =
    [ information count ]
    @ Option.to_list (Option.bind commit ~f:(committed_detail ~label:"Checkpoint"))
    @ if Option.is_some commit then checkpoint else []
  in
  let trigger_style =
    Style.merge
      [ Theme.button_style ~kind:Quiet ~compact:false
      ; style
          [ Min_height (px 26.); Radius 5.; Padding_left (px 2.); Justify_content Start ]
      ]
  in
  let trigger =
    View.button_with_content
      ~style:trigger_style
      ~accessible_name:label
      ~on_click:(fun () -> Context.toggle t access scope)
      (View.row
         ~style:(style [ Align_items Center; Gap (px 5.) ])
         [ information (if expanded then "▾" else "▸"); information label ])
    |> Or_error.ok_exn
  in
  View.disclosure_with_header
    ~key:(key ("context-window-" ^ window_id scope))
    ~style:(style [ Gap (px 2.); Min_width (px 0.) ])
    ~header_style:(style [ Direction Row_reverse ])
    ~label
    ~expanded
    ~hidden:Unmount
    ~header:[]
    ~trigger
    details
  |> Or_error.ok_exn
;;

let failure = function
  | W.Receipt.Basis_changed ->
    "The reviewed window changed. Refresh and review the current cut."
  | Cancelled -> "The rollover was cancelled."
  | Checkpoint_required -> "The host needs a valid saved checkpoint for this cut."
  | Hook_vetoed -> "The session’s rollover policy declined this cut."
  | Hook_failed -> "The session’s rollover preparation failed."
;;

let receipt_details (receipt : W.Receipt.t) =
  match receipt.outcome with
  | Pending -> [ information "The rollover is awaiting a committed host receipt." ]
  | Failed reason -> [ Theme.text ~size:12. ~tone:Attention (failure reason) ]
  | Committed { cut_revision; quality; _ } ->
    let status =
      match quality with
      | Checkpointed -> "Last rollover committed"
      | Archive_only_missing_checkpoint | Archive_only_unavailable_checkpoint ->
        "Last rollover committed with archive only"
    in
    [ information (Printf.sprintf "%s · cut r%Ld" status cut_revision) ]
;;

let attempt_details t access ?commit (presentation : Context.presentation) =
  let outcome =
    match presentation.attempt with
    | Idle -> []
    | Sending -> [ information "Waiting for the original rollover result…" ]
    | Unsettled { can_retry } ->
      [ information "The original rollover is still unconfirmed."
      ; actions
          [ control ~label:"Check rollover" (Context.refresh t access)
          ; control ~enabled:can_retry ~label:"Retry original" (Context.retry t access)
          ]
      ]
    | Settled receipt ->
      if
        Option.exists commit ~f:(fun (commit : Context.Facts.commit) ->
          W.Receipt.equal commit.receipt receipt)
      then []
      else receipt_details receipt
  in
  let notices =
    Option.to_list presentation.notice
    |> List.map ~f:(Theme.text ~size:12. ~tone:Attention)
  in
  outcome @ notices
;;

let checkpoint_action t access ~close_inspector (available : Context.available) =
  match available.commit with
  | Some { target = Some _; _ } ->
    [ actions
        [ control
            ~enabled:(not available.revealing)
            ~label:"Show checkpoint in history"
            (Context.show_checkpoint t access ~close_inspector)
        ]
    ]
  | Some { target = None; _ } ->
    [ information "No verified history target is available for this cut." ]
  | None -> []
;;

let committed_details t access ~close_inspector (available : Context.available) =
  let checkpoint = checkpoint_action t access ~close_inspector available in
  let latest =
    Option.bind available.commit ~f:(committed_detail ~label:"Last rollover committed")
    |> Option.to_list
  in
  let has_predecessor =
    List.exists available.previous ~f:(fun window -> Option.is_some window.Context.commit)
  in
  let predecessor_action = if has_predecessor then [] else checkpoint in
  ( latest
  , predecessor_action
  , List.map available.previous ~f:(previous t access ~checkpoint) )
;;

let checkpoint_availability : W.Status.checkpoint option -> _ = function
  | Some Can_checkpoint -> []
  | Some Writer_required ->
    [ information "A read/write attachment is required to roll over." ]
  | Some Settled_window_required ->
    [ information "Wait for the window to settle before rolling over." ]
  | Some Durable_checkpoint_unavailable | None ->
    [ information "This runtime cannot create a durable checkpoint for this window." ]
;;

let rows t access ~close_inspector ?find () =
  let presentation = Context.present t access in
  let find =
    Option.map find ~f:(fun invoke ->
      control ~kind:Quiet ~label:"Find in conversation" (invoke ()))
  in
  let state =
    match presentation.status with
    | Checking -> [ information "Checking recovery windows…" ]
    | Unavailable message ->
      [ information message
      ; actions [ control ~label:"Refresh context" (Context.refresh t access) ]
      ]
    | Disabled { can_enable } ->
      [ heading "Recovery windows are off"
      ; information "Enable recovery windows to retain context for this session."
      ; actions
          [ control
              ~enabled:can_enable
              ~label:"Enable recovery windows"
              (Context.enable t access)
          ]
      ]
    | Available available ->
      let committed, checkpoint, previous =
        committed_details t access ~close_inspector available
      in
      [ View.row
          ~style:
            (style [ Align_items Center; Justify_content Space_between; Gap (px 5.) ])
          [ heading
              (match available.index with
               | None -> "Current window"
               | Some index -> Printf.sprintf "Current window %d" index)
          ; active_badge
          ]
      ; information
          (Printf.sprintf
             "%s · revision r%Ld"
             (message_count available.message_count)
             available.current.revision)
      ; actions
          (Option.to_list find
           @ [ control
                 ~enabled:available.can_review
                 ~label:"Start a new window"
                 (Context.open_review t access)
             ])
      ]
      @ checkpoint_availability available.checkpoint
      @ committed
      @ checkpoint
      @ attempt_details t access ?commit:available.commit presentation
      @ previous
      @ [ actions
            [ control ~kind:Quiet ~label:"Refresh context" (Context.refresh t access) ]
        ]
      @
      if available.can_load_more
      then [ actions [ control ~label:"More windows" (Context.load_more t access) ] ]
      else []
  in
  let state =
    match presentation.status with
    | Available _ -> state
    | Checking | Unavailable _ | Disabled _ ->
      state
      @ Option.to_list (Option.map find ~f:(fun find -> actions [ find ]))
      @ attempt_details t access presentation
  in
  let card =
    View.column
      ~style:
        (style
           [ Background (Background.solid Theme.canvas)
           ; Border_color Theme.line
           ; Border_width 1.
           ; Radius 7.
           ; Padding_top (px 8.)
           ; Padding_bottom (px 8.)
           ; Padding_left (px 9.)
           ; Padding_right (px 9.)
           ; Gap (px 8.)
           ; Min_width (px 0.)
           ])
      state
  in
  [ ( key "conversation-context"
    , View.column
        ~style:
          (style
             [ Border_top_width 1.
             ; Border_color Theme.line
             ; Padding_top (px 12.)
             ; Gap (px 8.)
             ])
        [ heading "Context"; card ] )
  ]
;;

let sheet t access ~compact =
  Option.map (Context.review t access) ~f:(fun review ->
    let cut = Context.reviewed_cut review in
    let window =
      match Context.reviewed_window_index t access review with
      | None -> "the current window"
      | Some index -> Printf.sprintf "Window %d" index
    in
    Confirmation_sheet.create_with_content
      ~key:(key "review-recovery-rollover")
      ~title:"Start a new recovery window"
      ~appearance:Compact_decision
      ~width:390.
      ~content:
        (Theme.text
           ~size:13.
           ~tone:Secondary
           (Printf.sprintf
              "Checkpoint %s, reviewed at revision r%Ld. A new window becomes active \
               after the host commits the cut."
              window
              cut.revision))
      ~focus_cancel:true
      ~cancel:(fun () -> Context.dismiss t access review)
      ~confirm_label:"Checkpoint and roll over"
      ~confirm:(fun () -> Context.confirm t access review)
      ~confirm_enabled:true
      ~destructive:false
      ~compact
      ())
;;
