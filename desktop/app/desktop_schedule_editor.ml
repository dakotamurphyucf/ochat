open! Core
open Gpuio
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Input = Gpuio_eio.Text_input
module Number = Gpuio_eio.Number_input
module Field = Desktop_schedule_form.Field

type t =
  | Text of Input.t
  | Policy_number of Number.t

type read_error =
  | Composing
  | Unavailable

let prompt = function
  | Field.Message -> "Message for the existing session", "Enter the message to send"
  | Worker -> "Declared worker name", "Exact case-sensitive name"
  | Period -> "Interval", "Minutes, or milliseconds followed by ms"
  | First_due -> "First due (UTC)", "YYYY-MM-DDTHH:MM:SSZ"
  | Start_date -> "First date", "YYYY-MM-DD"
  | End_date -> "Last date (optional)", "YYYY-MM-DD"
  | Time -> "Local time", "HH:MM"
  | Zone -> "Time zone", "IANA time zone"
  | Weekday_names -> "Weekdays", "Mon, Tue, Wed, Thu, Fri"
  | Month_dates -> "Days of the month", "Comma-separated days from 1 to 31"
  | Catch_up -> "Maximum catch-up slots", "1–32"
  | Grace -> "Grace period (ms)", "Milliseconds"
;;

let label field = fst (prompt field)

let config_text field ~read_only =
  let label, placeholder = prompt field in
  let multiline = Field.equal field Message in
  Text_input.Config.create
    ~mode:(if multiline then Multiline else Single_line)
    ~label
    ~placeholder
    ~submit_on_enter:false
    ~min_rows:(if multiline then 3 else 1)
    ~max_rows:(if multiline then 6 else 1)
    ~read_only
    ()
  |> Or_error.ok_exn
;;

let grace_domain =
  let max = Int64.(to_float (max_value / 1_000_000L)) in
  Numeric.Domain.create ~min:0. ~max ~step:16. |> Or_error.ok_exn
;;

let catch_up_domain = Numeric.Domain.create ~min:1. ~max:32. ~step:1. |> Or_error.ok_exn

let number_config field ~read_only =
  let label, placeholder = prompt field in
  let domain = if Field.equal field Grace then grace_domain else catch_up_domain in
  Number_input.Config.create
    ~domain
    ~label
    ~placeholder
    ~step_controls:Hidden
    ~step_mode:Application
    ~read_only
    ()
  |> Or_error.ok_exn
;;

let number_commands ~dismiss =
  let override key modifiers =
    Shortcut.create
      ~key
      ~modifiers
      ~priority:Override
      ~text_input:Always
      ~during_composition:false
      ()
    |> Or_error.ok_exn
  in
  let command name label shortcuts on_invoke =
    let id = Command.Id.of_string ("ochat.schedule." ^ name) |> Or_error.ok_exn in
    Command.create ~id ~label ~shortcuts ~on_invoke () |> Or_error.ok_exn
  in
  (* Policy fields are validated from exact integer drafts. The native numeric
     step grid must not normalize any Return binding. Marked text stays with
     the focused editor so the input method can finish composing. *)
  let commit_keys = List.map [ []; [ Shift ]; [ Primary ] ] ~f:(override "enter") in
  [ command "keep-policy-draft" "Keep schedule value" commit_keys (fun () ->
      Effect.Ignore)
  ; command "dismiss-policy-field" "Dismiss schedule" [ override "escape" [] ] dismiss
  ]
  |> Command.Registry.create
  |> Or_error.ok_exn
;;

let create window field ~read_only graph =
  let open Cont.Let_syntax in
  let is_policy_number =
    let%arr field = field in
    match field with
    | Field.Grace | Catch_up -> true
    | _ -> false
  in
  let config configure =
    let%arr field = field
    and read_only = read_only in
    configure field ~read_only
  in
  match%sub is_policy_number with
  | false ->
    let%arr editor = Input.create window ~config:(config config_text) graph in
    Text editor
  | true ->
    let%arr editor =
      Number.create
        window
        ~config:(config number_config)
        ~initial:Number_input.Value.empty
        graph
    in
    Policy_number editor
;;

let view editor ~style ~initial_text ~on_draft ~on_dismiss =
  match editor with
  | Text editor ->
    Input.view editor ~initial_text ~style ~on_event:(function
      | Text_input.Event.Changed snapshot
        when Option.is_none (Text_input.Snapshot.composition snapshot) ->
        on_draft (Text_input.Snapshot.text snapshot)
      | Changed _ | Submitted _ | Search_changed _ -> Effect.Ignore)
  | Policy_number editor ->
    let initial_draft = Number_input.Draft.of_string initial_text |> Or_error.ok_exn in
    View.command_scope
      ~commands:(number_commands ~dismiss:on_dismiss)
      [ Number.view editor ~initial_draft ~style ~on_event:(function
          | Number_input.Event.Changed snapshot
            when Option.is_none (Number_input.Snapshot.composition snapshot) ->
            on_draft (Number_input.Snapshot.draft snapshot)
          | Step_requested request ->
            let open Effect.Let_syntax in
            let%map _ = Number.resolve_step editor request Decline in
            ()
          | Observed _ | Changed _ | Committed _ | Rejected _ | Cancelled _ ->
            Effect.Ignore)
      ]
;;

let read_draft editor =
  let open Effect.Let_syntax in
  let draft text composition =
    if Option.is_none composition then Ok text else Error Composing
  in
  match editor with
  | Text editor ->
    let%map snapshot = Input.read_snapshot editor in
    (match snapshot with
     | Ok snapshot ->
       draft
         (Text_input.Snapshot.text snapshot)
         (Text_input.Snapshot.composition snapshot)
     | Error _ -> Error Unavailable)
  | Policy_number editor ->
    let%map snapshot = Number.read_snapshot editor in
    (match snapshot with
     | Ok snapshot ->
       draft
         (Number_input.Snapshot.draft snapshot)
         (Number_input.Snapshot.composition snapshot)
     | Error _ -> Error Unavailable)
;;
