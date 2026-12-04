open! Core
open Gpuio
module Cont = Bonsai.Cont
module Effect = Bonsai.Effect
module Input = Gpuio_eio.Text_input
module Field = Desktop_schedule_form.Field

type t = Input.t

type read_error =
  | Composing
  | Unavailable

let prompt = function
  | Field.Message -> "Message for the existing session", "Enter the message to send"
  | Worker -> "Declared worker name", "Exact case-sensitive name"
  | Period ->
    "Interval (minutes)", "For whole milliseconds, enter a value such as 45000 ms"
  | First_due -> "First due (UTC)", "YYYY-MM-DDTHH:MM:SSZ"
  | Start_date -> "First date", "YYYY-MM-DD"
  | Time -> "Local time", "HH:MM"
  | Zone -> "Time zone", "IANA time zone"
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

let create window field ~read_only graph =
  let open Cont.Let_syntax in
  let config =
    let%arr field = field
    and read_only = read_only in
    config_text field ~read_only
  in
  Input.create window ~config graph
;;

let view editor ~style ~initial_text ~on_draft =
  Input.view editor ~initial_text ~style ~on_event:(function
    | Text_input.Event.Changed snapshot ->
      on_draft
        (Option.some_if
           (Option.is_none (Text_input.Snapshot.composition snapshot))
           (Text_input.Snapshot.text snapshot))
    | Submitted _ | Search_changed _ -> Effect.Ignore)
;;

let read_draft editor =
  let open Effect.Let_syntax in
  let%map snapshot = Input.read_snapshot editor in
  match snapshot with
  | Ok snapshot ->
    if Option.is_none (Text_input.Snapshot.composition snapshot)
    then Ok (Text_input.Snapshot.text snapshot)
    else Error Composing
  | Error _ -> Error Unavailable
;;
