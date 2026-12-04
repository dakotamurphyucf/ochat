open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_repl_wire
module Client = Agent_client.Developer_repl_connection

type kind =
  | Create
  | Statement
  | Run_task
  | Reset
  | Close
[@@deriving equal]

type reply =
  | Created of Studio_testing.Run_capture.Summary.t * Wire.View.t
  | Submitted of Wire.Submit.t * Wire.Submission.t
  | Task_admitted of Repl_transcript.Task.t * Wire.Task_view.t
  | Reset_done of Wire.View.t
  | Closed

type target =
  | Statement of Wire.Lookup.t
  | Task of Protocol.Developer_common.Lookup.t

type t =
  { kind : kind
  ; key : Protocol.Idempotency_key.t
  ; target : target option
  ; capture : Studio_testing.Run_capture.t option
  ; send : Client.t -> (reply, Protocol.Error.t) result
  ; retry : Client.t -> (unit -> (reply, Protocol.Error.t) result) option
  ; abandon_close : (Client.t -> (unit, Protocol.Error.t) result) option
  }

let kind t = t.kind
let key t = t.key
let target t = t.target
let capture t = t.capture
let send t = t.send
let retry t = t.retry
let abandon_close t client = Option.map t.abandon_close ~f:(fun abandon -> abandon client)

let make
      kind
      ?target
      ?capture
      ?abandon_close
      ~key
      ~get_key
      ~pending
      ~send
      ~retry
      ~project
      ()
  =
  let send client = Result.map (send client) ~f:project in
  let retry client =
    pending (Client.pending client)
    |> List.find ~f:(fun item -> Protocol.Idempotency_key.equal key (get_key item))
    |> Option.map ~f:(fun item () -> Result.map (retry client item) ~f:project)
  in
  { kind; key; target; capture; send; retry; abandon_close }
;;

let create ~capture request =
  make
    Create
    ~capture
    ~key:(Wire.Create.key request)
    ~get_key:(fun item -> (Client.Pending_create.identity item).key)
    ~pending:(fun pending -> pending.creates)
    ~send:(fun client -> Client.create_instance client request)
    ~retry:Client.retry_create
    ~project:(fun view -> Created (Studio_testing.Run_capture.summary capture, view))
    ()
;;

let submit request =
  let instance = Wire.Submit.instance request in
  let key = Wire.Submit.key request in
  make
    Statement
    ~target:(Statement (Wire.Lookup.create ~instance ~key))
    ~key
    ~get_key:(fun item -> (Client.Pending_submit.identity item).key)
    ~pending:(fun pending -> pending.submits)
    ~send:(fun client -> Client.submit client request)
    ~retry:Client.retry_submit
    ~project:(fun view -> Submitted (request, view))
    ()
;;

let run_task ~view ~task request =
  let run_id = Wire.View.run_id view in
  let key = Wire.Task_submit.key request in
  make
    Run_task
    ~target:(Task (Protocol.Developer_common.Lookup.create ~run_id ~key))
    ~key
    ~get_key:(fun item -> (Client.Pending_task.identity item).key)
    ~pending:(fun pending -> pending.tasks)
    ~send:(fun client -> Client.task_submit client ~view request)
    ~retry:Client.retry_task
    ~project:(fun receipt -> Task_admitted (task, receipt))
    ()
;;

let reset request =
  make
    Reset
    ~key:(Wire.Current_epoch.key request)
    ~get_key:(fun item -> (Client.Pending_reset.identity item).key)
    ~pending:(fun pending -> pending.resets)
    ~send:(fun client -> Client.reset_and_wait client request)
    ~retry:Client.retry_reset
    ~project:(fun view -> Reset_done view)
    ()
;;

let close request =
  let key = Wire.Current_epoch.key request in
  let abandon_close client =
    let pending = Client.pending client in
    match
      List.find pending.closes ~f:(fun item ->
        let identity = Client.Pending_close.identity item in
        Protocol.Idempotency_key.equal key identity.key
        && Wire.Wire_id.Instance.equal
             identity.instance
             (Wire.Current_epoch.instance request)
        && Option.exists
             (Client.Pending_close.expected_epoch item)
             ~f:(Wire.Wire_id.Epoch.equal (Wire.Current_epoch.epoch request)))
    with
    | None -> Ok ()
    | Some item -> Client.abandon_close client item
  in
  make
    Close
    ~abandon_close
    ~key
    ~get_key:(fun item -> (Client.Pending_close.identity item).key)
    ~pending:(fun pending -> pending.closes)
    ~send:(fun client -> Client.close_observed_epoch_and_wait client request)
    ~retry:Client.retry_close
    ~project:(fun () -> Closed)
    ()
;;
