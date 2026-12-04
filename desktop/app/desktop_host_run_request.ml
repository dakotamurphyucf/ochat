open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Desktop_session.Controller
module Expected = P.Session_lifecycle.Expected
module Scope = Library_service.Scope

type t =
  { session : Desktop_session.t
  ; reference : P.Session_ref.t
  ; generation : int
  ; on_admission : P.Run_receipt.t -> unit
  ; original : Controller.Pending.t
  ; key : P.Idempotency_key.t
  }

let session t = t.session
let reference t = t.reference
let key t = t.key

let equal t other =
  phys_equal t.session other.session && phys_equal t.original other.original
;;

let generation session reference =
  Option.bind
    (Controller.observed_incarnation (Desktop_session.controller session))
    ~f:(fun expected ->
      Option.some_if
        (P.Session_ref.equal (Expected.reference expected) reference)
        (Expected.generation expected))
;;

let observable state =
  match Controller.State.view state with
  | Ready _ | Recovering _ -> not (Controller.State.fenced_command state)
  | Opening | Unattached _ | Created_unattached _ | Failed _ | Access_fenced _ | Detached
    -> false
;;

let current t =
  Option.exists (Desktop_session.state t.session) ~f:observable
  && Option.exists (generation t.session t.reference) ~f:(Int.equal t.generation)
;;

let pending session ~reference ~on_admission =
  Option.value
    (let open Option.Let_syntax in
     let%bind state = Desktop_session.state session in
     let%bind generation = generation session reference in
     if not (observable state)
     then None
     else
       Some
         (List.filter_map (Controller.State.pending state) ~f:(fun original ->
            if Controller.Pending.is_start_run original
            then
              Option.map
                (Controller.Pending.identity original).idempotency_key
                ~f:(fun key ->
                  { session; reference; generation; on_admission; original; key })
            else None)))
    ~default:[]
;;

let denied () =
  P.Error.create
    Permission_denied
    ~message:"This run request is no longer available to this account."
    ~retryable:false
    ()
;;

let verify t scope =
  if not (current t && Scope.is_current scope)
  then Error (denied ())
  else (
    let%bind.Result _, observation = Library_service.session_status scope t.reference in
    let observed = P.Session_lifecycle.Observation.expected observation in
    if
      current t
      && Scope.has_scope scope Send_messages
      && Int.equal t.generation (Expected.generation observed)
    then Ok ()
    else Error (denied ()))
;;

let lifecycle t scope run_id =
  Scope.read scope (fun connection ->
    let runs = C.Run_views.create connection ~server_id:(Scope.server_id scope) in
    let%map.Result outcome = C.Run_views.lookup runs { session = t.reference; run_id } in
    match outcome with
    | Available view -> Some view.run.lifecycle
    | Unavailable _ -> None)
;;

type outcome =
  | Missing
  | Pending
  | Unavailable
  | Failed of P.Error.t
  | Committed of P.Run_receipt.t * P.Run.Lifecycle.t option

let check t scope =
  let open Result.Let_syntax in
  let%bind () = verify t scope in
  let binding = Desktop_session.binding t.session in
  let%bind request =
    Controller.reconcile (Desktop_session.controller t.session) ~binding t.original
  in
  let%bind result =
    Result.of_option
      (Controller.Request.await request ~for_binding:binding)
      ~error:(denied ())
  in
  let%bind receipt = result in
  match receipt with
  | P.Command_receipt.Missing -> Ok Missing
  | Pending _ -> Ok Pending
  | Unavailable -> Ok Unavailable
  | Failed error -> Ok (Failed error)
  | Committed (Accepted_run { session_id; receipt })
    when P.Id.Session.equal session_id (P.Session_ref.session_id t.reference)
         && P.Id.Principal.equal receipt.principal_id (Scope.identity scope).principal_id
         && P.Idempotency_key.equal receipt.key t.key
         && P.Run_receipt.Kind.equal receipt.kind Admission ->
    Desktop_session.note_run_admission t.session receipt;
    t.on_admission receipt;
    Ok (Committed (receipt, lifecycle t scope receipt.run_id |> Result.ok |> Option.join))
  | Committed _ -> Error (P.Error.invalid_request "Unexpected original run receipt.")
;;
