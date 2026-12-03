open! Core
module P = Agent_protocol
module Controller = Desktop_session.Controller

module Attempt = struct
  type t =
    { draft : Desktop_drafts.Entry.t
    ; edit : Desktop_drafts.Entry.edit
    ; text : string
    ; mutable key : P.Idempotency_key.t option
    ; mutable sent : bool
    }

  let create draft ~text =
    { draft; edit = Desktop_drafts.Entry.edit draft; text; key = None; sent = false }
  ;;

  let draft t = t.draft
  let edit t = t.edit
  let text t = t.text
  let key t = t.key
  let prepared t key = t.key <- Some key
  let mark_sent t = t.sent <- true
  let sent t = t.sent

  let matches t token =
    Controller.Pending.is_send token
    && Option.exists t.key ~f:(fun key ->
      Option.exists
        (Controller.Pending.identity token).idempotency_key
        ~f:(P.Idempotency_key.equal key))
  ;;
end

type observation =
  | Unknown
  | Processing
  | Missing
  | Unavailable

type settlement =
  | Accepted of P.History.Id.t
  | Rejected of string

type original =
  { attempt : Attempt.t
  ; mutable observation : observation
  ; mutable aside : bool
  }

type t = { mutable originals : original list }

let create () = { originals = [] }
let originals t = t.originals
let attempt original = original.attempt
let observation original = original.observation
let is_aside original = original.aside

let retain t attempt =
  if
    not (List.exists t.originals ~f:(fun original -> phys_equal original.attempt attempt))
  then t.originals <- { attempt; observation = Unknown; aside = false } :: t.originals
;;

let find t token =
  List.find t.originals ~f:(fun original -> Attempt.matches original.attempt token)
;;

let observe original observation =
  original.observation <- observation;
  match observation with
  | Processing -> original.aside <- false
  | Unknown | Missing | Unavailable -> ()
;;

let set_aside t original =
  List.mem t.originals original ~equal:phys_equal
  &&
  match original.observation with
  | Unknown | Processing -> false
  | Missing | Unavailable ->
    original.aside <- true;
    true
;;

let reviewed t pending =
  let sends = List.filter pending ~f:Controller.Pending.is_send in
  Option.some_if
    ((not (List.is_empty sends))
     && List.for_all t.originals ~f:(fun original ->
       original.aside && List.exists sends ~f:(Attempt.matches original.attempt))
     && List.for_all sends ~f:(fun token -> Option.is_some (find t token)))
    sends
;;

let retire t resolved =
  t.originals
  <- List.filter t.originals ~f:(fun original -> not (phys_equal original resolved))
;;
