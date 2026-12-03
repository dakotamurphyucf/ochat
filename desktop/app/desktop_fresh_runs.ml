open! Core
module P = Agent_protocol
module F = P.Fresh_run
module Client = Agent_client.Fresh_runs

type scope =
  { parent : F.Parent.t
  ; attachment : P.Id.Attachment.t
  ; revision : P.Id.Prompt_revision.t option
  }
[@@deriving equal]

type 'a delivery =
  | Unsent
  | Interrupted
  | Response of ('a, P.Error.t) result

type access =
  { current : unit -> scope option
  ; can_offer : unit -> bool
  ; can_start : unit -> bool
  ; changed : unit -> unit
  ; dispatch :
      'a.
      write:bool
      -> still_selected:(unit -> bool)
      -> (Client.t -> ('a, P.Error.t) result)
      -> record:('a delivery -> unit)
      -> apply:('a delivery -> unit)
      -> unit
  }

type original =
  { intent : F.Intent.t
  ; mutable saved : F.Receipt.t option
  ; mutable published : scope option
  ; mutable busy : bool
  ; mutable issue : string option
  }

type owner =
  { mutable pending : original option
  ; mutable admitted : original option
  }

type offers_state =
  | Offered of F.Offer.t list
  | Offers_unavailable

type t =
  { owner : owner
  ; mutable loading : scope option
  ; mutable offered : (scope * offers_state) option
  }

type receipt =
  { record : (F.Offer.t * F.Receipt.t) option
  ; busy : bool
  ; check : bool
  ; issue : string option
  }

let own () = { pending = None; admitted = None }
let has_receipt_custody owner = Option.is_some owner.pending
let mount owner = { owner; loading = None; offered = None }

let hide t =
  t.loading <- None;
  t.offered <- None
;;

let matches_parent scope (offer : F.Offer.t) =
  F.Parent.equal scope.parent offer.parent
  && Option.exists scope.revision ~f:(P.Id.Prompt_revision.equal offer.parent_revision)
;;

let current access scope = Option.exists (access.current ()) ~f:(equal_scope scope)

let observe t access =
  match access.current () with
  | None -> hide t
  | Some _ when not (access.can_offer ()) -> hide t
  | Some scope ->
    if
      (not (Option.exists t.loading ~f:(equal_scope scope)))
      && not (Option.exists t.offered ~f:(fun (seen, _) -> equal_scope seen scope))
    then (
      t.loading <- Some scope;
      let still_selected () =
        access.can_offer ()
        && current access scope
        && Option.exists t.loading ~f:(phys_equal scope)
      in
      let apply result =
        if still_selected ()
        then (
          t.loading <- None;
          let offers =
            match result with
            | Response (Ok offers) ->
              Offered (List.filter offers ~f:(matches_parent scope))
            | Unsent | Interrupted | Response (Error _) -> Offers_unavailable
          in
          t.offered <- Some (scope, offers);
          access.changed ())
      in
      access.dispatch
        ~write:false
        ~still_selected
        (fun client -> Client.offers client ~parent:scope.parent)
        ~record:ignore
        ~apply)
;;

let selected_offers t access =
  Option.filter t.offered ~f:(fun (scope, _) ->
    access.can_offer () && current access scope)
  |> Option.map ~f:snd
;;

let offers t access =
  match selected_offers t access with
  | Some (Offered offers) -> offers
  | Some Offers_unavailable | None -> []
;;

let offers_unavailable t access =
  match selected_offers t access with
  | Some Offers_unavailable -> true
  | Some (Offered _) | None -> false
;;

let can_start t access offer =
  access.can_start ()
  && Option.is_none t.owner.pending
  && (not (Option.exists t.owner.admitted ~f:(fun entry -> entry.busy)))
  && List.mem (offers t access) offer ~equal:F.Offer.equal
;;

let error_text (error : P.Error.t) =
  match error.code with
  | Conflict | Idempotency_conflict | Invalid_state ->
    "The parent or worker capture changed. Review the current target before starting."
  | Unauthenticated | Permission_denied | Lease_stale ->
    "The runtime did not authorize this authored Run."
  | Resource_limit -> "The runtime has no space to admit a fresh session."
  | _ -> "The runtime refused this authored Run."
;;

let unconfirmed = "Check the original receipt before starting another fresh Run."

let remember owner entry (receipt : F.Receipt.t) =
  entry.saved <- Some receipt;
  match receipt.phase with
  | Reserved | Child_created -> ()
  | Run_admitted _ ->
    if Option.exists owner.pending ~f:(phys_equal entry) then owner.pending <- None;
    owner.admitted <- Some entry
;;

let start t access offer ~still_confirmed ~finished =
  if can_start t access offer
  then
    Option.iter (access.current ()) ~f:(fun scope ->
      let original =
        let open Result.Let_syntax in
        let key = P.Id.Operation.create () |> P.Id.Operation.to_string in
        let%bind key = P.Idempotency_key.of_string key in
        F.Intent.create ~offer ~key
      in
      match original with
      | Error error -> finished (Some (error_text error))
      | Ok intent ->
        let entry =
          { intent; saved = None; published = None; busy = true; issue = None }
        in
        t.owner.pending <- Some entry;
        access.changed ();
        let still_selected () = current access scope && still_confirmed () in
        let result_receipt = function
          | Response (Ok (F.Outcome.Admitted receipt | Partial (receipt, _))) ->
            Some receipt
          | Unsent | Interrupted | Response (Ok (Rejected _ | Uncertain _) | Error _) ->
            None
        in
        let refusal = function
          | Unsent -> Some "The selected parent is no longer available for this Run."
          | Response (Ok (F.Outcome.Rejected error)) -> Some (error_text error)
          | Interrupted | Response _ -> None
        in
        let record outcome =
          entry.busy <- false;
          Option.iter (result_receipt outcome) ~f:(remember t.owner entry);
          (match refusal outcome with
           | Some _ -> t.owner.pending <- None
           | None -> entry.issue <- Some unconfirmed);
          access.changed ()
        in
        let apply outcome =
          if still_selected ()
          then (
            Option.iter (result_receipt outcome) ~f:(fun receipt ->
              entry.published <- Some scope;
              if
                match receipt.phase with
                | Run_admitted _ -> true
                | _ -> false
              then entry.issue <- None);
            let refusal = refusal outcome in
            if Option.is_some refusal
            then (
              hide t;
              observe t access);
            finished refusal;
            access.changed ())
        in
        access.dispatch
          ~write:true
          ~still_selected
          (fun client -> Client.start client intent)
          ~record
          ~apply)
;;

let selected_entry t = Option.first_some t.owner.pending t.owner.admitted
let matches_entry scope entry = matches_parent scope entry.intent.offer

let record_at scope entry =
  if Option.exists entry.published ~f:(equal_scope scope)
  then Option.map entry.saved ~f:(fun receipt -> entry.intent.offer, receipt)
  else None
;;

let receipt t access =
  let open Option.Let_syntax in
  let%bind scope = access.current () in
  let%map entry = selected_entry t in
  let record = record_at scope entry in
  let same_parent = matches_entry scope entry in
  let issue =
    if same_parent
    then entry.issue
    else Some "The parent changed. The original fresh Run receipt is unavailable."
  in
  { record
  ; busy = entry.busy
  ; check =
      same_parent
      && (not entry.busy)
      && (Option.is_none record || Option.is_some t.owner.pending)
  ; issue
  }
;;

let check_receipt t access =
  match access.current (), selected_entry t with
  | Some scope, Some entry when matches_entry scope entry && not entry.busy ->
    let still_selected () = current access scope in
    let original = F.Receipt_query.of_intent entry.intent in
    entry.busy <- true;
    entry.issue <- None;
    access.changed ();
    let record result =
      entry.busy <- false;
      entry.published <- None;
      (match result with
       | Response (Ok (Some receipt)) -> remember t.owner entry receipt
       | Response (Ok None) ->
         entry.issue <- Some "The host has no confirmed receipt yet."
       | Unsent | Interrupted | Response (Error _) ->
         entry.issue <- Some "The current runtime could not verify this original receipt.");
      access.changed ()
    in
    let apply = function
      | Response (Ok (Some _)) when still_selected () ->
        entry.published <- Some scope;
        access.changed ()
      | _ -> ()
    in
    access.dispatch
      ~write:false
      ~still_selected
      (fun client -> Client.receipt client original)
      ~record
      ~apply
  | _ -> ()
;;

let can_open t access expected =
  Option.exists (receipt t access) ~f:(fun shown ->
    (not shown.busy)
    && Option.exists shown.record ~f:(fun (_, receipt) ->
      F.Receipt.equal receipt expected
      &&
      match receipt.phase with
      | Run_admitted _ -> true
      | Reserved | Child_created -> false))
;;
