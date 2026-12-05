open! Core
module P = Agent_protocol
module W = P.Recovery_rollover_control
module Facts = P.Recovery_context_facts.Reply
module Q = P.Recovery_query
module Controls = Agent_client.Recovery_windows.Selected
module Effect = Bonsai.Effect
module Scope = P.Recovery_window.Scope

type basis =
  { generation : int
  ; attachment : P.Id.Attachment.t
  ; revision : int64
  ; writer : bool
  ; can_enable : bool
  }
[@@deriving equal]

type access =
  { visible : unit -> bool
  ; basis : unit -> basis option
  ; changed : unit -> unit
  ; open_history : close_inspector:bool -> unit
  ; restore_history : unit -> unit
  ; request :
      'a.
      still_selected:(unit -> bool)
      -> (Controls.t -> ('a, P.Error.t) result)
      -> deliver:(('a, P.Error.t) result -> unit)
      -> unit
  }

type review =
  { basis : basis
  ; cut : W.Basis.t
  }

type attempt =
  { cut : W.Basis.t
  ; key : P.Idempotency_key.t
  }

type mutation =
  | Clear
  | Submitting of attempt
  | Unknown of attempt

type owner =
  { reference : P.Session_ref.t
  ; mutable mutation : mutation
  }

type observed =
  { status : W.Status.t
  ; windows : Q.Summary.t P.Page.t
  ; facts : Facts.view option
  }

type observation =
  | Hidden
  | Loading of basis
  | Rejected of basis * P.Error.t
  | Inspected of basis * observed

type historical_selection =
  | Verified of basis * Desktop_checkpoint_history.t
  | Withdrawn

type t =
  { owner : owner
  ; mutable observation : observation
  ; mutable review : review option
  ; mutable expanded : Scope.t option
  ; mutable serial : int
  ; mutable reading : bool
  ; mutable enabling : bool
  ; mutable revealing : bool
  ; mutable historical : historical_selection option
  ; mutable notice : string option
  }

type window =
  { index : int
  ; summary : Q.Summary.t
  ; expanded : bool
  ; facts : Facts.previous option
  ; commit : Facts.commit option
  }

type available =
  { current : W.Basis.t
  ; index : int option
  ; message_count : int option
  ; previous : window list
  ; commit : Facts.commit option
  ; checkpoint : W.Status.checkpoint option
  ; revealing : bool
  ; can_load_more : bool
  ; can_review : bool
  }

type status =
  | Checking
  | Unavailable of string
  | Disabled of { can_enable : bool }
  | Available of available

type attempt_status =
  | Idle
  | Sending
  | Unsettled of { can_retry : bool }
  | Settled of W.Receipt.t

type presentation =
  { status : status
  ; attempt : attempt_status
  ; notice : string option
  }

let own ~reference = { reference; mutation = Clear }

let has_receipt_custody owner =
  match owner.mutation with
  | Clear -> false
  | Submitting _ | Unknown _ -> true
;;

let mount owner =
  { owner
  ; observation = Hidden
  ; review = None
  ; expanded = None
  ; serial = 0
  ; reading = false
  ; enabling = false
  ; revealing = false
  ; historical = None
  ; notice = None
  }
;;

let hide_inspector t =
  t.serial <- t.serial + 1;
  t.observation <- Hidden;
  t.review <- None;
  t.expanded <- None;
  t.notice <- None
;;

let hide t =
  hide_inspector t;
  t.historical <- None
;;

let current access = if access.visible () then access.basis () else None
let matches access basis = Option.exists (current access) ~f:(equal_basis basis)
let same_cut attempt (receipt : W.Receipt.t) = W.Basis.equal attempt.cut receipt.expected

let selected_attempt owner generation =
  let candidate =
    match owner.mutation with
    | Clear -> None
    | Submitting attempt | Unknown attempt -> Some attempt
  in
  Option.filter candidate ~f:(fun attempt ->
    Int.equal generation (Scope.generation attempt.cut.scope))
;;

let receipt = function
  | W.Status.Unavailable -> None
  | Available { receipt; _ } -> receipt
;;

let terminal (receipt : W.Receipt.t) =
  match receipt.outcome with
  | Pending -> false
  | Committed _ | Failed _ -> true
;;

let matches_attempt owner attempt =
  match owner.mutation with
  | Clear -> false
  | Submitting active | Unknown active -> phys_equal active attempt
;;

let accept_observation owner attempt status =
  match attempt, receipt status with
  | Some attempt, Some receipt
    when matches_attempt owner attempt && same_cut attempt receipt && terminal receipt ->
    owner.mutation <- Clear
  | _ -> ()
;;

let message (failure : P.Error.t) =
  match failure.code with
  | Permission_denied -> "Recovery windows are unavailable with the current access."
  | Method_not_found | Incompatible_protocol ->
    "This runtime does not offer the selected recovery window controls."
  | Conflict | Lease_stale -> "Recovery changed. Refresh to read the current window."
  | _ -> "The runtime could not verify recovery windows. Refresh to try again."
;;

let invalid message = P.Error.create Conflict ~message ~retryable:true ()

let valid_observation basis (observed : observed) =
  let open Result.Let_syntax in
  let%bind () =
    if
      List.for_all observed.windows.items ~f:(fun (row : Q.Summary.t) ->
        Int.equal (Scope.generation row.scope) basis.generation)
    then Ok ()
    else Error (invalid "recovery window generation changed")
  in
  match observed.status.view, observed.facts with
  | W.Status.Available { current; _ }, (None | Some (Available _))
    when Int.equal (Scope.generation current.scope) basis.generation
         && Option.for_all observed.facts ~f:(function
           | Facts.Available { current = actual; _ } -> W.Basis.equal actual.basis current
           | Unavailable -> false) -> Ok ()
  | Unavailable, (None | Some Unavailable)
    when List.is_empty observed.windows.items
         && Option.is_none observed.windows.next_cursor -> Ok ()
  | _ -> Error (invalid "recovery status and window facts changed")
;;

let window_page_size = 32
let window_limit = 2 * window_page_size

let rec inspect t access basis ~cursor ~prefix =
  let open Result.Let_syntax in
  let attempt = selected_attempt t.owner basis.generation in
  let key = Option.map attempt ~f:(fun attempt -> attempt.key) in
  let session = t.owner.reference in
  let attachment_id = Option.some_if basis.writer basis.attachment in
  let fetch controls =
    let%bind page = P.Page.Request.create ~limit:window_page_size ?cursor () in
    let%bind status =
      Controls.inspect_rollover controls { session; attachment_id; key }
    in
    let%bind windows =
      match
        Controls.list
          controls
          { session; generation = Some basis.generation; state = None; page }
      with
      | Error { code = Invalid_state; message; _ }
        when String.equal message "recovery windows are unavailable" ->
        (match status.view with
         | Unavailable -> Ok { P.Page.items = []; next_cursor = None }
         | Available _ -> Error (invalid "the active recovery window changed"))
      | result -> result
    in
    let%bind () =
      if
        Option.for_all prefix ~f:(fun (observed : observed) ->
          W.Status.equal observed.status status)
      then Ok ()
      else Error (invalid "recovery changed while listing older windows")
    in
    let all =
      Option.value_map prefix ~default:windows.items ~f:(fun previous ->
        previous.windows.items @ windows.items)
    in
    let%bind () =
      if
        List.length all <= window_limit
        && not
             (List.contains_dup all ~compare:(fun (a : Q.Summary.t) (b : Q.Summary.t) ->
                Scope.compare a.scope b.scope))
      then Ok ()
      else Error (invalid "recovery window list exceeded its verified bounds")
    in
    let%bind facts =
      match status.view with
      | Unavailable -> Ok None
      | Available _ ->
        let%bind request =
          P.Recovery_context_facts.create session ~generation:basis.generation
        in
        (match Controls.context_facts controls request with
         | Ok reply -> Ok (Some reply.view)
         | Error { code = Incompatible_protocol | Method_not_found; _ } -> Ok None
         | Error _ as failure -> failure)
    in
    let observed = { status; windows = { windows with items = all }; facts } in
    let%map () = valid_observation basis observed in
    observed
  in
  if not t.reading
  then (
    t.reading <- true;
    t.serial <- t.serial + 1;
    let serial = t.serial in
    t.observation <- Loading basis;
    let still_selected () = Int.equal t.serial serial && matches access basis in
    access.request ~still_selected fetch ~deliver:(fun result ->
      t.reading <- false;
      if still_selected ()
      then (
        t.observation
        <- (match result with
            | Ok observed ->
              accept_observation t.owner attempt observed.status.view;
              Inspected (basis, observed)
            | Error failure -> Rejected (basis, failure));
        access.changed ())
      else if access.visible ()
      then (
        observe t access;
        access.changed ())))

and observe t access =
  (match t.historical with
   | Some (Verified (original, _))
     when not (Option.exists (access.basis ()) ~f:(equal_basis original)) ->
     t.historical <- Some Withdrawn
   | Some _ | None -> ());
  match current access with
  | None ->
    (match t.observation with
     | Hidden -> ()
     | Loading _ | Rejected _ | Inspected _ -> hide_inspector t)
  | Some basis ->
    let original =
      match t.observation with
      | Hidden -> None
      | Loading basis | Rejected (basis, _) | Inspected (basis, _) -> Some basis
    in
    if not (Option.exists original ~f:(equal_basis basis))
    then (
      t.review <- None;
      inspect t access basis ~cursor:None ~prefix:None)
;;

let observed t access =
  match t.observation with
  | Inspected (basis, state) when matches access basis -> Some (basis, state)
  | Hidden | Loading _ | Rejected _ | Inspected _ -> None
;;

let can_mutate t = (not t.enabling) && not (has_receipt_custody t.owner)

let reviewable t access =
  Option.bind (observed t access) ~f:(fun (basis, observed) ->
    match observed.status.view, observed.status.checkpoint with
    | Available { current; _ }, Some Can_checkpoint when basis.writer && can_mutate t ->
      Some (basis, current)
    | _ -> None)
;;

let display_status t access =
  match observed t access with
  | Some (basis, { status = { view = Unavailable; _ }; _ }) ->
    Disabled { can_enable = basis.can_enable && can_mutate t }
  | Some
      (_, { status = { view = Available { current; _ }; checkpoint; _ }; windows; facts })
    ->
    let commit, immediate_previous, message_count =
      match facts with
      | Some (Facts.Available { current; previous; commit }) ->
        commit, previous, current.message_count
      | Some Unavailable | None -> None, None, None
    in
    let index =
      List.findi windows.items ~f:(fun _ (row : Q.Summary.t) ->
        Scope.equal row.scope current.scope)
      |> Option.map ~f:(fun (index, _) -> index + 1)
    in
    let previous =
      List.filter_mapi windows.items ~f:(fun index (summary : Q.Summary.t) ->
        if Scope.equal summary.scope current.scope
        then None
        else
          Some
            { index = index + 1
            ; summary
            ; expanded = Option.exists t.expanded ~f:(Scope.equal summary.scope)
            ; facts =
                Option.filter immediate_previous ~f:(fun previous ->
                  Scope.equal previous.scope summary.scope)
            ; commit =
                Option.filter commit ~f:(fun commit ->
                  Scope.equal commit.receipt.expected.scope summary.scope)
            })
    in
    Available
      { current
      ; index
      ; message_count
      ; previous
      ; commit
      ; checkpoint
      ; revealing = t.revealing
      ; can_review = Option.is_some (reviewable t access)
      ; can_load_more =
          List.length windows.items < window_limit && Option.is_some windows.next_cursor
      }
  | None ->
    (match current access, t.observation with
     | None, _ ->
       Unavailable "Reconnect to the selected session to verify its recovery windows."
     | Some basis, Rejected (original, failure) when equal_basis basis original ->
       Unavailable (message failure)
     | Some _, _ -> Checking)
;;

let present t access =
  let receipt =
    Option.bind (observed t access) ~f:(fun (_, observed) -> receipt observed.status.view)
  in
  let attempt =
    match current access with
    | None -> Idle
    | Some basis ->
      (match selected_attempt t.owner basis.generation, t.owner.mutation with
       | Some _, Submitting _ -> Sending
       | Some _, Unknown _ -> Unsettled { can_retry = basis.writer }
       | _ -> Option.value_map receipt ~default:Idle ~f:(fun value -> Settled value))
  in
  { status = display_status t access
  ; attempt
  ; notice = Option.bind (current access) ~f:(fun _ -> t.notice)
  }
;;

let reload t access =
  t.serial <- t.serial + 1;
  t.observation <- Hidden;
  Option.iter (current access) ~f:(fun basis ->
    inspect t access basis ~cursor:None ~prefix:None)
;;

let refresh (t : t) access =
  Effect.of_thunk (fun () ->
    t.notice <- None;
    reload t access;
    access.changed ())
;;

let load_more t access =
  Effect.of_thunk (fun () ->
    Option.iter (observed t access) ~f:(fun (basis, prefix) ->
      if List.length prefix.windows.items < window_limit
      then
        Option.iter prefix.windows.next_cursor ~f:(fun cursor ->
          inspect t access basis ~cursor:(Some cursor) ~prefix:(Some prefix);
          access.changed ())))
;;

let toggle t access scope =
  Effect.of_thunk (fun () ->
    match observed t access with
    | Some (_, observed)
      when List.exists observed.windows.items ~f:(fun (row : Q.Summary.t) ->
             Scope.equal row.scope scope) ->
      t.expanded
      <- Option.some_if (not (Option.exists t.expanded ~f:(Scope.equal scope))) scope;
      access.changed ()
    | Some _ | None -> ())
;;

let enable t access =
  Effect.of_thunk (fun () ->
    match observed t access with
    | Some (basis, { status = { view = Unavailable; _ }; _ })
      when basis.can_enable && can_mutate t ->
      t.enabling <- true;
      t.notice <- None;
      let fetch controls =
        Controls.enable
          controls
          { session = t.owner.reference
          ; attachment_id = basis.attachment
          ; expected_generation = basis.generation
          }
      in
      access.request
        ~still_selected:(fun () -> matches access basis)
        fetch
        ~deliver:(fun result ->
          t.enabling <- false;
          if access.visible ()
          then (
            t.notice <- Result.error result |> Option.map ~f:message;
            reload t access;
            access.changed ()));
      access.changed ()
    | Some _ | None -> ())
;;

let reviewed_cut (review : review) = review.cut

let reviewed_window_index t access (review : review) =
  match display_status t access with
  | Available { current; index; _ } when W.Basis.equal current review.cut -> index
  | Available _ | Checking | Disabled _ | Unavailable _ -> None
;;

let review t access =
  Option.filter t.review ~f:(fun review ->
    Option.exists (reviewable t access) ~f:(fun (basis, cut) ->
      equal_basis review.basis basis && W.Basis.equal review.cut cut))
;;

let open_review t access =
  Effect.of_thunk (fun () ->
    t.review <- Option.map (reviewable t access) ~f:(fun (basis, cut) -> { basis; cut });
    if Option.is_some t.review then access.changed ())
;;

let dismiss t access review =
  Effect.of_thunk (fun () ->
    if Option.exists t.review ~f:(phys_equal review)
    then (
      t.review <- None;
      access.changed ()))
;;

let send t access basis attempt =
  t.owner.mutation <- Submitting attempt;
  t.notice <- None;
  let still_selected () =
    access.visible ()
    && Option.exists (current access) ~f:(fun latest ->
      latest.writer
      && Int.equal latest.generation basis.generation
      && P.Id.Attachment.equal latest.attachment basis.attachment)
  in
  let fetch controls =
    Controls.checkpoint_and_rollover
      controls
      { expected = attempt.cut; attachment_id = basis.attachment; key = attempt.key }
  in
  access.request ~still_selected fetch ~deliver:(fun result ->
    if matches_attempt t.owner attempt
    then (
      (* Record operation custody regardless of this mount's lifetime. A new
         mount must reauthorize and look up this exact request before display. *)
      t.owner.mutation <- Unknown attempt;
      if access.visible ()
      then (
        (match result with
         | Ok receipt when same_cut attempt receipt -> ()
         | Ok _ | Error _ ->
           t.notice
           <- Some
                "The original result is unconfirmed. Check it or retry the same request.");
        reload t access;
        access.changed ())));
  access.changed ()
;;

let confirm t access reviewed =
  Effect.of_thunk (fun () ->
    match review t access with
    | Some valid when phys_equal valid reviewed ->
      t.review <- None;
      let key =
        P.Id.Transaction.(create () |> to_string) |> P.Idempotency_key.of_string
      in
      (match key with
       | Ok key -> send t access valid.basis { cut = valid.cut; key }
       | Error failure ->
         t.notice <- Some (message failure);
         access.changed ())
    | Some _ | None -> ())
;;

let retry t access =
  Effect.of_thunk (fun () ->
    match current access, t.owner.mutation with
    | Some basis, Unknown attempt
      when basis.writer && Int.equal basis.generation (Scope.generation attempt.cut.scope)
      -> send t access basis attempt
    | _ -> ())
;;

type historical =
  | Current of Desktop_checkpoint_history.t
  | Stale

let historical t (access : access) =
  match t.historical, access.basis () with
  | Some (Verified (original, view)), Some now when equal_basis original now ->
    Some (Current view)
  | Some _, Some _ -> Some Stale
  | None, _ | Some _, None -> None
;;

let return_to_history t access =
  Effect.of_thunk (fun () ->
    t.historical <- None;
    access.restore_history ();
    access.changed ())
;;

let show_checkpoint (t : t) access ~close_inspector =
  Effect.of_thunk (fun () ->
    if not t.revealing
    then (
      match observed t access with
      | Some (basis, { facts = Some (Facts.Available { commit = Some commit; _ }); _ }) ->
        (match commit.receipt.outcome, commit.target with
         | Committed { cut_revision; _ }, Some target ->
           t.revealing <- true;
           let serial = t.serial in
           let still_selected () = Int.equal t.serial serial && matches access basis in
           access.request
             ~still_selected
             (fun controls ->
                Desktop_checkpoint_history.read controls ~cut_revision target)
             ~deliver:(fun result ->
               t.revealing <- false;
               if still_selected ()
               then (
                 (match result with
                  | Ok history ->
                    t.notice <- None;
                    t.historical <- Some (Verified (basis, history));
                    access.open_history ~close_inspector;
                    observe t access
                  | Error _ ->
                    t.notice
                    <- Some
                         "The checkpoint message is no longer available. Refresh \
                          Recovery.");
                 access.changed ()));
           access.changed ()
         | _ -> ())
      | _ -> ()))
;;
