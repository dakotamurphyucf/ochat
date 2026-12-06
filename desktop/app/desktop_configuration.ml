open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module View = Ochat_desktop_conversation.Conversation_configuration
module Setting = Inference.Observation.Configuration
module Choice = P.Session_configuration_options.Choice
module Patch = P.Session_configuration.Patch
module Effect = Bonsai.Effect

type observation =
  { generation : int
  ; configuration : P.Session_configuration.t
  ; options : P.Session_configuration_options.t option
  }

let read_selected controller ~binding ~wait_for_lane =
  let open Result.Let_syntax in
  let%bind selected = Controller.Selected.acquire controller ~binding in
  let generation = Controller.Selected.generation selected in
  let query : type a. a C.Reconnect.Selected.read -> (a, P.Error.t) result =
    fun command ->
    let%bind request =
      if wait_for_lane
      then Controller.Selected.read_when_available selected command
      else Controller.Selected.read selected command
    in
    Result.of_option
      (Controller.Request.await request ~for_binding:binding)
      ~error:(P.Error.invalid_request "Configuration observation is no longer current.")
    |> Result.join
  in
  let rec observe retries =
    let%bind configuration = query Configuration in
    match
      query (Configuration_options { generation; revision = configuration.revision })
    with
    | Ok options -> Ok { generation; configuration; options = Some options }
    | Error { code = Incompatible_protocol; _ } ->
      Ok { generation; configuration; options = None }
    | Error { code = Conflict; _ } when retries > 0 -> observe (retries - 1)
    | Error error -> Error error
  in
  let%map observed = observe 1 in
  selected, observed
;;

type access =
  { projection : unit -> C.Projection.t option
  ; visible : unit -> bool
  ; changed : unit -> unit
  ; pending : unit -> Controller.Pending.t option
  ; can_write : P.Session_configuration.t C.Reconnect.Selected.write -> bool
  ; read : apply:((observation, P.Error.t) result -> unit) -> unit
  ; write :
      P.Session_configuration.t C.Reconnect.Selected.write
      -> on_accept:(P.Session_configuration.t -> unit)
      -> finish:
           ((P.Session_configuration.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reconcile :
      Controller.Pending.t
      -> finish:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> unit
  ; reference : P.Session_ref.t
  }

type intent =
  { generation : int
  ; revision : int64
  ; choice : Choice.t
  }

type outcome =
  | Idle
  | Submitting of intent
  | Unconfirmed of intent
  | Settled of intent * int64
  | Retry of intent * View.feedback

type owner = { mutable outcome : outcome }

type basis =
  { generation : int
  ; sequence : int64
  ; active_operation : bool
  ; lineage : C.Projection.history_basis
  }

type t =
  { owner : owner
  ; mutable observed : (basis * observation) option
  ; mutable requested : basis option
  ; mutable reading : bool
  ; mutable dirty : bool
  ; mutable read_failed : bool
  ; mutable details_visible : bool
  ; mutable checking_receipt : bool
  }

let own () = { outcome = Idle }

let mount owner =
  { owner
  ; observed = None
  ; requested = None
  ; reading = false
  ; dirty = false
  ; read_failed = false
  ; details_visible = false
  ; checking_receipt = false
  }
;;

let basis projection =
  let fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) in
  { generation = fields.session.generation
  ; sequence = fields.latest_event_sequence
  ; active_operation =
      Option.exists fields.session.active_operation ~f:P.Operation.is_active
  ; lineage = C.Projection.history_basis projection
  }
;;

let same_incarnation (basis : basis) projection =
  Int.equal
    basis.generation
    (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session.generation
  && C.Projection.same_history_basis projection basis.lineage
;;

let current_observation t access =
  let open Option.Let_syntax in
  let%bind projection = access.projection () in
  let%bind admitted, observation = t.observed in
  if not (same_incarnation admitted projection)
  then None
  else if Bool.equal admitted.active_operation (basis projection).active_operation
  then Some observation
  else (
    (* A published option may cease to be valid as soon as an operation can
       produce more history. Keep the exact readback facts while it refreshes. *)
    let options =
      Option.bind observation.options ~f:(fun options ->
        P.Session_configuration_options.create
          ~generation:options.generation
          ~revision:options.revision
          ~choices:None
          ~readiness:options.readiness
        |> Result.ok)
    in
    Some { observation with options })
;;

let is_reading t = t.reading

let hide t =
  t.observed <- None;
  t.requested <- None;
  t.read_failed <- false;
  t.details_visible <- false;
  t.dirty <- false
;;

let rec refresh t access ~force =
  match access.projection () with
  | None -> hide t
  | Some projection ->
    let next = basis projection in
    let should_read =
      force
      || Option.value_map t.requested ~default:true ~f:(fun previous ->
        (not (same_incarnation previous projection))
        || (access.visible () && Int64.(next.sequence > previous.sequence)))
    in
    if should_read
    then
      if t.reading
      then t.dirty <- true
      else (
        t.reading <- true;
        t.requested <- Some next;
        t.read_failed <- false;
        access.read ~apply:(fun result ->
          t.reading <- false;
          let again = t.dirty in
          t.dirty <- false;
          if Option.exists (access.projection ()) ~f:(same_incarnation next)
          then (
            (match result with
             | Ok observation when Int.equal observation.generation next.generation ->
               t.observed <- Some (next, observation)
             | Ok _ | Error _ ->
               t.read_failed <- true;
               t.observed <- None);
            if again then refresh t access ~force:true;
            access.changed ())
          else if again
          then refresh t access ~force:true))
;;

let observe t ?(refresh_on_open = false) access =
  let visible = access.visible () in
  let just_opened = visible && not t.details_visible in
  t.details_visible <- visible;
  refresh t access ~force:(refresh_on_open && just_opened)
;;

let refresh_visible t access = if access.visible () then refresh t access ~force:true

let effort state =
  List.find_map (Setting.settings state) ~f:(fun setting ->
    match setting.Setting.name, setting.selection with
    | Reasoning_effort, Value (Reasoning_effort value) ->
      Some
        (match value with
         | `None -> Choice.No_reasoning
         | `Minimal -> Minimal
         | `Low -> Low
         | `Medium -> Medium
         | `High -> High
         | `Xhigh -> Extra_high)
    | _ -> None)
;;

let setting_label state =
  View.model_with_effort ~model:(Setting.model state) (effort state)
;;

let same_choice left right =
  String.equal (Choice.model left) (Choice.model right)
  && Option.equal Choice.equal_effort (Choice.effort left) (Choice.effort right)
;;

let matches state choice =
  String.equal (Setting.model state) (Choice.model choice)
  && Option.for_all (Choice.effort choice) ~f:(fun desired ->
    Option.equal Choice.equal_effort (Some desired) (effort state))
;;

let request observed choice =
  let open Option.Let_syntax in
  let%bind selected = observed.configuration.selected in
  let model =
    Option.some_if
      (not (String.equal (Setting.model selected) (Choice.model choice)))
      (Choice.model choice)
  in
  let%bind declared = Choice.patch choice |> Result.ok in
  let settings =
    match Choice.effort choice with
    | Some desired
      when not (Option.equal Choice.equal_effort (effort selected) (Some desired)) ->
      Patch.settings declared
    | None | Some _ -> []
  in
  let%map patch = Patch.create ?model ~settings () |> Result.ok in
  C.Reconnect.Selected.Update_configuration
    { generation = observed.generation
    ; revision = observed.configuration.revision
    ; patch
    }
;;

let find_authorized_choice (observation : observation) choice =
  Option.bind observation.options ~f:(fun options ->
    let open Option.Let_syntax in
    let%bind choices = options.choices in
    List.find choices ~f:(same_choice choice))
;;

let committed_revision intent revision =
  Int64.(intent.revision < max_value && equal (succ intent.revision) revision)
;;

let is_in_flight t access =
  match t.owner.outcome with
  | Submitting _ | Unconfirmed _ -> true
  | Settled (intent, revision) ->
    Option.value_map (current_observation t access) ~default:true ~f:(fun observed ->
      Int.equal observed.generation intent.generation
      && Int64.(observed.configuration.revision < revision))
  | Idle | Retry _ -> false
;;

let save t access (reviewed : observation) choice =
  let intent =
    { generation = reviewed.generation
    ; revision = reviewed.configuration.revision
    ; choice
    }
  in
  let save_on_current () =
    match current_observation t access with
    | Some observed when Int.equal intent.generation observed.generation ->
      if not (Int64.equal intent.revision observed.configuration.revision)
      then (
        t.owner.outcome <- Retry (intent, Conflict);
        access.changed ();
        None)
      else
        let open Option.Let_syntax in
        let%bind authorized = find_authorized_choice observed choice in
        let%bind command = request observed authorized in
        Option.some_if (access.can_write command) command
    | _ -> None
  in
  Effect.of_thunk (fun () ->
    if not (is_in_flight t access || Option.is_some (access.pending ()))
    then
      Option.iter (save_on_current ()) ~f:(fun command ->
        t.owner.outcome <- Submitting intent;
        access.changed ();
        let accept (configuration : P.Session_configuration.t) =
          match t.owner.outcome with
          | (Submitting previous | Unconfirmed previous) when phys_equal previous intent
            ->
            if committed_revision intent configuration.revision
            then t.owner.outcome <- Settled (intent, configuration.revision)
            else t.owner.outcome <- Unconfirmed intent
          | _ -> ()
        in
        access.write command ~on_accept:accept ~finish:(fun result ->
          (match t.owner.outcome, result with
           | Submitting previous, Ok (Accepted configuration)
             when phys_equal previous intent -> accept configuration
           | ( Submitting previous
             , (Ok (Rejected { code = Conflict; _ }) | Error { code = Conflict; _ }) )
             when phys_equal previous intent -> t.owner.outcome <- Retry (intent, Conflict)
           | Submitting previous, (Ok (Uncertain _) | Error { code = Interrupted; _ })
             when phys_equal previous intent -> t.owner.outcome <- Unconfirmed intent
           | Submitting previous, (Ok (Rejected _) | Error _)
             when phys_equal previous intent -> t.owner.outcome <- Retry (intent, Rejected)
           | _ -> ());
          refresh t access ~force:true;
          access.changed ())))
;;

let receipt t access token =
  Effect.of_thunk (fun () ->
    match t.owner.outcome, current_observation t access, access.pending () with
    | Unconfirmed intent, Some observed, Some original
      when (not t.checking_receipt)
           && phys_equal token original
           && Int.equal intent.generation observed.generation ->
      t.checking_receipt <- true;
      access.changed ();
      access.reconcile original ~finish:(fun result ->
        t.checking_receipt <- false;
        (match t.owner.outcome, result with
         | ( Unconfirmed previous
           , Ok (Committed (Configuration_updated { session_id; revision })) )
           when phys_equal previous intent
                && P.Id.Session.equal
                     session_id
                     (P.Session_ref.session_id access.reference)
                && committed_revision intent revision ->
           t.owner.outcome <- Settled (intent, revision)
         | Unconfirmed previous, Ok (Failed { code = Conflict; _ })
           when phys_equal previous intent -> t.owner.outcome <- Retry (intent, Conflict)
         | Unconfirmed previous, Ok (Failed _) when phys_equal previous intent ->
           t.owner.outcome <- Retry (intent, Rejected)
         | _ -> ());
        refresh t access ~force:true;
        access.changed ())
    | _ -> ())
;;

let feedback t (observed : observation) =
  match t.owner.outcome with
  | Submitting intent when Int.equal intent.generation observed.generation ->
    Some View.Saving, None
  | Unconfirmed intent when Int.equal intent.generation observed.generation ->
    ( Some (if t.checking_receipt then View.Saving else View.Unconfirmed)
    , Some intent.choice )
  | Retry (intent, feedback) when Int.equal intent.generation observed.generation ->
    Some feedback, Some intent.choice
  | Settled (intent, revision) when Int.equal intent.generation observed.generation ->
    let displayed = observed.configuration.revision in
    if Int64.(displayed < revision)
    then Some View.Saving, None
    else if Int64.(displayed > revision)
    then Some View.Committed_before_latest, None
    else if
      Option.exists observed.configuration.selected ~f:(fun selected ->
        matches selected intent.choice)
    then Some View.Saved, None
    else Some View.Read_unavailable, None
  | _ -> None, None
;;

let observed_readiness options =
  Option.value_map
    options
    ~default:P.Session_configuration_options.Unknown
    ~f:(fun options -> options.P.Session_configuration_options.readiness)
;;

let readiness t access =
  current_observation t access
  |> Option.bind ~f:(fun observed -> observed.options)
  |> observed_readiness
;;

let present t access : View.t =
  match current_observation t access with
  | None ->
    { model = None
    ; effective = None
    ; selection = Fixed None
    ; proposed = None
    ; readiness = Unknown
    ; feedback = Some (if t.read_failed then Read_unavailable else Loading)
    ; retry = None
    ; check_receipt = None
    }
  | Some observed ->
    let effective =
      Option.map observed.configuration.capture ~f:(fun capture ->
        setting_label capture.configuration, capture.phase)
    in
    let selected = observed.configuration.selected in
    let label = Option.map selected ~f:setting_label in
    let choices =
      Option.bind observed.options ~f:(fun options -> options.choices)
      |> Option.value ~default:[]
      |> List.stable_dedup ~compare:(fun left right ->
        match String.compare (Choice.model left) (Choice.model right) with
        | 0 ->
          Option.compare Choice.compare_effort (Choice.effort left) (Choice.effort right)
        | order -> order)
    in
    let enabled = not (is_in_flight t access || Option.is_some (access.pending ())) in
    let can_change choice = Option.exists (request observed choice) ~f:access.can_write in
    let selection : View.selection =
      match label with
      | Some label when List.exists choices ~f:can_change ->
        let chosen =
          List.find choices ~f:(fun choice ->
            Option.exists selected ~f:(fun state ->
              String.equal (Setting.model state) (Choice.model choice)
              && Option.equal Choice.equal_effort (effort state) (Choice.effort choice)))
        in
        Available
          { label
          ; selected = chosen
          ; choices
          ; disabled = not enabled
          ; choose = save t access observed
          }
      | _ -> Fixed label
    in
    let feedback, proposed =
      if Option.exists observed.options ~f:(fun options -> Option.is_some options.choices)
      then (
        match feedback t observed, selection with
        | (None, None), Fixed (Some _) -> Some View.No_supported_change, None
        | outcome, _ -> outcome)
      else None, None
    in
    let retry =
      match t.owner.outcome, proposed with
      | Retry _, Some choice
        when enabled
             && Option.exists (find_authorized_choice observed choice) ~f:can_change ->
        Some (fun () -> save t access observed choice)
      | _ -> None
    in
    let check_receipt =
      match feedback with
      | Some Unconfirmed ->
        Option.map (access.pending ()) ~f:(fun token () -> receipt t access token)
      | _ -> None
    in
    { model = Option.map selected ~f:Setting.model
    ; effective
    ; selection
    ; proposed
    ; readiness = observed_readiness observed.options
    ; feedback
    ; retry
    ; check_receipt
    }
;;
