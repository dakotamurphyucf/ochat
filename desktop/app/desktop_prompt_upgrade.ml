open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module Intent = Controller.Prompt_upgrade
module Id = Unique_id.Int ()
module Selected = C.Reconnect.Selected

type access =
  { projection : unit -> C.Projection.t option
  ; visible : unit -> bool
  ; can_review : unit -> bool
  ; can_write : P.Session.t Selected.write -> bool
  ; pending : unit -> (Controller.Pending.t * Intent.t) option
  ; changed : unit -> unit
  ; read :
      P.Id.Prompt_definition.t -> apply:((P.Prompt.t, P.Error.t) result -> unit) -> unit
  ; write :
      P.Session.t Selected.write
      -> record:((P.Session.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> apply:((P.Session.t Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reconcile :
      Controller.Pending.t
      -> record:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> apply:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> unit
  }

type source =
  { session : P.Session.t
  ; definition : P.Id.Prompt_definition.t
  ; installed : P.Id.Prompt_revision.t
  ; lineage : C.Projection.history_basis
  }

type catalog_target =
  { name : string
  ; target : P.Id.Prompt_revision.t
  }

type completion =
  { intent : Intent.t
  ; mutation : P.Mutation_result.t
  ; catalog_name : string option
  }

type owner =
  { mutable running : bool
  ; mutable completion : completion option
  }

type row =
  | Target of P.Id.Prompt_revision.t * [ `Review | `Stop | `Unavailable ]
  | Check_receipt
  | Awaiting_readback
  | Upgraded

type decision =
  | Review
  | Moderator_consent of bool
  | Submitting
  | Check_original
  | Rejected of string

type presentation =
  { identity : P.Id.Prompt_definition.t
  ; name : string option
  ; installed : P.Id.Prompt_revision.t option
  ; target : P.Id.Prompt_revision.t
  ; decision : decision
  }

type form =
  { id : Id.t
  ; intent : Intent.t
  ; review : (source * catalog_target) option
  ; mutable decision : decision
  }

type t =
  { owner : owner
  ; mutable observed : (source * catalog_target option) option
  ; mutable reading : bool
  ; mutable visible : bool
  ; mutable active : form option
  }

let own () = { running = false; completion = None }

let mount owner =
  { owner; observed = None; reading = false; visible = false; active = None }
;;

let id form = Id.to_string form.id

let current access =
  let open Option.Let_syntax in
  let%bind projection = access.projection () in
  match C.Projection.synchronization projection with
  | Snapshot_required _ -> None
  | Current ->
    let session = (P.Public.Snapshot.fields (C.Projection.snapshot projection)).session in
    (match session.spec.prompt, session.prompt_revision with
     | Catalog definition, Some installed ->
       Some
         { session
         ; definition
         ; installed
         ; lineage = C.Projection.history_basis projection
         }
     | _ -> None)
;;

let same_source access (prior : source) (now : source) =
  Int.equal prior.session.generation now.session.generation
  && P.Id.Session.equal prior.session.id now.session.id
  && P.Id.Prompt_definition.equal prior.definition now.definition
  && P.Id.Prompt_revision.equal prior.installed now.installed
  && Option.exists (access.projection ()) ~f:(fun projection ->
    C.Projection.same_history_basis projection prior.lineage)
;;

let stopped (source : source) =
  match
    ( source.session.desired_state
    , source.session.observed_state
    , source.session.active_operation )
  with
  | Stopped, Stopped, None -> true
  | _ -> false
;;

let exact_review access source =
  Option.exists (current access) ~f:(fun now ->
    same_source access source now
    && Int64.equal source.session.revision now.session.revision
    && stopped now)
;;

let catalog_entry (prompt : P.Prompt.t) =
  match prompt.enabled, prompt.availability, prompt.current_revision with
  | true, Available, Some target -> Some { target; name = prompt.name }
  | _ -> None
;;

let different_revision (source : source) (catalog : catalog_target) =
  not (P.Id.Prompt_revision.equal source.installed catalog.target)
;;

let stale_review =
  Rejected "The reviewed session or catalog target changed. Reopen the review."
;;

let rec observe t (access : access) =
  let visible = access.visible () in
  let just_opened = visible && not t.visible in
  t.visible <- visible;
  Option.iter t.active ~f:(fun form ->
    match form.decision, form.review with
    | (Review | Moderator_consent _), Some (source, _)
      when not (exact_review access source) -> form.decision <- stale_review
    | _ -> ());
  match current access with
  | None -> t.observed <- None
  | Some source when visible && (not t.reading) && access.can_review () ->
    if
      just_opened
      || not
           (Option.exists t.observed ~f:(fun (prior, _) ->
              same_source access prior source))
    then (
      t.reading <- true;
      access.read source.definition ~apply:(fun result ->
        t.reading <- false;
        if
          access.visible ()
          && Option.exists (current access) ~f:(same_source access source)
        then (
          (match result with
           | Error { code = Conflict; _ } -> ()
           | _ ->
             t.observed <- Some (source, Option.bind (Result.ok result) ~f:catalog_entry));
          access.changed ())
        else observe t access))
  | Some _ -> ()
;;

let command (intent : Intent.t) ~allow_migration =
  Selected.Upgrade_prompt
    { generation = intent.generation
    ; revision = intent.revision
    ; prompt_id = intent.prompt_id
    ; target_revision = intent.target
    ; allow_migration
    }
;;

let intent (source : source) (catalog : catalog_target) : Intent.t =
  { generation = source.session.generation
  ; revision = source.session.revision
  ; prompt_id = source.definition
  ; target = catalog.target
  }
;;

let observed t access source =
  Option.bind t.observed ~f:(fun (read, target) ->
    if same_source access read source && access.can_review () then target else None)
;;

let observed_target t access source =
  Option.filter (observed t access source) ~f:(different_revision source)
;;

let completion source { intent; mutation; catalog_name = _ } =
  if
    (not (Int.equal intent.generation source.session.generation))
    || not (P.Id.Prompt_definition.equal intent.prompt_id source.definition)
  then None
  else if
    Int64.(
      source.session.revision < mutation.revision
      || source.session.latest_event_sequence < mutation.latest_event_sequence)
  then Some Awaiting_readback
  else Option.some_if (P.Id.Prompt_revision.equal source.installed intent.target) Upgraded
;;

let pin_label t access =
  let open Option.Let_syntax in
  let%bind source = current access in
  let%bind saved = t.owner.completion in
  match completion source saved with
  | Some Upgraded when access.can_review () ->
    let current_catalog_name =
      Option.bind (observed t access source) ~f:(fun catalog ->
        Option.some_if (not (different_revision source catalog)) catalog.name)
    in
    Option.map (Option.first_some current_catalog_name saved.catalog_name) ~f:(fun name ->
      source.installed, name)
  | _ -> None
;;

let pending access source =
  Option.filter (access.pending ()) ~f:(fun (_, (intent : Intent.t)) ->
    Int.equal intent.generation source.session.generation
    && P.Id.Prompt_definition.equal intent.prompt_id source.definition)
;;

let row t access =
  Option.bind (current access) ~f:(fun source ->
    match pending access source with
    | Some _ -> Some Check_receipt
    | None ->
      let completed = Option.bind t.owner.completion ~f:(completion source) in
      (match completed with
       | Some Awaiting_readback -> completed
       | _ ->
         (match observed_target t access source with
          | None -> completed
          | Some catalog ->
            let write = command (intent source catalog) ~allow_migration:false in
            let eligibility =
              if not (access.can_write write)
              then `Unavailable
              else if stopped source
              then `Review
              else `Stop
            in
            Some (Target (catalog.target, eligibility)))))
;;

let form t access =
  Option.bind (current access) ~f:(fun source ->
    Option.filter t.active ~f:(fun form ->
      Int.equal form.intent.generation source.session.generation
      && P.Id.Prompt_definition.equal form.intent.prompt_id source.definition))
;;

let same_form t access candidate = Option.exists (form t access) ~f:(phys_equal candidate)

let present (form : form) =
  { identity = form.intent.prompt_id
  ; name = Option.map form.review ~f:(fun (_, target) -> target.name)
  ; installed = Option.map form.review ~f:(fun (source, _) -> source.installed)
  ; target = form.intent.target
  ; decision = form.decision
  }
;;

let open_review t access =
  let show intent review decision =
    t.active <- Some { id = Id.create (); intent; review; decision };
    access.changed ()
  in
  if (not t.owner.running) && (not t.reading) && Option.is_none (form t access)
  then
    Option.iter (current access) ~f:(fun source ->
      match pending access source with
      | Some (_, intent) -> show intent None Check_original
      | None ->
        Option.iter (observed_target t access source) ~f:(fun catalog ->
          if
            stopped source
            && access.can_write (command (intent source catalog) ~allow_migration:false)
          then (
            t.reading <- true;
            access.read source.definition ~apply:(fun result ->
              t.reading <- false;
              if access.visible () && exact_review access source
              then (
                let fresh = Option.bind (Result.ok result) ~f:catalog_entry in
                t.observed <- Some (source, fresh);
                match Option.filter fresh ~f:(different_revision source) with
                | Some fresh when P.Id.Prompt_revision.equal catalog.target fresh.target
                  -> show (intent source fresh) (Some (source, fresh)) Review
                | _ -> access.changed ())))))
;;

let dismiss t access form =
  if same_form t access form
  then (
    t.active <- None;
    access.changed ())
;;

let set t access form decision =
  if same_form t access form
  then (
    form.decision <- decision;
    access.changed ())
;;

let toggle_consent t access (form : form) =
  match form.decision with
  | Moderator_consent approved -> set t access form (Moderator_consent (not approved))
  | _ -> ()
;;

let rejected error =
  let message =
    match error.P.Error.code with
    | Conflict | Prompt_unavailable | Prompt_not_found ->
      "The reviewed session or catalog target changed. Reopen the review."
    | Permission_denied -> "The current attachment cannot upgrade this prompt."
    | Incompatible_protocol -> "This runtime does not support guarded prompt upgrades."
    | _ ->
      "The runtime could not prepare the reviewed prompt. The new pin was not confirmed."
  in
  Rejected message
;;

let completion_from_session intent (session : P.Session.t) ~catalog_name =
  { intent
  ; catalog_name = Some catalog_name
  ; mutation =
      { revision = session.revision
      ; latest_event_sequence = session.latest_event_sequence
      }
  }
;;

let write t access form ~catalog_name ~allow_migration =
  t.owner.running <- true;
  access.write
    (command form.intent ~allow_migration)
    ~record:(fun result ->
      t.owner.running <- false;
      match result with
      | Ok (Accepted session) ->
        t.owner.completion
        <- Some (completion_from_session form.intent session ~catalog_name)
      | _ -> ())
    ~apply:(function
      | Ok (Accepted _) -> dismiss t access form
      | Ok (Uncertain _) -> set t access form Check_original
      | Ok (Rejected error)
        when (not allow_migration)
             && P.Session.Upgrade_prompt_request.Moderator_consent.is_required error
             && Option.exists form.review ~f:(fun (basis, _) -> exact_review access basis)
        -> set t access form (Moderator_consent false)
      | Ok (Rejected error) | Error error -> set t access form (rejected error))
;;

let check t access form =
  match access.pending () with
  | Some (token, intent) when Intent.equal intent form.intent ->
    set t access form Submitting;
    t.owner.running <- true;
    access.reconcile
      token
      ~record:(fun result ->
        t.owner.running <- false;
        match result with
        | Ok (Committed (Session_mutation { mutation; _ })) ->
          let catalog_name =
            Option.map form.review ~f:(fun (_, catalog) -> catalog.name)
          in
          t.owner.completion <- Some { intent; mutation; catalog_name }
        | _ -> ())
      ~apply:(function
        | Ok (Committed (Session_mutation _)) -> dismiss t access form
        | Ok (Failed error) -> set t access form (rejected error)
        | _ -> set t access form Check_original)
  | _ -> set t access form (Rejected "The original receipt is no longer pending.")
;;

let confirm t access form =
  if same_form t access form && not t.owner.running
  then (
    match form.decision, form.review with
    | Check_original, _ -> check t access form
    | (Review | Moderator_consent true), Some (basis, catalog) ->
      let allow_migration =
        match form.decision with
        | Moderator_consent true -> true
        | _ -> false
      in
      let unchanged () =
        exact_review access basis
        && access.can_write (command form.intent ~allow_migration)
      in
      if not (unchanged ())
      then set t access form stale_review
      else (
        set t access form Submitting;
        access.read basis.definition ~apply:(fun reply ->
          if same_form t access form
          then (
            match
              Result.bind reply ~f:(fun prompt ->
                catalog_entry prompt
                |> Option.filter ~f:(different_revision basis)
                |> Result.of_option
                     ~error:(P.Error.invalid_request "catalog target unavailable"))
            with
            | Ok catalog_now
              when unchanged ()
                   && P.Id.Prompt_revision.equal catalog.target catalog_now.target ->
              write t access form ~catalog_name:catalog_now.name ~allow_migration
            | _ ->
              t.observed <- None;
              set t access form stale_review;
              observe t access)))
    | _ -> ())
;;
