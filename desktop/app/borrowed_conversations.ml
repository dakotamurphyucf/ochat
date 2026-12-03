open! Core
module P = Agent_protocol
module Creation = Desktop_setup.Creation
module Pool = Desktop_session_pool
module Origin = Pool.Origin
module Conversation = Desktop_conversation
module Controller = Desktop_session.Controller
module Route = Ochat_desktop_ui.Workbench.Route

type destination =
  { host : Borrowed_host.t
  ; reference : P.Session_ref.t
  ; generation : int
  }

type approval_update = Ochat_desktop_hosts.Profile_observation.update =
  | Current
  | Changed of Borrowed_host.Profile.t option
  | Unavailable of P.Error.t
  | Monitoring_failed of P.Error.t

type opened =
  { session : Desktop_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  }

module Create_selection = struct
  type t =
    { prompt : P.Id.Prompt_definition.t
    ; revision : P.Id.Prompt_revision.t
    ; workspace : P.Id.Workspace_definition.t
    ; name : string option
    }
  [@@deriving equal]

  let of_selection = function
    | Controller.Selection.Create_verified
        { spec =
            { prompt = Catalog prompt; workspace = Configured workspace; display_name; _ }
        ; prompt_revision
        } -> Some { prompt; revision = prompt_revision; workspace; name = display_name }
    | _ -> None
  ;;
end

type pending_create =
  { origin : Origin.t
  ; profile : Borrowed_host.Profile.t
  ; selection : Create_selection.t
  ; original : Creation.t
  }

type t =
  { clock : Eio_unix.Stdenv.base
  ; scope : Gpuio_eio.Scope.t
  ; pool : Conversation.owned Pool.t
  ; drafts : Desktop_drafts.t
  ; runtimes : Borrowed_runtimes.t
  ; mutable destinations : destination list
  ; mutable pending_creates : pending_create list
  }

let create ~env ~scope ~pool ~drafts =
  { clock = env
  ; scope
  ; pool
  ; drafts
  ; runtimes = Borrowed_runtimes.create ~env ~scope
  ; destinations = []
  ; pending_creates = []
  }
;;

let profiles_changed t = Borrowed_runtimes.request_refresh t.runtimes
let observe_approval t = Borrowed_runtimes.observe_approval t.runtimes

let watch t ~revoked ~confirmed ~unavailable ~failed =
  let release host =
    Pool.retire_origin
      t.pool
      ~origin:(Borrowed_host.origin host)
      ~retain:Conversation.has_receipt_custody
  in
  Borrowed_runtimes.watch
    t.runtimes
    ~revoked:(fun host ->
      release host;
      revoked host)
    ~confirmed
    ~unavailable
    ~failed:(fun host error ->
      release host;
      failed host error)
;;

let approval destination = Borrowed_host.approval_id destination.host

let find t ~approval:requested ~reference ~generation =
  List.find t.destinations ~f:(fun destination ->
    Route.Approval_id.equal requested (approval destination)
    && P.Session_ref.equal reference destination.reference
    && Int.equal generation destination.generation)
;;

let remember t (destination : destination) =
  let rest =
    List.filter t.destinations ~f:(fun item ->
      not
        (Route.Approval_id.equal (approval item) (approval destination)
         && P.Session_ref.equal item.reference destination.reference))
  in
  t.destinations <- List.take (destination :: rest) Desktop_drafts.capacity
;;

let is_current t (destination : destination) =
  Option.is_some
    (find
       t
       ~approval:(approval destination)
       ~reference:destination.reference
       ~generation:destination.generation)
;;

let route (destination : destination) =
  Route.Selected_conversation
    { reference = destination.reference
    ; generation = destination.generation
    ; approval = Some (approval destination)
    }
;;

let destination host (opened : opened) =
  let opened_incarnation =
    Controller.observed_incarnation (Desktop_session.controller opened.session)
  in
  match opened_incarnation with
  | Some expected
    when P.Session_ref.equal
           (P.Session_lifecycle.Expected.reference expected)
           opened.reference ->
    Ok
      { host
      ; reference = opened.reference
      ; generation = P.Session_lifecycle.Expected.generation expected
      }
  | Some _ | None ->
    Error
      (P.Error.invalid_request
         "The named runtime did not verify the selected incarnation.")
;;

let principal host =
  let authority = Borrowed_host.Profile.authority (Borrowed_host.profile host) in
  authority.account.principal
;;

let find_owner t host reference =
  Pool.find
    t.pool
    ~origin:(Borrowed_host.origin host)
    ~principal:(principal host)
    reference
;;

let find_profile_owner t profile reference =
  Option.bind (Borrowed_runtimes.current t.runtimes profile) ~f:(fun host ->
    find_owner t host reference)
;;

let forget_removed t profile expected =
  let module Expected = P.Session_lifecycle.Expected in
  Option.map (Borrowed_runtimes.current t.runtimes profile) ~f:(fun host ->
    let origin = Borrowed_host.origin host in
    t.destinations
    <- List.filter t.destinations ~f:(fun (item : destination) ->
         not
           (Origin.equal origin (Borrowed_host.origin item.host)
            && P.Session_ref.equal item.reference (Expected.reference expected)
            && Int.equal item.generation (Expected.generation expected)));
    origin)
;;

let editable owned =
  match Desktop_session.current (Conversation.session owned) with
  | Some (_, Read_write) | None -> true
  | Some (_, (Owner_read_write | Read_only)) -> false
;;

let owner_busy owned =
  Conversation.may_own_work owned || Conversation.has_receipt_custody owned
;;

let owner_pressure =
  P.Error.invalid_request "Open conversations are still working or awaiting a receipt."
;;

let preflight t host ~reference =
  let origin = Borrowed_host.origin host in
  let principal = principal host in
  if not (Desktop_drafts.can_open t.drafts ~origin ~principal ~reference)
  then
    Error
      (P.Error.invalid_request
         "Draft storage is full. Open a conversation and send or clear an unsent draft.")
  else if
    Option.exists reference ~f:(fun reference ->
      Option.is_some (find_owner t host reference))
    || Pool.can_reserve t.pool ~is_busy:owner_busy
  then Ok ()
  else Error owner_pressure
;;

let close t session =
  Gpuio_eio.Scope.start
    t.scope
    ~f:(fun () -> Desktop_session.close session)
    ~on_result:(fun _ -> Bonsai.Effect.Ignore)
  |> ignore
;;

let same_incarnation old fresh =
  let observed session =
    Controller.observed_incarnation (Desktop_session.controller session)
  in
  match observed old, observed fresh with
  | Some left, Some right ->
    let module Expected = P.Session_lifecycle.Expected in
    Int.equal (Expected.generation left) (Expected.generation right)
    && P.Session_lifecycle.Revision.equal
         (Expected.lifecycle_revision left)
         (Expected.lifecycle_revision right)
  | _ -> false
;;

let install t host (opened : opened) ~changed ~describe_error ~before_renew =
  let origin = Borrowed_host.origin host in
  let principal = principal host in
  let fresh = opened.session in
  let add owned = Pool.add t.pool ~origin ~principal opened.reference owned in
  match find_owner t host opened.reference with
  | None ->
    (match Pool.reserve t.pool ~is_busy:owner_busy with
     | Full ->
       close t fresh;
       Error owner_pressure
     | Place reclaim ->
       Option.iter reclaim ~f:(fun owned -> close t (Conversation.session owned));
       let owned =
         Conversation.own
           ~scope:t.scope
           ~session:fresh
           ~reference:opened.reference
           ~principal
           ~agent:opened.agent
           ~workspace:opened.workspace
           ~host_name:(Borrowed_host.Profile.name (Borrowed_host.profile host))
           ~changed
           ~describe_error
       in
       add owned;
       Ok owned)
  | Some owned ->
    let old = Conversation.session owned in
    let same = same_incarnation old fresh in
    let mode session = Option.map (Desktop_session.current session) ~f:snd in
    if
      same
      && Option.is_some (mode old)
      && Option.equal P.Session.equal_attachment_mode (mode old) (mode fresh)
    then (
      close t fresh;
      Ok owned)
    else (
      let custody =
        if not (Conversation.has_receipt_custody owned)
        then Ok ()
        else if same && Conversation.needs_reopen owned
        then Conversation.take_receipts owned fresh
        else
          Error
            (P.Error.invalid_request
               "Check original requests before replacing this conversation.")
      in
      match custody with
      | Error _ as failure ->
        close t fresh;
        failure
      | Ok () ->
        before_renew owned;
        let previous = Conversation.renew owned fresh in
        add owned;
        close t previous;
        Ok owned)
;;

let interrupted () =
  P.Error.create
    Interrupted
    ~message:"The originating Library selection is no longer active."
    ~retryable:false
    ()
;;

let admission still_selected () =
  if still_selected () then Ok () else Error (interrupted ())
;;

let features =
  P.Inference_query.Features.all
  @ [ P.History_budget.feature
    ; P.Session_lifecycle.Observed_attach.feature
    ; P.Session_configuration_options.feature
    ; P.Goal_query.Features.inspect
    ; P.Goal_control.Features.control
    ; P.Goal_operator_input.feature
    ; P.Run_wake.Operator_input.feature
    ; P.Session.Upgrade_prompt_request.current_catalog_feature
    ; P.Fresh_run.feature
    ; P.Recovery_note_read.feature
    ; P.Recovery_note_share_control.feature
    ; P.Recovery_note_delivery_control.feature
    ; P.Recovery_note_shared_read.feature
    ; P.Recovery_query.Features.windows
    ; P.Recovery_rollover_control.feature
    ; P.Recovery_rollover_control.checkpoint_feature
    ; P.Recovery_context_facts.feature
    ; P.Recovery_history_request.feature
    ; P.Recovery_text_range.feature
    ; P.Recurrence_query.Features.inspect
    ; P.Recurrence_control.Features.control
    ; P.Recurrence_control.Features.acknowledgement
    ]
;;

let with_profile t profile ~still_selected ~f =
  let open Result.Let_syntax in
  let%bind host =
    Borrowed_runtimes.open_ t.runtimes profile ~features ~still_selecting:still_selected
  in
  let%map opened = f host in
  host, opened
;;

let with_selection t target ~still_selected ~f =
  with_profile t (Borrowed_target.profile target) ~still_selected ~f
;;

let pending_create t profile =
  List.find t.pending_creates ~f:(fun pending ->
    match Borrowed_host.Profile.same_approval profile pending.profile with
    | Ok true -> true
    | Ok false | Error _ -> false)
;;

let has_pending_creation t ~profile = Option.is_some (pending_create t profile)

let check_creation t origin original =
  let receipt, still_current = Creation.check original in
  let clear () =
    t.pending_creates
    <- List.filter t.pending_creates ~f:(fun pending ->
         not (Origin.equal pending.origin origin))
  in
  match receipt with
  | Creation.Created { session; reference; agent; workspace } when still_current () ->
    clear ();
    Ok { session; reference; agent; workspace }
  | Failed failure ->
    clear ();
    Error failure
  | Created _ -> Error (interrupted ())
  | Unknown failure -> Error failure
;;

let check_current_creation t profile ~still_selected =
  with_profile t profile ~still_selected ~f:(fun host ->
    let%bind.Result () = admission still_selected () in
    match pending_create t profile with
    | Some pending when Origin.equal (Borrowed_host.origin host) pending.origin ->
      check_creation t pending.origin pending.original
    | Some _ | None ->
      Error (P.Error.invalid_request "There is no original creation on this pairing."))
;;

let open_choice t host ~still_selected ~selection ~agent ~workspace =
  let origin = Borrowed_host.origin host in
  let open Result.Let_syntax in
  let%bind () = admission still_selected () in
  let create_selection = Create_selection.of_selection selection in
  let pending =
    Option.bind create_selection ~f:(fun _ ->
      List.find t.pending_creates ~f:(fun pending -> Origin.equal origin pending.origin))
  in
  match pending with
  | Some pending
    when Option.exists create_selection ~f:(Create_selection.equal pending.selection) ->
    check_creation t origin pending.original
  | Some _ ->
    Error
      (P.Error.invalid_request
         "Check the original creation with its selected definition, workspace and name \
          before changing the request.")
  | None
    when Option.is_some create_selection
         && List.length t.pending_creates >= Desktop_drafts.capacity ->
    Error
      (P.Error.invalid_request
         "Check existing unconfirmed creation requests before creating another session.")
  | None ->
    (match
       Creation.select
         (Borrowed_host.runtime host)
         ~clock:(Eio.Stdenv.clock t.clock)
         ~selection
         ~mode:Read_write
         ~can_dispatch:(admission still_selected)
         ()
     with
     | Error _ as failure -> failure
     | Ok (Selected (session, reference)) ->
       let agent, workspace =
         match Controller.borrowed_labels (Desktop_session.controller session) with
         | None -> agent, workspace
         | Some labels ->
           ( Option.value labels.agent ~default:agent
           , Option.value labels.workspace ~default:workspace )
       in
       Ok { session; reference; agent; workspace }
     | Ok (Pending (session, pending)) ->
       (match create_selection with
        | None ->
          close t session;
          Error
            (P.Error.invalid_request
               "The host could not confirm the original attachment.")
        | Some selection ->
          let original = Creation.original session pending ~agent ~workspace in
          let profile = Borrowed_host.profile host in
          t.pending_creates
          <- { origin; profile; selection; original } :: t.pending_creates;
          Error
            (P.Error.create
               Interrupted
               ~message:
                 "Creation outcome unknown. Check the original receipt before trying \
                  again."
               ~retryable:true
               ())))
;;

let ready_or_pending opened =
  if Option.is_some (Desktop_session.current opened.session)
  then Ok opened
  else (
    let failure =
      match
        Option.map
          (Desktop_session.state opened.session)
          ~f:Desktop_session.Controller.State.view
      with
      | Some (Unattached (_, Some error) | Access_fenced error | Failed error) -> error
      | _ -> interrupted ()
    in
    if
      Desktop_session.Controller.has_receipt_custody
        (Desktop_session.controller opened.session)
    then Ok opened
    else (
      Desktop_session.close opened.session;
      Error failure))
;;

let select ?(require_writer = false) t host target ~still_selected =
  let%bind.Result { Borrowed_target.selection; agent; workspace } =
    Borrowed_target.choice target
  in
  let%bind.Result selection =
    if not require_writer
    then Ok selection
    else (
      match selection with
      | Attach_verified expected ->
        Ok (Controller.Selection.Attach_verified_writer expected)
      | _ ->
        Error (P.Error.invalid_request "Choose a retained session to attach for editing."))
  in
  let%bind.Result opened =
    open_choice t host ~still_selected ~selection ~agent ~workspace
  in
  if Option.is_none (Borrowed_target.reference target)
  then Ok opened
  else ready_or_pending opened
;;

let reopen
      t
      (destination : destination)
      ~previous
      ~expected
      ~agent
      ~workspace
      ~still_selected
  =
  let result =
    let%bind.Result opened =
      open_choice
        t
        destination.host
        ~still_selected
        ~selection:(Attach_verified expected)
        ~agent
        ~workspace
    in
    ready_or_pending opened
  in
  if still_selected ()
  then
    Result.iter_error
      result
      ~f:(Controller.reject_verified_reconnect (Desktop_session.controller previous));
  result
;;
