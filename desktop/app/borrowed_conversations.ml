open! Core
module P = Agent_protocol
module Creation = Desktop_setup.Creation
module Receipts = Borrowed_creation_receipts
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

type custody =
  | Fresh of Pool.slot option
  | Created of Pool.slot
  | Retained of Conversation.owned

type opened =
  { session : Desktop_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  ; custody : custody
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

type creation_outcome =
  | Checking of Creation.t
  | Committed of Creation.recovered

type pending_create =
  { selection : Create_selection.t
  ; slot : Pool.slot
  ; mutable outcome : creation_outcome
  }

type t =
  { clock : Eio_unix.Stdenv.base
  ; scope : Gpuio_eio.Scope.t
  ; pool : Conversation.owned Pool.t
  ; drafts : Desktop_drafts.t
  ; runtimes : Borrowed_runtimes.t
  ; mutable destinations : destination list
  ; pending_creates : pending_create Receipts.t
  }

let create ~env ~scope ~pool ~drafts =
  { clock = env
  ; scope
  ; pool
  ; drafts
  ; runtimes = Borrowed_runtimes.create ~env ~scope ()
  ; destinations = []
  ; pending_creates = Receipts.create ~capacity:Desktop_drafts.capacity
  }
;;

let profiles_changed t = Borrowed_runtimes.request_refresh t.runtimes
let observe_approval t = Borrowed_runtimes.observe_approval t.runtimes

let watch t ~revoked ~confirmed ~unavailable ~failed =
  let release host ~retain =
    let origin = Borrowed_host.origin host in
    Receipts.remove t.pending_creates ~origin;
    Pool.retire_origin t.pool ~origin ~retain
  in
  Borrowed_runtimes.watch
    t.runtimes
    ~revoked:(fun host ->
      if not (Borrowed_host.current host)
      then (
        (* A removed or replaced approval cannot recover its old connection
           attachment. Preserve receipts for any durable commands. *)
        release host ~retain:Conversation.has_receipt_custody_after_revocation;
        revoked host))
    ~confirmed
    ~unavailable
    ~failed:(fun host error ->
      release host ~retain:Conversation.has_receipt_custody;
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

let pending_host_runs t profile =
  Option.value_map
    (Borrowed_runtimes.current t.runtimes profile)
    ~default:[]
    ~f:(fun host ->
      Pool.filter_map
        t.pool
        ~origin:(Borrowed_host.origin host)
        ~principal:(principal host)
        ~f:(fun reference owner ->
          match
            Desktop_host_run_request.pending
              (Conversation.session owner)
              ~reference
              ~on_admission:(Conversation.remember_run owner)
          with
          | [] -> None
          | requests -> Some requests)
      |> List.concat)
;;

let owns_host_run t profile request =
  Option.exists
    (find_profile_owner t profile (Desktop_host_run_request.reference request))
    ~f:(fun owner ->
      phys_equal (Conversation.session owner) (Desktop_host_run_request.session request))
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

let unavailable_for_reclaim owned = Conversation.blocks_reclaim owned ~preserve_mount:true

let pending_create t host =
  Receipts.find t.pending_creates ~origin:(Borrowed_host.origin host)
;;

let owner_pressure =
  P.Error.invalid_request
    "OChat has reached its limit for open or retained conversations."
;;

let preflight t host ~reference =
  let origin = Borrowed_host.origin host in
  let principal = principal host in
  if Option.is_none reference && Option.is_some (pending_create t host)
  then Ok ()
  else if not (Desktop_drafts.can_open t.drafts ~origin ~principal ~reference)
  then
    Error
      (P.Error.invalid_request
         "Draft storage is full. Open a conversation and send or clear an unsent draft.")
  else if
    Option.exists reference ~f:(fun reference ->
      Option.is_some (find_owner t host reference))
    || Pool.can_reserve t.pool ~is_busy:unavailable_for_reclaim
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

let close_uninstalled t opened =
  match opened.custody with
  | Created _ | Retained _ -> ()
  | Fresh slot ->
    Option.iter slot ~f:(Pool.release t.pool);
    Desktop_session.close opened.session
;;

let reserve_for_open t host ~reference ~open_ =
  match
    Pool.reserve
      t.pool
      ~origin:(Borrowed_host.origin host)
      ~principal:(principal host)
      ~reference
      ~is_busy:unavailable_for_reclaim
  with
  | Full -> Error owner_pressure
  | Place { slot; reclaim } ->
    let transferred = ref false in
    let transfer () = transferred := true in
    Exn.protect
      ~finally:(fun () -> if not !transferred then Pool.release t.pool slot)
      ~f:(fun () ->
        Option.iter reclaim ~f:(fun owned -> close t (Conversation.session owned));
        open_ slot ~transfer)
;;

let same_lifecycle left right =
  let module Expected = P.Session_lifecycle.Expected in
  P.Session_ref.equal (Expected.reference left) (Expected.reference right)
  && Int.equal (Expected.generation left) (Expected.generation right)
  && P.Session_lifecycle.Revision.equal
       (Expected.lifecycle_revision left)
       (Expected.lifecycle_revision right)
;;

let same_incarnation old fresh =
  let observed session =
    Controller.observed_incarnation (Desktop_session.controller session)
  in
  match observed old, observed fresh with
  | Some left, Some right -> same_lifecycle left right
  | _ -> false
;;

let interrupted () =
  P.Error.create
    Interrupted
    ~message:"The originating Library selection is no longer active."
    ~retryable:false
    ()
;;

let clear_creation t host pending =
  if Option.exists (pending_create t host) ~f:(phys_equal pending)
  then (
    Receipts.remove t.pending_creates ~origin:(Borrowed_host.origin host);
    Pool.release t.pool pending.slot)
;;

let install_fresh
      t
      host
      (opened : opened)
      ~creation
      ~slot
      ~changed
      ~describe_error
      ~before_renew
  =
  let origin = Borrowed_host.origin host in
  let principal = principal host in
  let fresh = opened.session in
  let reject failure =
    if Option.is_none creation then close t fresh;
    Error failure
  in
  let install slot =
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
    match Pool.commit t.pool slot opened.reference owned with
    | Ok () -> Ok owned
    | Error _ -> reject (interrupted ())
  in
  if not (Borrowed_host.current host)
  then reject (interrupted ())
  else (
    match find_owner t host opened.reference with
    | None ->
      (match slot with
       | Some slot -> install slot
       | None -> reject (interrupted ()))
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
      else if Option.is_some creation && not same
      then reject (interrupted ())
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
        | Error failure -> reject failure
        | Ok () ->
          before_renew owned;
          let previous = Conversation.renew owned fresh in
          ignore (Pool.touch t.pool ~origin ~principal opened.reference owned : bool);
          close t previous;
          Ok owned))
;;

let install t host opened ~changed ~describe_error ~before_renew =
  let install ~creation ~slot =
    install_fresh t host opened ~creation ~slot ~changed ~describe_error ~before_renew
  in
  match opened.custody with
  | Fresh slot ->
    Exn.protect
      ~f:(fun () -> install ~creation:None ~slot)
      ~finally:(fun () -> Option.iter slot ~f:(Pool.release t.pool))
  | Created slot ->
    (match pending_create t host with
     | Some pending when phys_equal pending.slot slot ->
       let%map.Result owned = install ~creation:(Some pending) ~slot:(Some slot) in
       clear_creation t host pending;
       owned
     | Some _ | None -> Error (interrupted ()))
  | Retained owned ->
    if
      Borrowed_host.current host
      && phys_equal opened.session (Conversation.session owned)
      && Option.exists (find_owner t host opened.reference) ~f:(phys_equal owned)
    then Ok owned
    else Error (P.Error.invalid_request "Select this session again in Library.")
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

let has_pending_creation t ~profile =
  Option.exists (Borrowed_runtimes.current t.runtimes profile) ~f:(fun host ->
    Option.is_some (pending_create t host))
;;

let has_creation_custody t = Receipts.has_custody t.pending_creates

let created slot ({ session; reference; agent; workspace } : Creation.recovered) =
  { session; reference; agent; workspace; custody = Created slot }
;;

let original_attachment_unconfirmed () =
  P.Error.invalid_request "The host could not confirm the original attachment."
;;

let finish_creation t host pending (recovered : Creation.recovered) ~still_selected =
  let opened = created pending.slot recovered in
  if Option.is_some (Desktop_session.current recovered.session)
  then Ok opened
  else
    let open Result.Let_syntax in
    let controller = Desktop_session.controller recovered.session in
    let binding = Desktop_session.binding recovered.session in
    let can_dispatch () =
      admission
        (fun () ->
           still_selected ()
           && Option.exists (pending_create t host) ~f:(phys_equal pending))
        ()
    in
    let%bind () = can_dispatch () in
    let%bind () =
      let original =
        Option.bind (Desktop_session.state recovered.session) ~f:(fun state ->
          List.find (Controller.State.pending state) ~f:Controller.Pending.is_attachment)
      in
      match original with
      | None -> Ok ()
      | Some original ->
        let%bind request = Controller.reconcile controller ~binding original in
        let reply = Controller.Request.await request ~for_binding:binding in
        if not (Controller.Request.is_current request ~for_binding:binding)
        then Error (interrupted ())
        else (
          match reply with
          | Some (Ok (Committed (Attached_session id)))
            when P.Id.Session.equal id (P.Session_ref.session_id recovered.reference) ->
            Ok ()
          | Some (Ok (Failed _)) -> Ok ()
          | Some (Error error) -> Error error
          | Some (Ok _) | None -> Error (original_attachment_unconfirmed ()))
    in
    let%bind request = Controller.retry_attachment ~can_dispatch controller ~binding in
    match Controller.Request.await request ~for_binding:binding with
    | Some (Accepted ()) when Controller.Request.is_current request ~for_binding:binding
      -> Ok opened
    | Some (Rejected failure) -> Error failure
    | Some (Accepted () | Uncertain _) | None ->
      Error (original_attachment_unconfirmed ())
;;

let check_creation t host pending ~still_selected ~on_creation_changed =
  let current () = Option.exists (pending_create t host) ~f:(phys_equal pending) in
  let finish recovered =
    pending.outcome <- Committed recovered;
    let result = finish_creation t host pending recovered ~still_selected in
    let controller = Desktop_session.controller recovered.session in
    match result, Controller.creation_requires_selection controller with
    | Error _, Some failure when current () ->
      clear_creation t host pending;
      close t recovered.session;
      on_creation_changed ();
      Error failure
    | _ -> result
  in
  match pending.outcome with
  | Committed recovered -> finish recovered
  | Checking original ->
    let receipt, still_current = Creation.check original in
    if not (current ())
    then Error (interrupted ())
    else (
      match receipt with
      | Creation.Created recovered when still_current () -> finish recovered
      | Failed failure ->
        clear_creation t host pending;
        Error failure
      | Created _ -> Error (interrupted ())
      | Unknown failure -> Error failure)
;;

let check_current_creation t profile ~still_selected ~on_creation_changed =
  with_profile t profile ~still_selected ~f:(fun host ->
    let%bind.Result () = admission still_selected () in
    match pending_create t host with
    | Some pending -> check_creation t host pending ~still_selected ~on_creation_changed
    | None ->
      Error (P.Error.invalid_request "There is no original creation on this pairing."))
;;

let open_choice
      ?(on_creation_changed = Fn.ignore)
      t
      host
      ~still_selected
      ~selection
      ~reference
      ~agent
      ~workspace
  =
  let origin = Borrowed_host.origin host in
  let open Result.Let_syntax in
  let%bind () = admission still_selected () in
  let create_selection = Create_selection.of_selection selection in
  let pending = Option.bind create_selection ~f:(fun _ -> pending_create t host) in
  match pending with
  | Some pending
    when Option.exists create_selection ~f:(Create_selection.equal pending.selection) ->
    check_creation t host pending ~still_selected ~on_creation_changed
  | Some _ ->
    Error
      (P.Error.invalid_request
         "Check the original creation with its selected definition, workspace and name \
          before changing the request.")
  | None ->
    let open_session () =
      Creation.select
        (Borrowed_host.runtime host)
        ~clock:(Eio.Stdenv.clock t.clock)
        ~selection
        ~mode:Read_write
        ~can_dispatch:(admission still_selected)
        ()
    in
    let labels session =
      match Controller.borrowed_labels (Desktop_session.controller session) with
      | None -> agent, workspace
      | Some labels ->
        ( Option.value labels.agent ~default:agent
        , Option.value labels.workspace ~default:workspace )
    in
    (match create_selection with
     | None ->
       let attach slot =
         match open_session () with
         | Error _ as failure -> failure
         | Ok (Selected (session, reference)) ->
           let agent, workspace = labels session in
           Ok { session; reference; agent; workspace; custody = Fresh slot }
         | Ok (Pending (session, _)) ->
           close t session;
           Error (original_attachment_unconfirmed ())
       in
       (match reference with
        | Some reference when Option.is_some (find_owner t host reference) -> attach None
        | _ ->
          reserve_for_open t host ~reference ~open_:(fun slot ~transfer ->
            let%map opened = attach (Some slot) in
            transfer ();
            opened))
     | Some _ when not (Borrowed_host.current host) -> Error (interrupted ())
     | Some selection ->
       (match
          Receipts.reserve t.pending_creates ~origin ~current:(fun () ->
            Borrowed_host.current host)
        with
        | None ->
          Error
            (P.Error.invalid_request
               "Check existing unconfirmed creation requests before creating another \
                session.")
        | Some receipt ->
          Exn.protect
            ~finally:(fun () -> Receipts.release t.pending_creates receipt)
            ~f:(fun () ->
              reserve_for_open t host ~reference:None ~open_:(fun slot ~transfer ->
                let keep session outcome =
                  if
                    Receipts.retain t.pending_creates receipt { selection; slot; outcome }
                  then (
                    transfer ();
                    Ok ())
                  else (
                    close t session;
                    Error (interrupted ()))
                in
                match open_session () with
                | Error _ as failure -> failure
                | Ok (Selected (session, reference)) ->
                  let controller = Desktop_session.controller session in
                  (match Controller.creation_requires_selection controller with
                   | Some failure ->
                     close t session;
                     on_creation_changed ();
                     Error failure
                   | None ->
                     let agent, workspace = labels session in
                     let recovered : Creation.recovered =
                       { session; reference; agent; workspace }
                     in
                     let%map () = keep session (Committed recovered) in
                     created slot recovered)
                | Ok (Pending (session, pending)) ->
                  let original = Creation.original session pending ~agent ~workspace in
                  let%bind () = keep session (Checking original) in
                  Error
                    (P.Error.create
                       Interrupted
                       ~message:
                         "Creation outcome unknown. Check the original receipt before \
                          trying again."
                       ~retryable:true
                       ())))))
;;

let ready_or_pending t opened =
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
      close_uninstalled t opened;
      Error failure))
;;

let retire_stale_writer owned ~still_selected =
  let open Result.Let_syntax in
  if Conversation.blocks_reclaim owned ~preserve_mount:false
  then
    Error
      (P.Error.create
         Conflict
         ~message:"Check work and original receipts before reopening this conversation."
         ~retryable:true
         ())
  else (
    let session = Conversation.session owned in
    let binding = Desktop_session.binding session in
    let%bind selected =
      Controller.Selected.acquire_current
        (Desktop_session.controller session)
        ~binding
        ~still_selected
    in
    let%bind request = Controller.Selected.detach selected ~receipt_binding:binding in
    match Controller.Selected.await_detach request ~for_binding:binding with
    | Some (Accepted ()) -> admission still_selected ()
    | Some (Rejected error) -> Error error
    | Some (Uncertain _) | None ->
      Error
        (P.Error.create
           Interrupted
           ~message:
             "Check the original detach receipt before reopening this conversation."
           ~retryable:true
           ()))
;;

let try_retain_writer t host expected ~require_writer ~still_selected ~agent ~workspace =
  let reference = P.Session_lifecycle.Expected.reference expected in
  let open Result.Let_syntax in
  match find_owner t host reference with
  | None -> Ok None
  | Some owned ->
    let session = Conversation.session owned in
    let controller = Desktop_session.controller session in
    (match
       Desktop_session.current session, Controller.observed_incarnation controller
     with
     | Some (_, Read_write), Some observed when same_lifecycle observed expected ->
       let still_selected () =
         still_selected ()
         && phys_equal session (Conversation.session owned)
         && Option.exists (find_owner t host reference) ~f:(phys_equal owned)
       in
       let binding = Desktop_session.binding session in
       let%bind request =
         Controller.verify_writer_reselection
           controller
           ~binding
           ~expected
           ~require_writer
           ~still_selected
       in
       let verified = Controller.Request.await request ~for_binding:binding in
       let%bind () = admission still_selected () in
       (match verified with
        | Some (Ok Reuse_writer) ->
          Ok (Some { session; reference; agent; workspace; custody = Retained owned })
        | Some (Ok Reattach_writer) ->
          let%map () = retire_stale_writer owned ~still_selected in
          None
        | None when Conversation.needs_reopen owned -> Ok None
        | Some (Error failure) -> Error failure
        | None -> Error (interrupted ()))
     | _ -> Ok None)
;;

let select ?(require_writer = false) ?on_creation_changed t host target ~still_selected =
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
  let reference = Borrowed_target.reference target in
  match selection with
  | Attach_verified expected | Attach_verified_writer expected ->
    let%bind.Result retained =
      try_retain_writer t host expected ~require_writer ~still_selected ~agent ~workspace
    in
    (match retained with
     | Some opened -> Ok opened
     | None ->
       let%bind.Result opened =
         open_choice t host ~still_selected ~selection ~reference ~agent ~workspace
       in
       ready_or_pending t opened)
  | _ ->
    open_choice
      ?on_creation_changed
      t
      host
      ~still_selected
      ~selection
      ~reference
      ~agent
      ~workspace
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
        ~reference:(Some (P.Session_lifecycle.Expected.reference expected))
        ~agent
        ~workspace
    in
    ready_or_pending t opened
  in
  if still_selected ()
  then
    Result.iter_error
      result
      ~f:(Controller.reject_verified_reconnect (Desktop_session.controller previous));
  result
;;
