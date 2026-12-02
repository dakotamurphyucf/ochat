open! Core
module P = Agent_protocol
module Creation = Desktop_setup.Creation
module Pool = Desktop_session_pool
module Origin = Pool.Origin
module Conversation = Desktop_conversation
module Controller = Desktop_session.Controller

type destination =
  { host : Borrowed_host.t
  ; reference : P.Session_ref.t
  }

type opened =
  { session : Desktop_session.t
  ; reference : P.Session_ref.t
  ; agent : string
  ; workspace : string
  }

type t =
  { clock : Eio_unix.Stdenv.base
  ; scope : Gpuio_eio.Scope.t
  ; pool : Conversation.owned Pool.t
  ; drafts : Desktop_drafts.t
  ; runtimes : Borrowed_runtimes.t
  ; mutable destinations : destination list
  ; mutable pending_creates : (Origin.t * Creation.t) list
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

let watch t ~revoked ~confirmed ~unavailable =
  let revoke host =
    Pool.retire_origin
      t.pool
      ~origin:(Borrowed_host.origin host)
      ~retain:Conversation.has_receipt_custody;
    revoked host
  in
  Borrowed_runtimes.watch t.runtimes ~revoked:revoke ~confirmed ~unavailable
;;

let find t reference =
  List.find t.destinations ~f:(fun destination ->
    P.Session_ref.equal destination.reference reference)
;;

let remember t (destination : destination) =
  let rest =
    List.filter t.destinations ~f:(fun item ->
      not (P.Session_ref.equal item.reference destination.reference))
  in
  t.destinations <- List.take (destination :: rest) Desktop_drafts.capacity
;;

let is_current t (destination : destination) =
  Option.exists (find t destination.reference) ~f:(fun stored ->
    phys_equal stored.host destination.host)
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
  @ [ P.History_budget.feature; P.Session_lifecycle.Observed_attach.feature ]
;;

let with_selection t target ~still_selected ~f =
  let open Result.Let_syntax in
  let%bind host =
    Borrowed_runtimes.open_
      t.runtimes
      (Borrowed_target.profile target)
      ~features
      ~still_selecting:still_selected
  in
  let%map opened = f host in
  host, opened
;;

let check_creation t origin original =
  let receipt, still_current = Creation.check original in
  let clear () =
    t.pending_creates
    <- List.filter t.pending_creates ~f:(fun (key, _) -> not (Origin.equal key origin))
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

let open_choice t host ~still_selected ~selection ~agent ~workspace ~creating =
  let origin = Borrowed_host.origin host in
  let open Result.Let_syntax in
  let%bind () = admission still_selected () in
  let pending =
    Option.some_if
      creating
      (List.find_map t.pending_creates ~f:(fun (key, original) ->
         Option.some_if (Origin.equal origin key) original))
    |> Option.join
  in
  match pending with
  | Some original -> check_creation t origin original
  | None when creating && List.length t.pending_creates >= Desktop_drafts.capacity ->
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
     | Ok (Selected (session, reference)) -> Ok { session; reference; agent; workspace }
     | Ok (Pending (session, pending)) ->
       t.pending_creates
       <- (origin, Creation.original session pending ~agent ~workspace)
          :: t.pending_creates;
       Error
         (P.Error.create
            Interrupted
            ~message:
              "Creation outcome unknown. Check the original receipt before trying again."
            ~retryable:true
            ()))
;;

let select t host target ~still_selected =
  let%bind.Result { Borrowed_target.selection; agent; workspace } =
    Borrowed_target.choice target
  in
  let creating = Option.is_none (Borrowed_target.reference target) in
  let%bind.Result opened =
    open_choice t host ~still_selected ~selection ~agent ~workspace ~creating
  in
  if creating || Option.is_some (Desktop_session.current opened.session)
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

let reopen t (destination : destination) ~expected ~agent ~workspace ~still_selected =
  open_choice
    t
    destination.host
    ~still_selected
    ~selection:(Attach_verified expected)
    ~agent
    ~workspace
    ~creating:false
;;
