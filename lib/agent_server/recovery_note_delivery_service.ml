open! Core
module A = Agent_session
module P = Agent_protocol
module W = P.Recovery_note_delivery_control
module Expected = P.Session_lifecycle.Expected
module Actor = A.Session_actor.Recovery_note_shares
module S = Agent_store.Session_store
module Inbox = Agent_store.Recovery_note_inbox
module Share = A.Recovery_note_share
module Archive = Agent_store.Session_archive_record

type 'a checked = ('a * (unit -> (unit, P.Error.t) result), P.Error.t) result

let denial () = Share.unavailable ()
let unavailable () = Error (denial ())
let check condition = if condition then Ok () else unavailable ()
let wrap result = Result.map_error result ~f:(fun _ -> denial ())

type t =
  { env : Eio_unix.Stdenv.base
  ; store : S.t
  ; registry : Session_registry.t
  ; now : unit -> P.Timestamp.t
  ; recover_target : Session_registry.recovery_loader
  ; read_indexed :
      Agent_store.Session_index.Entry.t -> (A.Session_state.t, P.Error.t) result
  ; check_registered_owner :
      Session_registry.entry
      -> session:P.Session_ref.t
      -> unit
      -> (unit, P.Error.t) result
  ; gate : Eio.Mutex.t
  }

let create
      ~env
      ~store
      ~registry
      ~now
      ~recover_target
      ~read_indexed
      ~check_registered_owner
  =
  { env
  ; store
  ; registry
  ; now
  ; recover_target
  ; read_indexed
  ; check_registered_owner
  ; gate = Eio.Mutex.create ()
  }
;;

let session t (entry : Session_registry.entry) =
  let%map.Result handle = Result.of_option entry.store_handle ~error:(denial ()) in
  P.Session_ref.create
    ~server_id:(S.server_id t.store)
    ~session_id:(S.Handle.session_id handle)
;;

let check_owner t = t.check_registered_owner

let check_management t ~source:(entry : Session_registry.entry) ~access =
  let%bind.Result session = session t entry in
  Actor.check_management_now
    entry.actor
    ~access
    ~check_owner:(check_owner t entry ~session)
;;

let with_target t ~source ~principal ~current ~recipient ?expected ?incarnation f =
  let open Result.Let_syntax in
  let%bind () =
    check
      (current ()
       && P.Id.Server.equal (P.Session_ref.server_id recipient) (S.server_id t.store)
       && not (P.Session_ref.equal source recipient))
  in
  let session_id = P.Session_ref.session_id recipient in
  let check_session (summary : P.Session.t) =
    check
      (current ()
       && P.Id.Session.equal summary.id session_id
       && Authorization.session_visible_to principal summary
       && Option.for_all expected ~f:(fun expected ->
         Int.equal summary.generation (Expected.generation expected)
         && Int64.(summary.revision >= Expected.session_revision expected)))
  in
  let check_lifecycle ~archived ~revision =
    check
      ((not archived)
       && Option.for_all expected ~f:(fun expected ->
         Int64.equal
           (Archive.Revision.to_int64 revision)
           (P.Session_lifecycle.Revision.to_int64 (Expected.lifecycle_revision expected)))
      )
  in
  let check_indexed (entry : Agent_store.Session_index.Entry.t) =
    let%bind () = check_session entry.session in
    check_lifecycle ~archived:entry.archived ~revision:entry.lifecycle_revision
  in
  let check_handle handle =
    let%bind observation = S.read_lifecycle t.store handle |> wrap in
    let lifecycle = S.Lifecycle.Observation.value observation in
    check_lifecycle
      ~archived:(not (Archive.Status.equal (Archive.status lifecycle) Active))
      ~revision:(Archive.revision lifecycle)
  in
  let check_incarnation (state : A.Session_state.t) =
    match incarnation with
    | None -> Ok ()
    | Some expected ->
      let%bind ledger = Result.of_option state.recovery_note_shares ~error:(denial ()) in
      let%bind actual = Share.incarnation ledger ~generation:state.identity.generation in
      check (Share.Incarnation.equal expected actual)
  in
  let before_recovery handle ~read_state =
    let%bind () = check_handle handle in
    let%bind state = read_state () in
    let%bind () = check_session (A.Session_state.summary state) in
    check_incarnation state
  in
  Session_registry.with_observed_attach
    ~recover:t.recover_target
    t.registry
    session_id
    ~check_indexed
    ~before_recovery
    (fun (entry : Session_registry.entry) ->
       let authorize () =
         let%bind () = check (current ()) in
         check_owner t entry ~session:recipient ()
       in
       let%bind handle = Result.of_option entry.store_handle ~error:(denial ()) in
       let%bind () = check_handle handle in
       let%bind state = A.Session_actor.state entry.actor in
       let%bind () = check_session (A.Session_state.summary state) in
       let%bind () = check_incarnation state in
       let%bind () = authorize () in
       Ok (f entry handle authorize))
  |> wrap
  |> Result.join
;;

let observe t ~source ~access ~principal ~current expected =
  let open Result.Let_syntax in
  let%bind source_ref = session t source in
  let%bind () = check_management t ~source ~access in
  let recipient = Expected.reference expected in
  let%bind target =
    with_target
      t
      ~source:source_ref
      ~principal
      ~current
      ~recipient
      ~expected
      (fun entry _ authorize -> Actor.establish_target entry.actor ~check_owner:authorize)
    |> wrap
  in
  let%map value =
    W.Recipient.of_json (Share.Incarnation.to_json (Actor.target_incarnation target))
  in
  value, fun () -> Actor.check_target target
;;

let with_participant t reference ~loaded ~indexed =
  let open Result.Let_syntax in
  let id = P.Session_ref.session_id reference in
  match Session_registry.find t.registry id with
  | Some entry -> loaded entry.actor ~check_owner:(check_owner t entry ~session:reference)
  | None ->
    let%bind state, current =
      Session_registry.read_indexed_checked t.registry id ~f:(fun entry ->
        let conflict message = P.Error.create Conflict ~message ~retryable:true () in
        let%bind () =
          if Agent_store.Session_archive_record.Admission.equal entry.admission Automatic
          then Ok ()
          else
            Error
              (P.Error.create Invalid_state
                 ~message:"indexed observation is ineligible"
                 ~retryable:false
                 ())
        in
        let%bind state =
          Result.map_error (t.read_indexed entry) ~f:(fun _ ->
            conflict "indexed observation could not be read")
        in
        if
          P.Id.Session.equal state.identity.session_id id
          && Int.equal state.identity.generation entry.session.generation
        then Ok state
        else Error (conflict "indexed observation is unavailable"))
    in
    let ledger = state.recovery_note_shares in
    let%bind () =
      check
        (Option.for_all ledger ~f:(fun ledger ->
           P.Session_ref.equal (Share.owner ledger) reference))
    in
    indexed ~state ~ledger ~current
;;

let discard_route t ~recipient row =
  let source = Share.Reference.source row.W.Received.reference in
  match
    with_participant
      t
      source
      ~loaded:(fun actor ~check_owner ->
        Actor.retains_delivery actor ~check_owner ~recipient row)
      ~indexed:(fun ~state ~ledger ~current ->
        let%map.Result () = current () in
        Option.exists ledger ~f:(fun ledger ->
          Share.retains_delivery
            ledger
            ~source_generation:state.identity.generation
            ~catalog:state.recovery_notes
            ~recipient
            row))
  with
  | Ok false | Error { code = Session_not_found; _ } -> true
  | Ok true | Error _ -> false
;;

let deliver
      t
      ~(source : Session_registry.entry)
      ~access
      ~principal
      ~current
      ~recipient
      ~key
      request
  =
  let open Result.Let_syntax in
  let%bind source_ref = session t source in
  let%bind incarnation = Share.Incarnation.of_json (W.Recipient.to_json recipient) in
  let%bind () = check_management t ~source ~access in
  Eio.Mutex.use_ro t.gate (fun () ->
    with_target
      t
      ~source:source_ref
      ~principal
      ~current
      ~recipient:(W.Recipient.session recipient)
      ~incarnation
      (fun target_entry handle authorize ->
         let%bind target =
           Actor.current_target target_entry.actor ~check_owner:authorize
         in
         let%bind () =
           check (Share.Incarnation.equal incarnation (Actor.target_incarnation target))
         in
         let prepare receipt =
           let%bind () = Actor.check_target target in
           let row =
             W.Received.
               { reference = Share.Receipt.reference receipt
               ; expires_at = request.Share.expires_at
               }
           in
           let%bind outcome =
             S.with_recovery_assets t.store ~handle ~f:(fun ~env ->
               Ok
                 (Inbox.stage
                    ~env
                    ~directory:(S.Handle.directory handle)
                    ~recipient
                    ~now:(t.now ())
                    ~discard:(discard_route t ~recipient:incarnation)
                    row))
             |> wrap
           in
           outcome
         in
         (* Keep ordering of durable stages and canonical decisions even when
           the caller disconnects while the source actor is processing. *)
         Eio.Cancel.protect (fun () ->
           let%map receipt =
             Actor.deliver
               source.actor
               ~access
               ~check_owner:(check_owner t source ~session:source_ref)
               ~target
               ~key
               ~prepare
               request
           in
           receipt, fun () -> Actor.check_target target)))
;;

let issued t ~(source : Session_registry.entry) ~access =
  let open Result.Let_syntax in
  let%bind source_ref = session t source in
  let source_rows () =
    Actor.issued
      source.actor
      ~access
      ~check_owner:(check_owner t source ~session:source_ref)
  in
  let%bind original = source_rows () in
  let rows, checks =
    List.map original ~f:(fun (recipient, row) ->
      match row.W.Issued.status with
      | Expired | Revoked | Unavailable -> row, None
      | Shared ->
        let check_target actor ~check_owner =
          let verify () =
            let%bind actual = Actor.incarnation actor ~check_owner in
            check (Share.Incarnation.equal actual recipient)
          in
          let%map () = verify () in
          verify
        in
        let check_indexed ~state ~ledger ~current =
          let%bind ledger = Result.of_option ledger ~error:(denial ()) in
          let%bind actual =
            Share.incarnation ledger ~generation:state.A.Session_state.identity.generation
          in
          let%bind () = check (Share.Incarnation.equal actual recipient) in
          let%map () = current () in
          current
        in
        (match
           with_participant
             t
             (Share.Incarnation.session recipient)
             ~loaded:check_target
             ~indexed:check_indexed
         with
         | Ok verify -> row, Some verify
         | Error _ -> { row with status = Unavailable }, None))
    |> List.unzip
  in
  let equal_row (first, row) (second, other) =
    Share.Incarnation.equal first second && W.Issued.equal row other
  in
  let current () =
    let%bind latest = source_rows () in
    let%bind () = check (List.equal equal_row original latest) in
    List.filter_opt checks |> List.fold_result ~init:() ~f:(fun () verify -> verify ())
  in
  let%map () = current () in
  rows, current
;;

let listing_incomplete () =
  P.Error.create
    Persistence_error
    ~message:"private recovery notes could not be verified"
    ~retryable:true
    ()
;;

let with_listing_budget t f =
  (* This deadline covers one complete scan, including inbox and cold sources. *)
  match Eio.Time.with_timeout (Eio.Stdenv.clock t.env) 2. (fun () -> Ok (f ())) with
  | Ok result -> result
  | Error `Timeout -> Error (listing_incomplete ())
;;

let issued t ~source ~access = with_listing_budget t (fun () -> issued t ~source ~access)

let check_received_row t reader row =
  let open Result.Let_syntax in
  let qualify actor ~check_owner =
    let present () = Actor.delivered_now actor ~check_owner ~reader row in
    let%map active = present () in
    Option.some_if active (row, fun () -> Result.bind (present ()) ~f:check)
  in
  let qualify_indexed ~state ~ledger ~current =
    let observed_at = t.now () in
    let active =
      Option.exists ledger ~f:(fun ledger ->
        Share.delivered
          ledger
          ~source_generation:state.A.Session_state.identity.generation
          ~catalog:state.recovery_notes
          ~recipient:(Actor.reader_incarnation reader)
          ~now:observed_at
          row)
    in
    let%map () = current () in
    Option.some_if
      active
      ( row
      , fun () ->
          let%bind () = current () in
          let now = t.now () in
          check
            (P.Timestamp.compare now observed_at >= 0
             && P.Timestamp.compare now row.expires_at < 0) )
  in
  let source = Share.Reference.source row.W.Received.reference in
  match with_participant t source ~loaded:qualify ~indexed:qualify_indexed with
  | Ok _ as result -> result
  | Error { code = Session_not_found | Invalid_state; _ } -> Ok None
  | Error _ -> Error (listing_incomplete ())
;;

let received t ~(recipient : Session_registry.entry) ~access =
  with_listing_budget t (fun () ->
    let open Result.Let_syntax in
    let%bind recipient_ref = session t recipient in
    let owner = check_owner t recipient ~session:recipient_ref in
    let%bind reader = Actor.recipient_reader recipient.actor ~access ~check_owner:owner in
    match reader with
    | None ->
      Ok ([], fun () -> Actor.check_recipient recipient.actor ~access ~check_owner:owner)
    | Some reader ->
      let%bind incarnation =
        W.Recipient.of_json (Share.Incarnation.to_json (Actor.reader_incarnation reader))
      in
      let%bind handle = Result.of_option recipient.store_handle ~error:(denial ()) in
      let%bind rows =
        S.with_recovery_assets t.store ~handle ~f:(fun ~env ->
          Inbox.list
            ~env
            ~directory:(S.Handle.directory handle)
            ~recipient:incarnation
            ~now:(t.now ()))
        |> Result.map_error ~f:(fun _ -> listing_incomplete ())
      in
      let%bind checks =
        List.fold_result rows ~init:[] ~f:(fun checks row ->
          match%map check_received_row t reader row with
          | Some verified -> verified :: checks
          | None -> checks)
      in
      let checks = List.rev checks in
      let current () =
        let%bind () = Actor.check_reader reader in
        List.fold_result checks ~init:() ~f:(fun () (_, verify) -> verify ())
        |> Result.map_error ~f:(fun _ -> listing_incomplete ())
      in
      let%map () = current () in
      List.map checks ~f:fst, current)
;;
