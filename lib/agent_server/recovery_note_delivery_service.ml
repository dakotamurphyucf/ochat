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
  { store : S.t
  ; registry : Session_registry.t
  ; now : unit -> P.Timestamp.t
  ; check_registered_owner :
      Session_registry.entry
      -> session:P.Session_ref.t
      -> unit
      -> (unit, P.Error.t) result
  ; gate : Eio.Mutex.t
  }

let create ~store ~registry ~now ~check_registered_owner =
  { store; registry; now; check_registered_owner; gate = Eio.Mutex.create () }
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

let check_source t reference ~f =
  let check (entry : Session_registry.entry) =
    f entry.actor ~check_owner:(check_owner t entry ~session:reference)
  in
  let id = P.Session_ref.session_id reference in
  match Session_registry.find t.registry id with
  | Some entry -> check entry
  | None -> Session_registry.with_loaded_read ~wait:false t.registry id check
;;

let discard_route t ~recipient row =
  let source = Share.Reference.source row.W.Received.reference in
  match
    check_source t source ~f:(fun actor ~check_owner ->
      Actor.retains_delivery actor ~check_owner ~recipient row)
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
        (match check_source t (Share.Incarnation.session recipient) ~f:check_target with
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

let received t ~(recipient : Session_registry.entry) ~access =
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
      |> wrap
    in
    let checks =
      List.filter_map rows ~f:(fun row ->
        let source = Share.Reference.source row.W.Received.reference in
        let qualify actor ~check_owner =
          let current () =
            let%bind present = Actor.delivered_now actor ~check_owner ~reader row in
            check present
          in
          let%map () = current () in
          row, current
        in
        check_source t source ~f:qualify |> Result.ok)
    in
    let current () =
      let%bind () = Actor.check_reader reader in
      List.fold_result checks ~init:() ~f:(fun () (_, check) -> check ())
    in
    let%map () = current () in
    List.map checks ~f:fst, current
;;
