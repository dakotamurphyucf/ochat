open! Core
module P = Agent_protocol
module Runtime = Ochat_desktop_session.Session_runtime
module Authority = Library_service.Scope
module Conversation = Desktop_conversation
module Pool = Desktop_session_pool
module Borrowed = Borrowed_conversations
module Creation = Desktop_setup.Creation
module Lifecycle = P.Session_lifecycle

type t =
  { scope : Gpuio_eio.Scope.t
  ; clock : Eio_unix.Stdenv.base
  ; local : unit -> Local_host.t option
  ; borrowed : Borrowed.t
  ; pool : Conversation.owned Pool.t
  ; drafts : Desktop_drafts.t
  ; before_renew : Conversation.owned -> unit
  ; changed : unit -> unit
  ; mutable admitting : bool
  }

let create ~scope ~clock ~local ~borrowed ~pool ~drafts ~before_renew ~changed =
  { scope
  ; clock
  ; local
  ; borrowed
  ; pool
  ; drafts
  ; before_renew
  ; changed
  ; admitting = false
  }
;;

let local t (identity : Authority.identity) =
  Option.filter (t.local ()) ~f:(fun host ->
    let authority = Runtime.authority (Local_host.runtime host) in
    let principal = Runtime.Authority.principal authority in
    P.Id.Server.equal identity.server_id (Runtime.Authority.server_id authority)
    && P.Id.Principal.equal identity.principal_id principal.id
    && String.equal identity.authentication_kind principal.authentication_kind)
;;

let local_owner t host reference =
  Pool.find
    t.pool
    ~origin:Pool.Origin.embedded
    ~principal:(Local_host.principal host)
    reference
;;

let owner t (identity : Authority.identity) reference =
  match identity.approval with
  | Embedded ->
    Option.bind (local t identity) ~f:(fun host -> local_owner t host reference)
  | Named profile -> Borrowed.find_profile_owner t.borrowed profile reference
;;

let find t identity reference =
  Option.map (owner t identity reference) ~f:Conversation.session
;;

let remove_committed t (identity : Authority.identity) expected ~writer =
  let reference = Lifecycle.Expected.reference expected in
  let original_generation = Lifecycle.Expected.generation expected in
  let principal = identity.principal_id in
  let matches_original owned =
    let session = Conversation.session owned in
    Option.exists writer ~f:(phys_equal session)
    || Desktop_session.controller session
       |> Desktop_session.Controller.observed_incarnation
       |> Option.exists ~f:(fun observed ->
         Int.equal original_generation (Lifecycle.Expected.generation observed))
  in
  if Option.for_all (owner t identity reference) ~f:matches_original
  then (
    let origin =
      match identity.approval with
      | Embedded -> Option.map (local t identity) ~f:(fun _ -> Pool.Origin.embedded)
      | Named profile -> Borrowed.forget_removed t.borrowed profile expected
    in
    Option.iter origin ~f:(fun origin ->
      Desktop_drafts.forget t.drafts ~origin ~principal reference;
      Option.iter (Pool.take t.pool ~origin ~principal reference) ~f:(fun owned ->
        t.before_renew owned;
        match
          Gpuio_eio.Scope.start
            t.scope
            ~f:(fun () -> Conversation.close owned)
            ~on_result:(fun _ -> Bonsai.Effect.Ignore)
        with
        | Ok _ | Error _ -> ())))
;;

let is_current_writer session ~generation =
  match Desktop_session.current session with
  | Some (current, (P.Session.Owner_read_write | Read_write)) ->
    Int.equal current.generation generation
  | Some (_, Read_only) | None -> false
;;

let busy owned = Conversation.blocks_reclaim owned ~preserve_mount:false
let unavailable_for_reclaim owned = Conversation.blocks_reclaim owned ~preserve_mount:true
let failure message = P.Error.create Conflict ~message ~retryable:true ()

let pressure () =
  failure "Other attached sessions still have work or original receipts to check."
;;

let describe_error (error : P.Error.t) = error.message

let install_local t host reference ~slot ~generation ~agent ~workspace session =
  let principal = Local_host.principal host in
  let origin = Pool.Origin.embedded in
  let rejected error =
    Desktop_session.close session;
    Error error
  in
  match local_owner t host reference with
  | Some owned when is_current_writer (Conversation.session owned) ~generation ->
    Desktop_session.close session;
    Ok (Conversation.session owned)
  | Some owned when busy owned -> rejected (pressure ())
  | Some owned ->
    t.before_renew owned;
    let previous = Conversation.renew owned session in
    ignore (Pool.touch t.pool ~origin ~principal reference owned : bool);
    Desktop_session.close previous;
    Ok session
  | None ->
    (match slot with
     | None -> rejected (failure "The host could not verify the selected attachment.")
     | Some slot ->
       let owned =
         Conversation.own
           ~scope:t.scope
           ~session
           ~reference
           ~principal
           ~agent
           ~workspace
           ~host_name:"This Mac"
           ~changed:t.changed
           ~describe_error
       in
       (match Pool.commit t.pool slot reference owned with
        | Ok () -> Ok session
        | Error _ -> rejected (pressure ())))
;;

let can_attach t identity reference =
  match owner t identity reference with
  | Some attached when busy attached -> Error (pressure ())
  | Some _ -> Ok ()
  | None when Pool.can_reserve t.pool ~is_busy:unavailable_for_reclaim -> Ok ()
  | None -> Error (pressure ())
;;

let same_lifecycle expected current =
  P.Session_ref.equal
    (Lifecycle.Expected.reference expected)
    (Lifecycle.Expected.reference current)
  && Int.equal
       (Lifecycle.Expected.generation expected)
       (Lifecycle.Expected.generation current)
  && Lifecycle.Revision.equal
       (Lifecycle.Expected.lifecycle_revision expected)
       (Lifecycle.Expected.lifecycle_revision current)
;;

let attach_local t scope identity host expected ~still_selected =
  let open Result.Let_syntax in
  let reference = Lifecycle.Expected.reference expected in
  let%bind retained = Local_host.retained host reference in
  if not (same_lifecycle expected retained.expected)
  then Error (failure "This session changed. Open its current row in Library.")
  else (
    let attach slot =
      let%bind outcome =
        Creation.select
          (Local_host.runtime host)
          ~clock:(Eio.Stdenv.clock t.clock)
          ~selection:(Select_retained_writer expected)
          ~mode:Read_write
          ~can_dispatch:(fun () ->
            if still_selected () && Option.exists (local t identity) ~f:(phys_equal host)
            then Authority.check scope
            else Error (failure "The management selection changed before attachment."))
          ()
      in
      match outcome with
      | Selected (session, opened)
        when P.Session_ref.equal reference opened
             && Option.exists (local t identity) ~f:(phys_equal host)
             && (is_current_writer
                   session
                   ~generation:(Lifecycle.Expected.generation expected)
                 || Desktop_session.Controller.has_receipt_custody
                      (Desktop_session.controller session)) ->
        install_local
          t
          host
          reference
          ~slot
          ~generation:(Lifecycle.Expected.generation expected)
          ~agent:retained.agent
          ~workspace:retained.workspace
          session
      | Selected (session, _) | Pending (session, _) ->
        Desktop_session.close session;
        Error (failure "The host could not verify the selected attachment.")
    in
    match local_owner t host reference with
    | Some _ -> attach None
    | None ->
      (match
         Pool.reserve
           t.pool
           ~origin:Pool.Origin.embedded
           ~principal:(Local_host.principal host)
           ~reference:(Some reference)
           ~is_busy:unavailable_for_reclaim
       with
       | Full -> Error (pressure ())
       | Place { slot; reclaim } ->
         Exn.protect
           ~finally:(fun () -> Pool.release t.pool slot)
           ~f:(fun () ->
             Option.iter reclaim ~f:Conversation.close;
             attach (Some slot))))
;;

let attach_named t profile (identity : Authority.identity) row expected ~still_selected =
  let open Result.Let_syntax in
  let%bind target =
    Borrowed_target.create
      ~profile
      ~server_id:identity.server_id
      ~principal_id:identity.principal_id
      ~authentication_kind:identity.authentication_kind
      ~subject:(Retained { expected; session = row.P.Session_catalog.session })
  in
  let%bind host, opened =
    Borrowed.with_selection t.borrowed target ~still_selected ~f:(fun host ->
      let%bind () =
        Borrowed.preflight t.borrowed host ~reference:(Borrowed_target.reference target)
      in
      Borrowed.select ~require_writer:true t.borrowed host target ~still_selected)
  in
  let%map owned =
    Borrowed.install
      t.borrowed
      host
      opened
      ~changed:t.changed
      ~describe_error
      ~before_renew:t.before_renew
  in
  Conversation.session owned
;;

let attach t scope row ~still_selected =
  let open Result.Let_syntax in
  let identity = Authority.identity scope in
  let%bind expected =
    P.Session_catalog.lifecycle_expected row ~server_id:identity.server_id
  in
  let reference = Lifecycle.Expected.reference expected in
  if t.admitting
  then Error (failure "Another management attachment is being opened.")
  else if
    not
      (still_selected ()
       && Authority.has_scope scope Send_messages
       && Authority.has_scope scope View_session_transcript)
  then Error (failure "This selection cannot attach for editing.")
  else (
    t.admitting <- true;
    Exn.protect
      ~finally:(fun () -> t.admitting <- false)
      ~f:(fun () ->
        let%bind () = Authority.check scope in
        let generation = Lifecycle.Expected.generation expected in
        match find t identity reference with
        | Some session when still_selected () && is_current_writer session ~generation ->
          Ok session
        | _ ->
          let%bind () = can_attach t identity reference in
          (match identity.approval with
           | Embedded ->
             (match local t identity with
              | None -> Error (failure "The selected local runtime is disconnected.")
              | Some host -> attach_local t scope identity host expected ~still_selected)
           | Named profile -> attach_named t profile identity row expected ~still_selected)))
;;
