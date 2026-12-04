open! Core
open Ochat_desktop_hosts
open Ochat_desktop_ui
module P = Agent_protocol
module Profile = Runtime_profile
module Scope = Gpuio_eio.Scope
module Window = Gpuio_eio.App.Window
module Effect = Bonsai.Effect
module Cont = Bonsai.Cont

type remote_state =
  | Saved
  | Checking
  | Verified of P.Initialize.Response.t
  | Identity_changed of Profile.mismatch
  | Offline of string

type selection =
  | This_mac
  | Named of Profile.t * remote_state

type focus_target =
  | Pair_runtime
  | Paired_profile of Profile.t

type review =
  { descriptor : Profile.Descriptor.t
  ; proposed : P.Initialize.Response.t
  ; previous : Profile.t option
  }

type stage =
  | Draft
  | Inspect_change of Profile.t * Profile.mismatch
  | Reviewed of review
  | Forgetting of Profile.t

type modal =
  { id : int
  ; mutable step_revision : int
  ; mutable stage : stage
  ; mutable credential_file : string option
  ; mutable draft : (string * string) option
  ; mutable working : bool
  ; mutable error : string option
  }

type step =
  | Enter_endpoint
  | Review_change of Profile.t * Profile.mismatch
  | Review of
      { proposed : P.Initialize.Response.t
      ; previous : Profile.t option
      ; descriptor : Profile.Descriptor.t
      }
  | Forget of Profile.t

type t =
  { env : Eio_unix.Stdenv.base
  ; scope : Scope.t
  ; app_scope : Scope.t
  ; approval_changed : unit -> unit
  ; catalog_peers : Library_read_peers.t
  ; home : string option
  ; store : (Runtime_profiles.t, P.Error.t) result
  ; changes : int Cont.Expert.Var.t
  ; mutable visible : bool
  ; mutable loaded : bool
  ; mutable next_modal : int
  ; mutable profiles : Profile.t list
  ; mutable selection : selection
  ; mutable requested_review : Profile.t option
  ; mutable reviewing : Profile.t option
  ; mutable modal : modal option
  ; mutable notice : (string * Desktop_theme.tone) option
  ; mutable requested_focus : (int * focus_target) option
  ; mutable operation : (Scope.Task.t * Profile_publication.t) option
  ; mutable generation : int
  ; mutable authority_revision : int
  ; mutable writing : bool
  }

let create ~env ~app ~window ~catalog_peers ~approval_changed =
  let home = Sys.getenv "HOME" in
  { env
  ; scope = Window.scope window
  ; app_scope = Gpuio_eio.App.scope app
  ; approval_changed
  ; catalog_peers
  ; home
  ; store = Runtime_profiles.create ~home
  ; changes = Cont.Expert.Var.create 0
  ; visible = false
  ; loaded = false
  ; next_modal = 0
  ; profiles = []
  ; selection = This_mac
  ; requested_review = None
  ; reviewing = None
  ; modal = None
  ; notice = None
  ; requested_focus = None
  ; operation = None
  ; generation = 0
  ; authority_revision = 0
  ; writing = false
  }
;;

let changes t =
  let open Cont.Let_syntax in
  let%arr rows = Cont.Expert.Var.value t.changes
  and peers = Library_read_peers.changes t.catalog_peers in
  rows, peers
;;

let publish t = Cont.Expert.Var.set t.changes (Cont.Expert.Var.get t.changes + 1)

let selection t =
  match t.selection with
  | This_mac | Named (_, Checking) -> t.selection
  | Named (profile, state) ->
    let state =
      match Library_read_peers.initialization t.catalog_peers profile, state with
      | Some initialized, _ -> Verified initialized
      | None, Verified _ -> Saved
      | None, (Saved | Checking | Identity_changed _ | Offline _) -> state
    in
    Named (profile, state)
;;

let profiles t = t.profiles
let notice t = t.notice
let requested_focus t = t.requested_focus
let modal t = t.modal
let modal_id modal = modal.id
let step_revision modal = modal.step_revision
let credential_file modal = Option.map modal.credential_file ~f:Filename.basename
let draft_fields modal = modal.draft
let working modal = modal.working
let error modal = modal.error
let active t = t.visible && Scope.is_active t.scope

let can_pair t =
  t.loaded
  && (not t.writing)
  && Result.is_ok t.store
  &&
  match t.selection with
  | Named (_, Checking) -> false
  | _ -> true
;;

let same_modal t modal = Option.exists t.modal ~f:(phys_equal modal)

let step modal =
  match modal.stage with
  | Draft -> Enter_endpoint
  | Inspect_change (profile, mismatch) -> Review_change (profile, mismatch)
  | Reviewed { proposed; previous; descriptor } ->
    Review { proposed; previous; descriptor }
  | Forgetting previous -> Forget previous
;;

let invalidate t =
  t.generation <- t.generation + 1;
  Option.iter t.operation ~f:(fun (task, publication) ->
    match Profile_publication.retire publication with
    | Await_readback -> ()
    | Cancel_pending ->
      Scope.Task.cancel task;
      t.operation <- None)
;;

let failure title = P.Error.create Interrupted ~message:title ~retryable:true ()

let forget_observation t =
  match t.selection with
  | This_mac -> ()
  | Named (profile, _) -> t.selection <- Named (profile, Saved)
;;

let start_operation t ~scope ~readback ~f ~on_result =
  invalidate t;
  let generation = t.generation in
  let current () = active t && Int.equal generation t.generation in
  let publication = Profile_publication.create () in
  let admit () =
    if current () && (not t.writing) && Profile_publication.admit publication
    then (
      t.writing <- true;
      t.authority_revision <- t.authority_revision + 1;
      forget_observation t;
      publish t;
      true)
    else false
  in
  let admitted () = Profile_publication.is_admitted publication in
  let deliver result profiles =
    let current = current ()
    and admitted = admitted () in
    if admitted || current
    then (
      t.operation <- None;
      if admitted then t.writing <- false;
      on_result ~current ~admitted ~profiles result;
      publish t)
  in
  let on_result result =
    Effect.of_thunk (fun () ->
      let result =
        match result with
        | Ok result -> result
        | Error _ -> Error (failure "The runtime request could not finish.")
      in
      if readback
      then (
        if admitted () || current ()
        then (
          (* Start after mailbox delivery so another window may have already
             changed the rows. Confirm provenance and change the model in the
             same short shared lease; no I/O runs in the native event turn. *)
          let reread () =
            Profile_delivery.reconcile
              t.store
              ~env:t.env
              ~allowed:(fun () -> admitted () || current ())
              ~apply:(deliver result)
          in
          match
            Scope.start scope ~f:reread ~on_result:(function
              | Ok () -> Effect.Ignore
              | Error _ ->
                Effect.of_thunk (fun () ->
                  deliver
                    result
                    (Error (failure "Could not read the current saved profiles."))))
          with
          | Ok task -> t.operation <- Some (task, publication)
          | Error _ ->
            deliver result (Error (failure "Could not read the current saved profiles."))))
      else deliver result (Ok []))
  in
  match Scope.start scope ~f:(fun () -> f ~current ~admit) ~on_result with
  | Ok task -> t.operation <- Some (task, publication)
  | Error _ ->
    let error = failure "This window cannot start a runtime request." in
    deliver (Error error) (Error error)
;;

let run t ~f ~on_result =
  start_operation
    t
    ~scope:t.scope
    ~readback:false
    ~f:(fun ~current ~admit:_ -> f ~current)
    ~on_result:(fun ~current:_ ~admitted:_ ~profiles:_ -> on_result)
;;

let check_current t profile =
  Result.bind t.store ~f:(fun store ->
    Runtime_profiles.check_current store ~env:t.env profile)
;;

let refresh_profiles t ?(preserve_verified = false) profiles =
  t.profiles <- profiles;
  t.loaded <- true;
  match t.reviewing, t.selection with
  | Some profile, _ ->
    (match Profile_delivery.resolve profiles ~still_current:true profile with
     | Current exact -> t.selection <- Named (exact, Saved)
     | Replaced _ | Forgotten | Retired ->
       t.selection <- This_mac;
       t.notice
       <- Some ("The saved approval changed. Select a current pairing.", Attention))
  | None, This_mac -> ()
  | None, Named (profile, state) ->
    t.selection
    <- (match Profile_delivery.resolve profiles ~still_current:true profile with
        | Current exact ->
          (match state with
           | Verified _ when preserve_verified -> Named (exact, state)
           | Saved | Checking | Verified _ | Identity_changed _ | Offline _ ->
             Named (exact, Saved))
        | Replaced exact -> Named (exact, Saved)
        | Forgotten | Retired -> This_mac)
;;

let current_profile t profile =
  match t.selection with
  | This_mac -> false
  | Named (selected, _) -> phys_equal selected profile
;;

type verified =
  { profile : Profile.t
  ; owner : t
  ; still_current : unit -> bool
  }

let verified t =
  let observed =
    (* The route retains its verified host identity independently of the
       catalog's physical event lane. Other roles still reverify their own
       connections and the durable approval before acting. *)
    match t.selection with
    | Named (_, Verified _) -> t.selection
    | _ -> selection t
  in
  match observed with
  | Named (profile, Verified _) when active t && not t.writing ->
    let generation = t.generation
    and authority_revision = t.authority_revision in
    Some
      { profile
      ; owner = t
      ; still_current =
          (fun () ->
            active t
            && (not t.writing)
            && Int.equal generation t.generation
            && Int.equal authority_revision t.authority_revision
            && current_profile t profile)
      }
  | _ -> None
;;

let verified_profile verified = verified.profile
let verified_current verified = verified.still_current ()

let refresh t =
  start_operation
    t
    ~scope:t.scope
    ~readback:true
    ~f:(fun ~current:_ ~admit:_ -> Ok ())
    ~on_result:(fun ~current:_ ~admitted:_ ~profiles _ ->
      match profiles with
      | Ok profiles -> refresh_profiles t profiles
      | Error _ ->
        refresh_profiles t [];
        t.notice <- Some ("Saved profiles are unavailable.", Desktop_theme.Attention))
;;

let validate_verified verified =
  let retired () = Error (failure "The selected runtime changed.") in
  if not (verified.still_current ())
  then retired ()
  else (
    let t = verified.owner in
    match check_current t verified.profile with
    | Ok () -> if verified.still_current () then Ok () else retired ()
    | Error error ->
      if verified.still_current ()
      then (
        (* Retire immediately, even if the window feedback is still queued. *)
        t.authority_revision <- t.authority_revision + 1;
        let revision = t.authority_revision
        and generation = t.generation in
        ignore
          (Scope.Expert.try_enqueue t.scope (fun () ->
             if
               active t
               && (not t.writing)
               && Int.equal revision t.authority_revision
               && Int.equal generation t.generation
               && current_profile t verified.profile
             then (
               t.notice <- Some ("Rechecking saved profiles.", Desktop_theme.Attention);
               refresh t;
               publish t))
           : bool));
      Error error)
;;

let visit_verified verified ~f =
  Effect.of_thunk (fun () ->
    if verified_current verified
    then
      ignore
        (Scope.start
           verified.owner.scope
           ~f:(fun () -> validate_verified verified)
           ~on_result:(function
             | Ok (Ok ()) when verified_current verified -> f verified.profile
             | _ -> Effect.Ignore)))
;;

let connect_verified
      verified
      ~sw
      ~notification_capacity
      ?max_inbound_event_bytes
      ~features
      ()
  =
  Profile.connect
    verified.profile
    ~sw
    ~env:verified.owner.env
    ~still_current:verified.still_current
    ~recheck:(fun () -> validate_verified verified)
    ~notification_capacity
    ?max_inbound_event_bytes
    ~features
    ()
;;

let display_error (error : P.Error.t) =
  match error.code with
  | Invalid_request -> "Check the daemon address and credential file."
  | Unauthenticated | Permission_denied -> "The runtime did not accept this account."
  | Conflict -> "The saved profiles changed. Reopen Runtime hosts before trying again."
  | Store_locked -> "Saved profiles are being updated. Try again."
  | Persistence_error -> "Saved profiles are unavailable."
  | _ -> "Could not verify the runtime. Check the endpoint and try again."
;;

let reset t =
  invalidate t;
  t.selection <- This_mac;
  t.reviewing <- None;
  t.modal <- None;
  t.notice <- None;
  t.requested_focus <- None
;;

let visit t route =
  Effect.of_thunk (fun () ->
    let visible = Workbench.Route.equal route Runtime_hosts in
    let review = t.requested_review in
    t.requested_review <- None;
    if not (Bool.equal t.visible visible)
    then (
      reset t;
      t.visible <- visible;
      if visible then t.reviewing <- review;
      t.loaded <- false;
      t.profiles <- [];
      if visible && not t.writing then refresh t;
      publish t))
;;

let review_saved t profile ~navigate =
  Effect.bind
    (Effect.of_thunk (fun () ->
       let available = Scope.is_active t.scope && not t.visible in
       if available then t.requested_review <- Some profile;
       available))
    ~f:(fun available ->
      if available then navigate Workbench.Route.Runtime_hosts else Effect.Ignore)
;;

let select t profile =
  Effect.of_thunk (fun () ->
    if active t && (not t.writing) && List.exists t.profiles ~f:(phys_equal profile)
    then (
      reset t;
      let state =
        Option.value_map
          (Library_read_peers.initialization t.catalog_peers profile)
          ~default:Saved
          ~f:(fun initialized -> Verified initialized)
      in
      t.selection <- Named (profile, state);
      publish t))
;;

let select_local t =
  Effect.of_thunk (fun () ->
    if active t && t.loaded
    then (
      reset t;
      publish t))
;;

let probe (t : t) descriptor ~current ?expected ?previous () =
  let recheck () = Option.value_map previous ~default:(Ok ()) ~f:(check_current t) in
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock t.env) 10. (fun () ->
    Eio.Switch.run (fun sw ->
      Profile.probe descriptor ~sw ~env:t.env ~still_current:current ~recheck ?expected ()))
;;

let reconnect t profile =
  Effect.of_thunk (fun () ->
    if active t && (not t.writing) && current_profile t profile && Option.is_none t.modal
    then (
      t.notice <- None;
      t.selection <- Named (profile, Checking);
      start_operation
        t
        ~scope:t.scope
        ~readback:true
        ~f:(fun ~current ~admit:_ ->
          Library_read_peers.connect t.catalog_peers profile ~still_selecting:current)
        ~on_result:(fun ~current ~admitted:_ ~profiles result ->
          match profiles with
          | Error error ->
            refresh_profiles t [];
            t.notice <- Some (display_error error, Attention)
          | Ok profiles ->
            refresh_profiles t profiles;
            (match Profile_delivery.resolve profiles ~still_current:current profile with
             | Current profile ->
               let state =
                 match result with
                 | Ok (Verified initialized) -> Verified initialized
                 | Ok (Mismatch mismatch) -> Identity_changed mismatch
                 | Error error when P.Error.equal_code error.code Conflict -> Saved
                 | Error error -> Offline (display_error error)
               in
               t.selection <- Named (profile, state)
             | Replaced _ | Forgotten ->
               t.notice <- Some ("The saved runtime approval changed.", Attention)
             | Retired -> ()));
      publish t))
;;

let disconnect t profile initialized =
  Effect.of_thunk (fun () ->
    let generation = t.generation in
    let current () =
      active t
      && (not t.writing)
      && Int.equal generation t.generation
      && current_profile t profile
      && Option.is_none t.modal
    in
    if current ()
    then
      ignore
        (Scope.start
           t.scope
           ~f:(fun () ->
             Library_read_peers.disconnect
               t.catalog_peers
               profile
               initialized
               ~still_selecting:current)
           ~on_result:(function
             | Ok (Error error) when current () ->
               Effect.of_thunk (fun () ->
                 if
                   Option.exists
                     (Library_read_peers.initialization t.catalog_peers profile)
                     ~f:(phys_equal initialized)
                 then (
                   t.notice <- Some (display_error error, Attention);
                   publish t))
             | _ -> Effect.Ignore)))
;;

let open_modal t stage =
  t.next_modal <- t.next_modal + 1;
  let modal =
    { id = t.next_modal
    ; step_revision = 0
    ; stage
    ; credential_file = None
    ; draft = None
    ; working = false
    ; error = None
    }
  in
  t.modal <- Some modal;
  modal
;;

let pair t =
  Effect.of_thunk (fun () ->
    if active t && can_pair t && Option.is_none t.modal
    then (
      ignore (open_modal t Draft : modal);
      publish t))
;;

let forget t profile =
  Effect.of_thunk (fun () ->
    if active t && can_pair t && current_profile t profile && Option.is_none t.modal
    then (
      ignore (open_modal t (Forgetting profile) : modal);
      publish t))
;;

let cancel t modal =
  Effect.of_thunk (fun () ->
    if active t && same_modal t modal
    then (
      if modal.working then invalidate t;
      t.modal <- None;
      publish t))
;;

let start_modal t modal ~f ~on_success =
  modal.working <- true;
  modal.error <- None;
  run t ~f ~on_result:(fun result ->
    modal.working <- false;
    match result with
    | Ok value -> on_success value
    | Error error ->
      modal.error <- Some (display_error error);
      if P.Error.equal_code error.code Conflict
      then (
        t.modal <- None;
        forget_observation t;
        t.notice <- Some (display_error error, Attention);
        refresh t));
  publish t
;;

let check t modal descriptor previous =
  start_modal
    t
    modal
    ~f:(fun ~current -> probe t descriptor ~current ?previous ())
    ~on_success:(function
      | Verified proposed ->
        modal.step_revision <- modal.step_revision + 1;
        modal.stage <- Reviewed { descriptor; proposed; previous }
      | Mismatch _ -> modal.error <- Some "This endpoint differs from its pinned server.")
;;

let review t profile =
  Effect.of_thunk (fun () ->
    match t.selection with
    | Named (selected, Identity_changed mismatch)
      when active t
           && (not t.writing)
           && phys_equal selected profile
           && Option.is_none t.modal ->
      ignore (open_modal t (Inspect_change (profile, mismatch)) : modal);
      publish t
    | _ -> ())
;;

let current_draft t modal ~step_revision =
  active t
  && same_modal t modal
  && (not modal.working)
  && Int.equal step_revision modal.step_revision
  &&
  match modal.stage with
  | Draft -> true
  | Reviewed _ | Forgetting _ | Inspect_change _ -> false
;;

let choose_credential t modal window ~step_revision =
  let config =
    Gpuio.File_dialog.Open.create
      ~selection:Files
      ~title:"Choose the daemon credential file"
      ~accept_label:"Choose file"
      ()
    |> Or_error.ok_exn
  in
  let open Effect.Let_syntax in
  let%map result = Gpuio_eio.File_dialog.open_ window ~config in
  if current_draft t modal ~step_revision
  then (
    match result with
    | Ok (Some [ path ]) ->
      modal.credential_file <- Some (Gpuio.File_path.to_string path);
      modal.error <- None;
      publish t
    | Ok None | Error Closed -> ()
    | Ok (Some _) | Error _ ->
      modal.error <- Some "Could not open the credential file picker.";
      publish t)
;;

let clear_credential t modal ~step_revision =
  Effect.of_thunk (fun () ->
    if current_draft t modal ~step_revision
    then (
      modal.credential_file <- None;
      publish t))
;;

let check_endpoint t modal ~step_revision ~name ~endpoint =
  Effect.of_thunk (fun () ->
    if current_draft t modal ~step_revision
    then (
      let name = String.strip name in
      let endpoint = String.strip endpoint in
      let daemon_credential_file = modal.credential_file in
      match
        Profile.create_descriptor ~home:t.home ~name ~endpoint ~daemon_credential_file
      with
      | Ok descriptor ->
        modal.draft <- Some (name, endpoint);
        check t modal descriptor None
      | Error error ->
        modal.error <- Some error.message;
        publish t))
;;

let edit_pairing t modal ~step_revision =
  Effect.of_thunk (fun () ->
    if
      active t
      && same_modal t modal
      && (not modal.working)
      && Int.equal step_revision modal.step_revision
    then (
      match modal.stage with
      | Reviewed { previous = None; _ } ->
        modal.step_revision <- modal.step_revision + 1;
        modal.stage <- Draft;
        modal.error <- None;
        publish t
      | Draft | Inspect_change _ | Forgetting _ | Reviewed _ -> ()))
;;

let write t ~current ~admit change =
  Result.bind t.store ~f:(fun store ->
    let result =
      Runtime_profiles.update store ~env:t.env ~still_current:current ~admit change
    in
    t.approval_changed ();
    result)
;;

type completion =
  | Identity_changed_during_review
  | Settled of
      Runtime_profiles.settlement
      * (P.Initialize.Response.t Profile.verification, P.Error.t) result option

let retire_obsolete_forget t modal profiles ~current =
  match modal.stage with
  | Forgetting previous ->
    (match Profile_delivery.resolve profiles ~still_current:current previous with
     | Replaced _ | Forgotten -> t.modal <- None
     | Current _ | Retired -> ())
  | Draft | Inspect_change _ | Reviewed _ -> ()
;;

let settle t modal ~current ~admitted ~profiles result =
  let rows = Result.ok profiles in
  let preserve_verified =
    match result with
    | Error (error : P.Error.t) ->
      (not admitted) && P.Error.equal_code error.code Store_locked
    | Ok _ -> false
  in
  (match profiles with
   | Ok profiles ->
     refresh_profiles t ~preserve_verified profiles;
     retire_obsolete_forget t modal profiles ~current
   | Error _ ->
     refresh_profiles t [];
     retire_obsolete_forget t modal [] ~current);
  match result with
  | Error (error : P.Error.t) ->
    if admitted
    then
      t.notice
      <- Some ("Could not read back saved profiles. Reopen Runtime hosts.", Attention);
    if current && same_modal t modal
    then (
      if P.Error.equal_code error.code Conflict
      then t.modal <- None
      else modal.error <- Some (display_error error);
      if not admitted then t.notice <- Some (display_error error, Attention))
  | Ok Identity_changed_during_review ->
    if current
    then
      modal.error
      <- Some "The host identity changed during review. Close and check it again."
  | Ok (Settled (settlement, connected)) ->
    (match settlement.result with
     | Error error ->
       if current && same_modal t modal then modal.error <- Some (display_error error);
       t.notice <- Some (display_error error, Attention)
     | Ok { paired; durability } ->
       if current
       then (
         t.modal <- None;
         match paired, rows with
         | None, Some _ -> t.requested_focus <- Some (modal.id, Pair_runtime)
         | Some original, Some profiles ->
           (match Profile_delivery.resolve profiles ~still_current:current original with
            | Current profile ->
              let state =
                match connected, durability with
                | Some (Ok (Profile.Verified initialized)), Durable ->
                  Verified initialized
                | Some (Ok (Mismatch mismatch)), Durable -> Identity_changed mismatch
                | Some (Error error), Durable -> Offline (display_error error)
                | None, _ | _, Unconfirmed -> Saved
              in
              t.selection <- Named (profile, state);
              t.requested_focus <- Some (modal.id, Paired_profile profile)
            | Replaced profile -> t.selection <- Named (profile, Saved)
            | Forgotten | Retired -> ())
         | _, None -> ());
       t.notice
       <- Some
            (match durability, paired, rows with
             | Unconfirmed, _, _ ->
               "Saved profile read back. Disk durability is unconfirmed.", Attention
             | Durable, _, None -> "Saved profiles could not be refreshed.", Attention
             | Durable, None, Some _ -> "Profile forgotten.", Secondary
             | Durable, Some profile, Some profiles ->
               (match Profile_delivery.resolve profiles ~still_current:true profile with
                | Current _ -> Profile.name profile ^ " paired.", Success
                | Replaced _ | Forgotten | Retired ->
                  "Pairing finished. The saved approval has since changed.", Attention)))
;;

let start_publication t modal ~f =
  modal.working <- true;
  modal.error <- None;
  start_operation
    t
    ~scope:t.app_scope
    ~readback:true
    ~f
    ~on_result:(fun ~current ~admitted ~profiles result ->
      modal.working <- false;
      settle t modal ~current ~admitted ~profiles result);
  publish t
;;

let confirm t modal ~step_revision =
  Effect.of_thunk (fun () ->
    if
      active t
      && (not t.writing)
      && same_modal t modal
      && (not modal.working)
      && Int.equal step_revision modal.step_revision
    then (
      match modal.stage with
      | Draft -> ()
      | Inspect_change (profile, _) ->
        check t modal (Profile.descriptor profile) (Some profile)
      | Forgetting profile ->
        start_publication t modal ~f:(fun ~current ~admit ->
          let%map.Result settlement = write t ~current ~admit (Forget profile) in
          Settled (settlement, None))
      | Reviewed { descriptor; proposed; previous } ->
        start_publication t modal ~f:(fun ~current ~admit ->
          let open Result.Let_syntax in
          let expected = Profile.Authority.of_initialize proposed in
          let%bind observation = probe t descriptor ~current ~expected ?previous () in
          match observation with
          | Mismatch _ -> Ok Identity_changed_during_review
          | Verified initialized ->
            let%bind paired =
              Profile.confirm
                descriptor
                ~authority:(Profile.Authority.of_initialize initialized)
            in
            let%map settlement = write t ~current ~admit (Pair { previous; paired }) in
            let connected =
              match settlement.result with
              | Ok { paired = Some profile; durability = Durable } when current () ->
                Some
                  (Library_read_peers.connect
                     t.catalog_peers
                     profile
                     ~still_selecting:current)
              | Ok _ | Error _ -> None
            in
            Settled (settlement, connected))))
;;
