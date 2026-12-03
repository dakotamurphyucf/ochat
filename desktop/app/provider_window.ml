open! Core
module P = Agent_protocol
module Dto = P.Provider_operator
module Client = Agent_client.Provider_login
module Endpoint = Provider_endpoint
module Receipts = Provider_receipts
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect

type phase =
  | Profiles
  | Method of Dto.Login_mode.t
  | Confirm_logout
  | Waiting of Dto.Login_mode.t * Dto.Flow_ref.t * Dto.Private_challenge.t option

type notice =
  | Confirmation of string
  | Information of string
  | Warning of string

type view =
  { serial : int
  ; host : string
  ; status : Dto.Status_result.t option
  ; profile : Dto.Status_result.profile option
  ; phase : phase
  ; modes : Dto.Login_mode.t list
  ; notice : notice option
  ; busy : bool
  ; unresolved : bool
  ; other_pending : bool
  ; restore_focus : int option
  }

type action =
  | Manage
  | Refresh
  | Choose_profile of Dto.Profile_id.t
  | Choose_mode of Dto.Login_mode.t
  | Sign_in
  | Begin
  | Sign_out
  | Logout
  | Default
  | Open_browser
  | Back

type panel =
  { endpoint : Endpoint.t
  ; scope : Scope.t
  ; mutable status : Dto.Status_result.t option
  ; mutable chosen : Dto.Profile_id.t option
  ; mutable dialog : bool
  ; mutable phase : phase
  ; mutable notice : notice option
  ; mutable busy : bool
  ; mutable poll : Scope.Task.t option
  ; mutable restore_focus : int option
  ; mutable login : (Dto.Login_mode.t * Dto.Flow_ref.t) option
  }

type t =
  { scope : Scope.t
  ; clock : float Eio.Time.clock_ty Eio.Resource.t
  ; receipts : Receipts.t
  ; owner : Receipts.owner
  ; open_browser : Uri.t -> bool
  ; changes : int Bonsai.Cont.Expert.Var.t
  ; mutable serial : int
  ; mutable selected : Endpoint.t option
  ; mutable panel : panel option
  ; mutable on_hosts : bool
  }

let create ~env ~window ~receipts ?(open_browser = Provider_browser.open_uri) () =
  { scope = Gpuio_eio.App.Window.scope window
  ; clock = Eio.Stdenv.clock env
  ; receipts
  ; owner = Receipts.owner ()
  ; open_browser
  ; changes = Bonsai.Cont.Expert.Var.create 0
  ; serial = 0
  ; selected = None
  ; panel = None
  ; on_hosts = false
  }
;;

let changes t = Bonsai.Cont.Expert.Var.value t.changes

let publish t =
  t.serial <- t.serial + 1;
  Bonsai.Cont.Expert.Var.set t.changes t.serial
;;

let current t (panel : panel) =
  Scope.is_active panel.scope
  && t.on_hosts
  && Endpoint.current panel.endpoint
  && Option.exists t.panel ~f:(phys_equal panel)
;;

let row (panel : panel) =
  let open Option.Let_syntax in
  let%bind status = panel.status in
  let%bind chosen = panel.chosen in
  List.find status.profiles ~f:(fun row -> Dto.Profile_id.equal row.profile chosen)
;;

let modes panel =
  Option.value_map
    (Option.bind (row panel) ~f:(fun row -> row.access))
    ~default:[]
    ~f:(fun access ->
      List.filter access.login_modes ~f:(function
        | Dto.Login_mode.Device -> true
        | Browser -> Endpoint.local panel.endpoint))
;;

let pending_flow (status : Dto.Status_result.t) profile =
  List.find_map status.flows ~f:(fun result ->
    if
      Dto.Profile_id.equal result.flow.profile profile
      && Dto.Flow_result.equal_phase result.phase Pending
    then Some result.flow
    else None)
;;

let other_pending panel =
  let visible =
    let open Option.Let_syntax in
    let%bind status = panel.status in
    let%bind profile = panel.chosen in
    pending_flow status profile
  in
  Option.is_some visible
  &&
  match panel.phase with
  | Waiting _ -> false
  | Profiles | Method _ | Confirm_logout -> true
;;

let view t =
  Option.filter t.panel ~f:(current t)
  |> Option.map ~f:(fun panel ->
    { serial = t.serial
    ; host = Endpoint.name panel.endpoint
    ; status = panel.status
    ; profile = row panel
    ; phase = panel.phase
    ; modes = modes panel
    ; notice = panel.notice
    ; busy = panel.busy
    ; unresolved = Receipts.occupied t.receipts panel.endpoint
    ; other_pending = other_pending panel
    ; restore_focus = panel.restore_focus
    })
;;

let dialog t = Option.exists t.panel ~f:(fun panel -> current t panel && panel.dialog)

let stop_poll panel =
  Option.iter panel.poll ~f:Scope.Task.cancel;
  panel.poll <- None
;;

let retire t =
  Option.iter t.panel ~f:(fun panel ->
    panel.phase <- Profiles;
    Scope.cancel panel.scope);
  t.panel <- None
;;

let key () =
  P.Id.Transaction.create () |> P.Id.Transaction.to_string |> P.Idempotency_key.of_string
;;

let local_error message = P.Error.create Invalid_state ~message ~retryable:false ()

let message ?operation (error : P.Error.t) =
  if Client.Observed.observation_changed error
  then "The provider credentials changed. Review the current profile before trying again."
  else (
    match error.code with
    | Unauthenticated | Permission_denied ->
      "Provider access is no longer authorized on this runtime."
    | Incompatible_protocol -> "Update this runtime to manage provider access."
    | Conflict
      when Option.exists operation ~f:(function
             | Receipts.Select -> true
             | _ -> false) ->
      "The host default changed. Review the current profile before selecting again."
    | Conflict -> "The provider operation changed. Review the current profile."
    | Interrupted ->
      "The original result is unconfirmed. Check status before another change."
    | _ -> "Provider access could not be read or changed. Check status and try again.")
;;

let update_status panel (status : Dto.Status_result.t) =
  let visible id =
    List.exists status.profiles ~f:(fun row -> Dto.Profile_id.equal row.profile id)
  in
  let default = Option.map status.selection ~f:(fun choice -> choice.profile) in
  panel.chosen
  <- (match Option.filter panel.chosen ~f:visible with
      | Some _ as chosen -> chosen
      | None ->
        Option.first_some
          (Option.filter default ~f:visible)
          (Option.map (List.hd status.profiles) ~f:(fun row -> row.profile)));
  panel.status <- Some status
;;

let read_status connection initialized_as =
  Client.Observed.status connection ~initialized_as { profile = None }
;;

let same_flow (a : Dto.Flow_ref.t) (b : Dto.Flow_ref.t) =
  P.Id.Server.equal a.server_id b.server_id
  && Dto.Profile_id.equal a.profile b.profile
  && Dto.Flow_id.equal a.flow_id b.flow_id
;;

let flow_in (status : Dto.Status_result.t) id =
  List.find status.flows ~f:(fun result -> same_flow result.flow id)
;;

let challenge connection flow = Client.challenge connection { flow }

let checked t panel f =
  let open Result.Let_syntax in
  Endpoint.with_client panel.endpoint ~f:(fun connection initialized ->
    if not (current t panel)
    then Error (local_error "The selected runtime changed.")
    else (
      let%bind answer = f connection initialized in
      let%map () = Endpoint.validate panel.endpoint in
      answer))
;;

let unavailable panel error =
  panel.status <- None;
  panel.phase <- Profiles;
  panel.notice <- Some (Warning (message error))
;;

let start t (panel : panel) f ~deliver =
  panel.busy <- true;
  publish t;
  match
    Scope.start
      panel.scope
      ~f:(fun () -> checked t panel f)
      ~on_result:(fun outcome ->
        Effect.of_thunk (fun () ->
          if current t panel
          then (
            panel.busy <- false;
            (match outcome with
             | Ok result -> deliver result
             | Error _ -> unavailable panel (local_error "Provider request failed."));
            publish t)))
  with
  | Ok _ -> ()
  | Error _ ->
    panel.busy <- false;
    unavailable panel (local_error "Provider request is unavailable.");
    publish t
;;

let terminal_notice = function
  | Dto.Flow_result.Completed -> Confirmation "Signed in on this runtime."
  | Cancelled -> Information "Sign-in cancelled."
  | Expired -> Warning "This authorization expired. Start a new sign-in."
  | Interrupted -> Warning "This sign-in was interrupted. Review the current profile."
  | Failed _ -> Warning "Sign-in failed. Review the current profile."
  | Pending -> Information "Authorization is pending."
;;

let prompt_expired =
  Warning "This authorization prompt expired. Check status for the result."
;;

let waiting_for panel flow =
  match panel.phase with
  | Waiting (_, shown, _) -> same_flow shown flow
  | Profiles | Method _ | Confirm_logout -> false
;;

let remaining t (flow : Dto.Flow_ref.t) =
  let now = Time_ns.of_span_since_epoch (Time_ns.Span.of_sec (Eio.Time.now t.clock)) in
  let remaining = P.Timestamp.diff_ns flow.expires_at (P.Timestamp.of_time_ns now) in
  Float.max 0. (Int64.to_float remaining /. 1e9)
;;

let poll t panel flow =
  let worker connection initialized =
    let open Result.Let_syntax in
    let rec loop () =
      let%bind () = Endpoint.validate panel.endpoint in
      let%bind status = read_status connection initialized in
      match flow_in status flow with
      | Some { phase = Pending; _ } ->
        Eio.Time.sleep t.clock 0.8;
        loop ()
      | Some { phase; _ } -> Ok (status, phase)
      | None -> Ok (status, Dto.Flow_result.Interrupted)
    in
    loop ()
  in
  stop_poll panel;
  let task =
    Scope.start
      panel.scope
      ~f:(fun () ->
        match
          Eio.Time.with_timeout_exn t.clock (remaining t flow) (fun () ->
            checked t panel worker)
        with
        | outcome -> `Observed outcome
        | exception Eio.Time.Timeout -> `Deadline)
      ~on_result:(fun result ->
        Effect.of_thunk (fun () ->
          if current t panel && waiting_for panel flow
          then (
            panel.poll <- None;
            panel.phase <- Profiles;
            (match result with
             | Ok (`Observed (Ok (status, phase))) ->
               update_status panel status;
               panel.notice <- Some (terminal_notice phase)
             | Ok (`Observed (Error error)) -> unavailable panel error
             | Ok `Deadline ->
               panel.status <- None;
               panel.notice <- Some prompt_expired
             | Error _ -> unavailable panel (local_error "Provider polling failed."));
            publish t)))
  in
  panel.poll <- Result.ok task;
  if Result.is_error task
  then unavailable panel (local_error "Provider polling could not start.")
;;

let show_waiting t panel mode flow challenge =
  if Float.(remaining t flow > 0.)
  then (
    panel.phase <- Waiting (mode, flow, challenge);
    poll t panel flow)
  else (
    panel.phase <- Profiles;
    panel.status <- None;
    panel.notice <- Some prompt_expired)
;;

let challenge_mode challenge =
  if Option.is_some (Dto.Private_challenge.with_browser_uri challenge ~f:(fun _ -> ()))
  then Dto.Login_mode.Browser
  else Device
;;

let observed_attempt t panel status receipt =
  let attempt =
    match receipt with
    | Some
        (Receipts.Login (owner, mode), P.Command_receipt.Committed (Provider_login flow))
      when Receipts.same_owner owner t.owner -> Some (mode, flow)
    | _ -> panel.login
  in
  Option.filter attempt ~f:(fun (_, flow) ->
    Option.exists (flow_in status flow) ~f:(fun result ->
      Dto.Flow_result.equal_phase result.phase Pending))
;;

let resume_waiting panel connection (status : Dto.Status_result.t) attempt =
  let open Option.Let_syntax in
  let%bind () = Option.some_if panel.dialog () in
  let%bind profile = panel.chosen in
  let%bind mode, (flow : Dto.Flow_ref.t) = attempt in
  let%bind () = Option.some_if (Dto.Profile_id.equal profile flow.profile) () in
  let permitted =
    List.exists status.profiles ~f:(fun row ->
      Dto.Profile_id.equal row.profile profile
      && Option.exists row.access ~f:(fun access -> access.challenge))
  in
  let challenge =
    if permitted
    then
      Result.ok (challenge connection flow)
      |> Option.filter ~f:(fun challenge ->
        Dto.Login_mode.equal mode (challenge_mode challenge)
        && (Endpoint.local panel.endpoint || Dto.Login_mode.equal mode Device))
    else None
  in
  Some (mode, flow, challenge)
;;

let refresh t panel ?notice () =
  let read connection initialized =
    let open Result.Let_syntax in
    let%bind receipt = Receipts.reconcile t.receipts panel.endpoint connection in
    let%map status = read_status connection initialized in
    let attempt = observed_attempt t panel status receipt in
    status, receipt, attempt, resume_waiting panel connection status attempt
  in
  start t panel read ~deliver:(function
    | Error error -> unavailable panel error
    | Ok (status, receipt, attempt, resumed) ->
      update_status panel status;
      panel.login <- attempt;
      panel.phase <- Profiles;
      panel.notice
      <- (match receipt with
          | Some (_, P.Command_receipt.Committed _) ->
            Some (Confirmation "The original provider operation was confirmed.")
          | Some (operation, Failed error) -> Some (Warning (message ~operation error))
          | Some (_, (Pending _ | Missing | Unavailable)) ->
            Some
              (Warning
                 "The original result is unconfirmed. Check status before another change.")
          | None -> notice);
      Option.iter resumed ~f:(fun (mode, flow, challenge) ->
        if panel.dialog
        then (
          panel.login <- Some (mode, flow);
          show_waiting t panel mode flow challenge)))
;;

let mount ?restore_focus t =
  retire t;
  if t.on_hosts
  then
    Option.iter t.selected ~f:(fun endpoint ->
      match Scope.child t.scope ~name:"Selected provider runtime" with
      | Error _ -> ()
      | Ok scope ->
        let panel =
          { endpoint
          ; scope
          ; status = None
          ; chosen = None
          ; dialog = false
          ; phase = Profiles
          ; notice = None
          ; busy = false
          ; poll = None
          ; restore_focus
          ; login = None
          }
        in
        t.panel <- Some panel;
        refresh t panel ());
  publish t
;;

let select t endpoint =
  Effect.of_thunk (fun () ->
    if not (Option.equal Endpoint.equal t.selected endpoint)
    then (
      t.selected <- endpoint;
      mount t))
;;

let visit t route =
  Effect.of_thunk (fun () ->
    let on_hosts = Ochat_desktop_ui.Workbench.Route.equal route Runtime_hosts in
    if Bool.(t.on_hosts <> on_hosts)
    then (
      t.on_hosts <- on_hosts;
      mount t))
;;

let mutate t panel kind ~operation ~confirmed =
  let request connection initialized =
    let open Result.Let_syntax in
    let%bind idempotency_key = key () in
    Receipts.submit t.receipts panel.endpoint connection kind ~f:(fun () ->
      operation connection initialized idempotency_key)
  in
  start t panel request ~deliver:(function
    | Ok result -> confirmed result
    | Error error ->
      let notice = Warning (message ~operation:kind error) in
      let uncertain = Receipts.occupied t.receipts panel.endpoint in
      let authority_lost =
        P.Error.equal_code error.code Permission_denied
        || P.Error.equal_code error.code Unauthenticated
      in
      if authority_lost then panel.status <- None;
      if
        Client.Observed.observation_changed error
        || P.Error.equal_code error.code Conflict
      then refresh t panel ~notice ()
      else (
        if
          uncertain
          || not
               (match kind with
                | Login _ -> true
                | _ -> false)
        then panel.phase <- Profiles;
        panel.notice <- Some notice))
;;

let observation panel =
  let open Option.Let_syntax in
  let%bind status = panel.status in
  let%bind profile = panel.chosen in
  Dto.Status_result.observation status ~profile
;;

let allowed panel f =
  Option.exists (Option.bind (row panel) ~f:(fun row -> row.access)) ~f
;;

let begin_login t panel mode observation =
  mutate
    t
    panel
    (Login (t.owner, mode))
    ~operation:(fun connection initialized_as idempotency_key ->
      Client.Observed.begin_login
        connection
        ~initialized_as
        observation
        ~mode
        ~idempotency_key)
    ~confirmed:(fun flow ->
      panel.login <- Some (mode, flow);
      let fetch connection _ =
        let challenge = Result.ok (challenge connection flow) in
        Ok
          (Option.filter challenge ~f:(fun value ->
             Dto.Login_mode.equal (challenge_mode value) mode))
      in
      start t panel fetch ~deliver:(function
        | Error error -> unavailable panel error
        | Ok challenge -> show_waiting t panel mode flow challenge))
;;

let cancel_login t panel flow =
  stop_poll panel;
  panel.phase <- Profiles;
  mutate
    t
    panel
    Cancel
    ~operation:(fun connection _ idempotency_key ->
      Client.cancel connection { flow; idempotency_key })
    ~confirmed:(fun result ->
      panel.login <- None;
      refresh t panel ~notice:(terminal_notice result.phase) ())
;;

let logout t panel observation =
  mutate
    t
    panel
    Logout
    ~operation:(fun connection initialized_as idempotency_key ->
      Client.Observed.logout connection ~initialized_as observation ~idempotency_key)
    ~confirmed:(fun result ->
      let notice =
        match result.drain, result.cleanup_pending with
        | Pending, _ ->
          Information "Signed out. This runtime is still finishing prior requests."
        | Drained, true ->
          Information "Signed out. The runtime is still cleaning up prior credentials."
        | Drained, false -> Confirmation "Signed out on this runtime."
      in
      refresh t panel ~notice ())
;;

let choose_default t panel profile expected_revision =
  mutate
    t
    panel
    Select
    ~operation:(fun connection _ idempotency_key ->
      Client.select_profile connection { profile; expected_revision; idempotency_key })
    ~confirmed:(fun _ ->
      refresh
        t
        panel
        ~notice:(Confirmation "The host default changed for future requests.")
        ())
;;

let open_browser t panel flow =
  let request connection _ = challenge connection flow in
  start t panel request ~deliver:(function outcome ->
      if waiting_for panel flow
      then (
        match outcome with
        | Error error ->
          stop_poll panel;
          unavailable panel error
        | Ok challenge ->
          if
            Float.(remaining t flow > 0.)
            && not
                 (Option.value
                    (Dto.Private_challenge.with_browser_uri challenge ~f:t.open_browser)
                    ~default:false)
          then
            panel.notice <- Some (Warning "The system could not open the sign-in page.")))
;;

let is_configured (profile : Dto.Status_result.profile) =
  Dto.Status_result.equal_availability profile.availability Configured
;;

let dismiss t panel =
  stop_poll panel;
  panel.phase <- Profiles;
  panel.dialog <- false;
  panel.restore_focus <- Some (t.serial + 1)
;;

let act t (shown : view) action =
  Effect.of_thunk (fun () ->
    match t.panel with
    | Some panel when current t panel && Int.equal shown.serial t.serial && panel.busy ->
      (match action with
       | Back when panel.dialog -> mount ~restore_focus:(t.serial + 1) t
       | _ -> ())
    | Some panel when current t panel && Int.equal shown.serial t.serial ->
      let ready =
        not (Receipts.occupied t.receipts panel.endpoint || other_pending panel)
      in
      (match action, panel.phase with
       | Manage, Profiles ->
         panel.restore_focus <- None;
         panel.dialog <- true;
         refresh t panel ()
       | Refresh, Waiting (_, flow, _) -> poll t panel flow
       | Refresh, _ -> refresh t panel ()
       | Choose_profile profile, Profiles ->
         Option.iter panel.status ~f:(fun status ->
           if
             List.exists status.profiles ~f:(fun item ->
               Dto.Profile_id.equal item.profile profile)
           then panel.chosen <- Some profile)
       | Sign_in, Profiles when ready ->
         Option.iter
           (List.hd (modes panel))
           ~f:(fun mode ->
             panel.notice <- None;
             panel.phase <- Method mode)
       | Choose_mode mode, Method _
         when List.mem (modes panel) mode ~equal:Dto.Login_mode.equal ->
         panel.phase <- Method mode
       | Begin, Method mode
         when ready && List.mem (modes panel) mode ~equal:Dto.Login_mode.equal ->
         Option.iter (observation panel) ~f:(begin_login t panel mode)
       | Sign_out, Profiles
         when ready
              && allowed panel (fun access -> access.logout)
              && Option.exists (row panel) ~f:is_configured ->
         panel.notice <- None;
         panel.phase <- Confirm_logout
       | Logout, Confirm_logout when ready && allowed panel (fun access -> access.logout)
         -> Option.iter (observation panel) ~f:(logout t panel)
       | Default, Profiles when ready && allowed panel (fun access -> access.select) ->
         let eligible =
           let open Option.Let_syntax in
           let%bind status = panel.status in
           let%bind current = status.selection in
           let%bind profile = Option.filter (row panel) ~f:is_configured in
           Option.some_if
             (not (Dto.Profile_id.equal profile.profile current.profile))
             (profile.profile, current.revision)
         in
         Option.iter eligible ~f:(fun (profile, revision) ->
           choose_default t panel profile revision)
       | Open_browser, Waiting (Browser, flow, _) when Endpoint.local panel.endpoint ->
         open_browser t panel flow
       | Back, Waiting (_, flow, _)
         when ready && allowed panel (fun access -> access.cancel) ->
         cancel_login t panel flow
       | Back, Waiting _ -> dismiss t panel
       | Back, (Method _ | Confirm_logout) -> panel.phase <- Profiles
       | Back, Profiles -> dismiss t panel
       | _ -> ());
      publish t
    | _ -> ())
;;
