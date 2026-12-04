open! Core
module Protocol = Agent_protocol
module Wire = Protocol.Developer_trace_wire
module Capture = Studio_testing.Run_capture
module Connection = Agent_client.Connection
module Client = Agent_client.Developer_trace_connection

module Header = struct
  type t =
    { execution_id : string
    ; submission : Chatml_source.Digest.t
    ; selection : Chatml_source.Digest.t
    }
  [@@deriving equal]

  let of_wire header =
    { execution_id = Wire.Header.execution_id header
    ; submission = Wire.Header.submission_fingerprint header
    ; selection = Wire.Header.selection_fingerprint header
    }
  ;;
end

module Page = struct
  type position =
    { after : Wire.Cursor.t option
    ; history : Wire.Cursor.t option list
    ; number : int
    }

  type t =
    { position : position
    ; events : Wire.Event.t list
    ; next : Wire.Cursor.t option
    ; resume : Wire.Cursor.t option
    ; state : Wire.Page.state
    ; dropped : Wire.Page.drop option
    ; omitted_sites : int
    }

  let first = { after = None; history = []; number = 1 }

  let following t after =
    { after = Some after
    ; history = List.take (t.position.after :: t.position.history) 16
    ; number = t.position.number + 1
    }
  ;;

  let preceding t =
    match t.position.history with
    | [] -> None
    | after :: history -> Some { after; history; number = t.position.number - 1 }
  ;;

  let events t = t.events
  let number t = t.position.number
  let previous t = not (List.is_empty t.position.history)
  let next t = Option.is_some t.next
  let dropped t = t.dropped
  let omitted_sites t = t.omitted_sites

  let terminal t =
    match t.state with
    | Incomplete -> None
    | Complete terminal -> Some terminal
  ;;

  let incomplete t = Option.is_none (terminal t)

  let project position wire =
    { position
    ; events = Wire.Page.events wire
    ; next = Wire.Page.next wire
    ; resume = Wire.Page.resume wire
    ; state = Wire.Page.state wire
    ; dropped = Wire.Page.omitted_after_prefix wire
    ; omitted_sites = Wire.Page.omitted_site_count wire
    }
  ;;

  let include_poll current page =
    if List.is_empty page.events
    then { page with position = current.position; events = current.events }
    else page
  ;;
end

module Source = struct
  type reveal =
    | Revealed
    | Historical

  type t =
    | Closed
    | Reading
    | Authorized of Trace_source.t
    | Historical_excerpt of Trace_source.t
    | Expired
    | Unavailable
    | Denied
    | Failed of Protocol.Error.t
end

module Snapshot = struct
  type status =
    | No_receipt
    | Offline
    | Unauthorized
    | Unsupported
    | Reading
    | No_recording
    | Expired
    | Unavailable
    | Failed of Protocol.Error.t
    | Page of Page.t

  type t =
    { receipts : Trace_receipt.t list
    ; selected : Trace_receipt.t option
    ; status : status
    ; source : Source.t
    ; busy : bool
    }

  let receipts t = t.receipts
  let selected t = t.selected
  let status t = t.status
  let source t = t.source
  let busy t = t.busy
end

type capture_resolver =
  connection:Connection.t -> Trace_receipt.t -> (Capture.t, Protocol.Error.t) result

module Route = struct
  type t =
    { connection : Connection.t
    ; current : unit -> bool
    ; verify : unit -> (unit, Protocol.Error.t) result
    ; resolve_capture : capture_resolver
    }

  let create connection ~current ~verify ~resolve_capture =
    { connection
    ; current
    ; verify
    ; resolve_capture = (fun ~connection:_ _ -> resolve_capture ())
    }
  ;;
end

type endpoint =
  { route : Route.t
  ; initialization : Protocol.Initialize.Response.t
  ; pager : (Client.t, Protocol.Error.t) result
  }

type owner =
  | Fixed of capture_resolver
  | Routed of (Trace_receipt.t -> Route.t option)

type access =
  | Connected
  | Disconnected
  | Revoked

type t =
  { owner : owner
  ; mutable endpoint : endpoint option
  ; mutable access : access
  ; mutable desired : Trace_receipt.t option
  ; mutable activated : bool
  ; mutable stamp : unit ref
  ; mutable authority_stamp : unit ref
  ; mutable header : Header.t option
  ; mutable snapshot : Snapshot.t
  ; mutable changed : unit Eio.Promise.t * unit Eio.Promise.u
  }

let error code message = Protocol.Error.create code ~message ~retryable:false ()

let same_origin (a : Protocol.Initialize.Response.t) (b : Protocol.Initialize.Response.t) =
  Protocol.Id.Server.equal a.server_id b.server_id
  && Protocol.Id.Principal.equal a.principal.id b.principal.id
  && String.equal a.principal.authentication_kind b.principal.authentication_kind
;;

let initialization connection =
  Connection.initialization connection
  |> Result.of_option ~error:(error Invalid_state "Trace reading requires initialization")
;;

let endpoint (route : Route.t) initialization =
  { route
  ; initialization
  ; pager = Result.bind (route.verify ()) ~f:(fun () -> Client.create route.connection)
  }
;;

let endpoint_current endpoint =
  endpoint.route.current ()
  && Option.exists
       (Connection.initialization endpoint.route.connection)
       ~f:(phys_equal endpoint.initialization)
;;

let current t =
  match t.access with
  | Disconnected | Revoked -> false
  | Connected -> Option.exists t.endpoint ~f:endpoint_current
;;

let publish t next =
  let _, wake = t.changed in
  t.snapshot <- next;
  t.changed <- Eio.Promise.create ();
  ignore (Eio.Promise.try_resolve wake () : bool)
;;

let invalidate t = t.stamp <- ref ()

let withdraw t status =
  invalidate t;
  publish t { t.snapshot with status; source = Closed; busy = false }
;;

let withdraw_authority t =
  t.access <- Revoked;
  t.header <- None;
  t.snapshot <- { t.snapshot with receipts = []; selected = None };
  withdraw t Unauthorized
;;

let snapshot t =
  (match t.access, t.endpoint, t.owner with
   | Connected, Some endpoint, Fixed _ when not (endpoint_current endpoint) ->
     (match Connection.initialization endpoint.route.connection with
      | None ->
        t.access <- Disconnected;
        withdraw t Offline
      | Some _ -> withdraw_authority t)
   | Connected, Some endpoint, Routed _ when not (endpoint_current endpoint) ->
     t.endpoint <- None;
     t.header <- None;
     t.snapshot <- { t.snapshot with receipts = []; selected = None };
     withdraw t Unauthorized
   | _ -> ());
  t.snapshot
;;

let await_after t previous =
  if phys_equal (snapshot t) previous then Eio.Promise.await (fst t.changed)
;;

let empty owner endpoint =
  { endpoint
  ; owner
  ; access = Connected
  ; desired = None
  ; activated = false
  ; stamp = ref ()
  ; authority_stamp = ref ()
  ; header = None
  ; snapshot =
      { receipts = []
      ; selected = None
      ; status = No_receipt
      ; source = Closed
      ; busy = false
      }
  ; changed = Eio.Promise.create ()
  }
;;

let fixed_route connection resolve_capture : Route.t =
  { connection; current = (fun () -> true); verify = (fun () -> Ok ()); resolve_capture }
;;

let create connection ~resolve_capture =
  let open Result.Let_syntax in
  let%bind initialization = initialization connection in
  let endpoint = endpoint (fixed_route connection resolve_capture) initialization in
  if endpoint_current endpoint
  then Ok (empty (Fixed resolve_capture) (Some endpoint))
  else Error (error Lease_stale "Trace authorization changed during initialization")
;;

let create_routed ~route = empty (Routed route) None

let page_error (failure : Protocol.Error.t) : Snapshot.status =
  match failure.code with
  | Unauthenticated | Permission_denied | Manifest_unauthorized -> Unauthorized
  | Cursor_expired -> Expired
  | Method_not_found | Incompatible_protocol -> Unsupported
  | Interrupted | Server_shutting_down -> Offline
  | Operation_not_found | Workspace_unavailable -> Unavailable
  | _ -> Failed failure
;;

let permitted t receipt =
  Option.exists t.endpoint ~f:(fun endpoint ->
    Trace_receipt.allows receipt endpoint.initialization)
;;

let authorized_route lookup receipt =
  let open Option.Let_syntax in
  let%bind (route : Route.t) = lookup receipt in
  let%bind initialization = Connection.initialization route.connection in
  Option.some_if
    (route.current () && Trace_receipt.allows receipt initialization)
    (route, initialization)
;;

let same_route t (route : Route.t) initialization =
  Option.exists t.endpoint ~f:(fun endpoint ->
    phys_equal endpoint.route.connection route.connection
    && phys_equal endpoint.initialization initialization
    && endpoint_current endpoint)
;;

let request_current t stamp receipt =
  current t
  && phys_equal stamp t.stamp
  && permitted t receipt
  && Option.exists t.snapshot.selected ~f:(Trace_receipt.equal receipt)
;;

let finish_if_current t stamp receipt f =
  if request_current t stamp receipt then f ();
  ignore (snapshot t : Snapshot.t)
;;

let load t ~receipt ~position ~poll =
  invalidate t;
  let stamp = t.stamp in
  if not (current t)
  then withdraw t Offline
  else if not (permitted t receipt)
  then withdraw t Unauthorized
  else if Trace_receipt.equal_kind (Trace_receipt.kind receipt) Check
  then withdraw t No_recording
  else (
    let endpoint = Option.value_exn t.endpoint in
    match endpoint.pager with
    | Error error -> withdraw t (page_error error)
    | Ok pager ->
      let limits = Client.capabilities pager |> Wire.Capabilities.limits in
      let limit = Int.min 2 (Wire.Limits.max_page_items limits) in
      let request =
        Wire.Page_request.create
          ~limits
          ~locator:(Trace_receipt.locator receipt)
          ~after:position.Page.after
          ~limit
      in
      let old_status = t.snapshot.status in
      let status =
        match old_status with
        | Page _ as visible -> visible
        | _ -> Snapshot.Reading
      in
      publish t { t.snapshot with status; busy = true; source = Closed };
      Exn.protect
        ~finally:(fun () ->
          if request_current t stamp receipt && t.snapshot.busy
          then publish t { t.snapshot with status = old_status; busy = false })
        ~f:(fun () ->
          let response =
            let open Result.Let_syntax in
            let%bind () = endpoint.route.verify () in
            if request_current t stamp receipt
            then Result.bind request ~f:(Client.page pager)
            else Error (error Lease_stale "Trace authorization changed")
          in
          finish_if_current t stamp receipt (fun () ->
            let status : Snapshot.status =
              match response with
              | Error error -> page_error error
              | Ok Unavailable -> No_recording
              | Ok Expired -> Expired
              | Ok (Retained wire) ->
                let observed = Wire.Page.header wire in
                let header = Header.of_wire observed in
                if
                  Trace_receipt.matches_header receipt observed
                  && Option.for_all t.header ~f:(Header.equal header)
                then (
                  t.header <- Some header;
                  let page = Page.project position wire in
                  Page
                    (Option.value_map poll ~default:page ~f:(fun prior ->
                       Page.include_poll prior page)))
                else
                  Failed
                    (error Conflict "Trace page changed execution or capture identity")
            in
            let changed = { t.snapshot with status; busy = false } in
            publish t changed)))
;;

let select_fixed t receipt =
  if not (Option.equal Trace_receipt.equal t.snapshot.selected receipt)
  then (
    t.header <- None;
    publish t { t.snapshot with selected = receipt; status = No_receipt };
    match receipt with
    | None -> withdraw t No_receipt
    | Some receipt -> load t ~receipt ~position:Page.first ~poll:None)
;;

let clear_routed t status =
  t.endpoint <- None;
  t.header <- None;
  t.snapshot <- { t.snapshot with selected = None };
  withdraw t status
;;

let select_routed t lookup receipt =
  match authorized_route lookup receipt with
  | None -> clear_routed t Unauthorized
  | Some (route, initialization)
    when same_route t route initialization
         && Option.exists t.snapshot.selected ~f:(Trace_receipt.equal receipt) ->
    publish t { t.snapshot with selected = Some receipt }
  | Some (route, initialization) ->
    (* Page capabilities can yield. Withdraw the old page before acquiring them
       and keep the resulting endpoint only for this exact selection attempt. *)
    t.header <- None;
    t.endpoint <- None;
    invalidate t;
    let stamp = t.stamp in
    publish
      t
      { t.snapshot with
        selected = Some receipt
      ; status = Reading
      ; source = Closed
      ; busy = true
      };
    Exn.protect
      ~finally:(fun () ->
        if phys_equal stamp t.stamp && t.snapshot.busy then clear_routed t Unavailable)
      ~f:(fun () ->
        let endpoint = endpoint route initialization in
        if phys_equal stamp t.stamp
        then
          if endpoint_current endpoint
          then (
            t.endpoint <- Some endpoint;
            load t ~receipt ~position:Page.first ~poll:None)
          else clear_routed t Unauthorized)
;;

let select_receipt t exact =
  let receipt = List.find t.snapshot.receipts ~f:(Trace_receipt.equal exact) in
  match t.owner, receipt with
  | Fixed _, _ -> select_fixed t receipt
  | Routed lookup, Some receipt ->
    t.activated <- true;
    t.desired <- Some receipt;
    select_routed t lookup receipt
  | Routed _, None -> ()
;;

let select t locator =
  let receipt =
    List.find t.snapshot.receipts ~f:(fun receipt ->
      Wire.Locator.equal (Trace_receipt.locator receipt) locator)
  in
  match receipt, t.owner with
  | Some receipt, _ -> select_receipt t receipt
  | None, Fixed _ -> select_fixed t None
  | None, Routed _ -> ()
;;

let latest receipts =
  Option.first_some
    (List.find receipts ~f:(fun receipt ->
       not (Trace_receipt.equal_kind (Trace_receipt.kind receipt) Check)))
    (List.hd receipts)
;;

let active t =
  match t.owner with
  | Fixed _ -> true
  | Routed _ -> t.activated
;;

let restore_routed t lookup =
  match t.desired with
  | Some desired ->
    (match List.find t.snapshot.receipts ~f:(Trace_receipt.equal desired) with
     | Some receipt -> select_routed t lookup receipt
     | None -> clear_routed t Unauthorized)
  | None -> Option.iter (latest t.snapshot.receipts) ~f:(select_receipt t)
;;

let activate t =
  match t.owner with
  | Fixed _ ->
    let snapshot = snapshot t in
    if Option.is_none snapshot.selected
    then Option.iter (latest snapshot.receipts) ~f:(select_receipt t)
  | Routed lookup ->
    t.activated <- true;
    restore_routed t lookup
;;

let bounded_receipts receipts ~permitted =
  let receipts =
    List.filter receipts ~f:permitted
    |> List.fold ~init:[] ~f:(fun unique receipt ->
      if
        List.length unique >= 24
        || List.exists unique ~f:(fun other ->
          Wire.Locator.equal (Trace_receipt.locator receipt) (Trace_receipt.locator other))
      then unique
      else receipt :: unique)
    |> List.rev
  in
  receipts
;;

let update_fixed_receipts t receipts =
  let receipts = bounded_receipts receipts ~permitted:(permitted t) in
  let selected =
    Option.bind t.snapshot.selected ~f:(fun current ->
      let locator = Trace_receipt.locator current in
      List.find receipts ~f:(fun next ->
        Wire.Locator.equal locator (Trace_receipt.locator next)))
  in
  publish t { t.snapshot with receipts };
  match Option.first_some selected (List.hd receipts) with
  | Some selected when Option.exists t.snapshot.selected ~f:(Trace_receipt.equal selected)
    -> publish t { t.snapshot with selected = Some selected }
  | Some selected -> select t (Trace_receipt.locator selected)
  | None ->
    t.header <- None;
    publish t { t.snapshot with selected = None };
    withdraw t (if current t then No_receipt else Offline)
;;

let set_receipts t ?select receipts =
  match t.owner, t.access with
  | Fixed _, (Connected | Disconnected) ->
    update_fixed_receipts t receipts;
    Option.iter select ~f:(select_receipt t)
  | Fixed _, Revoked -> ()
  | Routed lookup, _ ->
    let receipts =
      bounded_receipts receipts ~permitted:(fun receipt ->
        Option.is_some (authorized_route lookup receipt))
    in
    publish t { t.snapshot with receipts };
    Option.iter select ~f:(fun exact ->
      if List.exists receipts ~f:(Trace_receipt.equal exact)
      then (
        t.activated <- true;
        t.desired <- Some exact));
    if t.activated then restore_routed t lookup
;;

let with_page t f =
  match (snapshot t).status, t.snapshot.selected with
  | Page page, Some selected when not t.snapshot.busy -> f selected page
  | _ -> ()
;;

let previous t =
  with_page t (fun receipt page ->
    Option.iter (Page.preceding page) ~f:(fun position ->
      load t ~receipt ~position ~poll:None))
;;

let next t =
  with_page t (fun receipt page ->
    Option.iter page.next ~f:(fun cursor ->
      load t ~receipt ~position:(Page.following page cursor) ~poll:None))
;;

let resume t =
  match (snapshot t).status, t.snapshot.selected with
  | Page page, Some receipt
    when Page.incomplete page && Option.is_none page.next && not t.snapshot.busy ->
    let position =
      Option.value_map page.resume ~default:page.position ~f:(Page.following page)
    in
    load t ~receipt ~position ~poll:(Some page)
  | (No_recording | Unavailable | Failed _), Some receipt when not t.snapshot.busy ->
    load t ~receipt ~position:Page.first ~poll:None
  | _ -> ()
;;

let source_error (failure : Protocol.Error.t) : Source.t =
  match failure.code with
  | Permission_denied | Unauthenticated | Manifest_unauthorized -> Denied
  | Cursor_expired | Lease_stale -> Expired
  | Operation_not_found | Workspace_unavailable | Blob_unavailable -> Unavailable
  | _ -> Failed failure
;;

let open_source t ~sequence =
  match (snapshot t).status, t.snapshot.selected with
  | Page page, Some receipt when not t.snapshot.busy ->
    let location =
      List.find page.events ~f:(fun event ->
        Int64.equal sequence (Wire.Event.sequence event))
      |> Option.bind ~f:Wire.Event.site
    in
    Option.bind location ~f:(fun location ->
      invalidate t;
      let stamp = t.stamp in
      let still_selected () = request_current t stamp receipt in
      let route = (Option.value_exn t.endpoint).route in
      let connection = route.connection in
      publish t { t.snapshot with source = Reading };
      Exn.protect
        ~finally:(fun () ->
          match t.snapshot.source with
          | Reading when still_selected () ->
            publish t { t.snapshot with source = Closed }
          | _ -> ())
        ~f:(fun () ->
          let result =
            let open Result.Let_syntax in
            let%bind () = route.verify () in
            let%bind capture =
              if still_selected ()
              then route.resolve_capture ~connection receipt
              else Error (error Lease_stale "Trace source authorization changed")
            in
            if not (still_selected ())
            then Error (error Lease_stale "Trace source authorization changed")
            else if
              not
                (Capture.Summary.equal
                   (Capture.summary capture)
                   (Trace_receipt.capture receipt))
            then Error (error Operation_not_found "The original capture is unavailable")
            else Trace_source.read capture ~connection location
          in
          if still_selected ()
          then (
            match result with
            | Error error ->
              publish t { t.snapshot with source = source_error error };
              None
            | Ok excerpt ->
              publish t { t.snapshot with source = Authorized excerpt };
              Some (receipt, excerpt))
          else (
            ignore (snapshot t : Snapshot.t);
            None)))
  | _ -> None
;;

let can_reveal t excerpt =
  match (snapshot t).source with
  | Authorized current -> phys_equal current excerpt
  | Closed | Reading | Historical_excerpt _ | Expired | Unavailable | Denied | Failed _ ->
    false
;;

let navigation_guard t excerpt =
  if can_reveal t excerpt
  then (
    let stamp = t.stamp in
    Option.map t.snapshot.selected ~f:(fun receipt () -> request_current t stamp receipt))
  else None
;;

let finish_source t excerpt (reveal : Source.reveal) =
  if can_reveal t excerpt
  then (
    let source : Source.t =
      match reveal with
      | Revealed -> Closed
      | Historical -> Historical_excerpt excerpt
    in
    publish t { t.snapshot with source })
;;

let dismiss_source t =
  match t.snapshot.source with
  | Closed -> ()
  | Reading
  | Authorized _
  | Historical_excerpt _
  | Expired
  | Unavailable
  | Denied
  | Failed _ ->
    invalidate t;
    publish t { t.snapshot with source = Closed }
;;

let deactivate t =
  match t.owner with
  | Fixed _ -> dismiss_source t
  | Routed _ ->
    t.activated <- false;
    clear_routed t No_receipt
;;

let disconnected t ~connection =
  match t.access, t.endpoint with
  | Connected, Some endpoint when phys_equal endpoint.route.connection connection ->
    t.access <- Disconnected;
    withdraw t Offline
  | _ -> ()
;;

let reconnect_fixed t idle resolve_capture connection =
  let open Result.Let_syntax in
  let attempt = ref () in
  t.authority_stamp <- attempt;
  let%bind fresh = initialization connection in
  if phys_equal connection idle.route.connection
  then Error (error Conflict "Trace reconnect requires a fresh physical connection")
  else if not (same_origin idle.initialization fresh)
  then (
    withdraw_authority t;
    Error (error Permission_denied "Trace reconnect changed host or principal"))
  else (
    t.access <- Disconnected;
    withdraw t Offline;
    let next = endpoint (fixed_route connection resolve_capture) fresh in
    if
      (not (phys_equal t.authority_stamp attempt))
      || (not (Option.exists t.endpoint ~f:(phys_equal idle)))
      || not (Option.exists (Connection.initialization connection) ~f:(phys_equal fresh))
    then Error (error Lease_stale "Trace authorization changed during reconnect")
    else (
      t.endpoint <- Some next;
      t.access <- Connected;
      let receipts = List.filter t.snapshot.receipts ~f:(permitted t) in
      publish t { t.snapshot with receipts };
      match t.snapshot.selected with
      | None ->
        withdraw t No_receipt;
        Ok ()
      | Some receipt when permitted t receipt ->
        load t ~receipt ~position:Page.first ~poll:None;
        Ok ()
      | Some _ ->
        t.header <- None;
        publish t { t.snapshot with selected = None };
        withdraw t Unauthorized;
        Ok ()))
;;

let reconnect t connection =
  match t.owner, t.endpoint with
  | Fixed resolve_capture, Some idle -> reconnect_fixed t idle resolve_capture connection
  | _ -> Error (error Invalid_state "A routed trace follows its owning Studio connection")
;;
