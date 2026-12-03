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

type endpoint =
  { connection : Connection.t
  ; initialization : Protocol.Initialize.Response.t
  ; pager : (Client.t, Protocol.Error.t) result
  }

type access =
  | Connected
  | Disconnected
  | Revoked

type t =
  { mutable endpoint : endpoint
  ; mutable access : access
  ; mutable stamp : unit ref
  ; mutable authority_stamp : unit ref
  ; mutable header : Header.t option
  ; mutable snapshot : Snapshot.t
  ; mutable changed : unit Eio.Promise.t * unit Eio.Promise.u
  ; resolve_capture :
      connection:Connection.t -> Trace_receipt.t -> (Capture.t, Protocol.Error.t) result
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

let endpoint connection initialization =
  { connection; initialization; pager = Client.create connection }
;;

let current t =
  match t.access with
  | Disconnected | Revoked -> false
  | Connected ->
    Option.exists
      (Connection.initialization t.endpoint.connection)
      ~f:(phys_equal t.endpoint.initialization)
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
  (match t.access with
   | Connected when not (current t) ->
     (match Connection.initialization t.endpoint.connection with
      | None ->
        t.access <- Disconnected;
        withdraw t Offline
      | Some _ -> withdraw_authority t)
   | Connected | Disconnected | Revoked -> ());
  t.snapshot
;;

let await_after t previous =
  if phys_equal (snapshot t) previous then Eio.Promise.await (fst t.changed)
;;

let create connection ~resolve_capture =
  let open Result.Let_syntax in
  let%bind initialization = initialization connection in
  let endpoint = endpoint connection initialization in
  if
    not
      (Option.exists
         (Connection.initialization connection)
         ~f:(phys_equal initialization))
  then Error (error Lease_stale "Trace authorization changed during initialization")
  else
    Ok
      { endpoint
      ; access = Connected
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
      ; resolve_capture
      }
;;

let page_error (failure : Protocol.Error.t) : Snapshot.status =
  match failure.code with
  | Unauthenticated | Permission_denied | Manifest_unauthorized -> Unauthorized
  | Cursor_expired -> Expired
  | Method_not_found | Incompatible_protocol -> Unsupported
  | Interrupted | Server_shutting_down -> Offline
  | Operation_not_found | Workspace_unavailable -> Unavailable
  | _ -> Failed failure
;;

let permitted t receipt = Trace_receipt.allows receipt t.endpoint.initialization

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
  else (
    match t.endpoint.pager with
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
          let response = Result.bind request ~f:(Client.page pager) in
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

let select t locator =
  let receipt =
    List.find t.snapshot.receipts ~f:(fun receipt ->
      Wire.Locator.equal (Trace_receipt.locator receipt) locator)
  in
  if not (Option.equal Trace_receipt.equal t.snapshot.selected receipt)
  then (
    t.header <- None;
    publish t { t.snapshot with selected = receipt; status = No_receipt };
    match receipt with
    | None -> withdraw t No_receipt
    | Some receipt -> load t ~receipt ~position:Page.first ~poll:None)
;;

let update_receipts t receipts =
  let receipts =
    List.filter receipts ~f:(permitted t)
    |> List.fold ~init:[] ~f:(fun unique receipt ->
      if
        List.length unique >= 24
        || List.exists unique ~f:(fun other ->
          Wire.Locator.equal (Trace_receipt.locator receipt) (Trace_receipt.locator other))
      then unique
      else receipt :: unique)
    |> List.rev
  in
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

let set_receipts t receipts =
  match t.access with
  | Connected | Disconnected -> update_receipts t receipts
  | Revoked -> ()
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
      let connection = t.endpoint.connection in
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
            let%bind capture = t.resolve_capture ~connection receipt in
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

let disconnected t ~connection =
  match t.access with
  | Connected when phys_equal t.endpoint.connection connection ->
    t.access <- Disconnected;
    withdraw t Offline
  | Connected | Disconnected | Revoked -> ()
;;

let reconnect t connection =
  let open Result.Let_syntax in
  let idle = t.endpoint in
  let attempt = ref () in
  t.authority_stamp <- attempt;
  let%bind fresh = initialization connection in
  if phys_equal connection idle.connection
  then Error (error Conflict "Trace reconnect requires a fresh physical connection")
  else if not (same_origin idle.initialization fresh)
  then (
    withdraw_authority t;
    Error (error Permission_denied "Trace reconnect changed host or principal"))
  else (
    t.access <- Disconnected;
    withdraw t Offline;
    let next = endpoint connection fresh in
    if
      (not (phys_equal t.authority_stamp attempt))
      || (not (phys_equal t.endpoint idle))
      || not (Option.exists (Connection.initialization connection) ~f:(phys_equal fresh))
    then Error (error Lease_stale "Trace authorization changed during reconnect")
    else (
      t.endpoint <- next;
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
