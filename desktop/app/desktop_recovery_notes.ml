open! Core
module P = Agent_protocol
module Share = P.Recovery_note_share_control
module Delivery = P.Recovery_note_delivery_control
module Read = P.Recovery_note_read
module Client = Agent_client.Recovery_windows.Selected
module Requests = Desktop_recovery_note_requests
module Effect = Bonsai.Effect

type basis =
  { source : Share.Source.t
  ; permissions : Client.note_access
  }

type access =
  { basis : unit -> basis option
  ; visible : unit -> bool
  ; changed : unit -> unit
  ; after : float -> (unit -> unit) -> unit
  ; read :
      'a.
      still_selected:(unit -> bool)
      -> (Client.t -> ('a, P.Error.t) result)
      -> apply:(('a, P.Error.t) result -> unit)
      -> unit
  ; write :
      still_selected:(unit -> bool)
      -> (Client.t -> (Share.Receipt.t, P.Error.t) result)
      -> record:((Share.Receipt.t, P.Error.t) result -> unit)
      -> apply:((unit, P.Error.t) result -> unit)
      -> unit
  }

type disclosure =
  | Owned of Share.Selection.t
  | Received of Share.Reference.t
[@@deriving equal]

type body =
  | Closed
  | Opening of disclosure
  | Open of disclosure * string

type duration =
  | One_hour
  | One_day
[@@deriving equal, enumerate]

type sharing =
  { note : Read.Metadata.t
  ; expected : Share.Basis.t
  ; choices : P.Session_catalog.t list
  ; recipient : P.Session_catalog.t option
  ; confirmed : Delivery.Recipient.t option
  ; duration : duration
  ; has_next : bool
  ; has_previous : bool
  }

type dialog =
  | Sharing of sharing
  | Revoking of Delivery.Issued.t

type review =
  { dialog : dialog
  ; busy : bool
  ; message : string option
  ; can_submit : bool
  }

type share_form =
  { note : Read.Metadata.t
  ; expected : Share.Basis.t
  ; mutable catalog : P.Session_catalog.t P.Page.t
  ; mutable pages : P.Page.Cursor.t option list
  ; mutable recipient : (P.Session_catalog.t * Delivery.Recipient.t option) option
  ; mutable duration : duration
  }

type draft =
  | Share_note of share_form
  | Revoke_share of Delivery.Issued.t * Share.Basis.t

type form =
  { id : int
  ; draft : draft
  ; mutable busy : bool
  ; mutable issue : string option
  }

type receipt =
  { intent : Requests.intent
  ; mutable uncertain : bool
  }

type owner =
  { mutable receipt : receipt option
  ; mutable writing : bool
  }

type catalog =
  { catalog : (int64 * Read.Metadata.t list) option
  ; management : Requests.management option
  ; received : Delivery.Received.t list
  ; issue : string option
  ; retry : bool
  }

type t =
  { owner : owner
  ; mutable basis : basis option
  ; mutable epoch : int
  ; mutable catalog : catalog option
  ; mutable loading : bool
  ; mutable form : form option
  ; mutable form_id : int
  ; mutable body : body
  ; mutable body_version : int
  ; mutable last_verified : P.Timestamp.t option
  ; mutable ticking : bool
  ; mutable notice : string option
  }

let own () = { receipt = None; writing = false }
let has_receipt owner = Option.is_some owner.receipt

let mount owner =
  { owner
  ; basis = None
  ; epoch = 0
  ; catalog = None
  ; loading = false
  ; form = None
  ; form_id = 0
  ; body = Closed
  ; body_version = 0
  ; last_verified = None
  ; ticking = false
  ; notice = None
  }
;;

let clear_body t =
  t.body <- Closed;
  t.body_version <- t.body_version + 1;
  t.last_verified <- None
;;

let hide t =
  t.epoch <- t.epoch + 1;
  t.basis <- None;
  t.catalog <- None;
  t.loading <- false;
  t.form <- None;
  t.ticking <- false;
  t.notice <- None;
  clear_body t
;;

let same_basis (left : basis) (right : basis) =
  Requests.same_incarnation left.source right.source
  && P.Id.Attachment.equal left.source.attachment_id right.source.attachment_id
  && Bool.equal left.permissions.owned right.permissions.owned
  && Bool.equal left.permissions.received right.permissions.received
  && Bool.equal left.permissions.read_shared right.permissions.read_shared
  && Bool.equal left.permissions.manage right.permissions.manage
;;

let visible_basis access = if access.visible () then access.basis () else None

let is_current t access basis epoch =
  Int.equal t.epoch epoch && Option.exists (visible_basis access) ~f:(same_basis basis)
;;

let applicable t access =
  Option.filter (visible_basis access) ~f:(fun basis ->
    Option.exists t.basis ~f:(same_basis basis))
;;

let from_result enabled request =
  if enabled then request () |> Result.map ~f:Option.some else Ok None
;;

let fetch client { source; permissions } =
  let owned =
    from_result permissions.owned (fun () -> Client.Owned_notes.list client source)
  in
  let received =
    from_result permissions.received (fun () -> Requests.list_received client source)
  in
  let management =
    from_result permissions.manage (fun () -> Requests.management client source)
  in
  let errors =
    List.filter_opt [ Result.error owned; Result.error received; Result.error management ]
  in
  let issue =
    if Result.is_error management
    then Some "Sharing status could not be verified. Refresh to try again."
    else if not (List.is_empty errors)
    then Some "Some recovery notes could not be verified. Refresh to try again."
    else None
  in
  let retry =
    List.exists errors ~f:(fun (error : P.Error.t) ->
      error.retryable || P.Error.equal_code error.code Conflict)
  in
  { catalog = Result.ok owned |> Option.join
  ; management = Result.ok management |> Option.join
  ; received = Result.ok received |> Option.join |> Option.value ~default:[]
  ; issue
  ; retry
  }
;;

let unexpired expires_at = P.Timestamp.compare (P.Timestamp.now ()) expires_at < 0

let can_open (catalog : catalog) = function
  | Owned selection ->
    Option.exists catalog.catalog ~f:(fun (_, notes) ->
      List.exists notes ~f:(fun note -> Share.Selection.equal selection note.selection))
  | Received reference ->
    List.exists catalog.received ~f:(fun row ->
      Share.Reference.equal reference row.reference && unexpired row.expires_at)
;;

let update_outline t catalog =
  t.catalog <- Some catalog;
  match t.body with
  | Closed -> ()
  | Opening disclosure | Open (disclosure, _) ->
    if can_open catalog disclosure
    then t.last_verified <- Some (P.Timestamp.now ())
    else clear_body t
;;

let rec refresh_basis ?(retry = true) t access basis =
  if not t.loading
  then (
    t.loading <- true;
    let epoch = t.epoch in
    let still_selected () = is_current t access basis epoch in
    access.read
      ~still_selected
      (fun client -> Ok (fetch client basis))
      ~apply:(fun result ->
        if still_selected ()
        then (
          t.loading <- false;
          (match result with
           | Ok catalog ->
             update_outline t catalog;
             if retry && catalog.retry
             then
               access.after 0.300 (fun () ->
                 if still_selected () && Option.exists t.catalog ~f:(phys_equal catalog)
                 then refresh_basis ~retry:false t access basis)
           | Error _ ->
             t.catalog <- None;
             t.notice <- Some "Recovery notes could not be verified.";
             clear_body t);
          access.changed ())))
;;

let observe t access =
  let basis = visible_basis access in
  if not (Option.equal same_basis t.basis basis)
  then (
    hide t;
    t.basis <- basis;
    Option.iter basis ~f:(fun basis ->
      if basis.permissions.owned || basis.permissions.received
      then refresh_basis t access basis))
;;

let refresh t access =
  Effect.of_thunk (fun () ->
    Option.iter (applicable t access) ~f:(fun basis ->
      t.notice <- None;
      refresh_basis t access basis;
      access.changed ()))
;;

let lease_current t =
  Option.exists t.last_verified ~f:(fun observed ->
    let elapsed = P.Timestamp.diff_ns (P.Timestamp.now ()) observed in
    Int64.(elapsed >= 0L && elapsed < 3_000_000_000L))
;;

let verify_disclosure client source = function
  | Owned selection ->
    let%map.Result _, notes = Client.Owned_notes.list client source in
    List.exists notes ~f:(fun note -> Share.Selection.equal note.selection selection)
  | Received reference ->
    let%map.Result notes = Requests.list_received client source in
    List.exists notes ~f:(fun note ->
      Share.Reference.equal note.reference reference && unexpired note.expires_at)
;;

let rec verify_displayed t access basis =
  if not t.ticking
  then (
    t.ticking <- true;
    let epoch = t.epoch in
    access.after 1. (fun () ->
      if Int.equal t.epoch epoch
      then (
        t.ticking <- false;
        if is_current t access basis epoch
        then (
          match t.body with
          | Closed | Opening _ -> ()
          | Open (selection, _) ->
            if not (lease_current t)
            then (
              clear_body t;
              refresh_basis t access basis;
              access.changed ())
            else (
              let version = t.body_version in
              let still_selected () =
                is_current t access basis epoch && Int.equal version t.body_version
              in
              access.read
                ~still_selected
                (fun client -> verify_disclosure client basis.source selection)
                ~apply:(fun result ->
                  if still_selected ()
                  then (
                    (match result with
                     | Ok true -> t.last_verified <- Some (P.Timestamp.now ())
                     | Ok false | Error _ ->
                       clear_body t;
                       refresh_basis t access basis);
                    access.changed ()));
              verify_displayed t access basis)))))
;;

let disclose t access selection =
  Effect.of_thunk (fun () ->
    match applicable t access, t.catalog with
    | Some basis, Some catalog
      when can_open catalog selection
           &&
           match selection with
           | Owned _ -> basis.permissions.owned
           | Received _ -> basis.permissions.read_shared ->
      clear_body t;
      t.body <- Opening selection;
      t.notice <- None;
      let epoch = t.epoch
      and version = t.body_version in
      let still_selected () =
        is_current t access basis epoch && Int.equal version t.body_version
      in
      let request client =
        match selection with
        | Owned selection -> Client.Owned_notes.read client basis.source selection
        | Received reference ->
          let open Result.Let_syntax in
          let%map reply =
            Client.read_shared_note
              client
              P.Recovery_note_shared_read.Request.{ recipient = basis.source; reference }
          in
          reply.text
      in
      access.read ~still_selected request ~apply:(fun result ->
        if still_selected ()
        then (
          match result with
          | Ok body when Option.exists t.catalog ~f:(fun c -> can_open c selection) ->
            t.body <- Open (selection, body);
            t.last_verified <- Some (P.Timestamp.now ());
            verify_displayed t access basis;
            access.changed ()
          | Error _ | Ok _ ->
            clear_body t;
            t.notice
            <- Some "This recovery note is no longer available. Refresh to check access.";
            refresh_basis t access basis;
            access.changed ()));
      access.changed ()
    | _ -> ())
;;

let close_body t access =
  Effect.of_thunk (fun () ->
    clear_body t;
    access.changed ())
;;

type notes =
  { catalog_revision : int64 option
  ; owned : Read.Metadata.t list
  ; issued : Delivery.Issued.t list
  ; received : Delivery.Received.t list
  ; can_read_shared : bool
  ; can_manage : bool
  ; body : body
  ; message : string option
  ; management_available : bool
  ; checking_receipt : bool
  ; uncertain : bool
  }

type presentation =
  | Checking
  | Unavailable of string
  | Notes of notes

let present t access =
  match applicable t access, t.catalog with
  | None, _ -> Checking
  | Some basis, None ->
    if t.loading
    then Checking
    else if not (basis.permissions.owned || basis.permissions.received)
    then Unavailable "This runtime does not provide recovery notes."
    else Unavailable "Recovery notes could not be verified."
  | Some basis, Some catalog ->
    let catalog_revision, owned =
      Option.value_map catalog.catalog ~default:(None, []) ~f:(fun (revision, notes) ->
        Some revision, notes)
    in
    let body =
      match t.body with
      | Closed -> Closed
      | Opening selection when can_open catalog selection -> t.body
      | Open (selection, _) when can_open catalog selection && lease_current t -> t.body
      | _ -> Closed
    in
    Notes
      { catalog_revision
      ; owned
      ; issued =
          Option.value_map catalog.management ~default:[] ~f:(fun value -> value.issued)
      ; received =
          List.filter catalog.received ~f:(fun value -> unexpired value.expires_at)
      ; can_read_shared = basis.permissions.read_shared
      ; can_manage = Option.is_some catalog.management && not (has_receipt t.owner)
      ; body
      ; message = Option.first_some t.notice catalog.issue
      ; management_available = basis.permissions.manage
      ; checking_receipt = t.owner.writing
      ; uncertain =
          Option.exists t.owner.receipt ~f:(fun pending ->
            pending.uncertain
            && Requests.same_incarnation basis.source (Requests.source pending.intent))
      }
;;

let form t access =
  let%bind.Option _ = applicable t access in
  t.form
;;

let form_id form = form.id

let review (form : form) =
  match form.draft with
  | Revoke_share (issued, _) ->
    { dialog = Revoking issued
    ; busy = form.busy
    ; message = form.issue
    ; can_submit = (not form.busy) && unexpired issued.expires_at
    }
  | Share_note share ->
    let confirmed = Option.bind share.recipient ~f:snd in
    { dialog =
        Sharing
          { note = share.note
          ; expected = share.expected
          ; choices = share.catalog.items
          ; recipient = Option.map share.recipient ~f:fst
          ; confirmed
          ; duration = share.duration
          ; has_next = Option.is_some share.catalog.next_cursor
          ; has_previous = List.length share.pages > 1
          }
    ; busy = form.busy
    ; message = form.issue
    ; can_submit = (not form.busy) && Option.is_some confirmed
    }
;;

let same_form t form = Option.exists t.form ~f:(phys_equal form)

let fresh_form t draft =
  t.form_id <- t.form_id + 1;
  let result = { id = t.form_id; draft; busy = false; issue = None } in
  t.form <- Some result;
  result
;;

let load_page t access basis form share pages =
  let cursor = List.hd_exn pages in
  form.busy <- true;
  form.issue <- None;
  share.recipient <- None;
  let epoch = t.epoch in
  let still_selected () = is_current t access basis epoch && same_form t form in
  access.read
    ~still_selected
    (fun client -> Client.recipient_candidates client ?cursor ())
    ~apply:(fun result ->
      if still_selected ()
      then (
        form.busy <- false;
        (match result with
         | Ok page ->
           let items =
             List.filter page.items ~f:(fun row ->
               (not row.archived)
               && P.Session_lifecycle.Result.Admission.equal row.admission Automatic
               && not
                    (P.Id.Session.equal
                       row.session.id
                       (P.Session_ref.session_id basis.source.session)))
           in
           share.pages <- pages;
           share.catalog <- { page with items }
         | Error _ ->
           form.issue
           <- Some "Recipient choices could not be verified. Close and reopen to refresh.");
        access.changed ()));
  access.changed ()
;;

let open_share t access note =
  Effect.of_thunk (fun () ->
    match applicable t access, t.catalog with
    | Some basis, Some { management = Some management; _ }
      when basis.permissions.manage
           && (not (has_receipt t.owner))
           && Option.is_none t.form ->
      let catalog_matches =
        Option.exists t.catalog ~f:(fun catalog ->
          Option.exists catalog.catalog ~f:(fun (revision, _) ->
            Int64.equal revision management.basis.catalog_revision
            && can_open catalog (Owned note.Read.Metadata.selection)))
      in
      if catalog_matches
      then (
        clear_body t;
        let draft =
          { note
          ; expected = management.basis
          ; catalog = { items = []; next_cursor = None }
          ; pages = []
          ; recipient = None
          ; duration = One_hour
          }
        in
        let form = fresh_form t (Share_note draft) in
        load_page t access basis form draft [ None ])
      else (
        t.notice <- Some "The note catalog changed. Refresh before sharing.";
        access.changed ())
    | _ -> ())
;;

let open_revoke t access issued =
  Effect.of_thunk (fun () ->
    match applicable t access, t.catalog with
    | Some basis, Some { management = Some management; _ }
      when basis.permissions.manage
           && (not (has_receipt t.owner))
           && Option.is_none t.form
           && Delivery.Status.equal issued.Delivery.Issued.status Shared
           && unexpired issued.expires_at
           && List.exists management.issued ~f:(Delivery.Issued.equal issued) ->
      clear_body t;
      ignore (fresh_form t (Revoke_share (issued, management.basis)) : form);
      access.changed ()
    | _ -> ())
;;

let choose t access form row =
  Effect.of_thunk (fun () ->
    match applicable t access, form.draft with
    | Some basis, Share_note share
      when same_form t form
           && (not form.busy)
           && List.exists share.catalog.items ~f:(phys_equal row) ->
      form.busy <- true;
      form.issue <- None;
      share.recipient <- Some (row, None);
      let epoch = t.epoch in
      let still_selected () = is_current t access basis epoch && same_form t form in
      access.read
        ~still_selected
        (fun client -> Requests.observe_recipient client basis.source row)
        ~apply:(fun result ->
          if still_selected ()
          then (
            form.busy <- false;
            (match result with
             | Ok observed -> share.recipient <- Some (row, Some observed)
             | Error _ ->
               form.issue
               <- Some "This recipient is unavailable. Choose another session or refresh.");
            access.changed ()));
      access.changed ()
    | _ -> ())
;;

let page t access form direction =
  Effect.of_thunk (fun () ->
    match applicable t access, form.draft with
    | Some basis, Share_note share when same_form t form && not form.busy ->
      (match direction with
       | `Next ->
         Option.iter share.catalog.next_cursor ~f:(fun cursor ->
           load_page t access basis form share (Some cursor :: List.take share.pages 31))
       | `Previous ->
         (match share.pages with
          | _ :: (_ :: _ as retained) -> load_page t access basis form share retained
          | _ -> ()))
    | _ -> ())
;;

let duration t access form value =
  Effect.of_thunk (fun () ->
    match form.draft with
    | Share_note share when same_form t form && not form.busy ->
      share.duration <- value;
      access.changed ()
    | _ -> ())
;;

let dismiss t access form =
  Effect.of_thunk (fun () ->
    if same_form t form
    then (
      t.form <- None;
      access.changed ()))
;;

let ambiguous (error : P.Error.t) =
  error.retryable
  ||
  match error.code with
  | Interrupted | Persistence_error | Internal_error | Server_shutting_down -> true
  | _ -> false
;;

let invoke t access basis receipt =
  t.owner.writing <- true;
  let epoch = t.epoch in
  let still_selected () = is_current t access basis epoch in
  access.write
    ~still_selected
    (fun client -> Requests.send receipt.intent client ~source:basis.source)
    ~record:(fun result ->
      t.owner.writing <- false;
      match result with
      | Error error when receipt.uncertain || ambiguous error -> receipt.uncertain <- true
      | Ok _ | Error _ -> t.owner.receipt <- None)
    ~apply:(fun result ->
      if still_selected ()
      then (
        t.notice
        <- Some
             (match result with
              | Ok () ->
                (match receipt.intent with
                 | Deliver _ -> "Shared with the selected session."
                 | Revoke _ -> "Share revoked.")
              | Error _ when receipt.uncertain ->
                "Check the original request before sending another change."
              | Error _ -> "Recovery note access changed. Review the latest status.");
        refresh_basis t access basis;
        access.changed ()));
  access.changed ()
;;

let submit t access form =
  Effect.of_thunk (fun () ->
    match applicable t access with
    | Some basis
      when same_form t form
           && (review form).can_submit
           && basis.permissions.manage
           && not (has_receipt t.owner) ->
      let open Result.Let_syntax in
      let intent =
        let%bind key =
          P.Id.Transaction.create ()
          |> P.Id.Transaction.to_string
          |> P.Idempotency_key.of_string
        in
        match form.draft with
        | Revoke_share (issued, expected) ->
          Ok
            (Requests.Revoke
               { source = basis.source
               ; basis = expected
               ; reference = issued.reference
               ; key
               })
        | Share_note share ->
          let%bind recipient =
            Option.bind share.recipient ~f:snd
            |> Result.of_option ~error:(P.Error.invalid_request "Choose a recipient.")
          in
          let hours =
            match share.duration with
            | One_hour -> 1
            | One_day -> 24
          in
          let%map expires_at =
            P.Timestamp.add_ms (P.Timestamp.now ()) (hours * 3_600_000)
          in
          Requests.Deliver
            { source = basis.source
            ; recipient
            ; expected = share.expected
            ; selection = share.note.selection
            ; expires_at
            ; key
            }
      in
      (match intent with
       | Ok intent ->
         let receipt = { intent; uncertain = false } in
         t.form <- None;
         t.owner.receipt <- Some receipt;
         invoke t access basis receipt
       | Error _ ->
         form.issue <- Some "The exact request could not be prepared.";
         access.changed ())
    | _ -> ())
;;

let check_receipt t access =
  Effect.of_thunk (fun () ->
    match applicable t access, t.owner.receipt with
    | Some basis, Some receipt
      when receipt.uncertain
           && (not t.owner.writing)
           && basis.permissions.manage
           && Requests.same_incarnation basis.source (Requests.source receipt.intent) ->
      invoke t access basis receipt
    | _ -> ())
;;
