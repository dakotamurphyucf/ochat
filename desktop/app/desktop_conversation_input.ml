open! Core
module P = Agent_protocol
module C = Agent_client
module Controller = Ochat_desktop_session.Session_controller
module UI = Ochat_desktop_conversation.Conversation_input_view
module Model = Ochat_desktop_conversation.Conversation_input
module D = Desktop_drafts.Entry
module Effect = Bonsai.Effect
module Theme = Ochat_desktop_ui.Desktop_theme

let page_size = 8

type access =
  { projection : unit -> C.Projection.t option
  ; changed : unit -> unit
  ; draft : D.t
  ; has_permission_receipt : P.Id.Permission.t -> bool
  ; can_write : 'a. 'a C.Reconnect.Selected.write -> bool
  ; read :
      'a. 'a C.Reconnect.Selected.read -> apply:(('a, P.Error.t) result -> unit) -> unit
  ; write :
      'a.
      'a C.Reconnect.Selected.write
      -> on_accept:('a -> unit)
      -> record:(('a Controller.Outcome.t, P.Error.t) result -> unit)
      -> apply:(('a Controller.Outcome.t, P.Error.t) result -> unit)
      -> unit
  ; reconcile :
      Controller.Pending.t
      -> record:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> apply:((P.Command_receipt.t, P.Error.t) result -> unit)
      -> unit
  ; note_mutation : P.Mutation_result.t -> unit
  ; reveal : P.History.Window_request.anchor -> unit Effect.t
  ; reveal_approval : P.Id.Permission.t -> unit
  ; notice : title:string -> Theme.tone -> string -> unit
  }

module Form = Desktop_pending_review

type observed =
  { projection : C.Projection.t
  ; fields : P.Public.Snapshot.Fields.t
  }

let observed (access : access) =
  Option.map (access.projection ()) ~f:(fun projection ->
    { projection; fields = P.Public.Snapshot.fields (C.Projection.snapshot projection) })
;;

let same_incarnation first second =
  Int.equal first.fields.session.generation second.fields.session.generation
  && C.Projection.same_history_basis
       second.projection
       (C.Projection.history_basis first.projection)
;;

let same_observation first second =
  same_incarnation first second
  && Int64.equal first.fields.latest_event_sequence second.fields.latest_event_sequence
;;

type page =
  { basis : observed
  ; offset : int
  ; view : P.Pending_query.View.t
  }

type t =
  { mutable page : page option
  ; mutable reading : bool
  ; mutable attempted : observed option
  ; mutable dirty : bool
  ; mutable expanded : P.Id.Permission.t option
  ; mutable answering : P.Id.Permission.t option
  ; mutable observed_pending : P.Id.Permission.t option
  ; mutable form : Form.t option
  }

let create () =
  { page = None
  ; reading = false
  ; attempted = None
  ; dirty = false
  ; expanded = None
  ; answering = None
  ; observed_pending = None
  ; form = None
  }
;;

let current_page t basis =
  Option.filter t.page ~f:(fun page -> same_observation basis page.basis)
;;

let rec load t access basis ~offset cursor =
  if t.reading
  then t.dirty <- true
  else (
    t.reading <- true;
    t.attempted <- Some basis;
    let request = P.Page.Request.{ limit = page_size; cursor } in
    access.read (Pending_inputs request) ~apply:(fun result ->
      t.reading <- false;
      let latest = observed access in
      let still_current = Option.exists latest ~f:(same_observation basis) in
      (match result with
       | Ok view
         when still_current
              && List.for_all view.page.items ~f:(fun item ->
                Int.equal item.generation basis.fields.session.generation) ->
         t.page <- Some { basis; offset; view };
         access.changed ()
       | (Ok _ | Error _) when still_current ->
         t.page <- None;
         access.changed ()
       | Ok _ | Error _ -> ());
      if t.dirty || not still_current
      then (
        t.dirty <- false;
        Option.iter latest ~f:(fun current -> refresh t access current))))

and refresh t access basis =
  let has_queue =
    (not (List.is_empty basis.fields.deferred_entries))
    || Option.exists t.page ~f:(fun page -> not (List.is_empty page.view.page.items))
  in
  if has_queue && not (Option.exists t.attempted ~f:(same_observation basis))
  then load t access basis ~offset:0 None
;;

let refresh_after_write t access =
  t.attempted <- None;
  Option.iter (observed access) ~f:(fun basis -> load t access basis ~offset:0 None)
;;

let observe t access =
  Option.iter (observed access) ~f:(fun basis ->
    let offers = Model.Approval.current basis.fields in
    let pending offer = P.Permission.equal_state offer.P.Permission.state Pending in
    Option.iter (List.find offers ~f:pending) ~f:(fun offer ->
      t.observed_pending <- Some offer.id);
    t.answering
    <- Option.filter t.answering ~f:(fun id ->
         List.exists offers ~f:(fun offer ->
           P.Id.Permission.equal id offer.id && pending offer));
    refresh t access basis)
;;

let form t access =
  Option.filter t.form ~f:(fun form ->
    Option.exists (observed access) ~f:(fun shown ->
      Int.equal shown.fields.session.generation form.target.expected_generation))
;;

let current_form t access candidate =
  Option.exists (form t access) ~f:(phys_equal candidate)
;;

let same_target
      (first : C.Reconnect.Selected.pending_target)
      (second : C.Reconnect.Selected.pending_target)
  =
  P.History.Id.equal first.history_id second.history_id
  && Int.equal first.expected_generation second.expected_generation
;;

let clear_saved access form =
  if Option.exists (D.pending_edit access.draft) ~f:(phys_equal form)
  then D.set_pending_edit access.draft None
;;

let store_edit access (form : Form.t) text =
  form.text <- Some text;
  if Form.has_edit form || Form.keep_on_close form
  then D.set_pending_edit access.draft (Some form)
  else clear_saved access form
;;

let edit t access form text =
  Effect.of_thunk (fun () ->
    if current_form t access form && not (Form.working form)
    then (
      store_edit access form text;
      access.changed ()))
;;

let dismiss t access form =
  Effect.of_thunk (fun () ->
    if current_form t access form && not (Form.working form)
    then (
      if not (Form.keep_on_close form) then clear_saved access form;
      t.form <- None;
      access.changed ()))
;;

let open_form t access basis view item kind =
  Effect.of_thunk (fun () ->
    if
      Option.exists (observed access) ~f:(same_observation basis) && Option.is_none t.form
    then (
      let target = Model.Pending.target view item in
      let original =
        if Form.is_edit kind
        then Model.Pending.editable_text item
        else Some (Model.Pending.excerpt item)
      in
      let offered =
        match D.pending_edit access.draft with
        | Some old when same_target old.target target && Form.equal_kind old.kind kind ->
          (match old.status with
           | Conflict _ ->
             let form = Form.create ~kind ~target ~original ~text:old.text in
             D.set_pending_edit access.draft (Some form);
             Some form
           | _ -> Some old)
        | Some _ ->
          access.notice
            ~title:"An earlier queued change is retained"
            Attention
            "Review the original queued input before changing another message.";
          None
        | None ->
          Some
            (Form.create
               ~kind
               ~target
               ~original
               ~text:(Option.filter original ~f:(fun _ -> Form.is_edit kind)))
      in
      t.form <- offered;
      access.changed ()))
;;

let review_outcome t access (form : Form.t) disposition ~committed =
  let close () =
    clear_saved access form;
    t.form <- None
  in
  (match disposition with
   | P.Pending_query.Outcome.Pending item when committed ->
     (match form.kind, form.text with
      | Form.Edit, Some text
        when Option.exists (Model.Pending.editable_text item) ~f:(String.equal text) ->
        close ()
      | _ ->
        form.status
        <- Conflict
             "The queued message changed. Review the current queue before editing again.")
   | Pending _ ->
     form.status
     <- Conflict
          "The queued message changed. Review the current queue before editing again."
   | Adopted { current; _ } ->
     let anchor =
       Option.map current ~f:(fun entry ->
         { P.History.Window_request.id = entry.id
         ; content_revision = entry.content_revision
         ; generation = form.target.expected_generation
         })
     in
     form.status <- Adopted anchor
   | Cancelled _
     when committed
          &&
          match form.kind with
          | Remove -> true
          | Edit -> false -> close ()
   | Cancelled _ -> form.status <- Gone "The host removed this queued message."
   | Retired _ -> form.status <- Gone "The host retired this queued message."
   | Unavailable _ -> form.status <- Unconfirmed);
  refresh_after_write t access;
  access.changed ()
;;

let inspect t access (form : Form.t) ~committed =
  access.read (Pending_input form.target.history_id) ~apply:(fun result ->
    if current_form t access form
    then (
      match result with
      | Ok disposition
        when P.History.Id.equal
               (P.Pending_query.Outcome.history_id disposition)
               form.target.history_id ->
        review_outcome t access form disposition ~committed
      | Ok _ | Error _ ->
        form.status <- Unconfirmed;
        access.changed ()))
;;

let record_edit access (form : Form.t) result =
  if Option.exists (D.pending_edit access.draft) ~f:(phys_equal form)
  then (
    match result with
    | Ok (Controller.Outcome.Uncertain token) -> form.status <- Uncertain token
    | Ok (Accepted value) ->
      (match value.P.Pending_control.Result.outcome with
       | P.Pending_query.Outcome.Pending item
         when Form.is_edit form.kind
              && P.History.Id.equal item.history.id form.target.history_id
              && Option.equal String.equal form.text (Model.Pending.editable_text item) ->
         clear_saved access form
       | Cancelled history_id
         when (not (Form.is_edit form.kind))
              && P.History.Id.equal history_id form.target.history_id ->
         clear_saved access form
       | _ -> form.status <- Unconfirmed)
    | Ok (Rejected _) ->
      form.status
      <- Conflict "The host did not accept the original change. Review the current queue."
    | Error _ -> form.status <- Unconfirmed)
;;

let settle_edit t access (form : Form.t) result =
  if current_form t access form
  then (
    (match result with
     | Ok (Controller.Outcome.Accepted result)
       when P.History.Id.equal
              (P.Pending_query.Outcome.history_id result.P.Pending_control.Result.outcome)
              form.target.history_id ->
       review_outcome t access form result.outcome ~committed:true
     | Ok (Uncertain token) -> form.status <- Uncertain token
     | Ok (Rejected { code = Conflict | Pending_input_conflict; _ }) ->
       form.status <- Conflict "The queued message changed. Checking its current state…";
       inspect t access form ~committed:false
     | Ok (Rejected { code = Permission_denied; _ }) ->
       form.status <- Rejected "The current account cannot change this queued message."
     | Ok (Rejected _) ->
       form.status <- Rejected "The host rejected this change. Your edit is retained."
     | Ok (Accepted _) | Error _ -> form.status <- Unconfirmed);
    access.changed ())
;;

let submit t access (form : Form.t) ~text =
  Effect.of_thunk (fun () ->
    if current_form t access form && Form.can_submit form
    then (
      Option.iter text ~f:(store_edit access form);
      let issue command =
        if access.can_write command
        then (
          form.status <- Issuing;
          D.set_pending_edit access.draft (Some form);
          access.changed ();
          access.write
            command
            ~on_accept:(fun result ->
              access.note_mutation result.P.Pending_control.Result.mutation)
            ~record:(record_edit access form)
            ~apply:(settle_edit t access form))
      in
      match form.kind, text with
      | Edit, Some text when not (String.is_empty (String.strip text)) ->
        issue (Replace_pending (form.target, text))
      | Remove, None -> issue (Cancel_pending form.target)
      | Edit, (None | Some _) | Remove, Some _ -> ()))
;;

let check_receipt t access (form : Form.t) =
  Effect.of_thunk (fun () ->
    match form.status with
    | Uncertain token when current_form t access form ->
      form.status <- Issuing;
      access.changed ();
      let record (result : (P.Command_receipt.t, P.Error.t) result) =
        if Option.exists (D.pending_edit access.draft) ~f:(phys_equal form)
        then (
          match result with
          | Ok (Committed (Session_mutation _)) -> form.status <- Check_committed_item
          | Ok (Failed _) -> form.status <- Unconfirmed
          | Ok (Committed _ | Missing | Unavailable | Pending _) | Error _ ->
            form.status <- Uncertain token)
      in
      access.reconcile token ~record ~apply:(fun result ->
        if current_form t access form
        then (
          (match result with
           | Ok (Committed (Session_mutation { mutation; _ })) ->
             access.note_mutation mutation;
             inspect t access form ~committed:true
           | Ok (Failed _) -> inspect t access form ~committed:false
           | Ok (Committed _ | Missing | Unavailable | Pending _) | Error _ ->
             form.status <- Uncertain token);
          access.changed ()))
    | _ -> ())
;;

let reveal t access (form : Form.t) =
  match form.status with
  | Adopted (Some anchor) when current_form t access form ->
    let open Effect.Let_syntax in
    let%bind () =
      Effect.of_thunk (fun () ->
        t.form <- None;
        access.changed ())
    in
    access.reveal anchor
  | _ -> Effect.Ignore
;;

let permission_request (offer : P.Permission.t) choice =
  C.Reconnect.Selected.Respond_permission
    { id = offer.id; generation = offer.generation; choice; reason = None }
;;

let answer t access offer choice =
  Effect.of_thunk (fun () ->
    let request = permission_request offer choice in
    let still_offered =
      Option.exists (observed access) ~f:(fun basis ->
        List.exists (Model.Approval.current basis.fields) ~f:(fun candidate ->
          Model.Approval.same_offer offer candidate
          && Model.Approval.offers candidate choice))
    in
    if
      still_offered
      && (not (access.has_permission_receipt offer.id))
      && Option.is_none t.answering
      && access.can_write request
    then (
      t.answering <- Some offer.id;
      access.changed ();
      access.write request ~on_accept:ignore ~record:ignore ~apply:(fun result ->
        (match result with
         | Ok (Rejected _ | Uncertain _) | Error _ -> t.answering <- None
         | Ok (Accepted _) -> ());
        if Option.is_some (observed access)
        then (
          (match result with
           | Ok (Controller.Outcome.Accepted _) -> ()
           | Ok (Uncertain _) | Error _ ->
             access.notice
               ~title:"Approval reply unconfirmed"
               Attention
               "Check the original request receipt."
           | Ok (Rejected { code = Already_resolved | Conflict; _ }) ->
             access.notice
               ~title:"Approval changed"
               Attention
               "Review the current host decision."
           | Ok (Rejected _) ->
             access.notice
               ~title:"Approval response rejected"
               Attention
               "Review the current offer and access.");
          access.changed ()))))
;;

let approvals t access basis =
  let approvals = Model.Approval.current basis.fields in
  let pending, terminal =
    List.partition_tf approvals ~f:(fun offer ->
      P.Permission.equal_state offer.state Pending)
  in
  let terminal =
    List.filter terminal ~f:(fun offer ->
      Option.exists t.observed_pending ~f:(P.Id.Permission.equal offer.id))
  in
  List.map
    (List.take pending 8 @ List.take terminal 1)
    ~f:(fun request ->
      let is_open () = Option.exists t.expanded ~f:(P.Id.Permission.equal request.id) in
      { UI.request
      ; open_details = is_open ()
      ; toggle_details =
          (fun () ->
            Effect.of_thunk (fun () ->
              if Option.exists (observed access) ~f:(same_incarnation basis)
              then (
                t.expanded <- (if is_open () then None else Some request.id);
                access.changed ())))
      ; choose =
          (fun choice ->
            let command = permission_request request choice in
            if
              Option.is_none t.answering
              && (not (access.has_permission_receipt request.id))
              && Model.Approval.offers request choice
              && access.can_write command
            then Some (fun () -> answer t access request choice)
            else None)
      })
;;

let review_queue t access form =
  Effect.of_thunk (fun () ->
    if current_form t access form && Form.can_review_queue form
    then (
      t.form <- None;
      refresh_after_write t access;
      access.changed ()))
;;

let check_item t access form =
  Effect.of_thunk (fun () ->
    if current_form t access form && Form.can_check_item form
    then (
      let committed = Form.has_committed_receipt form in
      inspect t access form ~committed))
;;

let resume t access basis form =
  Effect.of_thunk (fun () ->
    if
      Option.exists (observed access) ~f:(same_incarnation basis)
      && Option.is_none t.form
      && Option.exists (D.pending_edit access.draft) ~f:(phys_equal form)
    then (
      t.form <- Some form;
      access.changed ()))
;;

let present t access ~timing =
  match observed access with
  | None -> UI.empty
  | Some basis ->
    let timing =
      Option.some_if
        timing
        { UI.value = D.timing access.draft
        ; set =
            (fun value ->
              Effect.of_thunk (fun () ->
                if
                  Option.exists (observed access) ~f:(fun now ->
                    same_incarnation basis now
                    && Model.Timing.for_session now.fields.session)
                then (
                  D.set_timing access.draft value;
                  access.changed ())))
        }
    in
    let queue =
      Option.bind (current_page t basis) ~f:(fun page ->
        if List.is_empty page.view.page.items
        then None
        else (
          let rows =
            List.map page.view.page.items ~f:(fun item ->
              let target = Model.Pending.target page.view item in
              let edit =
                Option.bind (Model.Pending.editable_text item) ~f:(fun text ->
                  Option.some_if
                    (access.can_write (Replace_pending (target, text)))
                    (fun () -> open_form t access basis page.view item Edit))
              in
              let remove =
                Option.some_if (access.can_write (Cancel_pending target)) (fun () ->
                  open_form t access basis page.view item Remove)
              in
              { UI.item; edit; remove })
          in
          let page_to ~offset cursor () =
            Effect.of_thunk (fun () ->
              if Option.exists (observed access) ~f:(same_observation basis)
              then load t access basis ~offset cursor)
          in
          Some
            { UI.rows
            ; offset = page.offset
            ; first = Option.some_if (page.offset > 0) (page_to ~offset:0 None)
            ; next =
                Option.map page.view.page.next_cursor ~f:(fun cursor ->
                  page_to ~offset:(page.offset + List.length rows) (Some cursor))
            }))
    in
    let review =
      Option.bind (D.pending_edit access.draft) ~f:(fun review ->
        Option.some_if
          (Int.equal review.target.expected_generation basis.fields.session.generation)
          (fun () -> resume t access basis review))
    in
    let jump_to_approval =
      List.find (Model.Approval.current basis.fields) ~f:(fun offer ->
        P.Permission.equal_state offer.state Pending)
      |> Option.map ~f:(fun offer () ->
        Effect.of_thunk (fun () ->
          if
            Option.exists (observed access) ~f:(fun current ->
              List.exists (Model.Approval.current current.fields) ~f:(fun shown ->
                Model.Approval.same_offer offer shown
                && P.Permission.equal_state shown.state Pending))
          then access.reveal_approval offer.id))
    in
    { UI.timing; approvals = approvals t access basis; queue; review; jump_to_approval }
;;
