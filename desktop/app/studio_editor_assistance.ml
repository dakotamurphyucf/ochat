open! Core
module Effect = Bonsai.Effect
module Var = Bonsai.Cont.Expert.Var
module Scope = Gpuio_eio.Scope
module A = Agent_protocol.Authoring
module Analysis = Studio_analysis
module Tab = Analysis.Documents.Tab
module External = Studio_external_assistance
module Scripts = Studio_document_scripts
module Native = Analysis.Documents.Native
module Value = Gpuio.Editor_document
module Assistance = Gpuio.Editor_assistance
module Selection = Gpuio.Text_input.Selection
module Service = Analysis.Service.Assistance
module Values = Studio_assistance_values
module Query = A.Analysis.Query

let eligible_context context =
  Assistance.Context.available context
  && Assistance.Context.focused context
  && Option.is_none (Assistance.Context.composition context)
;;

module Feedback = struct
  type t =
    | Message of string
    | Definition_refusal of
        { text : string
        ; context : Assistance.Context.t
        ; still_requested : unit -> bool
        }

  let message text = Message text

  let definition_refusal text ~context ~still_requested =
    Definition_refusal { text; context; still_requested }
  ;;

  let text = function
    | Message text | Definition_refusal { text; _ } -> text
  ;;

  let survives_observation t ~active ~trigger context =
    match t with
    | Message _ -> false
    | Definition_refusal { context = saved; still_requested; _ } ->
      let open Assistance.Context in
      Assistance.Trigger.equal trigger Pointer_left
      && eligible_context saved
      && eligible_context context
      && Gpuio.Text_input.Revision.equal (revision saved) (revision context)
      && Selection.equal (selection saved) (selection context)
      && active ()
      && still_requested ()
  ;;
end

module First_pointer = struct
  type t =
    | Awaiting_eligibility
    | Eligible
  [@@deriving equal]

  let awaiting = function
    | Eligible -> false
    | Awaiting_eligibility -> true
  ;;

  let observe t context ~current_move =
    if eligible_context context then Eligible, awaiting t && current_move else t, false
  ;;

  type move = unit ref

  let new_move () = ref ()
  let owns ~(queued : move) ~current = Option.exists current ~f:(phys_equal queued)
end

type completion_kind =
  | Suggestions
  | Checked_template

type command =
  | Completions of completion_kind * Gpuio_eio.Editor_document.Completion.Appearance.t
  | Symbol_information
  | Go_to_definition
  | Find_references
  | Open_external_script of string option
  | Select_script of string option

type reference =
  { kind : Gpuio.Editor_navigation.Kind.t
  ; destination : Service.destination
  }

type references =
  { rows : reference list
  ; partial : bool
  ; byte_offset : int
  }

type symbol =
  { display : Query.Display.t
  ; environment : string
  ; script_id : string option
  }

type content =
  | Symbol of symbol
  | Reference_list of references
  | Script_choices of
      { ids : string list
      ; external_only : bool
      }

type popover =
  { content : content
  ; anchor : Gpuio.Editor_geometry.t option
  }

type intent =
  | Command of command
  | Reveal_reference of references * reference

type explicit =
  { intent : intent
  ; snapshot : Native.Snapshot.t
  ; view : Native.View.t
  ; still_requested : unit -> bool
  }

type navigation =
  | Definition of Service.destination
  | References of references
  | Unavailable of string

type deferred_pointer =
  { tab : Tab.t
  ; request : Analysis.request
  ; move : First_pointer.move
  }

type placement =
  { request : Analysis.request
  ; editor : Analysis.editor
  ; caller : Assistance.Caller_generation.t
  ; hover_scan : Service.Hover_scan.t
  ; mutable explicit : explicit option
  ; mutable pending : Assistance.Request_id.t option
  ; mutable offered : bool
  ; mutable tracking_pointer : bool
  ; mutable first_pointer : First_pointer.t
  ; mutable painted : Analysis.receipt option
  }

type t =
  { studio : Desktop_studio.t
  ; window : Gpuio_eio.App.Window.t
  ; analysis : Analysis.t
  ; pause_hover : unit -> unit
  ; pause_mount : unit -> unit
  ; script_choices :
      Analysis.request
      -> current:(unit -> bool)
      -> (Scripts.declaration list, Agent_protocol.Error.t) result
  ; script_declaration :
      Analysis.request
      -> current:(unit -> bool)
      -> string
      -> (Service.destination option, Agent_protocol.Error.t) result
  ; external_scripts : External.t
  ; complete :
      Analysis.request
      -> current:(unit -> bool)
      -> byte_offset:int
      -> completion_kind
      -> (Values.completions, Agent_protocol.Error.t) result
  ; information :
      Analysis.request
      -> current:(unit -> bool)
      -> byte_offset:int
      -> (symbol option, Agent_protocol.Error.t) result
  ; hover :
      Analysis.request
      -> current:(unit -> bool)
      -> byte_offset:int
      -> lexical:A.Assistance.Lexical.Result.t option
      -> scan:Service.Hover_scan.t
      -> (Values.hover option, Agent_protocol.Error.t) result
  ; navigation :
      Analysis.request
      -> current:(unit -> bool)
      -> byte_offset:int
      -> references:bool
      -> (navigation, Agent_protocol.Error.t) result
  ; message : Feedback.t option Var.t
  ; popover : popover option Var.t
  ; mutable serial : int64
  ; mutable invocation : int64
  ; mutable acquiring : Scope.Task.t option
  ; mutable placement : placement option
  ; mutable deferred_pointer : deferred_pointer option
  ; mutable receipt : Analysis.receipt option
  ; mutable reader : Scope.Task.t option
  ; mutable work : Scope.Task.t option
  }

let navigation_message = function
  | Query.No_binding -> "Place the caret on a checked binding."
  | Ambiguous_binding -> "The compiler found more than one binding at this position."
  | Unlocated_binding -> "This binding has no authored declaration."
  | Unchecked_source -> "This source has no current checked evidence."
  | No_exact_document_point -> "This position has no exact authored script mapping."
  | Navigation_page _ -> "No declaration was recorded at this position."
;;

let checked_navigation source ~external_capture ~byte_offset ~references =
  let open Result.Let_syntax in
  let%bind checked = Service.check source in
  match checked with
  | None -> Ok (Unavailable "This source has no current checked evidence.")
  | Some checked ->
    let%bind position =
      match external_capture with
      | None -> Ok (Service.Editor_byte byte_offset)
      | Some (source, fingerprint) ->
        Service.external_position checked ~source ~fingerprint ~byte_offset
    in
    let native_script = Option.is_some external_capture in
    let%bind definition =
      Service.navigate checked ~position ~purpose:Declaration ~after:None ~max_items:1
    in
    let project kind sites =
      List.fold_result sites ~init:[] ~f:(fun reversed site ->
        let%map destination = Service.destination ~native_script checked site in
        { kind; destination } :: reversed)
      |> Result.map ~f:List.rev
    in
    let rec collect ~pages ~after reversed =
      let%bind page =
        Service.navigate checked ~position ~purpose:Binding_references ~after ~max_items:8
      in
      match page with
      | Navigation_page { items; next_cursor } ->
        let%bind rows = project Reference items in
        let reversed = List.rev_append rows reversed in
        (match next_cursor with
         | Some after when pages > 1 ->
           collect ~pages:(pages - 1) ~after:(Some after) reversed
         | _ ->
           Ok
             (References
                { rows = List.rev reversed
                ; partial = Option.is_some next_cursor
                ; byte_offset
                }))
      | _ -> Ok (Unavailable (navigation_message page))
    in
    if references
    then (
      let%bind initial =
        match definition with
        | Navigation_page { items; _ } -> project Definition items
        | _ -> Ok []
      in
      collect ~pages:2 ~after:None (List.rev initial))
    else (
      match definition with
      | Navigation_page { items = [ site ]; _ } ->
        let%map destination = Service.destination ~native_script checked site in
        Definition destination
      | _ -> Ok (Unavailable (navigation_message definition)))
;;

let create studio ~window ~clock analysis =
  let complete input ~current ~byte_offset = function
    | Suggestions ->
      Analysis.with_source analysis ~clock input ~current ~f:(fun source ->
        let open Result.Let_syntax in
        let metadata = Service.source source in
        match Service.qualified_members source ~byte_offset ~max_items:16 with
        | Ok (Members members) -> Ok (Values.members ~source:metadata members)
        | Ok Unavailable -> Ok Values.Unavailable
        | Error error -> Error error
        | Ok Not_applicable ->
          let%map answer = Service.complete source ~byte_offset ~max_items:16 in
          Values.completions ~source:metadata answer)
    | Checked_template ->
      Analysis.with_source
        analysis
        ~script:(At_caret byte_offset)
        ~clock
        input
        ~current
        ~f:(fun source ->
          let open Result.Let_syntax in
          let%map offer = Service.complete_checked_template source ~byte_offset in
          match offer with
          | None -> Values.Unavailable
          | Some (replacement, suggestion) ->
            Values.checked_template ~source:(Service.source source) replacement suggestion)
  in
  let with_checked input ~current ~byte_offset ~f =
    Analysis.with_source
      analysis
      ~script:(At_caret byte_offset)
      ~clock
      input
      ~current
      ~f:(fun source ->
        let open Result.Let_syntax in
        let%bind checked = Service.check source in
        match checked with
        | None -> Ok None
        | Some checked -> f source checked)
  in
  let information input ~current ~byte_offset =
    with_checked input ~current ~byte_offset ~f:(fun _ checked ->
      let open Result.Let_syntax in
      let%map selected = Service.type_at checked ~byte_offset in
      match selected with
      | Some (Selected display) ->
        Some
          { display
          ; environment = Service.environment checked
          ; script_id = Service.script_id checked
          }
      | Some (Missing _ | Ambiguous _) | None -> None)
  in
  let hover input ~current ~byte_offset ~lexical ~scan =
    with_checked input ~current ~byte_offset ~f:(fun source checked ->
      let open Result.Let_syntax in
      let%map hovered = Service.hover_at checked ~scan ~lexical ~byte_offset in
      Option.bind hovered ~f:(fun (display, occurrence) ->
        Values.hover
          ~source:(Service.source source)
          ~byte_offset
          ~occurrence
          ~environment:(Service.environment checked)
          ?script_id:(Service.script_id checked)
          display))
  in
  let external_scripts =
    External.create ~window ~clock (Desktop_studio.documents studio)
  in
  let navigation input ~current ~byte_offset ~references =
    let external_capture = Analysis.captured_script input in
    let lookup prepared =
      checked_navigation prepared ~external_capture ~byte_offset ~references
    in
    match External.use external_scripts input ~current ~f:lookup with
    | Some result -> result
    | None ->
      Analysis.with_source
        analysis
        ~script:(At_caret byte_offset)
        ~clock
        input
        ~current
        ~f:lookup
  in
  let script_declaration input ~current id =
    Analysis.with_source
      analysis
      ~script:(Named id)
      ~clock
      input
      ~current
      ~f:(fun prepared ->
        let open Result.Let_syntax in
        let%bind checked = Service.check prepared in
        match checked with
        | None -> Ok None
        | Some checked ->
          Result.map (Service.declaration_destination checked) ~f:Option.some)
  in
  { studio
  ; window
  ; analysis
  ; pause_hover = (fun () -> Eio.Time.Mono.sleep clock 0.425)
  ; pause_mount = (fun () -> Eio.Time.Mono.sleep clock 0.025)
  ; complete
  ; script_choices = Analysis.script_choices ~clock
  ; script_declaration
  ; external_scripts
  ; information
  ; hover
  ; navigation
  ; message = Var.create None
  ; popover = Var.create None
  ; serial = 0L
  ; invocation = 0L
  ; acquiring = None
  ; placement = None
  ; deferred_pointer = None
  ; receipt = None
  ; reader = None
  ; work = None
  }
;;

let message t = Bonsai.Cont.map (Var.value t.message) ~f:(Option.map ~f:Feedback.text)
let popover t = Var.value t.popover

let current_references t =
  match Var.get t.popover with
  | Some { content = Reference_list references; _ } -> Some references
  | Some { content = Symbol _ | Script_choices _; _ } | None -> None
;;

let await request =
  let result, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await result
;;

let start t f =
  Scope.start (Gpuio_eio.App.Window.scope t.window) ~f ~on_result:(fun _ -> Effect.Ignore)
  |> Result.ok
;;

let report_unavailable t =
  Var.set t.message (Some (Feedback.message "The source editor is unavailable."))
;;

let document placement = Tab.document placement.editor.tab

let active t placement =
  Option.exists t.placement ~f:(phys_equal placement)
  && Analysis.request_is_current placement.request
;;

let start_pointer t placement ~queued =
  let claim () =
    match queued with
    | None -> true
    | Some queued ->
      let current_move =
        Option.map t.deferred_pointer ~f:(fun deferred -> deferred.move)
      in
      let current = First_pointer.owns ~queued ~current:current_move in
      if current then t.deferred_pointer <- None;
      current
  in
  if
    active t placement
    && Option.is_none t.acquiring
    && (not placement.tracking_pointer)
    && Option.is_none placement.explicit
    && Option.is_none placement.pending
    && not placement.offered
  then (
    placement.tracking_pointer <- true;
    match
      start t (fun () ->
        let claimed = claim () in
        if
          claimed
          && active t placement
          && Option.is_none t.acquiring
          && Option.is_none placement.explicit
        then (
          match await (Native.Assistance.trigger_at_pointer (document placement)) with
          | Ok () -> ()
          | Error _ -> placement.tracking_pointer <- false)
        else placement.tracking_pointer <- false)
    with
    | Some _ -> ()
    | None ->
      ignore (claim () : bool);
      placement.tracking_pointer <- false)
  else ignore (claim () : bool)
;;

let observe_pointer_eligibility t placement context =
  if active t placement && First_pointer.awaiting placement.first_pointer
  then (
    let current =
      Option.filter t.deferred_pointer ~f:(fun { tab; request; move = _ } ->
        phys_equal tab placement.editor.tab
        && Analysis.equal_pending_pointer request placement.request)
    in
    let current_move = Option.map current ~f:(fun deferred -> deferred.move) in
    let state, should_sample =
      First_pointer.observe
        placement.first_pointer
        context
        ~current_move:(Option.is_some current_move)
    in
    placement.first_pointer <- state;
    if not (First_pointer.awaiting placement.first_pointer)
    then
      if should_sample
      then start_pointer t placement ~queued:current_move
      else t.deferred_pointer <- None)
;;

let read t placement =
  let open Option.Let_syntax in
  let%bind snapshot = await (Native.read (document placement)) |> Result.ok in
  let value = Native.Snapshot.value snapshot in
  Option.some_if
    (active t placement
     && Value.Guard.equal placement.editor.guard (Value.Snapshot.guard value)
     && Option.exists
          (Value.Snapshot.attachment value)
          ~f:(Value.Attachment.equal placement.editor.attachment)
     && Option.is_none (Value.Snapshot.composition value))
    snapshot
;;

let selection snapshot = Value.Snapshot.selection (Native.Snapshot.value snapshot)

module Explicit = struct
  type admission =
    | Admitted
    | Retired
    | Unavailable
  [@@deriving equal]

  let admit ~current ~selection context =
    if
      (not current)
      || not (Selection.equal selection (Assistance.Context.selection context))
    then Retired
    else if eligible_context context
    then Admitted
    else Unavailable
  ;;
end

let current_receipt t placement =
  Option.filter t.receipt ~f:(fun receipt ->
    Analysis.is_current t.analysis receipt
    && Option.exists
         (Analysis.editor receipt (Analysis.result receipt).source)
         ~f:(fun editor ->
           phys_equal editor.tab placement.editor.tab
           && Value.Guard.equal editor.guard placement.editor.guard
           && Value.Attachment.equal editor.attachment placement.editor.attachment))
;;

let paint t placement request =
  let next = current_receipt t placement in
  if
    active t placement
    && (not (Option.equal phys_equal next placement.painted))
    && not placement.offered
  then (
    let batch =
      Option.value_map
        next
        ~default:Gpuio.Editor_diagnostic.Batch.empty
        ~f:(fun receipt ->
          Studio_problem_paint.diagnostic_batch (Analysis.result receipt))
    in
    match
      await (Native.Diagnostics.replace (document placement) ~if_current:request batch)
    with
    | Ok _ when active t placement -> placement.painted <- next
    | Ok _ | Error _ -> ())
;;

let refresh_diagnostics t placement =
  if
    active t placement
    && (not placement.offered)
    && (not placement.tracking_pointer)
    && Option.is_none placement.pending
    && Option.is_none placement.explicit
    && not (Option.equal phys_equal (current_receipt t placement) placement.painted)
  then ignore (await (Native.Assistance.trigger (document placement)) : (_, _) result)
;;

let error_message (error : Agent_protocol.Error.t) =
  match error.code, A.Failure.classify error with
  | Interrupted, _ | _, (Stale_context | Stale_source) -> None
  | Permission_denied, _ -> Some "The selected runtime denied assistance."
  | Resource_limit, _ -> Some "The source exceeds an assistance limit."
  | Workspace_unavailable, _ ->
    Some "The selected workspace is unavailable for assistance."
  | Conflict, _ -> Some "The source changed. Look up the binding again."
  | _ ->
    (match Scripts.unavailable_message error with
     | Some _ as reason -> reason
     | None -> Some "Assistance is unavailable for this source.")
;;

let external_error_message (error : Agent_protocol.Error.t) =
  match error.code, error.message with
  | ( Workspace_unavailable
    , ( "Open this ChatMD from an authorized Project to open its external script."
      | "The current ChatMD script has no checked external source." ) )
  | ( Conflict
    , ( "The external script changed. Open it again from ChatMD."
      | "Reopen the external script from its current ChatMD declaration." ) ) ->
    Some error.message
  | _ -> error_message error
;;

let same_reference (first : reference) (second : reference) =
  Gpuio.Editor_navigation.Kind.equal first.kind second.kind
  && Option.exists first.destination.reveal ~f:(fun first ->
    Option.exists second.destination.reveal ~f:(fun second ->
      let a = Chatml_source.Location.span first.location.bytes in
      let b = Chatml_source.Location.span second.location.bytes in
      let source_a = first.location.source in
      let source_b = second.location.source in
      (* A Document open mints a fresh source ID. Both targets were checked in
         the same selected working copy, so compare its member and revision. *)
      String.equal first.member second.member
      && Chatml_source.Digest.equal (A.Source.digest source_a) (A.Source.digest source_b)
      && Int.equal (A.Source.byte_length source_a) (A.Source.byte_length source_b)
      && Option.equal
           Int.equal
           (A.Source.editor_revision source_a)
           (A.Source.editor_revision source_b)
      && Int.equal a.left.offset b.left.offset
      && Int.equal a.right.offset b.right.offset))
;;

let query t placement request intent ~pointer ~still_requested =
  let native = document placement in
  let context = Native.Assistance.Request.context request in
  let byte_offset =
    Option.value_or_thunk pointer ~default:(fun () ->
      Assistance.Context.caret_byte context)
  in
  let current () = active t placement && still_requested () in
  let navigation ~references =
    t.navigation placement.request ~current ~byte_offset ~references
  in
  let tell message =
    if current () then Var.set t.message (Option.map message ~f:Feedback.message)
  in
  let consume () =
    current () && Result.is_ok (await (Native.Assistance.cancel native request))
  in
  let release () = ignore (consume () : bool) in
  let show content =
    let scope = Native.Anchor.Scope.of_assistance request in
    let rec anchor ~retry =
      match await (Native.Anchor.read native ~scope Caret) with
      | Ok observation when current () ->
        (match Native.Anchor.Observation.value observation with
         | Visible { geometry; _ } -> Some geometry
         | Unavailable Unpainted when retry ->
           t.pause_mount ();
           if current () then anchor ~retry:false else None
         | Unavailable _ -> None)
      | Ok _ | Error _ -> None
    in
    let anchor = anchor ~retry:true in
    if consume () && current () then Var.set t.popover (Some { content; anchor })
  in
  let choose_scripts ~external_only =
    match t.script_choices placement.request ~current with
    | Ok declarations ->
      let ids =
        List.filter_map declarations ~f:(fun declaration ->
          Option.some_if
            ((not external_only) || Scripts.is_external declaration)
            (Scripts.script_id declaration))
      in
      (match ids with
       | [] ->
         release ();
         tell
           (Some
              (if external_only
               then "This ChatMD has no uniquely identified external script."
               else "This ChatMD has no uniquely identified script."))
       | _ -> show (Script_choices { ids; external_only }))
    | Error error ->
      release ();
      tell (error_message error)
  in
  let reveal kind (destination : Service.destination) =
    Var.set t.popover None;
    match destination.reveal with
    | Some target ->
      Studio_editor_navigation.reveal
        t.studio
        ~window:t.window
        ~pause:t.pause_mount
        placement.request
        placement.editor
        request
        ~kind
        target
        ~current
        ~changed:(fun () ->
          Var.set
            t.message
            (Some (Feedback.message "The destination changed. Look up the binding again.")))
    | None ->
      release ();
      (match A.Analysis.Site.projection destination.site with
       | Some (Approximate_declaration _) ->
         tell (Some "The declaration has an approximate authored location.")
       | Some (External_origin _) ->
         tell (Some "This declaration comes from an external script attachment.")
       | Some (Authored_exact _) | None ->
         tell (Some "The checked destination is unavailable in this working copy."))
  in
  if Option.is_some pointer then t.pause_hover ();
  if current () && eligible_context context
  then (
    match intent with
    | Command (Completions (kind, appearance)) ->
      (match t.complete placement.request ~current ~byte_offset kind with
       | Ok (Values.Candidates batch) when current () ->
         (match
            await
              (Native.Completion.present_with_appearance
                 native
                 ~placement:Caret_or_editor_strip
                 ~appearance
                 ~if_current:request
                 batch)
          with
          | Ok _ when current () -> placement.offered <- true
          | Error View_hidden ->
            tell (Some "Focus the editor and leave room for a completion row.")
          | Ok _ | Error _ -> ())
       | Ok Empty ->
         release ();
         tell (Some "No completions at this position.")
       | Ok Unavailable ->
         release ();
         let message =
           match kind with
           | Suggestions -> "Completions are unavailable at this position."
           | Checked_template ->
             "No checked script example is available at this position."
         in
         tell (Some message)
       | Error error ->
         release ();
         tell (error_message error)
       | Ok (Values.Candidates _) -> ())
    | Command Symbol_information ->
      (match pointer with
       | None ->
         (match t.information placement.request ~current ~byte_offset with
          | Ok (Some symbol) when current () -> show (Symbol symbol)
          | Ok (Some _) -> ()
          | Ok None ->
            release ();
            tell (Some "Place the caret on a checked symbol to show its type.")
          | Error error ->
            release ();
            tell (error_message error))
       | Some _ ->
         let lexical =
           Option.bind (current_receipt t placement) ~f:(fun receipt ->
             (Analysis.result receipt).lexical)
         in
         (match
            t.hover
              placement.request
              ~current
              ~byte_offset
              ~lexical
              ~scan:placement.hover_scan
          with
          | Ok (Some { anchor; content }) when current () ->
            (match
               await
                 (Native.Information.present native ~if_current:request ~anchor content)
             with
             | Ok _ when current () -> placement.offered <- true
             | Ok _ | Error _ -> ())
          | Ok (Some _) -> ()
          | Ok None | Error _ -> release ()))
    | Command Go_to_definition ->
      (match navigation ~references:false with
       | Ok (Definition destination) when current () -> reveal Definition destination
       | Ok (Unavailable message) ->
         release ();
         if current ()
         then
           Var.set
             t.message
             (Some (Feedback.definition_refusal message ~context ~still_requested))
       | Error error ->
         release ();
         tell (external_error_message error)
       | Ok (Definition _ | References _) -> ())
    | Command Find_references ->
      (match navigation ~references:true with
       | Ok (References references) when current () -> show (Reference_list references)
       | Ok (Unavailable message) ->
         release ();
         tell (Some message)
       | Error error ->
         release ();
         tell (external_error_message error)
       | Ok (Definition _ | References _) -> ())
    | Command (Select_script None) -> choose_scripts ~external_only:false
    | Command (Select_script (Some id)) ->
      (match t.script_declaration placement.request ~current id with
       | Ok (Some destination) when current () -> reveal Definition destination
       | Ok (Some _) -> ()
       | Ok None ->
         release ();
         tell (Some "The selected ChatMD script has no current checked declaration.")
       | Error error ->
         release ();
         tell (error_message error))
    | Command (Open_external_script selected) ->
      let target =
        match selected with
        | None -> Scripts.External_at byte_offset
        | Some id -> Scripts.External_named id
      in
      (match
         External.open_script
           t.external_scripts
           placement.request
           placement.editor
           ~current
           ~consume
           target
       with
       | Ok () -> ()
       | Error error
         when Option.is_none selected
              && String.equal error.message (Scripts.message No_declaration) ->
         choose_scripts ~external_only:true
       | Error error ->
         release ();
         tell (external_error_message error))
    | Reveal_reference (old, reference) ->
      if
        Int.equal old.byte_offset byte_offset
        && Option.exists (current_references t) ~f:(phys_equal old)
      then (
        match navigation ~references:true with
        | Ok (References fresh) when current () ->
          (match List.find fresh.rows ~f:(same_reference reference) with
           | Some row -> reveal row.kind row.destination
           | None ->
             release ();
             Var.set t.popover None;
             tell (Some "The reference changed. Look up the binding again."))
        | Error error ->
          release ();
          tell (error_message error)
        | Ok _ -> release ()))
;;

let route t placement request =
  let module Request = Native.Assistance.Request in
  let context = Request.context request in
  if
    Option.exists
      (Request.caller_generation request)
      ~f:(Assistance.Caller_generation.equal placement.caller)
    && Gpuio.Text_input.Revision.equal
         (Assistance.Context.revision context)
         (Value.Guard.revision placement.editor.guard)
  then (
    placement.pending <- None;
    Option.iter t.work ~f:Scope.Task.cancel;
    t.work <- None;
    let start_query intent pointer ~still_requested =
      let id = Request.id request in
      placement.pending <- Some id;
      t.work
      <- start t (fun () ->
           Exn.protect
             ~f:(fun () -> query t placement request intent ~pointer ~still_requested)
             ~finally:(fun () ->
               if Option.exists placement.pending ~f:(Assistance.Request_id.equal id)
               then (
                 placement.pending <- None;
                 ignore
                   (start t (fun () -> refresh_diagnostics t placement)
                    : Scope.Task.t option))));
      if Option.is_none t.work
      then (
        placement.pending <- None;
        if Option.is_none pointer && still_requested () then report_unavailable t)
    in
    let trigger = Request.trigger request in
    (match trigger with
     | Source_changed | Selection_changed | Pointer_left -> t.deferred_pointer <- None
     | Eligibility_changed when Option.is_some (Assistance.Context.composition context) ->
       t.deferred_pointer <- None
     | Initial | Eligibility_changed | Explicit | At_pointer _ -> ());
    let paint_and_admit_pointer () =
      paint t placement request;
      observe_pointer_eligibility t placement context
    in
    match placement.explicit with
    | Some command ->
      (* This generation was initialized with the user's exact snapshot.
         Passive observations from the previous reader cannot claim it. *)
      placement.explicit <- None;
      placement.tracking_pointer <- false;
      placement.first_pointer
      <- fst (First_pointer.observe placement.first_pointer context ~current_move:false);
      (match
         Explicit.admit
           ~current:(command.still_requested ())
           ~selection:(selection command.snapshot)
           context
       with
       | Admitted ->
         External.cancel_open t.external_scripts;
         placement.offered <- false;
         start_query command.intent None ~still_requested:command.still_requested
       | Retired -> paint t placement request
       | Unavailable ->
         report_unavailable t;
         paint t placement request)
    | None ->
      (match trigger with
       | Explicit ->
         placement.tracking_pointer <- false;
         paint_and_admit_pointer ()
       | At_pointer offset ->
         placement.offered <- false;
         if Option.is_none (Var.get t.popover)
         then
           start_query
             (Command Symbol_information)
             (Some offset)
             ~still_requested:(fun () -> true)
       | Initial | Source_changed | Selection_changed | Eligibility_changed | Pointer_left
         ->
         placement.offered <- false;
         (match trigger with
          | Pointer_left | Eligibility_changed | Source_changed ->
            placement.tracking_pointer <- false
          | _ -> ());
         (match trigger with
          | Initial | Source_changed | Selection_changed -> Var.set t.popover None
          | _ -> ());
         Option.iter (Var.get t.message) ~f:(fun feedback ->
           if
             not
               (Feedback.survives_observation
                  feedback
                  ~active:(fun () -> active t placement)
                  ~trigger
                  context)
           then Var.set t.message None);
         paint_and_admit_pointer ()))
;;

let retire_explicit t placement ~unavailable =
  Option.iter placement.explicit ~f:(fun command ->
    if unavailable && active t placement && command.still_requested ()
    then report_unavailable t);
  placement.explicit <- None
;;

let focus_explicit t placement =
  Option.iter placement.explicit ~f:(fun command ->
    match read t placement with
    | Some current
      when command.still_requested ()
           && Value.Guard.equal
                (Value.Snapshot.guard (Native.Snapshot.value current))
                (Value.Snapshot.guard (Native.Snapshot.value command.snapshot))
           && Option.equal
                Value.Attachment.equal
                (Value.Snapshot.attachment (Native.Snapshot.value current))
                (Value.Snapshot.attachment (Native.Snapshot.value command.snapshot))
           && Selection.equal (selection current) (selection command.snapshot) ->
      (match await (Native.View.command command.view ~if_attached:current Focus) with
       | Ok () -> ()
       | Error _ -> retire_explicit t placement ~unavailable:true)
    | Some _ -> retire_explicit t placement ~unavailable:false
    | None -> retire_explicit t placement ~unavailable:true)
;;

let read_observations t placement =
  if active t placement
  then (
    focus_explicit t placement;
    if active t placement
    then (
      let native = document placement in
      let rec listen () =
        if active t placement
        then (
          match Native.Assistance.await native with
          | Ok request when active t placement ->
            route t placement request;
            listen ()
          | Ok _ | Error _ -> retire_explicit t placement ~unavailable:true)
      in
      match
        await (Native.Assistance.configure native (Enabled (Some placement.caller)))
      with
      | Ok () -> listen ()
      | Error _ -> retire_explicit t placement ~unavailable:true))
;;

let set_placement t input ~explicit =
  if
    Option.is_some explicit
    || not
         (Option.equal
            Analysis.equal_request
            input
            (Option.map t.placement ~f:(fun placement -> placement.request)))
  then (
    External.observe_selection t.external_scripts;
    t.deferred_pointer
    <- Option.filter t.deferred_pointer ~f:(fun deferred ->
         Option.exists input ~f:(Analysis.equal_pending_pointer deferred.request));
    let old = t.placement in
    Option.iter t.reader ~f:Scope.Task.cancel;
    Option.iter t.work ~f:Scope.Task.cancel;
    t.work <- None;
    t.serial <- Int64.succ t.serial;
    let serial = t.serial in
    Var.set t.message None;
    (match explicit with
     | Some { intent = Reveal_reference _; _ } -> ()
     | None | Some { intent = Command _; _ } -> Var.set t.popover None);
    let next =
      let open Option.Let_syntax in
      let%bind request = input in
      let%map editor = Analysis.active_editor request in
      { request
      ; editor
      ; caller = Assistance.Caller_generation.of_int64 serial |> Or_error.ok_exn
      ; hover_scan = Service.Hover_scan.create ()
      ; explicit
      ; pending = None
      ; offered = false
      ; tracking_pointer = false
      ; first_pointer = Awaiting_eligibility
      ; painted = None
      }
    in
    t.placement <- next;
    t.reader
    <- start t (fun () ->
         if Int64.equal t.serial serial
         then
           Option.iter old ~f:(fun old ->
             ignore
               (await (Native.Assistance.configure (document old) Disabled)
                : (_, _) result));
         Option.iter next ~f:(read_observations t));
    match next, t.reader, explicit with
    | Some placement, None, _ -> retire_explicit t placement ~unavailable:true
    | None, _, Some command when command.still_requested () -> report_unavailable t
    | Some _, Some _, _ | None, _, _ -> ())
;;

let activate t =
  Effect.of_thunk (fun () ->
    set_placement t (Desktop_studio.analysis_request t.studio) ~explicit:None)
;;

let diagnostics t receipt =
  Effect.of_thunk (fun () ->
    t.receipt <- receipt;
    Option.iter t.placement ~f:(fun placement ->
      ignore (start t (fun () -> refresh_diagnostics t placement) : Scope.Task.t option)))
;;

let invoke t ~view tab intent =
  Effect.of_thunk (fun () ->
    let docs = Desktop_studio.documents t.studio in
    if Option.exists (Analysis.Documents.current docs) ~f:(phys_equal tab)
    then (
      t.deferred_pointer <- None;
      t.invocation <- Int64.succ t.invocation;
      let invocation = t.invocation in
      (match Var.get t.message with
       | Some (Feedback.Definition_refusal _) -> Var.set t.message None
       | Some (Feedback.Message _) | None -> ());
      Option.iter t.acquiring ~f:Scope.Task.cancel;
      t.acquiring <- None;
      let selected = Analysis.Documents.selection_revision docs in
      let still_requested () =
        Int64.equal invocation t.invocation
        && Int.equal selected (Analysis.Documents.selection_revision docs)
        && Option.exists (Analysis.Documents.current docs) ~f:(phys_equal tab)
      in
      Option.iter t.placement ~f:(fun placement -> placement.explicit <- None);
      Option.iter t.work ~f:Scope.Task.cancel;
      t.work <- None;
      let unavailable () = if still_requested () then report_unavailable t in
      match Desktop_studio.analysis_requester t.studio with
      | None -> unavailable ()
      | Some request ->
        let acquire () =
          match await (Native.read (Tab.document tab)) with
          | Ok snapshot when still_requested () ->
            let value = Native.Snapshot.value snapshot in
            if
              Option.is_some (Value.Snapshot.attachment value)
              && Option.is_none (Value.Snapshot.composition value)
            then (
              Analysis.Documents.observe_snapshot docs tab snapshot;
              match request () with
              | Some _ as input ->
                let explicit = Some { intent; snapshot; view; still_requested } in
                set_placement t input ~explicit
              | None -> unavailable ())
            else unavailable ()
          | Ok _ | Error _ -> unavailable ()
        in
        let finished = ref false in
        let acquisition =
          start t (fun () ->
            Exn.protect ~f:acquire ~finally:(fun () ->
              finished := true;
              if Int64.equal invocation t.invocation then t.acquiring <- None))
        in
        (match acquisition with
         | Some task when (not !finished) && Int64.equal invocation t.invocation ->
           t.acquiring <- Some task
         | Some _ -> ()
         | None -> unavailable ())))
;;

let command t ~view tab command =
  Effect.Many
    [ Effect.of_thunk (fun () -> Var.set t.popover None)
    ; invoke t ~view tab (Command command)
    ]
;;

let reveal_reference t ~view tab list row =
  Effect.of_thunk (fun () ->
    if
      Option.exists (current_references t) ~f:(phys_equal list)
      && Option.is_some row.destination.reveal
    then Effect.Expert.handle (invoke t ~view tab (Reveal_reference (list, row))))
;;

let close_popover t ~view tab =
  Effect.of_thunk (fun () ->
    if Option.is_some (Var.get t.popover)
    then (
      Var.set t.popover None;
      Option.iter t.placement ~f:(fun placement ->
        if active t placement && phys_equal placement.editor.tab tab
        then
          ignore
            (start t (fun () ->
               Option.iter (read t placement) ~f:(fun snapshot ->
                 ignore
                   (await (Native.View.command view ~if_attached:snapshot Focus)
                    : (_, _) result)))
             : Scope.Task.t option))))
;;

let dismiss_popover t =
  Effect.of_thunk (fun () ->
    t.deferred_pointer <- None;
    Var.set t.popover None)
;;

let cancel_pointer_start t tab =
  Effect.of_thunk (fun () ->
    t.deferred_pointer
    <- Option.filter t.deferred_pointer ~f:(fun deferred ->
         not (phys_equal deferred.tab tab)))
;;

let pointer t tab =
  Effect.of_thunk (fun () ->
    let docs = Desktop_studio.documents t.studio in
    if
      Option.is_none t.acquiring
      && Option.exists (Analysis.Documents.current docs) ~f:(phys_equal tab)
    then (
      let remember request =
        t.deferred_pointer <- Some { tab; request; move = First_pointer.new_move () }
      in
      match t.placement with
      | Some placement when active t placement && phys_equal placement.editor.tab tab ->
        if First_pointer.awaiting placement.first_pointer
        then (if Option.is_none placement.explicit then remember placement.request)
        else start_pointer t placement ~queued:None
      | Some _ | None ->
        Option.iter (Desktop_studio.analysis_request t.studio) ~f:remember))
;;
