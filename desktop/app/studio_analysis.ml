open! Core
module App = Gpuio_eio.App
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Var = Bonsai.Cont.Expert.Var
module Documents = Studio_workspace_native.Workspace_documents
module Tab = Documents.Tab
module Native = Documents.Native
module Value = Gpuio.Editor_document
module P = Agent_protocol
module Service = Studio_analysis_backend.Analysis_service
module Admission = Studio_analysis_backend.Analysis_admission
module Queue = Studio_analysis_backend.Analysis_queue
module Authority = Studio_analysis_scope
module Highlights = Studio_source_highlighting.Source_highlights

type observation =
  { tab : Tab.t
  ; guard : Value.Guard.t
  ; attachment : Value.Attachment.t option
  ; baseline : P.Authoring.Source.t
  ; path : string
  }

type request =
  { documents : Documents.t
  ; scope : Authority.t
  ; authority_current : unit -> bool
  ; authority_epoch : int
  ; selection : int
  ; active : observation
  ; capture_owner : observation option
  ; related : observation list
  }

type editor =
  { tab : Tab.t
  ; guard : Value.Guard.t
  ; attachment : Value.Attachment.t
  }

type receipt =
  { result : Service.t
  ; editors : (P.Authoring.Source.t * editor) list
  ; authority_current : unit -> bool
  ; highlights : Highlights.t
  ; classified_highlights : Highlights.t option
  }

let result (receipt : receipt) = receipt.result

let editor receipt source =
  List.Assoc.find receipt.editors source ~equal:P.Authoring.Source.equal
;;

let authority_current receipt = receipt.authority_current ()
let highlights receipt = receipt.highlights
let classified_highlights receipt = receipt.classified_highlights

type state =
  | Idle
  | Updating
  | Refreshing
  | Unavailable of P.Error.t
  | Ready of receipt

type t =
  { queue : request Queue.t
  ; admission : Admission.t
  ; changes : int Var.t
  ; mutable latest : request option
  ; mutable result : (receipt, P.Error.t) result option
  ; mutable refreshing : bool
  ; mutable worker_error : P.Error.t option
  }

let source_kind tab = Studio_source_kind.of_member (Tab.label tab)
let is_chatmd tab = Studio_source_kind.equal (source_kind tab) Chatmd

let eligible tab =
  (match Tab.origin tab with
   | Working_copy | Script_capture _ -> true
   | Captured _ -> false)
  &&
  match source_kind tab with
  | Chatml | Chatmli | Chatmd -> true
  | Project_json | Json | Json_lines | Sexp | Markdown | Common _ | Plain_text -> false
;;

let observe tab =
  if eligible tab && not (Value.Status.equal (Tab.status tab) Composing)
  then
    Option.map (Tab.source_guard tab) ~f:(fun guard ->
      { tab
      ; guard
      ; attachment = Tab.attachment tab
      ; baseline = Tab.source tab
      ; path = Tab.label tab
      })
  else None
;;

let request documents ~scope ~authority_epoch ~authority_current =
  let open Option.Let_syntax in
  let%bind () = Option.some_if (authority_current ()) () in
  let%bind tab = Documents.current documents in
  let%bind active = observe tab in
  let capture_owner =
    match Tab.origin tab with
    | Script_capture capture ->
      List.find (Documents.tabs documents) ~f:(fun owner ->
        Int.equal (Tab.id owner) capture.owner)
      |> Option.bind ~f:observe
    | Working_copy | Captured _ -> None
  in
  let candidates =
    match scope, Tab.origin tab with
    | _, Script_capture _ -> []
    | (Authority.Local_project _ | Host { project = Some _; _ }), _
      when not (is_chatmd tab) ->
      Documents.tabs documents
      |> List.filter ~f:(fun tab ->
        (not (phys_equal active.tab tab))
        && (match Tab.origin tab with
            | Working_copy -> true
            | Captured _ | Script_capture _ -> false)
        && eligible tab
        && not (is_chatmd tab))
    | (Local_document _ | Local_project _ | Host _), _ -> []
  in
  let%map related = List.map candidates ~f:observe |> Option.all in
  { documents
  ; scope
  ; authority_current
  ; authority_epoch
  ; selection = Documents.selection_revision documents
  ; active
  ; capture_owner
  ; related
  }
;;

let equal_observation (a : observation) (b : observation) =
  phys_equal a.tab b.tab
  && Value.Guard.equal a.guard b.guard
  && Option.equal Value.Attachment.equal a.attachment b.attachment
  && P.Authoring.Source.equal a.baseline b.baseline
  && String.equal a.path b.path
;;

let equal_request a b =
  phys_equal a.documents b.documents
  && Int.equal a.selection b.selection
  && Int.equal a.authority_epoch b.authority_epoch
  && Authority.equal a.scope b.scope
  && equal_observation a.active b.active
  && Option.equal equal_observation a.capture_owner b.capture_owner
  && List.equal equal_observation a.related b.related
;;

let equal_pending_pointer original current =
  let original =
    match original.active.attachment with
    | Some _ -> original
    | None ->
      { original with
        active = { original.active with attachment = current.active.attachment }
      }
  in
  original.authority_current () && equal_request original current
;;

let active_editor request =
  let active = request.active in
  Option.map active.attachment ~f:(fun attachment ->
    { tab = active.tab; guard = active.guard; attachment })
;;

let current input =
  Option.exists
    (request
       input.documents
       ~scope:input.scope
       ~authority_epoch:input.authority_epoch
       ~authority_current:input.authority_current)
    ~f:(equal_request input)
;;

let request_is_current = current
let request_scope_current (input : request) = input.authority_current ()

let captured_script input =
  match Tab.origin input.active.tab with
  | Script_capture capture -> Some (input.active.baseline, capture.fingerprint)
  | Captured _ | Working_copy -> None
;;

let request_authority_current (input : request) =
  let original_current =
    match Tab.origin input.active.tab with
    | Working_copy | Captured _ -> true
    | Script_capture capture ->
      List.exists (Documents.tabs input.documents) ~f:(fun owner ->
        Int.equal capture.owner (Tab.id owner)
        && Option.exists (observe owner) ~f:(fun now ->
          Value.Guard.equal capture.owner_guard now.guard))
  in
  input.authority_current ()
  && original_current
  && List.for_all (input.active :: input.related) ~f:(fun before ->
    Option.exists (observe before.tab) ~f:(fun now ->
      Value.Guard.equal before.guard now.guard
      && P.Authoring.Source.equal before.baseline now.baseline
      && String.equal before.path now.path))
;;

let await_effect request =
  let result, resolved = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolved));
  Eio.Promise.await result
;;

let stale =
  P.Error.create Interrupted ~message:"The editor selection changed." ~retryable:false ()
;;

let snapshot ~clock ~current documents (observation : observation) ~mount_attempts =
  let rec read remaining =
    match await_effect (Native.read (Tab.document observation.tab)) with
    | Ok snapshot when current () ->
      let value = Native.Snapshot.value snapshot in
      let attachment = Value.Snapshot.attachment value in
      if Option.is_none attachment && remaining > 0
      then (
        Eio.Time.Mono.sleep clock 0.025;
        read (remaining - 1))
      else (
        Documents.observe_snapshot documents observation.tab snapshot;
        if
          Value.Guard.equal observation.guard (Value.Snapshot.guard value)
          && Option.is_some attachment
          && Option.equal Value.Attachment.equal observation.attachment attachment
          && Option.is_none (Value.Snapshot.composition value)
        then Ok value
        else Error stale)
    | Ok _ | Error _ -> Error stale
  in
  read mount_attempts
;;

let member (observation : observation) value =
  let editor_revision =
    Value.Guard.revision observation.guard
    |> Gpuio.Text_input.Revision.to_int64
    |> Int64.to_int
  in
  match editor_revision with
  | Some editor_revision ->
    Ok
      (Authority.member
         ~path:observation.path
         ~baseline:observation.baseline
         ~contents:(Value.Snapshot.contents value |> Value.Contents.text)
         ~editor_revision:(Int.max 1 editor_revision))
  | None ->
    Error
      (P.Error.create
         Resource_limit
         ~message:"The editor revision exceeds the analysis limit."
         ~retryable:false
         ())
;;

let with_observed_sources ~clock input ~current:latest ~f =
  let open Result.Let_syntax in
  let current () = latest () && current input in
  let snapshot = snapshot ~clock ~current input.documents in
  let%bind active = snapshot input.active ~mount_attempts:20 in
  let%bind active_member = member input.active active in
  let%bind related =
    List.fold_result input.related ~init:[] ~f:(fun found observation ->
      let%map value = snapshot observation ~mount_attempts:0 in
      (observation, value) :: found)
  in
  let%bind related_members =
    List.fold_result related ~init:[] ~f:(fun found (observation, value) ->
      let%map member = member observation value in
      member :: found)
  in
  let observed = (input.active, active) :: related in
  let answer = f ~current ~active:active_member ~related:related_members in
  if
    current ()
    && List.for_all observed ~f:(fun (observation, _) ->
      Result.is_ok (snapshot observation ~mount_attempts:0))
    && current ()
  then Result.map answer ~f:(fun result -> result, observed)
  else Error stale
;;

let with_turn t (input : request) ~kind ~current ~f =
  Admission.with_turn t.admission ~host:(Authority.host_id input.scope) ~kind ~current ~f
;;

let with_source t ?script ~clock input ~current ~f =
  with_observed_sources ~clock input ~current ~f:(fun ~current ~active ~related ->
    match Tab.origin input.active.tab with
    | Working_copy | Captured _ ->
      with_turn t input ~kind:Interactive ~current ~f:(fun ~current ->
        Authority.with_source ?script input.scope ~current ~active ~related ~f)
    | Script_capture capture ->
      let open Result.Let_syntax in
      let%bind owner =
        input.capture_owner
        |> Result.of_option
             ~error:
               (P.Error.create
                  Conflict
                  ~message:
                    "Reopen the external script from its current ChatMD declaration."
                  ~retryable:false
                  ())
      in
      let%bind snapshot =
        await_effect (Native.read (Tab.document owner.tab))
        |> Result.map_error ~f:(fun _ -> stale)
      in
      let value = Native.Snapshot.value snapshot in
      let owner_current () =
        current ()
        && request_authority_current input
        && Option.exists (observe owner.tab) ~f:(fun now ->
          Value.Guard.equal owner.guard now.guard)
      in
      let%bind () =
        if
          owner_current ()
          && Value.Guard.equal owner.guard capture.owner_guard
          && Value.Guard.equal owner.guard (Value.Snapshot.guard value)
          && Option.is_none (Value.Snapshot.composition value)
        then Ok ()
        else
          Error
            (P.Error.create
               Conflict
               ~message:"Reopen the external script from its current ChatMD declaration."
               ~retryable:false
               ())
      in
      let%bind active = member owner value in
      with_turn t input ~kind:Interactive ~current:owner_current ~f:(fun ~current ->
        Authority.with_source
          ~script:(External_named capture.script_id)
          input.scope
          ~current
          ~active
          ~related:[]
          ~f))
  |> Result.map ~f:fst
;;

let with_editor ~clock input ~current ~f =
  with_observed_sources ~clock input ~current ~f:(fun ~current ~active:_ ~related:_ ->
    f ~current)
  |> Result.map ~f:fst
;;

let with_external_source ~clock input ~current ~retained ~script ~f =
  with_observed_sources ~clock input ~current ~f:(fun ~current ~active ~related:_ ->
    let live () = current () || (retained () && request_authority_current input) in
    Authority.with_source ~script input.scope ~current:live ~active ~related:[] ~f)
  |> Result.map ~f:fst
;;

let script_choices ~clock input ~current =
  with_observed_sources ~clock input ~current ~f:(fun ~current:_ ~active ~related:_ ->
    Studio_document_scripts.parse ~path:active.path ~contents:active.contents
    |> Result.map ~f:Studio_document_scripts.declarations
    |> Result.map_error ~f:Studio_document_scripts.unavailable_error)
  |> Result.map ~f:fst
;;

let authored_request input =
  match Tab.origin input.active.tab with
  | Working_copy | Captured _ -> true
  | Script_capture _ -> false
;;

let perform t ~clock ~after_response input ~current =
  let open Result.Let_syntax in
  let%map result, observed =
    with_observed_sources ~clock input ~current ~f:(fun ~current ~active ~related ->
      let answer =
        with_turn t input ~kind:Diagnostics ~current ~f:(fun ~current ->
          let run () = Authority.run input.scope ~current ~active ~related in
          match run () with
          | Error
              { P.Error.code = Server_shutting_down | Interrupted; retryable = true; _ }
            when current () -> run ()
          | result -> result)
      in
      Result.iter answer ~f:after_response;
      answer)
  in
  let editors =
    List.filter_map result.Service.editors ~f:(fun (baseline, source) ->
      let open Option.Let_syntax in
      let%bind observation, snapshot =
        List.find observed ~f:(fun (observation, _) ->
          P.Authoring.Source.equal baseline observation.baseline)
      in
      let%map attachment = Value.Snapshot.attachment snapshot in
      source, { tab = observation.tab; guard = Value.Snapshot.guard snapshot; attachment })
  in
  let highlights =
    Option.value_map result.lexical ~default:Highlights.Unavailable ~f:(fun lexical ->
      Highlights.lexical lexical ~source:result.source)
  in
  { result
  ; editors
  ; authority_current = input.authority_current
  ; highlights
  ; classified_highlights = Option.map result.classification ~f:Highlights.classified
  }
;;

let create_using app ~clock ~after_response =
  let t =
    { queue = Queue.create ~clock
    ; admission = Admission.create ()
    ; changes = Var.create 0
    ; latest = None
    ; result = None
    ; refreshing = false
    ; worker_error = None
    }
  in
  let scope = App.scope app in
  let publish result =
    t.result <- result;
    Var.set t.changes (Var.get t.changes + 1)
  in
  let stop code message =
    t.worker_error <- Some (P.Error.create code ~message ~retryable:false ());
    publish None
  in
  let watcher =
    Scope.start
      scope
      ~f:(fun () ->
        Eio.Switch.run (fun sw ->
          Queue.run
            t.queue
            ~sw
            ~perform:(perform t ~clock ~after_response)
            ~deliver:(fun input result ->
              Scope.Expert.enqueue scope (fun () ->
                if current input && Option.exists t.latest ~f:(phys_equal input)
                then publish (Some result)))))
      ~on_result:(fun _ ->
        Effect.of_thunk (fun () ->
          stop Internal_error "Studio analysis could not continue."))
  in
  if Result.is_error watcher
  then stop Resource_limit "Studio could not start the analysis observer.";
  t
;;

let create app ~clock = create_using app ~clock ~after_response:ignore

module For_testing = struct
  let create = create_using
end

let changes t = Var.value t.changes

let refreshing t input =
  Option.exists t.latest ~f:(fun latest -> phys_equal latest.active.tab input.active.tab)
  && (t.refreshing || Option.exists t.result ~f:Result.is_ok)
;;

let submit t input =
  let input = Option.filter input ~f:authored_request in
  Effect.of_thunk (fun () ->
    if not (Option.equal equal_request t.latest input)
    then (
      t.refreshing <- Option.exists input ~f:(refreshing t);
      t.latest <- input;
      t.result <- None;
      Queue.offer t.queue input ~equal:equal_request;
      Admission.wake_waiters t.admission;
      Var.set t.changes (Var.get t.changes + 1)))
;;

let state t input =
  let input = Option.filter input ~f:authored_request in
  match input, t.worker_error with
  | None, _ -> Idle
  | Some _, Some error -> Unavailable error
  | Some input, None when not (Option.exists t.latest ~f:(equal_request input)) ->
    if refreshing t input then Refreshing else Updating
  | Some _, None ->
    (match t.result with
     | None -> if t.refreshing then Refreshing else Updating
     | Some (Ok result) -> Ready result
     | Some (Error error) -> Unavailable error)
;;

let is_current t receipt =
  Option.exists t.latest ~f:current
  &&
  match t.result with
  | Some (Ok admitted) -> phys_equal admitted receipt
  | None | Some (Error _) -> false
;;
