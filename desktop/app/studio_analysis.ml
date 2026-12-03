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
module Queue = Studio_analysis_backend.Analysis_queue
module Authority = Studio_analysis_scope

type observation =
  { tab : Tab.t
  ; guard : Value.Guard.t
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
  }

let result (receipt : receipt) = receipt.result

let editor receipt source =
  List.Assoc.find receipt.editors source ~equal:P.Authoring.Source.equal
;;

type state =
  | Idle
  | Updating
  | Unavailable of P.Error.t
  | Ready of receipt

type t =
  { queue : request Queue.t
  ; changes : int Var.t
  ; mutable latest : request option
  ; mutable result : (receipt, P.Error.t) result option
  ; mutable worker_error : P.Error.t option
  }

let eligible tab =
  let path = Tab.label tab in
  (match Tab.origin tab with
   | Working_copy -> true
   | Captured _ -> false)
  && (String.is_suffix path ~suffix:".chatml"
      || String.is_suffix path ~suffix:".chatmli"
      || String.is_suffix path ~suffix:".chatmd")
;;

let observe tab =
  if eligible tab && not (Value.Status.equal (Tab.status tab) Composing)
  then
    Option.map (Tab.source_guard tab) ~f:(fun guard ->
      { tab; guard; baseline = Tab.source tab; path = Tab.label tab })
  else None
;;

let request documents ~scope ~authority_epoch ~authority_current =
  let open Option.Let_syntax in
  let%bind () = Option.some_if (authority_current ()) () in
  let%bind tab = Documents.current documents in
  let%bind active = observe tab in
  let candidates =
    match scope with
    | Authority.Local_document _ | Host { project = None; _ } -> []
    | Local_project _ | Host { project = Some _; _ } ->
      Documents.tabs documents
      |> List.filter ~f:(fun tab -> (not (phys_equal active.tab tab)) && eligible tab)
  in
  let%map related = List.map candidates ~f:observe |> Option.all in
  { documents
  ; scope
  ; authority_current
  ; authority_epoch
  ; selection = Documents.selection_revision documents
  ; active
  ; related
  }
;;

let same_editor_revision a b =
  Value.Handle.equal (Value.Guard.document a) (Value.Guard.document b)
  && Gpuio.Text_input.Revision.equal (Value.Guard.revision a) (Value.Guard.revision b)
;;

let equal_observation (a : observation) (b : observation) =
  phys_equal a.tab b.tab
  && same_editor_revision a.guard b.guard
  && P.Authoring.Source.equal a.baseline b.baseline
  && String.equal a.path b.path
;;

let equal_request a b =
  phys_equal a.documents b.documents
  && Int.equal a.selection b.selection
  && Int.equal a.authority_epoch b.authority_epoch
  && Authority.equal a.scope b.scope
  && equal_observation a.active b.active
  && List.equal equal_observation a.related b.related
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

let await_effect request =
  let result, resolved = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolved));
  Eio.Promise.await result
;;

let stale =
  P.Error.create Interrupted ~message:"The editor selection changed." ~retryable:false ()
;;

let snapshot (observation : observation) =
  let value =
    await_effect (Native.read (Tab.document observation.tab))
    |> Result.ok
    |> Option.map ~f:Native.Snapshot.value
  in
  Option.filter value ~f:(fun value ->
    same_editor_revision observation.guard (Value.Snapshot.guard value)
    && Option.is_some (Value.Snapshot.attachment value)
    && Option.is_none (Value.Snapshot.composition value))
  |> Result.of_option ~error:stale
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

let still_mounted (observation, admitted) =
  match snapshot observation with
  | Error _ -> false
  | Ok value ->
    Value.Guard.equal (Value.Snapshot.guard value) (Value.Snapshot.guard admitted)
    && Option.equal
         Value.Attachment.equal
         (Value.Snapshot.attachment admitted)
         (Value.Snapshot.attachment value)
;;

let perform ~after_response input ~current:latest =
  let open Result.Let_syntax in
  let current () = latest () && current input in
  let%bind active = snapshot input.active in
  let%bind active_member = member input.active active in
  let%bind related =
    List.fold_result input.related ~init:[] ~f:(fun found observation ->
      let%map value = snapshot observation in
      (observation, value) :: found)
  in
  let%bind related_members =
    List.fold_result related ~init:[] ~f:(fun found (observation, value) ->
      let%map member = member observation value in
      member :: found)
  in
  let run () =
    Authority.run input.scope ~current ~active:active_member ~related:related_members
  in
  let answer = run () in
  let answer =
    match answer with
    | Error { P.Error.code = Server_shutting_down | Interrupted; retryable = true; _ }
      when current () -> run ()
    | _ -> answer
  in
  Result.iter answer ~f:after_response;
  let observed = (input.active, active) :: related in
  if current () && List.for_all observed ~f:still_mounted && current ()
  then (
    let%map result = answer in
    let editors =
      List.filter_map result.Service.editors ~f:(fun (baseline, source) ->
        let open Option.Let_syntax in
        let%bind observation, snapshot =
          List.find observed ~f:(fun (observation, _) ->
            P.Authoring.Source.equal baseline observation.baseline)
        in
        let%map attachment = Value.Snapshot.attachment snapshot in
        ( source
        , { tab = observation.tab; guard = Value.Snapshot.guard snapshot; attachment } ))
    in
    { result; editors })
  else Error stale
;;

let create_using app ~clock ~after_response =
  let t =
    { queue = Queue.create ~clock
    ; changes = Var.create 0
    ; latest = None
    ; result = None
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
            ~perform:(perform ~after_response)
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

let submit t input =
  Effect.of_thunk (fun () ->
    if not (Option.equal equal_request t.latest input)
    then (
      t.latest <- input;
      t.result <- None;
      Queue.offer t.queue input ~equal:equal_request;
      Var.set t.changes (Var.get t.changes + 1)))
;;

let state t input =
  match input, t.worker_error with
  | None, _ -> Idle
  | Some _, Some error -> Unavailable error
  | Some input, None when not (Option.exists t.latest ~f:(equal_request input)) ->
    Updating
  | Some _, None ->
    (match t.result with
     | None -> Updating
     | Some (Ok result) -> Ready result
     | Some (Error error) -> Unavailable error)
;;
