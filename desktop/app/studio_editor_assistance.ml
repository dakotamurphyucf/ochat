open! Core
module Effect = Bonsai.Effect
module Var = Bonsai.Cont.Expert.Var
module Scope = Gpuio_eio.Scope
module A = Agent_protocol.Authoring
module Analysis = Studio_analysis
module Tab = Analysis.Documents.Tab
module Native = Analysis.Documents.Native
module Value = Gpuio.Editor_document
module Assistance = Gpuio.Editor_assistance
module Service = Analysis.Service.Assistance
module Values = Studio_assistance_values

type command =
  | Completions
  | Symbol_information

type placement =
  { request : Analysis.request
  ; editor : Analysis.editor
  ; caller : Assistance.Caller_generation.t
  ; mutable intent : command option
  ; mutable offered : bool
  ; mutable tracking_pointer : bool
  ; mutable painted : Analysis.receipt option
  }

type t =
  { window : Gpuio_eio.App.Window.t
  ; analysis : Analysis.t
  ; pause_hover : unit -> unit
  ; complete :
      Analysis.request
      -> current:(unit -> bool)
      -> byte_offset:int
      -> (Values.completions, Agent_protocol.Error.t) result
  ; information :
      Analysis.request
      -> current:(unit -> bool)
      -> byte_offset:int
      -> (Gpuio.Editor_information.t option, Agent_protocol.Error.t) result
  ; message : string option Var.t
  ; mutable serial : int64
  ; mutable placement : placement option
  ; mutable receipt : Analysis.receipt option
  ; mutable reader : Scope.Task.t option
  ; mutable work : Scope.Task.t option
  }

let create ~window ~clock analysis =
  let complete input ~current ~byte_offset =
    Analysis.with_source ~clock input ~current ~f:(fun source ->
      let open Result.Let_syntax in
      let%map answer = Service.complete source ~byte_offset ~max_items:16 in
      Values.completions ~source:(Service.source source) answer)
  in
  let information input ~current ~byte_offset =
    Analysis.with_source ~clock input ~current ~f:(fun source ->
      let open Result.Let_syntax in
      let%bind checked = Service.check source in
      match checked with
      | None -> Ok None
      | Some checked ->
        let%map selected = Service.type_at checked ~byte_offset in
        (match selected with
         | Some (Selected display) ->
           Values.information ~environment:(Service.environment checked) display
         | Some (Missing _ | Ambiguous _) | None -> None))
  in
  { window
  ; analysis
  ; pause_hover = (fun () -> Eio.Time.Mono.sleep clock 0.425)
  ; complete
  ; information
  ; message = Var.create None
  ; serial = 0L
  ; placement = None
  ; receipt = None
  ; reader = None
  ; work = None
  }
;;

let message t = Var.value t.message

let await request =
  let result, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map request ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await result
;;

let start t f =
  Scope.start (Gpuio_eio.App.Window.scope t.window) ~f ~on_result:(fun _ -> Effect.Ignore)
  |> Result.ok
;;

let document placement = Tab.document placement.editor.tab

let active t placement =
  Option.exists t.placement ~f:(phys_equal placement)
  && Analysis.request_is_current placement.request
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

let error_message (error : Agent_protocol.Error.t) =
  match error.code with
  | Interrupted | Stale_context | Stale_source -> None
  | Permission_denied -> Some "The selected runtime denied assistance."
  | Resource_limit -> Some "The source exceeds an assistance limit."
  | _ -> Some "Assistance is unavailable for this source."
;;

let query t placement request command ~pointer =
  let native = document placement in
  let context = Native.Assistance.Request.context request in
  let byte_offset =
    Option.value_or_thunk pointer ~default:(fun () ->
      Assistance.Context.caret_byte context)
  in
  let current () = active t placement in
  let tell message = if current () then Var.set t.message message in
  let release () =
    if current ()
    then ignore (await (Native.Assistance.cancel native request) : (_, _) result)
  in
  if Option.is_some pointer then t.pause_hover ();
  if
    current ()
    && Assistance.Context.available context
    && Assistance.Context.focused context
    && Option.is_none (Assistance.Context.composition context)
  then (
    match command with
    | Completions ->
      (match t.complete placement.request ~current ~byte_offset with
       | Ok (Values.Candidates batch) when current () ->
         (match await (Native.Completion.present native ~if_current:request batch) with
          | Ok _ when current () -> placement.offered <- true
          | Error View_hidden ->
            tell (Some "Place the caret in the visible source to open completions.")
          | Ok _ | Error _ -> ())
       | Ok Empty ->
         release ();
         tell (Some "No completions at this position.")
       | Ok Unavailable ->
         release ();
         tell (Some "Completions are unavailable at this position.")
       | Error error ->
         release ();
         tell (error_message error)
       | Ok (Values.Candidates _) -> ())
    | Symbol_information ->
      (match t.information placement.request ~current ~byte_offset with
       | Ok (Some information) when current () ->
         let anchor =
           Option.bind pointer ~f:(fun offset ->
             Assistance.Range.create ~byte_start:offset ~byte_end:offset |> Result.ok)
           |> Option.value_map ~default:Gpuio.Editor_anchor.Target.Caret ~f:(fun range ->
             Gpuio.Editor_anchor.Target.Range range)
         in
         (match
            await
              (Native.Information.present native ~if_current:request ~anchor information)
          with
          | Ok _ when current () -> placement.offered <- true
          | Error View_hidden when Option.is_none pointer ->
            tell
              (Some "Place the caret in the visible source to show symbol information.")
          | Ok _ | Error _ -> ())
       | Ok None ->
         release ();
         if Option.is_none pointer
         then tell (Some "Place the caret on a checked symbol to show its type.")
       | Error error ->
         release ();
         if Option.is_none pointer then tell (error_message error)
       | Ok (Some _) -> ()))
;;

let route t placement request =
  let module Request = Native.Assistance.Request in
  if
    Option.exists
      (Request.caller_generation request)
      ~f:(Assistance.Caller_generation.equal placement.caller)
    && Gpuio.Text_input.Revision.equal
         (Assistance.Context.revision (Request.context request))
         (Value.Guard.revision placement.editor.guard)
  then (
    Option.iter t.work ~f:Scope.Task.cancel;
    t.work <- None;
    match Request.trigger request with
    | Explicit ->
      let command = placement.intent in
      placement.intent <- None;
      (match command with
       | Some command ->
         placement.offered <- false;
         t.work <- start t (fun () -> query t placement request command ~pointer:None)
       | None -> paint t placement request)
    | At_pointer offset ->
      placement.offered <- false;
      t.work
      <- start t (fun () ->
           query t placement request Symbol_information ~pointer:(Some offset))
    | Initial | Source_changed | Selection_changed | Eligibility_changed | Pointer_left ->
      placement.offered <- false;
      (match Request.trigger request with
       | Pointer_left | Eligibility_changed | Source_changed ->
         placement.tracking_pointer <- false
       | _ -> ());
      Var.set t.message None;
      paint t placement request)
;;

let activate t input =
  Effect.of_thunk (fun () ->
    let old = t.placement in
    Option.iter t.reader ~f:Scope.Task.cancel;
    Option.iter t.work ~f:Scope.Task.cancel;
    t.serial <- Int64.succ t.serial;
    let serial = t.serial in
    Var.set t.message None;
    let next =
      let open Option.Let_syntax in
      let%bind request = input in
      let%map editor = Analysis.active_editor request in
      { request
      ; editor
      ; caller = Assistance.Caller_generation.of_int64 serial |> Or_error.ok_exn
      ; intent = None
      ; offered = false
      ; tracking_pointer = false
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
         Option.iter next ~f:(fun placement ->
           if active t placement
           then (
             let native = document placement in
             match
               await
                 (Native.Assistance.configure native (Enabled (Some placement.caller)))
             with
             | Ok () ->
               let rec listen () =
                 if active t placement
                 then (
                   match Native.Assistance.await native with
                   | Ok request when active t placement ->
                     route t placement request;
                     listen ()
                   | Ok _ | Error _ -> ())
               in
               listen ()
             | Error _ -> ()))))
;;

let diagnostics t receipt =
  Effect.of_thunk (fun () ->
    t.receipt <- receipt;
    Option.iter t.placement ~f:(fun placement ->
      if (not placement.offered) && Option.is_none placement.intent
      then
        ignore
          (start t (fun () ->
             if
               active t placement
               && (not
                     (Option.equal
                        phys_equal
                        (current_receipt t placement)
                        placement.painted))
               && Option.is_none placement.intent
             then
               ignore
                 (await (Native.Assistance.trigger (document placement)) : (_, _) result))
           : Scope.Task.t option)))
;;

let command t ~view tab command =
  Effect.of_thunk (fun () ->
    Option.iter t.placement ~f:(fun placement ->
      if active t placement && phys_equal placement.editor.tab tab
      then
        ignore
          (start t (fun () ->
             match read t placement with
             | Some snapshot ->
               (match await (Native.View.command view ~if_attached:snapshot Focus) with
                | Ok () when active t placement ->
                  Var.set t.message None;
                  placement.intent <- Some command;
                  (match await (Native.Assistance.trigger (document placement)) with
                   | Ok () -> ()
                   | Error _ when active t placement ->
                     placement.intent <- None;
                     Var.set t.message (Some "The source editor is unavailable.")
                   | Error _ -> ())
                | Ok () | Error _ -> ())
             | None -> ())
           : Scope.Task.t option)))
;;

let pointer t tab =
  Effect.of_thunk (fun () ->
    Option.iter t.placement ~f:(fun placement ->
      if
        active t placement
        && phys_equal placement.editor.tab tab
        && (not placement.tracking_pointer)
        && Option.is_none placement.intent
        && not placement.offered
      then (
        placement.tracking_pointer <- true;
        ignore
          (start t (fun () ->
             if active t placement
             then (
               match
                 await (Native.Assistance.trigger_at_pointer (document placement))
               with
               | Ok () -> ()
               | Error _ -> placement.tracking_pointer <- false))
           : Scope.Task.t option))))
;;
