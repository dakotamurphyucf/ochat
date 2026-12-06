open! Core
module Effect = Bonsai.Effect
module A = Agent_protocol.Authoring
module Analysis = Studio_analysis
module Docs = Analysis.Documents
module Tab = Docs.Tab
module Native = Docs.Native
module Value = Gpuio.Editor_document
module Navigation = Gpuio.Editor_navigation
module Intent = Native.Navigation_intent
module Locations = Studio_analysis_backend.Analysis_locations
module Service = Studio_analysis_backend.Analysis_service.Assistance

let await update =
  let value, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map update ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await value
;;

let matches source snapshot =
  let value = Native.Snapshot.value snapshot in
  let contents = Value.Snapshot.contents value |> Value.Contents.text in
  Option.is_none (Value.Snapshot.composition value)
  && Int.equal (A.Source.byte_length source) (String.length contents)
  && Option.for_all (A.Source.editor_revision source) ~f:(fun expected ->
    let observed =
      Value.Snapshot.guard value
      |> Value.Guard.revision
      |> Gpuio.Text_input.Revision.to_int64
    in
    Int64.(equal (max 1L observed) (of_int expected)))
  && Chatml_source.Digest.equal
       (A.Source.digest source)
       (Chatml_source.Digest.of_contents contents ~checkpoint:Eio.Fiber.check)
;;

let choice (location : Locations.exact) ~kind =
  let open Option.Let_syntax in
  let metadata = A.Source.to_json location.source |> Jsonaf.to_string in
  let source =
    Chatml_source.Digest.of_contents metadata ~checkpoint:Eio.Fiber.check
    |> Chatml_source.Digest.to_hex
    |> Navigation.Source_id.of_string
  in
  let%bind source = Result.ok source in
  let span = Chatml_source.Location.span location.bytes in
  let%bind range =
    Gpuio.Editor_assistance.Range.create
      ~byte_start:span.left.offset
      ~byte_end:span.right.offset
    |> Result.ok
  in
  let%bind choices =
    Navigation.Choices.create ~kind [ Navigation.Location.create ~source ~range ]
    |> Result.ok
  in
  let%map choice = List.hd (Navigation.Choices.items choices) in
  source, choice
;;

let reveal
      studio
      ~window
      ~pause
      input
      (editor : Analysis.editor)
      request
      ~kind
      (target : Service.reveal)
      ~current
      ~changed
  =
  let docs = Desktop_studio.documents studio in
  let location = target.location in
  let source = location.source in
  let is_member tab =
    match Tab.origin tab with
    | Working_copy -> String.equal (Tab.label tab) target.member
    | Script_capture _ ->
      phys_equal editor.tab tab && A.Source.equal (Tab.source tab) source
    | Captured _ -> false
  in
  let before = Docs.selection_revision docs in
  let allowed () =
    current ()
    && Int.equal before (Docs.selection_revision docs)
    && Option.exists (Docs.current docs) ~f:(phys_equal editor.tab)
  in
  let start f =
    ignore
      (Gpuio_eio.Scope.start (Gpuio_eio.App.Window.scope window) ~f ~on_result:(fun _ ->
         Effect.Ignore)
       : (_, _) result)
  in
  match choice location ~kind with
  | Some (token, choice) when allowed () ->
    (match await (Intent.admit (Tab.document editor.tab) ~if_current:request choice) with
     | Ok intent when allowed () ->
       let navigate target ~selected =
         let applicable () =
           Analysis.request_authority_current input
           && Int.equal selected (Docs.selection_revision docs)
           && Option.exists (Docs.current docs) ~f:(phys_equal target)
         in
         let rec try_attached remaining =
           if applicable ()
           then (
             let document = Tab.document target in
             match await (Native.read document) with
             | Ok if_current when applicable () && matches source if_current ->
               (match
                  Intent.Destination.bind
                    intent
                    (Resolved { source = token; document; if_current })
                with
                | Ok bound ->
                  (match await (Intent.Destination.navigate bound Reveal) with
                   | Ok _ -> ()
                   | Error View_hidden when remaining > 0 ->
                     pause ();
                     try_attached (remaining - 1)
                   | Error _ -> if applicable () then changed ())
                | Error Stale_view when remaining > 0 ->
                  pause ();
                  try_attached (remaining - 1)
                | Error _ -> if applicable () then changed ())
             | Ok _ | Error _ -> if applicable () then changed ())
         in
         try_attached 20
       in
       start (fun () ->
         if allowed ()
         then (
           match
             if is_member editor.tab
             then Some editor.tab
             else List.find (Docs.tabs docs) ~f:is_member
           with
           | Some target when phys_equal editor.tab target ->
             navigate target ~selected:before
           | Some target ->
             (match await (Native.read (Tab.document target)) with
              | Ok snapshot when allowed () && matches source snapshot ->
                await (Docs.select_for_reveal docs target);
                navigate target ~selected:(before + 1)
              | Ok _ | Error _ -> if allowed () then changed ())
           | None ->
             let on_selected () =
               Effect.of_thunk (fun () ->
                 Option.iter (Docs.current docs) ~f:(fun target ->
                   if is_member target
                   then start (fun () -> navigate target ~selected:(before + 1))))
             in
             Effect.Expert.handle
               (Desktop_studio.open_navigation_member
                  studio
                  target
                  ~current:allowed
                  ~on_selected
                  ~on_changed:(fun () -> Effect.of_thunk changed))))
     | Ok _ | Error _ -> if allowed () then changed ())
  | Some _ | None -> if allowed () then changed ()
;;

let matches_contents source snapshot =
  let snapshot = Native.Snapshot.value snapshot in
  Option.is_none (Value.Snapshot.composition snapshot)
  && String.equal
       (Chatml_source.contents source)
       (Value.Snapshot.contents snapshot |> Value.Contents.text)
;;

let reveal_trace studio ~window ~pause receipt location ~still_selected =
  let module Trace = Studio_trace.Trace_service.Source in
  let module Source = Studio_trace.Trace_source in
  let module Scope = Gpuio_eio.Scope in
  let docs = Desktop_studio.documents studio in
  Effect.Expert.of_fun ~f:(fun ~callback ->
    let before = Docs.selection_revision docs in
    let at_selection revision () =
      still_selected () && Int.equal revision (Docs.selection_revision docs)
    in
    let navigate (destination : Desktop_studio.Trace_destination.t) tab ~revision =
      let allowed = at_selection revision in
      let rec attach remaining =
        if not (allowed ())
        then Trace.Historical
        else (
          match await (Native.read (Tab.document tab)) with
          | Ok snapshot when allowed () && matches_contents destination.source snapshot ->
            let id = A.Source.id (Tab.source tab) in
            (match
               Source.working_location destination.source location ~destination:id
             with
             | None -> Trace.Historical
             | Some location ->
               (match
                  await (Docs.reveal docs ~current:allowed tab ~snapshot location)
                with
                | Ok _ ->
                  await (Docs.focus_trace docs tab ~current:allowed ~still_selected);
                  Trace.Revealed
                | Error (View_hidden | Stale_view) when remaining > 0 ->
                  pause ();
                  attach (remaining - 1)
                | Error _ -> Trace.Historical))
          | Ok _ | Error _ -> Trace.Historical)
      in
      attach 20
    in
    let run () =
      let allowed = at_selection before in
      match Desktop_studio.trace_destination studio receipt location with
      | Some destination when allowed () ->
        (match Docs.local_tab docs ~copy:destination.copy destination.member with
         | Some tab ->
           (match await (Native.read (Tab.document tab)) with
            | Ok snapshot when allowed () && matches_contents destination.source snapshot
              ->
              await (Docs.select_for_trace docs tab ~current:allowed)
              |> Option.value_map ~default:Trace.Historical ~f:(fun revision ->
                navigate destination tab ~revision)
            | Ok _ | Error _ -> Trace.Historical)
         | None ->
           let module Observed = Docs.Files.Observation in
           (match Desktop_studio.observe_trace_member studio destination with
            | Some observed
              when allowed ()
                   && String.equal
                        (Observed.contents observed)
                        (Chatml_source.contents destination.source) ->
              let selected = ref false in
              let on_selected () = Effect.of_thunk (fun () -> selected := true) in
              await
                (Docs.open_local
                   docs
                   ~focus_editor:false
                   ~copy:destination.copy
                   observed
                   ~still_current:allowed
                   ~authorized:(fun () ->
                     Desktop_studio.owns_local_copy studio destination.copy)
                   ~on_selected);
              let revision = before + 1 in
              (match Docs.local_tab docs ~copy:destination.copy destination.member with
               | Some tab when !selected -> navigate destination tab ~revision
               | Some _ | None -> Trace.Historical)
            | Some _ | None -> Trace.Historical))
      | Some _ | None -> Trace.Historical
    in
    let scheduled =
      Scope.start (Gpuio_eio.App.Window.scope window) ~f:run ~on_result:(fun result ->
        Effect.of_thunk (fun () ->
          callback (Result.ok result |> Option.value ~default:Trace.Historical)))
    in
    if Result.is_error scheduled then callback Trace.Historical)
;;
