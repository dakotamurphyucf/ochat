open! Core
module P = Agent_protocol
module A = P.Authoring
module Analysis = Studio_analysis
module Service = Analysis.Service.Assistance
module Docs = Analysis.Documents
module Tab = Docs.Tab
module Scope = Gpuio_eio.Scope
module Effect = Bonsai.Effect
module Digest = Chatml_source.Digest

type opening = { retire : unit -> unit }

type selected =
  { prepared : Analysis.Service.prepared
  ; capture : Service.external_script
  ; editor : Analysis.editor
  ; current : unit -> bool
  ; opening : opening
  }

type t =
  { window : Gpuio_eio.App.Window.t
  ; clock : Eio.Time.Mono.ty Eio.Time.Mono.t
  ; docs : Docs.t
  ; mutable opening : opening option
  ; mutable selected : selected option
  }

let create ~window ~clock docs =
  { window
  ; clock :> Eio.Time.Mono.ty Eio.Time.Mono.t
  ; docs
  ; opening = None
  ; selected = None
  }
;;

let retire_selected t =
  Option.iter t.selected ~f:(fun owner -> owner.opening.retire ());
  t.selected <- None
;;

let cancel_open t =
  Option.iter t.opening ~f:(fun opening -> opening.retire ());
  t.opening <- None
;;

let selected_tab t owner =
  let capture = owner.capture in
  Option.exists (Docs.current t.docs) ~f:(fun tab ->
    match Tab.origin tab with
    | Script_capture origin ->
      Int.equal origin.owner (Tab.id owner.editor.tab)
      && Gpuio.Editor_document.Guard.equal origin.owner_guard owner.editor.guard
      && String.equal origin.script_id capture.script_id
      && A.Source.equal (Tab.source tab) capture.source
      && Digest.equal origin.fingerprint capture.fingerprint
    | Working_copy | Captured _ -> false)
;;

let observe_selection t =
  Option.iter t.selected ~f:(fun owner ->
    if not (owner.current () && selected_tab t owner) then retire_selected t)
;;

let unavailable () =
  P.Error.create
    Resource_limit
    ~message:"The source editor cannot retain another external script."
    ~retryable:false
    ()
;;

let stale () =
  P.Error.create Interrupted ~message:"The source changed." ~retryable:false ()
;;

let await action =
  let value, resolve = Eio.Promise.create () in
  Effect.Expert.handle (Effect.map action ~f:(Eio.Promise.resolve resolve));
  Eio.Promise.await value
;;

let start t f =
  Scope.start (Gpuio_eio.App.Window.scope t.window) ~f ~on_result:(fun _ -> Effect.Ignore)
  |> Result.is_ok
;;

let open_script t request (editor : Analysis.editor) ~current ~consume script =
  cancel_open t;
  let ready, notify = Eio.Promise.create () in
  let stopped, stop = Eio.Promise.create () in
  let transferred = ref false in
  let installed = ref false in
  let retire () =
    if not (Eio.Promise.is_resolved stopped) then Eio.Promise.resolve stop ()
  in
  let opening = { retire } in
  t.opening <- Some opening;
  let pending () = Option.exists t.opening ~f:(phys_equal opening) in
  let finish_open () = if pending () then t.opening <- None in
  let opening_current () = pending () && current () in
  let retaining () =
    !transferred
    && (pending () || !installed)
    && (not (Eio.Promise.is_resolved stopped))
    && List.exists (Docs.tabs t.docs) ~f:(fun tab ->
      Int.equal (Tab.id editor.tab) (Tab.id tab))
  in
  let owner_current () = retaining () && Analysis.request_authority_current request in
  let run () =
    Exn.protect
      ~finally:(fun () ->
        retire ();
        finish_open ();
        if not (Eio.Promise.is_resolved ready)
        then Eio.Promise.resolve notify (Error (unavailable ())))
      ~f:(fun () ->
        match
          Analysis.with_external_source
            ~clock:t.clock
            request
            ~current:opening_current
            ~retained:retaining
            ~script
            ~f:(fun prepared ->
              let open Result.Let_syntax in
              let%bind checked = Service.check prepared in
              match checked with
              | Some checked ->
                let%map capture = Service.external_script checked in
                Eio.Promise.resolve
                  notify
                  (Ok { prepared; capture; editor; current = owner_current; opening });
                Eio.Promise.await stopped
              | None ->
                Error
                  (P.Error.create
                     Workspace_unavailable
                     ~message:"The current ChatMD script has no checked external source."
                     ~retryable:false
                     ()))
        with
        | Error error when not (Eio.Promise.is_resolved ready) ->
          Eio.Promise.resolve notify (Error error)
        | Ok () | Error _ -> ())
  in
  if not (start t run)
  then (
    finish_open ();
    retire ();
    Error (unavailable ()))
  else
    Exn.protect
      ~finally:(fun () ->
        if not !transferred
        then (
          retire ();
          finish_open ()))
      ~f:(fun () ->
        match Eio.Promise.await ready with
        | Error _ as error -> error
        | Ok owner when opening_current () && consume () && opening_current () ->
          let script = owner.capture in
          let on_selected () =
            Effect.of_thunk (fun () ->
              if pending () && owner.current () && selected_tab t owner
              then (
                retire_selected t;
                t.selected <- Some owner;
                installed := true;
                finish_open ()))
          in
          let mount () =
            Exn.protect
              ~finally:(fun () ->
                if not !installed
                then (
                  retire ();
                  finish_open ()))
              ~f:(fun () ->
                await
                  (Docs.open_script
                     t.docs
                     ~owner:editor.tab
                     ~guard:editor.guard
                     ~script_id:script.script_id
                     ~environment:script.environment
                     ~fingerprint:script.fingerprint
                     ~source:script.source
                     ~contents:script.contents
                     ~still_current:opening_current
                     ~authorized:(fun () -> Analysis.request_scope_current request)
                     ~on_selected))
          in
          transferred := true;
          if start t mount
          then Ok ()
          else (
            retire ();
            finish_open ();
            Error (unavailable ()))
        | Ok _ -> Error (stale ()))
;;

let use t request ~current ~f =
  match t.selected, Analysis.captured_script request with
  | Some owner, Some (source, fingerprint)
    when owner.current ()
         && selected_tab t owner
         && A.Source.equal source owner.capture.source
         && Digest.equal fingerprint owner.capture.fingerprint ->
    Some
      (Analysis.with_editor ~clock:t.clock request ~current ~f:(fun ~current ->
         let result = f owner.prepared in
         if current () && owner.current () then result else Error (stale ())))
  | (None | Some _), _ -> None
;;
