open! Core
open Ochat_desktop_ui

type t =
  { content :
      (layout:Workbench.Layout.t
       -> resources:Resources.registered
       -> browse:(Library_hosts.selection -> Workbench.action)
       -> setup_local:(unit -> Workbench.action)
       -> Workbench.content)
        Bonsai.Cont.t
  ; overlay :
      (layout:Workbench.Layout.t
       -> resources:Resources.registered
       -> Workbench.action Gpuio.View.t option)
        Bonsai.Cont.t
  ; visit : Workbench.Route.t -> Workbench.action
  }

let create
      ~env
      ~hosts
      ~window
      ~receipts
      ~run_recovery
      ~selected_local
      ~local
      ?open_browser
      graph
  =
  let module Cont = Bonsai.Cont in
  let open Cont.Let_syntax in
  let provider = Provider_window.create ~env ~window ~receipts ?open_browser () in
  let host_changes = Desktop_hosts.changes hosts in
  let provider_changes = Provider_window.changes provider in
  let endpoint =
    let%arr selected_local = selected_local
    and _host_revision = host_changes in
    Provider_endpoint.selected ~hosts ~local ~selected_local
  in
  Cont.Edge.on_change
    endpoint
    ~equal:(Option.equal Provider_endpoint.equal)
    ~callback:(Cont.return (Provider_window.select provider))
    graph;
  let content =
    let%arr local = selected_local
    and _host_revision = host_changes
    and _provider_revision = provider_changes
    and run_recovery = run_recovery in
    Runtime_hosts_view.render hosts ~provider ~local ~run_recovery
  in
  let overlay =
    let host_overlay = Runtime_host_sheet.overlay hosts ~window graph in
    let%arr host_overlay = host_overlay
    and _provider_revision = provider_changes in
    fun ~layout ~resources ->
      match host_overlay ~layout ~resources with
      | Some _ as sheet -> sheet
      | None -> Provider_access_view.overlay provider ~layout ~resources
  in
  let visit route =
    let open Bonsai.Effect.Let_syntax in
    let%bind () = Desktop_hosts.visit hosts route in
    Provider_window.visit provider route
  in
  { content; overlay; visit }
;;
