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

(** Runtime hosts is mounted once per real window, with panel effects confined
    to the selected verified runtime and the active route. *)
val create
  :  env:Eio_unix.Stdenv.base
  -> hosts:Desktop_hosts.t
  -> window:Gpuio_eio.App.Window.t
  -> receipts:Provider_receipts.t
  -> run_recovery:Desktop_host_run_recovery.row list Bonsai.Cont.t
  -> selected_local:Local_host.t option Bonsai.Cont.t
  -> local:(unit -> Local_host.t option)
  -> ?open_browser:(Uri.t -> bool)
  -> Bonsai.Cont.graph
  -> t
