(** Read display preferences on the native main thread before entering GPUIO. *)
val initial : unit -> Ochat_desktop_ui.Library_appearance.t

(** Observe AppKit updates for the application scope, delivered on the GPUIO UI
    domain. Every window uses the same source, including after a reopen. *)
val observe
  :  Eio_unix.Stdenv.base
  -> Gpuio_eio.Scope.t
  -> initial:Ochat_desktop_ui.Library_appearance.t
  -> Ochat_desktop_ui.Library_appearance.t Bonsai.Cont.t
