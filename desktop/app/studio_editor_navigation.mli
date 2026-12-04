module Analysis = Studio_analysis
module Service = Studio_analysis_backend.Analysis_service.Assistance

val reveal
  :  Desktop_studio.t
  -> window:Gpuio_eio.App.Window.t
  -> pause:(unit -> unit)
  -> Analysis.request
  -> Analysis.editor
  -> Gpuio_eio.Editor_document.Assistance.Request.t
  -> kind:Gpuio.Editor_navigation.Kind.t
  -> Service.reveal
  -> current:(unit -> bool)
  -> changed:(unit -> unit)
  -> unit
