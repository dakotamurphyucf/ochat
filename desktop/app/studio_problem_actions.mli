module A = Agent_protocol.Authoring.Analysis
module Locations = Studio_analysis_backend.Analysis_locations

type t

val create
  :  Studio_analysis.t
  -> documents:Studio_analysis.Documents.t
  -> window:Gpuio_eio.App.Window.t
  -> clock:_ Eio.Time.Mono.t
  -> editors:Studio_editor_view.t
  -> t

val reveal
  :  t
  -> Studio_analysis.receipt
  -> Locations.exact
  -> (unit -> unit Bonsai.Effect.t) option

val repair
  :  t
  -> Studio_analysis.receipt
  -> Locations.exact
  -> A.Diagnostic.Repair.t
  -> (unit -> unit Bonsai.Effect.t) option
