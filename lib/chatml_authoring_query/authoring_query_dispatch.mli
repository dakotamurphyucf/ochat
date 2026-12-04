open Core

val project
  :  Authoring_query_evidence.Evidence.t
  -> request:Agent_protocol.Authoring_analysis.Query.Request.t
  -> sites:Authoring_query_site.Site_projection.t
  -> limits:Authoring_query_budget.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Agent_protocol.Authoring_analysis.Query.payload, Authoring_query_error.t) Result.t

val authored_type_at
  :  Chatml_semantics.Snapshot.t
  -> request:Agent_protocol.Authoring_analysis.Query.Request.t
  -> compiled_point:(Agent_protocol.Authoring_analysis.Source.t * int) option
  -> sites:Authoring_query_site.Site_projection.t
  -> limits:Authoring_query_budget.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Agent_protocol.Authoring_analysis.Query.payload, Authoring_query_error.t) Result.t

val configured_exports
  :  Chatml_semantics.Configured_exports.t
  -> request:Agent_protocol.Authoring_analysis.Query.Request.t
  -> limits:Authoring_query_budget.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Agent_protocol.Authoring_analysis.Query.payload, Authoring_query_error.t) Result.t

val navigate
  :  Chatml_semantics.Snapshot.t
  -> request:Agent_protocol.Authoring_analysis.Query.Request.t
  -> compiled_point:(Agent_protocol.Authoring_analysis.Source.t * int) option
  -> start:int
  -> next_cursor:(int -> (Agent_protocol.Page.Cursor.t, Agent_protocol.Error.t) Result.t)
  -> sites:Authoring_query_site.Site_projection.t
  -> limits:Authoring_query_budget.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Agent_protocol.Authoring_analysis.Query.payload, Authoring_query_error.t) Result.t

val syntax_at
  :  Chatml_semantics.Partial.t
  -> request:Agent_protocol.Authoring_analysis.Query.Request.t
  -> sites:Authoring_query_site.Site_projection.t
  -> limits:Authoring_query_budget.Limits.t
  -> checkpoint:(unit -> unit)
  -> (Agent_protocol.Authoring_analysis.Query.payload, Authoring_query_error.t) Result.t
