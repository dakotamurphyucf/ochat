(** Transport-neutral authoring client over an already initialized OChat
    connection. Every operation checks the selected feature, actual advertised
    method, result variant and echoed host/context/source affinity before
    returning a value. The client tracks the latest context generation it
    observed through this connection, so an older read cannot publish after
    a newer local mutation. A selected feature or an opaque ID is never a
    substitute for server authorization. *)

module P = Agent_protocol.Authoring

type t

(** [create connection] reads the successful initialization selected for this
    connection and [authoring.capabilities]. It does not initialize, open a
    context or replay an earlier request. The returned client becomes stale
    when that connection closes or initializes again, even if the server and
    principal IDs are unchanged. Create a new client to negotiate fresh method
    capabilities after reinitialization. *)
val create : Connection.t -> (t, Agent_protocol.Error.t) result

(** Snapshot from [create]. It may be stale after a later initialize; calls
    reject that client and require a new [create]. This is not authorization. *)
val capabilities : t -> P.Capabilities.t

(** Whether the exact live initialization selected this optional feature.
    Requests still check installation, current context and host authority. *)
val feature_selected : t -> string -> bool

(** True only for the physical connection and current initialization that
    created this client. A cross-feature handoff still needs its own read. *)
val is_on_connection : t -> Connection.t -> bool

(** False for an unknown, closed, refreshed or superseded context. A UI checks
    this before applying a previously returned result after another edit. *)
val is_current_context : t -> P.Context.Expected.t -> bool

val roots : t -> (P.Source_read.Roots_result.t, Agent_protocol.Error.t) result

(** Corroborate the exact fresh [root]. [None] means the host cannot prove
    continuity for this authenticated actor and directory. *)
val root_recovery_binding
  :  t
  -> root:Agent_protocol.Id.Authoring_root.t
  -> (Chatml_source.Digest.t option, Agent_protocol.Error.t) result

val list_host_members
  :  t
  -> P.Source_read.Host_list_request.t
  -> (P.Source_read.Host_list_result.t, Agent_protocol.Error.t) result

val read_host_member
  :  t
  -> P.Source_read.Host_read_request.t
  -> (P.Source_read.Host_read_result.t, Agent_protocol.Error.t) result

val open_context
  :  t
  -> P.Context.Open_request.t
  -> (P.Context.t, Agent_protocol.Error.t) result

val refresh_context
  :  t
  -> P.Context.Refresh_request.t
  -> (P.Context.t, Agent_protocol.Error.t) result

val close_context
  :  t
  -> P.Context.Close_request.t
  -> (P.Context.Close_result.t, Agent_protocol.Error.t) result

val list_sources
  :  t
  -> P.Source_read.List_request.t
  -> (P.Source_read.List_result.t, Agent_protocol.Error.t) result

val read_source
  :  t
  -> P.Source_read.Read_request.t
  -> (P.Source_read.Read_result.t, Agent_protocol.Error.t) result

val document_version
  :  t
  -> P.Document.Version_request.t
  -> (P.Document.Version.t, Agent_protocol.Error.t) result

val replace_document
  :  t
  -> P.Document.Replace_request.t
  -> (P.Document.Result.t, Agent_protocol.Error.t) result

val close_document
  :  t
  -> P.Document.Close_request.t
  -> (P.Document.Result.t, Agent_protocol.Error.t) result

(** Each semantic call requires selected [Features.semantic], the installed
    method, and the same live context generation before and after transport.
    Analyze's [Unavailable] is a typed successful result, not a failed check. *)
val analyze
  :  t
  -> P.Analysis.Analyze.Request.t
  -> (P.Analysis.Analyze.t, Agent_protocol.Error.t) result

val analyze_prefix
  :  t
  -> P.Analysis.Prefix.Request.t
  -> (P.Analysis.Prefix.t, Agent_protocol.Error.t) result

(** [Check_configured_exports] requires selected [Features.configured_exports]
    and the complete source and cursor proved by a current provisional reply.
    [Navigate] additionally requires selected [Features.binding_navigation]
    and a current certified snapshot. Continue a references page with its
    opaque cursor and the same source, point, context, purpose and page size.
    [Authored_type_at] requires selected [Features.authored_type_at] and the
    current certified selected script. *)
val query_semantics
  :  t
  -> P.Analysis.Query.Request.t
  -> (P.Analysis.Query.t, Agent_protocol.Error.t) result

(** Each call requires its own installed lexical or assistance feature and
    advertised method. The client rejects a wrong context/source/view, or a
    result published after the connection observed a newer generation. Invalid
    UTF-8 source bytes do not prevent lexical scan results. *)
val lexical
  :  t
  -> P.Assistance.Lexical.Request.t
  -> (P.Assistance.Lexical.Result.t, Agent_protocol.Error.t) result

val assist
  :  t
  -> P.Assistance.Assistance.Request.t
  -> (P.Assistance.Assistance.Result.t, Agent_protocol.Error.t) result

(** Reconnect creates a new authoring context. A caller must reauthorize its
    origin and resend a complete overlay set explicitly against fresh CAS
    values. No context ID or document version survives it. *)
