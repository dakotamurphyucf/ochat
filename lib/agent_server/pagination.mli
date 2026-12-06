(** Authenticated, principal/query/data-bound cursors. Collection changes or host
    restart invalidate old cursors explicitly. Session paging preserves requested
    order; a signed changed data binding returns Conflict/refresh_required while
    authority/query/restart mismatches are invalid/expired. No cursor retains server memory.
    Partial history windows advertise structural incompleteness and navigation
    cursors; they must not be used as model input without completing the window. *)
type t

val create : unit -> t

(** Signed stateless continuation for one authenticated authoring navigation
    query, including its sealed capture, source and parameters. The caller
    checks current source access again before using the offset. *)
module Authoring_navigation : sig
  val prepare
    :  t
    -> Agent_protocol.Principal.t
    -> Agent_protocol.Authoring.Analysis.Query.Request.t
    -> after:Agent_protocol.Page.Cursor.t option
    -> ( int * (int -> (Agent_protocol.Page.Cursor.t, Agent_protocol.Error.t) result)
         , Agent_protocol.Error.t )
         result
end

val lists
  :  t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.Command.t
  -> Agent_protocol.Method_result.t
  -> (Agent_protocol.Method_result.t, Agent_protocol.Error.t) result

(** Catalog paging uses the exact checked organization snapshot used for projection.
    Org revision changes conservatively refresh-conflict even for unchanged entries.
    Session_list results passed to [lists] are already paged by this operation. *)
val session_catalog
  :  t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.Session.List_request.t
  -> host_id:Agent_protocol.Id.Server.t
  -> organization_revision:int64
  -> Agent_protocol.Session_catalog.t list
  -> ( Agent_protocol.Session_catalog.t Agent_protocol.Page.t
       , Agent_protocol.Error.t )
       result

(** Ordered, current-authority/query/data-bound paging; a changed observation
    or organization revision returns explicit Conflict/refresh_required. *)
val activity
  :  t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.Activity_query.t
  -> organization_revision:int64
  -> Agent_protocol.Session_activity.t list
  -> ( Agent_protocol.Session_activity.t Agent_protocol.Page.t
       , Agent_protocol.Error.t )
       result

val work
  :  t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.Session_work.Query.t
  -> Agent_protocol.Session_work.t list
  -> (Agent_protocol.Session_work.t Agent_protocol.Page.t, Agent_protocol.Error.t) result

val history
  :  t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.Session.Get_request.t
  -> Agent_protocol.Snapshot.t
  -> (Agent_protocol.Snapshot.t, Agent_protocol.Error.t) result

(** Stateless admission-ordinal pagination for private-ledger projections.
    Authentication is rerun for every query; a cursor is consistency evidence,
    never authority. Raw credentials/attributes and durable rows are not encoded. *)
module Inference : sig
  type binding

  val binding
    :  principal:Agent_protocol.Principal.t
    -> request:Agent_protocol.Inference_query.Request.t
    -> generation:int
    -> accounting_revision:int64
    -> (binding, Agent_protocol.Error.t) result

  (** None starts before ordinal1. Verifies bounded claims/signature before
      trusting them. Changed authority/query/restart expires; authenticated same
      query with changed generation/revision returns Conflict/restart_required. *)
  val after
    :  t
    -> binding
    -> Agent_protocol.Page.Cursor.t option
    -> (int64, Agent_protocol.Error.t) result

  val cursor
    :  t
    -> binding
    -> after_ordinal:int64
    -> (Agent_protocol.Page.Cursor.t, Agent_protocol.Error.t) result
end

(** Select private queue records before content projection. Signed cursor binds
    current principal/query, generation and independent pending revision; no raw
    content or custody is encoded into cursor claims. Preserves exact FIFO order. *)
val pending
  :  t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.Pending_query.Request.t
  -> generation:int
  -> pending_revision:Agent_protocol.Pending_input.Revision.t
  -> Agent_session.Pending_input_document.t list
  -> ( Agent_session.Pending_input_document.t Agent_protocol.Page.t
       , Agent_protocol.Error.t )
       result

(** Current authority and immutable run observation bound the opaque cursor.
    Callers filter foreign-principal records before pagination. *)
val runs
  :  t
  -> Agent_protocol.Principal.t
  -> Agent_protocol.Run_query.Request.t
  -> Agent_protocol.Run_query.View.t list
  -> ( Agent_protocol.Run_query.View.t Agent_protocol.Page.t
       , Agent_protocol.Error.t )
       result

module Subscribed_history : sig
  val page
    :  t
    -> Agent_protocol.Principal.t
    -> Agent_protocol.History.Window_request.subscribed
    -> Agent_protocol.Snapshot.t
    -> (Agent_protocol.Public.History.Window.t, Agent_protocol.Error.t) result
end
