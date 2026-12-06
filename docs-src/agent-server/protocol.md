# Ochat agent protocol 2.0

Use the same method/envelope contract over [Unix](transports/unix.md),
[stdio](transports/stdio.md), or [HTTP](transports/http.md). Transport framing and
authentication differ; session semantics do not. This is JSON-RPC-style Ochat
protocol, not an MCP endpoint.

The [ChatML extension foundations](extensibility-foundations.md) describe additive
status and host-capability metadata, storage guarantees and the current execution
feature availability.

Protocol 2.0 introduces [neutral transcript projections](../neutral-transcript-protocol.md)
and typed live activity. Version-1 clients must upgrade; this server does not
negotiate their former response shape. The existing `ingress.submit` method and
its dedicated permission scope remain available. Protocol support does not enable
ChatML features on a host where their runtime service is unavailable.

## Initialize and correlate

Send this complete request before other work:

```json
{"jsonrpc":"2.0","id":"initialize","method":"protocol.initialize","params":{"implementation":{"name":"tutorial","version":"1"},"protocol_min":{"major":2,"minor":0},"protocol_max":{"major":2,"minor":0},"features":[],"event_encodings":["json"],"max_inbound_event_bytes":16777216}}
```

The response identifies the negotiated protocol, server/features/limits. Reject an
unsupported version; do not silently assume a future version is compatible.
Request IDs may be strings or numbers and are returned exactly. Notifications have
no request ID. Response envelopes contain `result` or `error`; notifications use
`method` and `params`. The [validated discovery stream](../examples/agent-server/clients/discover.ndjson)
shows complete requests. List methods require a positive `limit` even when other
filters are absent. Server limits may be narrower than the codec's encoded range.

The [generated type reference](protocol-types.md) includes every public request,
result, event, nested content shape, enum, error and scope, with links to the
actual JSON encoders/decoders. It is regenerated from public interfaces by the
documentation check. OCaml `option` denotes optional data, not permission to add
unknown wire fields; enum/tag encoding is defined by the linked codec.

The [terminal REPL walkthrough](../guide/chatml-development-workflow.md)
provides complete offline setup, commands and expected results. The
[authoring and execution reference](../guide/chatml-development-services.md)
shows how exact editor revisions, Developer Check/Fixture/Live, REPL actions
and trace pages compose without treating source identity as authority.

### Attach to an observed retained session

For reopening a selected durable session, negotiate
`sessions.attach_observed_lifecycle.v1` and `sessions.bounded_history.v1` on
the same physical connection. Read `session.get` for the current lifecycle
observation, then submit `session.attach_observed` with that host-qualified
observation, `read_only` or `read_write`, a history budget and an original
idempotency key. A guarded client reports unavailable if either feature is absent.

The host checks mode authorization and visibility before comparing the observed
incarnation. It compares the generation and lifecycle revision under the session's
reservation before attachment. For an indexed session, it checks eligibility and
then reads the locked durable journal before recovery. A refreshed observation can
follow a committed generation even if the cached metadata still trails the journal.
The observed session revision is a lower bound on the state before the attach.
Ordinary appends can advance it. The attachment's own revision does not satisfy
that bound.
An archived or explicitly gated session needs its separate lifecycle action.
Visibility for an authorized receipt uses the immutable creator from the healthy
durable index. The cold guard reads committed journal state without repairs or
archive validation. Ordinary recovery handles those operations after admission.

A successful reply contains one bounded snapshot, its current lifecycle
observation and a nonowner attachment. No owner lease or reclaim credential is
issued. The typed client validates the reply against the selected host, session,
mode, generation, lifecycle revision and minimum session revision. An original-key retry on the same
owning connection returns the same attachment while it is still present. A caller
on a replacement connection can use `command.receipt` to inspect the prior outcome
under its granted scope. Opening a new subscription requires a fresh observation
and a new key. Closing the client releases its attachment while host-owned work
continues independently.

## Method reference

Methods below use typed `Command` and `Method_result` variants in the
[type reference](protocol-types.md). The authoring family is grouped under one
`Authoring` outer variant with a closed method-specific request/result sum.
Request type names identify the complete field schema there. All mutations
require applicable actor state and authorization, not merely passing JSON
validation.

The daemon installs one authoring service through the same command dispatcher
used by embedded, HTTP and stdio connections. `protocol.initialize` selects
only features with installed handlers. Core is required to create and edit a
context; semantic, lexical and assistance also require core to be selected.
Bundle upload can be installed and negotiated independently. Capabilities
reports the methods available under the current connection's selected features;
uninstalled methods return `method_not_found`. The default daemon supplies
core, lexical scanning and local assistance for caller-supplied documents.
Native source access, durable upload and the semantic handler require explicit
host policies. `server.authoring_upload_access` can install upload alone or
augment an installed core/native service without changing the dispatcher or
connection lifecycle. Its write, publication, read and rebind grants are
independent. The default has no semantic handler, so semantic methods return
`method_not_found`; an installed semantic handler reports typed Unavailable
when no authentic selected Build exists. Successful reinitialization
retires old context generations and joins their work before the new feature
epoch is published.

Recovery methods require their feature to be selected during initialization.
Use `recovery.windows` for capture and lineage, `recovery.history_query` for
list/search, `recovery.text_range` or `recovery.asset_read` for retrieval,
`recovery.rollover_control` for status and existing checkpoint requests,
and `recovery.checkpoint_rollover` for an explicit canonical checkpoint and
cut. Select `recovery.context_facts` for authorized window counts and committed
checkpoint targets. Select `recovery.note_share_control` for source-owner note
grants, `recovery.note_share_delivery` for explicit reference delivery and
listing, and `recovery.note_shared_read` to read a share for the attached
recipient.
[Window and history operations](operations.md#local-recovery-windows) ·
[Rollover requests](../development/operator-recovery-rollover.md) ·
[Sharing a note](../development/recovery-note-shares.md)

| Method | Request type | Minimum method scope | Result / behavior |
|---|---|---|---|
| `protocol.initialize` | `Initialize.Request` | Authentication only | Negotiate protocol; must precede other methods. |
| `command.receipt` | `Command_receipt.Request` | Original request authorization plus current session visibility | Read-only bounded committed summary or unresolved/unavailable status; never retries execution. |
| `provider.setup` | `Provider_operator.Setup_request` | `provider.manage` | Explicit create-only trusted host bootstrap; returns host incarnation, never a credential. |
| `provider.status` | `Provider_operator.Status_request` or `Provider_operator.Observed_request.Status` | `provider.view` plus profile policy | Bounded authorized profiles, owner flows and current selection revision. Explicit negotiated status adds current actions and credential anchors. |
| `provider.login.begin` | `Provider_operator.Login_request` or `Provider_operator.Observed_request.Login` | `provider.manage` plus profile policy | Explicit browser/device acquisition with a host-qualified flow receipt. An observed request atomically compares the reviewed credential before admitting a candidate. |
| `provider.login.challenge` | `Provider_operator.Challenge_request` | `provider.manage` plus exact live flow ownership | Owner-private authorized transport result; no receipt, event, history or audit payload. |
| `provider.login.cancel` | `Provider_operator.Cancel_request` | `provider.manage` plus flow ownership | Cancel/join only the original owned flow; preserve a working login. |
| `provider.logout` | `Provider_operator.Logout_request` or `Provider_operator.Observed_request.Logout` | `provider.manage` plus profile policy | Local disable followed by bounded drain and owned cleanup. An observed request atomically compares the reviewed credential before disabling it. |
| `provider.select` | `Provider_operator.Select_request` | `provider.select` plus profile policy | Selection revision CAS changes future default captures. Existing targets/plans remain pinned. |
| `provider.configure_environment` | `Provider_operator.Environment_request` | `provider.manage` plus profile policy | Enroll a predeclared host source ID; no arbitrary environment name, key or path. |
| `protocol.ping` | `Ping.Request` | Authentication only | Ping response; not proof of a model completing work. |
| `server.info` | Empty object | Authentication only | Implementation/version/features/transports/limits and unsafe-development-auth indicator. |
| `server.health` | `Health.Request` | Authentication only; details scoped | Current health projection. |
| `prompt.list` | `Prompt.List_request` | `prompt.list` | Paged catalog. |
| `prompt.get` | `Prompt.Get_request` | `prompt.list` | Prompt definition/revision projection. |
| `prompt.dependencies.status` | `Prompt_dependency_selection.Status_request` | `configuration.admin` | Last installed dependency-history generation or missing/invalid history, plus available/busy/uncertain/closed publication state; no acquisition or repair. |
| `prompt.dependencies.update` | `Prompt_dependency_selection.Update_request` | `configuration.admin` | Explicit bounded target set and expected generation; one installed publication result with each actual Ready revision or Unavailable outcome. No automatic retry. |
| `workspace.list` | `Workspace.List_request` | `workspace.list` | Paged catalog. |
| `workspace.get` | `Workspace.Get_request` | `workspace.list` | Workspace projection. |
| `project.create` | `Organization_request.Create` | `organization.manage` plus owner/admin visibility | Host-qualified logical project create. |
| `project.get` | `Organization_request.Project.Get` | `organization.view` plus owner/admin visibility | Host-qualified logical project get. |
| `project.list` | `Organization_request.List` | `organization.view` plus owner/admin visibility | Host-qualified logical project list. |
| `project.update` | `Organization_request.Project.Update` | `organization.manage` plus owner/admin visibility | Host-qualified logical project update. |
| `project.delete` | `Organization_request.Project.Delete` | `organization.manage` plus owner/admin visibility | Host-qualified logical project delete. |
| `collection.create` | `Organization_request.Create` | `organization.manage` plus owner/admin visibility | Host-qualified logical collection create. |
| `collection.get` | `Organization_request.Collection.Get` | `organization.view` plus owner/admin visibility | Host-qualified logical collection get. |
| `collection.list` | `Organization_request.List` | `organization.view` plus owner/admin visibility | Host-qualified logical collection list. |
| `collection.update` | `Organization_request.Collection.Update` | `organization.manage` plus owner/admin visibility | Host-qualified logical collection update. |
| `collection.delete` | `Organization_request.Collection.Delete` | `organization.manage` plus owner/admin visibility | Host-qualified logical collection delete. |
| `blob.read` | `Blob.Read_request` | `session.transcript.read` plus blob ownership | Bounded chunk with cursor and metadata. |
| `session.create` | `Session.Create_request` | `session.create` plus requested attachment scopes | Session, mutation acknowledgement and optional attachment/replay. |
| `session.seed` | `Session_seed.Request` | `session.create`; Retained also requires `session.transcript.read` and source visibility | New stopped identity with validated neutral history and exact Catalog/Retained code; no attachment or initializer. |
| `session.list` | `Session.List_request` | `session.transcript.read` | Paged visible sessions with filters. |
| `activity.list` | `Activity_query` | `session.transcript.read` and `security.read` plus current session visibility | Bounded immutable activity/attention summaries, selected catalog order. |
| `session.work` | `Session_work.Query` | `session.transcript.read` and `security.read` plus current session visibility | Bounded payload-free retained work with typed occurrence witnesses. |
| `session.search` | `Search_query` | `session.transcript.read` plus current session visibility | Bounded literal search over current readable canonical user/assistant text. |
| `session.search.navigate` | `Search_navigation.Request` | `session.transcript.read` plus current session visibility | Revalidate a hit and read bounded current context without activation. |
| `session.get` | `Session.Get_request` | `session.transcript.read` | Scoped snapshot; optional history window. |
| `session.recovery.enable` | `Recovery_query.Enable` | `session.message.send` and `session.transcript.read`, current owner writer | Enable capture for the expected session generation and return the active window. |
| `session.recovery.windows` | `Recovery_query.List_windows` | `session.transcript.read` and session visibility | Page through the lineage, optionally filtering by generation or window state. |
| `session.recovery.query` | `Recovery_history_request` | `session.transcript.read` and current source visibility | List or search authorized items in a selected window with bounded results. |
| `session.recovery.read_text` | `Recovery_text_range` | `session.transcript.read` and current source visibility | Read a bounded UTF-8 range from the exact cited text part. |
| `session.recovery.read_asset` | `Recovery_asset_read` | `session.transcript.read` and current source visibility | Read a bounded chunk of a retained original image or document. |
| `session.recovery.context_facts` | `Recovery_context_facts` | `session.transcript.read` and current session visibility | Read current and previous window facts for the exact generation, with the last committed cut and any verified checkpoint target. |
| `session.recovery.status` | `Recovery_rollover_control.Inspect` | `session.transcript.read` and session visibility | Inspect the current window, capacity evidence, offered actions and transition receipt. |
| `session.recovery.checkpoint_and_rollover` | `Recovery_rollover_control.Checkpoint_request` | `session.message.send`, transcript visibility and current owner writer | Checkpoint and seal the exact quiescent durable cut without note selections or an automatic capacity policy. Retry with the original cut and key. |
| `session.recovery.rollover` | `Recovery_rollover_control.Request` | `session.message.send`, transcript visibility and current writer | Submit or retry against an expected window and revision. Forcing a rollover also requires configuration administration. |
| `session.recovery.followup` | `Recovery_followup` | `session.message.send`, transcript visibility and current owner writer | Inspect the successor phase or apply an action at the exact current window and revision. Negotiate `recovery.followup_control`. |
| `session.recovery.notes.list_owned` | `Recovery_note_read.Request.List` | Current attachment and `session.transcript.read` | List the selected session’s private note metadata and catalog revision. |
| `session.recovery.notes.read_owned` | `Recovery_note_read.Request.Read` | Current attachment and `session.transcript.read` | Explicitly open one current note by ID and revision. |
| `session.recovery.notes.inspect` | `Recovery_note_share_control.Request` | `grant.manage` and `session.transcript.read`, source owner writer | Read revision metadata for grant management or an exact note path. |
| `session.recovery.notes.share` | `Recovery_note_share_control.Request` | Same source owner and scopes as inspect | Grant one recipient access to a specific note revision until the supplied expiry. |
| `session.recovery.notes.observe_recipient` | `Recovery_note_delivery_control.Request` | Source owner with transcript and grant-management scopes | Observe the intended recipient incarnation for explicit delivery. |
| `session.recovery.notes.share_and_deliver` | `Recovery_note_delivery_control.Request` | Same source owner and scopes as recipient observation | Share one exact note revision and deliver an opaque reference. |
| `session.recovery.notes.list_issued` | `Recovery_note_delivery_control.Request` | Same source owner and scopes as recipient observation | List the source’s issued references and their status. |
| `session.recovery.notes.list_received` | `Recovery_note_delivery_control.Request` | Current recipient attachment and `session.transcript.read` | List the recipient’s current delivered references without note text. |
| `session.recovery.notes.read_shared` | `Recovery_note_shared_read.Request` | `session.transcript.read` and the exact current recipient attachment | Reveal the bounded plain text of one authorized exact share. |
| `session.recovery.notes.revoke_share` | `Recovery_note_share_control.Request` | Same source owner and scopes as inspect | Revoke the specified grant and return its receipt. |
| `session.configuration_get` | `Session_configuration.Get_request` | `session.transcript.read` | Safe selected/captured configuration and independent configuration revision; profile identity requires `diagnostics.read`. |
| `session.configuration_options` | `Session_configuration_options.Request` | `session.transcript.read`, current visible attachment | Optional negotiated read of exact generation and configuration revision. Editable choices require a current writer and `session.message.send`. |
| `session.configuration_update` | `Session_configuration.Update_request` | `session.message.send`; profile patches also require `provider.select` | Writable attachment, expected generation/configuration revision and nonempty model/profile/settings patch; next root capture selection. |
| `session.instructions_get` | `Instruction_control.Request.Inspect` | `session.transcript.read` plus current session/root visibility | Selected safe root/member/digest identities and available actions; no bodies or execution activation. |
| `session.instructions_refresh` | `Instruction_control.Request.Refresh` | `session.transcript.read` plus current session/root visibility | Explicit root listing or discovery; never replaces selected bytes. |
| `session.instructions_capture` | `Instruction_control.Request.Capture` | `session.transcript.read` plus current session/root visibility | Fresh manifest verification and comparison capture ID; no bodies or source capability. |
| `session.instructions_preview` | `Instruction_control.Request.Preview` | Current connection attachment, session visibility and source-root read grants | Read one member of the exact capture after checking its digest and session generation. |
| `session.instructions_activate` | `Instruction_control.Request.Activate` | `session.message.send` plus current session/root visibility | Connection-owned writable attachment, expected generation/selection revision and explicit key; durable selection receipt. |
| `session.instructions_remove` | `Instruction_control.Request.Remove` | `session.message.send` plus current session visibility | Connection-owned writable attachment, expected generation/selection revision and explicit key; Clear/project/qualified-skill removal without source access. |
| `session.inference_summary` | `Inference_query.Summary_request` | Authentication plus session visibility | Safe retained totals, coverage and host turns; not lifetime totals or pricing. |
| `session.inference_observations` | `Inference_query.Request` | `session.transcript.read`; configuration and diagnostics also require `diagnostics.read` | Ordered, paginated retained attempts, with scoped disclosure. |
| `session.attach` | `Session.Attach_request` | `session.transcript.read` plus requested mode | Attachment, replay decision, sequence and optional reclaim token. |
| `session.attach_observed` | `Session_lifecycle.Observed_attach` | Current session visibility and `session.transcript.read`; write mode also requires `session.message.send` | Bounded nonowner attachment to a specific observed retained incarnation. |
| `session.detach` | `Session.Detach_request` | `session.transcript.read` | Detach an attachment owned by this connection. A temporary lifecycle reservation returns a retryable conflict before recording a receipt. Retry on the same connection with the original key. A successful replay returns the original acknowledgement. |
| `session.renew_owner` | `Session.Renew_owner_request` | `session.transcript.read` plus valid owner lease | Renew matching generation; owner lease and mutation result. |
| `session.start` | `Session.Start_request` | `session.message.send` | Writable attachment; start or queue if permitted. |
| `session.run.start` | `Run_start` | `session.message.send`, current original authentication and session visibility | Writable attachment; expected generation/session revision, explicit run mode and durable admission receipt. |
| `session.run.fresh_query` | `Fresh_run.Query` | `session.transcript.read`, current original creator | Read eligible authored worker offers under the current parent writer or reconcile the original key without a writer. |
| `session.run.start_fresh` | `Fresh_run.Start_request` | `session.create`, `session.transcript.read`, and `session.message.send` on the original parent's current writer | Admits one authored startup in one linked fresh child and returns the original progress or Run receipt. |
| `session.runs` | `Run_query.Request` | Current transcript/security visibility and session visibility | Host-qualified, bounded page for the original run principal or session administrator. A visible run may carry the current associated permission ID. |
| `session.run` | `Run_query.Lookup_request` | Current transcript/security visibility and session visibility | Exact retained run lookup with the same projection as the page. Hidden foreign or expired evidence is unavailable. |
| `session.update_metadata` | `Session_metadata.Request` | `session.message.send` | Writable attachment; expected metadata revision; rename and label patch. |
| `session.update_organization` | `Session_organization.Request` | `session.message.send` and `organization.manage` | Current writable attachment; shared expected metadata revision; project set/clear and collection add/remove. |
| `session.stop` | `Session.Stop_request` | `session.stop` | Writable attachment; graceful/cancel stop. |
| `session.cancel_operation` | `Session.Cancel_operation_request` | `session.message.send` | Writable attachment; target current operation ID. |
| `session.send_message` | `Session.Send_message_request` | `session.message.send` | Writable attachment; history ID, started/deferred disposition and optional operation ID. |
| `session.pending_inputs` | `Pending_query.Request` | `session.transcript.read` and current session visibility | Nonactivating FIFO page and independent pending revision; current scoped history projection. |
| `session.pending_input` | `Pending_query.Lookup_request` | `session.transcript.read` and current session visibility | Pending, retained adopted/cancelled/retired, or unavailable evidence for one stable occurrence ID. |
| `session.cancel_pending_input` | `Pending_control.Cancel_request` | `session.message.send` and `session.transcript.read` | Current writable attachment, persisted submitting principal, generation and pending/content CAS; adopted winner remains canonical. |
| `session.replace_pending_input` | `Pending_control.Replace_request` | `session.message.send` and `session.transcript.read` | Same ownership and CAS; replace only plaintext pending payload, preserving identity and timing. |
| `session.compact` | `Session.Compact_request` | `session.message.send` | Writable attachment; optional expected revision; starts compaction. |
| `session.edit_history` | `History_edit.Edit_request` | `session.message.send` | Writable attachment; exact generation/session/content revisions; replace a retained canonical user text and archive its invalidated suffix. |
| `session.continue_history` | `History_edit.Continue_request` | `session.message.send` | Writable attachment; exact generation/session revision and empty pending queue; continue saved history only through an already available runtime. |
| `session.delete_history` | `Session.Delete_history_request` | `session.message.send` | Writable attachment; required expected revision; remove a canonical occurrence and matching tool pair while idle/stopped. |
| `session.export` | `Session.Export_request` | `session.transcript.read` | Authorized attachment; format/revision/window, principal-bound blob. |
| `session.reset` | `Session.Reset_request` | `session.own` | Writable attachment; required expected revision and explicit preservation flags. |
| `session.rebuild` | `Session.Rebuild_request` | `session.own` | Writable attachment; expected revision, pinned/current-catalog choice. |
| `session.upgrade_prompt` | `Session.Upgrade_prompt_request` | `session.own` | Writable attachment; expected revision, target revision, migration flag and optional current-catalog guard. |
| `session.delete` | `Session.Delete_request` | `session.delete` | Loaded active sessions require a writable attachment; retained archived/gated sessions use current management visibility. Expected revision, archive/remove policy; confirmation equals session ID. |
| `session.retained_delete` | `Session_lifecycle.Retained_delete` | `session.delete` and current session visibility | Negotiated exact archive or remove of an eligible stopped retained incarnation without activating or attaching. |
| `session.restore` | `Session_lifecycle.Request` | `session.delete` | Exact host/session, generation, canonical and lifecycle revision; restore to explicit resume admission without activation. |
| `session.resume` | `Session_lifecycle.Request` | `session.message.send` | Same expected anchor; commit Automatic admission without starting a runtime or changing desired state. |
| `permission.list` | `Permission.List_request` | `security.read` | Paged permission state. |
| `permission.respond` | `Permission.Respond_request` | `permission.respond` | Writable attachment; offered decision, identity and compare-and-set checks. |
| `grant.list` | `Grant.List_request` | `grant.manage` | Paged grant state. |
| `grant.revoke` | `Grant.Revoke_request` | `grant.manage` | Writable attachment; revoke matching grant. |
| `audit.read` | `Audit.Read_request` | `audit.read` | Redacted audit records; not executable replay. |
| `job.list` | `Job.List_request` | `session.message.send` | Paged jobs; no generic external job-create method. |
| `job.get` | `Job.Get_request` | `session.message.send` | Job state/delivery projection. |
| `job.cancel` | `Job.Cancel_request` | `session.message.send` | Writable attachment checked inside actor; cancel job. |
| `schedule.list` | `Schedule.List_request` | `session.message.send` | Paged schedules. |
| `schedule.get` | `Schedule.Get_request` | `session.message.send` | Schedule state. |
| `schedule.create` | `Schedule.Create_request` | `session.message.send` | Writable attachment; persist timer/delivery intent. |
| `schedule.cancel` | `Schedule.Cancel_request` | `session.message.send` | Writable attachment; cancel schedule. |
| `ingress.submit` | `Ingress.Submit_request` | `ingress.submit` | Protocol 1.1; exact producer-bound registration; durable data acceptance acknowledgement. |
| `authoring.capabilities` | Empty object | `authoring.core.v1` or `authoring.bundle.v1` selected | Typed selected-method/encoding/limit reply. |
| `authoring.roots` | Empty object | `authoring.core.v1` plus installed native source policy | Typed authorized host-root catalog. |
| `authoring.root.recovery` | `Authoring.Source_read.Root_recovery.Request` | `authoring.core.v1` and `authoring.root_recovery.v1` selected, with current access to the root | Echoes the connection-local root ID and returns an optional opaque continuity binding. |
| `authoring.host.list` | `Authoring.Source_read.Host_list_request` | `authoring.core.v1` plus installed native source policy | Fresh authorized host member listing, not a context-pinned read. |
| `authoring.host.read` | `Authoring.Source_read.Host_read_request` | `authoring.core.v1` plus installed native source policy | Fresh exact host read with source digest. |
| `authoring.context.open` | `Authoring.Context.Open_request` | `authoring.core.v1` selected | Project or standalone document capture. |
| `authoring.context.refresh` | `Authoring.Context.Refresh_request` | `authoring.core.v1` selected | Explicit recapture against context CAS. |
| `authoring.context.close` | `Authoring.Context.Close_request` | `authoring.core.v1` selected | Close the current generation and return its host, context ID and generation. |
| `authoring.source.list` | `Authoring.Source_read.List_request` | `authoring.core.v1` selected | Captured context source inventory. |
| `authoring.source.read` | `Authoring.Source_read.Read_request` | `authoring.core.v1` selected | Captured exact source read. |
| `authoring.document.version` | `Authoring.Document.Version_request` | `authoring.core.v1` selected | Current source/context CAS version. |
| `authoring.document.replace` | `Authoring.Document.Replace_request` | `authoring.core.v1` selected | Full validated UTF-8 overlay replacement. |
| `authoring.document.close` | `Authoring.Document.Close_request` | `authoring.core.v1` selected | Revert an overlay with retained editor revision. |
| `authoring.analysis` | `Authoring.Analysis.Analyze.Request` | `authoring.core.v1` and `authoring.semantic.v1` selected | Current project or selected ChatMD script analysis; Complete, Failed, or typed Unavailable result. |
| `authoring.prefix` | `Authoring.Analysis.Prefix.Request` | `authoring.core.v1` and `authoring.semantic.v1` selected | The semantic service prepares current, source-bound provisional evidence for Project or selected ChatMD script input. Selected scripts echo the exact authored request while retaining the distinct compiled source/cursor internally. Edits reuse only previously captured imports until explicit analysis or recapture. |
| `authoring.query` | `Authoring.Analysis.Query.Request` | `authoring.core.v1` and `authoring.semantic.v1` selected. `navigate` additionally requires `authoring.binding_navigation.v1`. `authored_type_at` additionally requires `authoring.authored_type_at.v1`. `check_configured_exports` additionally requires `authoring.configured_exports.v1`. | Bounded point queries over Complete, same-run Failed or Provisional evidence. Checked navigation follows a declaration or its recorded uses. A first-use configured export query checks one admitted module against a current provisional prefix. |
| `authoring.lexical` | `Authoring.Assistance.Lexical.Request` | `authoring.core.v1` and `authoring.lexical.v1` selected | Byte-exact ChatML or authored/effective ChatMD roles, open constructs, and scanned-prefix status, including malformed UTF-8 source bytes. |
| `authoring.assistance` | `Authoring.Assistance.Assistance.Request` | `authoring.core.v1` and `authoring.assistance.v1` selected | Bounded local markup, reference, path, template and environment suggestions with exact authored replacements and explicit evidence. |
| `authoring.bundle.begin` | `Authoring.Bundle.Begin.request` | `authoring.bundle.v1` selected; installed upload policy; with a parent, `authoring.core.v1` and current context authority | Qualified immutable manifest, optional physically checked parent and explicit begin idempotency. |
| `authoring.bundle.read_begin` | `Authoring.Bundle.Begin.request` | Advertised with `authoring.bundle.v1`, current upload-write grant and optional parent receipt policy | Recover the original eligible Begin receipt by exact key, manifest and parent. Creates no stage and grants no current parent context. |
| `authoring.bundle.chunk` | `Authoring.Bundle.Chunk.request` | `authoring.bundle.v1` selected; installed upload policy | Bounded exact binary member chunk with replay-safe offset. |
| `authoring.bundle.commit` | `Authoring.Bundle.Commit.request` | `authoring.bundle.v1` selected; installed upload policy; with a persisted parent, `authoring.core.v1` and current context authority | Seal complete upload under explicit idempotency; acceptance may precede closure publication; terminal retries recheck the parent. |
| `authoring.bundle.status` | `Authoring.Bundle.Status.request` | `authoring.bundle.v1` selected; installed upload policy | Principal-bound staging/validation/publication/retention state for a known upload ID. |

The default daemon installs core lifecycle, exact supplied-document bytes,
lexical scanning and local assistance. With explicit
`server.authoring_project_access` grants it also installs native roots and
semantic Analyze, Prefix and Query on the same owner; clients select both
`authoring.core.v1` and `authoring.semantic.v1` for those methods. A Project
Entry request and a host ChatMD script's Library request are distinct configured
selections. Analysis may return typed Unavailable when the selected source or
environment is absent. Configure the actor's exact principal ID and
authentication kind; feature negotiation does not grant source access.

For draft recovery, obtain a root ID from `authoring.roots` on the current
authenticated connection. If both required features in the method table were
selected, send that ID as `root`. The reply echoes `root` and may include
`binding`, a 64-character hexadecimal string. Compare bindings only for the
same authenticated host and credential after re-admitting the root. A missing
binding leaves continuity unverified. An unchanged binding corroborates the
root across reconnect or daemon restart. This read leaves source and session
state untouched. Fresh authorization still applies to each member read, and
the server never accepts the binding as a grant.

`server.authoring_upload_access` separately admits parentless durable bundle
publication and rebind for exact authenticated principals. Clients select
`authoring.bundle.v1`. An upload-only daemon does not advertise core or native
methods. A configured native and upload daemon uses one service and Store; its
native read grants never imply upload write or publication, and upload grants
never imply native read. A parent-bearing begin additionally requires
`authoring.core.v1`, the same live connection's current parent context, and
current actor/source authority. Its wire context label alone cannot attach a
parent. A same-key terminal commit retry rechecks that persisted parent;
refresh or revocation can deny the retry without changing the durable upload.

### First-use configured module members

After `authoring.prefix` returns provisional evidence for the current caret,
send that evidence to `authoring.query` with `kind.kind` set to
`check_configured_exports`. Set the query's source and byte offset to
`Prefix.full_source` and `Prefix.cursor_byte`. For a selected ChatMD script
these are the host's compiled source and byte position. The echoed authored
request remains the evidence for the editor's own draft and caret.

The host resolves the direct qualifier in the checked scope and checks the
admitted module and its required dependencies without running them.
`checked` returns a bounded page of public member names and signatures.
`qualifier_unavailable`, `qualifier_shadowed` and `module_unchecked`
distinguish unavailable scope or selection, a lexical binding and an
unsuccessful module check. Current-source, authorization and resource
failures use the ordinary authoring errors.

### Checked type information in authored scripts

Use `authoring.query` with `kind.kind` set to `authored_type_at`, the
`certified` evidence from a current selected-script Complete analysis, and
the admitted authored source and byte offset. The host checks the source
against the selected script's input and projects the point through the same
exact extraction map as authored navigation. An offset that splits a Unicode
scalar or a CRLF is invalid.

An exact point returns the ordinary `type_at` payload with the frozen ChatML
type display, when a checked type exists. A valid authored point without a
unique exact projection returns `no_exact_authored_point`. For example,
external script tags and source regions that only have approximate attribution
cannot provide a checked type. Use ordinary `type_at` on an admitted compiled
source.

### Checked binding navigation

Use `authoring.query` with `kind.kind` set to `navigate` and the `certified`
evidence from a current Complete analysis. Choose `kind.purpose` as
`declaration` or `binding_references`. Set `kind.coordinates` to
`compiled_source` for a captured ChatML point or `authored_document` for an
authored byte point in an admitted selected-script input. The latter requires
an exact point through the retained extraction map. Legacy `references` and
`definitions` continue to describe facts at the supplied point.

A declaration returns the checked binding's owned authored site. References
return unique recorded uses in stable checker encounter order. Present the
native range and its authored exact, approximate or external projection when
supplied. An empty references page describes a resolved binding with no recorded
uses. Separate statuses describe a missing or ambiguous binding, an unlocated
binding, an unchecked source or an authored point with no exact projection.
Configured module qualifiers identify a target module that several aliases can
share. They report `unlocated_binding`. A checked imported member with a recorded
symbol can resolve to its declaration independently of its qualifier.

Continue references by copying the returned `next_cursor` into `kind.after`
and repeating the same source, point, evidence, purpose and page size. Pages
stay within the caller's checked closure and current source admission. The
server signs the continuation for this authenticated request and revalidates
the capture, selected script or Project, and authority on each page. An edit,
changed snapshot or stale authority requires a fresh checked lookup. A result
or cursor grants no source or edit access.

Read-only attachments cannot authorize writer operations or permission answers.
Ingress has separate authority: it needs its dedicated scope and matching
registration, without an attachment or transcript permission. Read scopes are
not stripped by read-only mode. Additional session,
blob, owner-lease and revision checks still apply beyond this minimum-scope table.

Inference queries read persisted observations without activating a session. Cursors
bind the authenticated principal, scopes and accounting revision; changes require
a fresh query. See [inference observations](../lib/inference-observations.md) for
retention, response limits, disclosure and the OCaml client contract.

The opt-in portable REPL family has its own closed
[`Developer_repl_wire`](../../lib/agent_protocol/developer_repl_wire.mli) contract.
`developer.repl.capabilities` reports the installed finite request, result,
reference-page, response and event limits. `developer.repl.create` and
`developer.repl.submit` use exact keyed Host history; a same-key retry is
resolved before consulting a changed editor selection or source. An instance,
epoch or revision wire ID is comparison data for this process only. Reset
issues new IDs while retaining authorized historical keyed observations.
`developer.repl.inspect_type` and `developer.repl.task_references_page` expose
bounded projections, never the retained type graph or a runnable Task handle.
`developer.repl.complete` reads names from the exact current instance, epoch
and revision. Its validated request selects an identifier prefix and at most
16 module-path components; the response carries at most 16 sorted names and a
`complete`, `limited` or `unavailable` status. Selected contract builtins,
committed lexical bindings and qualified module values are available without
source admission, inference, replay or runtime initialization. Configured root
names come from the pinned source selection; their members are `unavailable`
until an ordinary submission has committed that module's checked
public information. Completion never speculatively checks an unused configured
module. A stale revision, reset epoch, revoked actor/source permission or
expired connection negotiation rejects the read. Work, frozen graph and name
byte limits remain separate from result count; `limited` does not claim an
exhaustive match set. Returned names describe committed scope, not whether an
unfinished editor draft typechecks.
`developer.repl.task.submit` explicitly starts a retained Task under the
durable Task owner; its observe, await and cancel methods use the Task row's
run/key and remain separate from Developer command receipts. REPL and Task
watch/unwatch methods share the existing connection notification pump. A watch
acknowledges future hints; Observe the exact key immediately after every Watch
acknowledgement for an authoritative baseline. Ordinary hints and
`Resync_required` both require Observe, without re-registering Watch. Reconnect
requires a new authorized Watch followed by Observe. Refreshing the same-key
Watch remains safe, but its acknowledgement must again be followed by Observe;
registration itself does not manufacture a resync event. The typed [first-party client](../../lib/agent_client/developer_repl_connection.mli)
retains exact Create, Submit, Task, Reset and Close requests before handoff.
It adopts unresolved requests only across the same host, principal and
authentication kind, and retries a lost reply only by explicit choice with
the original key; a missing Observe result is never proof of nonexecution.

The opt-in read-only Developer trace family has closed
[`Developer_trace_wire`](../../lib/agent_protocol/developer_trace_wire.mli)
Capabilities and Page methods. Its typed
[first-party client](../../lib/agent_client/developer_trace_connection.mli)
uses the existing initialized connection and its single response/notification
reader over embedded, HTTP, Unix or first-party stdio transport. Each page
request names one exact Command, REPL statement or REPL Task, a finite item
limit and an optional cursor. The client validates returned locator, requested
cursor and count; the host checks current read and provenance authority again
for every page. Reconnect requires the same server, principal and
authentication kind but neither stores nor replays a cursor. A retained page
contains bounded sites and summaries, never authored source bytes or a runnable
effect handle. An incomplete page's resume cursor is the next poll position,
including when no ordinary next-page cursor exists.

## Requests and results

### Registered external data

`ingress.submit` uses a closed version-1 request containing `session_id`,
`registration_id`, `namespace`, `idempotency_key` and `payload`. The authenticated
connection supplies producer identity; a caller-supplied `producer` field is rejected.
The principal needs `ingress.submit`, session visibility and the exact registration's
producer identity. Administrative visibility alone does not authorize another
producer's registration. No writer attachment or transcript access is required.

The host validates namespace/schema, bounded payload, rate/storage limits, current
source/generation and registration lifetime/revocation. Accepted data is saved with
its queue frame before acknowledgement. The version-1 result has `status: "accepted"`,
session/registration/event IDs, idempotency key, payload digest and acceptance time.
It does not claim handler execution, subscription completion or a model response.

Retry the same key and payload to recover the same acknowledgement after reconnect.
Changing its payload conflicts. Every retry rechecks current authority, including
explicit revocation; the general command response cache is not used for this method.
Already accepted data can remain runnable after producer revocation; cancelling or
advancing the subscription invalidates queued delivery. See the
[ingress execution contract](extensibility-foundations.md#external-data-ingress-foundation).

### Sessions and messages

Obtain catalog IDs from `prompt.list`/`workspace.list`, not by converting friendly
configuration names yourself. `Session.Spec` chooses host, prompt reference,
workspace request, liveness, persistence, start intent, optional profile/display
name and labels. Daemon sessions select configured catalogs; local-path host
options belong to embedded execution, not arbitrary remote filesystem access.

To upgrade a stopped session while preserving its identity, generation and
history, use `session.upgrade_prompt` with its current session revision and the
target revision of its installed prompt definition. The session stays stopped.
An omitted or false `require_current_catalog` retains the historical contract.
That contract accepts an eligible immutable revision of the same definition.

After negotiating `sessions.upgrade_prompt.current_catalog.v1`, a caller with
`prompt.list` and `session.own` can set `require_current_catalog: true`. Use the
exact available revision from `prompt.get` on the same initialized authority.
The host compares it before preparation and again as the session actor admits the
durable mutation. If the session revision or target changed, read and review
them again. A nonretryable `migration_required` error with
`data: {"reason":"moderator_replacement"}` is the guarded operation's exact
request for moderator-replacement approval. Set `allow_migration: true` only
after obtaining that approval for the same review. Check the original
`command.receipt` after an interrupted outcome before submitting another
upgrade.

Create can return an attachment; otherwise attach explicitly. Keep session,
attachment, operation, history, permission and blob IDs distinct. Never use IDs
as paths. An attach response can report current state, replayed durable events or
a snapshot. Apply it before treating live notifications as an initialized view.

`session.delete` with `policy: "archive"` retains the session identity, pinned
prompt/configuration and workspace contents, while closing runtime ownership.
Use `session.list` with `archive: "archived"` or `"all"` to discover retained
sessions and `session.get` to inspect them without loading a runtime. Permanent
`policy: "remove"` removes session-owned storage after guarded cleanup; workspace
contents are preserved. For a session-directory workspace, Remove relocates the
whole directory to `<data-root>/lost-and-found/deleted-<session-id>-<transaction-id>/workspace`,
retaining the original terminal removal proof beside it. These directories are
not cataloged or restored as sessions; subsequent cleanup preserves them, including
empty directories and ownership markers. External and system-temporary workspaces
keep their existing paths. A live parent/child ownership obligation prevents removal.

`session.restore` and `session.resume` accept `expected` and `idempotency_key`.
Copy the current inspection's lifecycle expected anchor: `reference` contains
`server_id` and `session_id`, accompanied by nonnegative `generation`,
`session_revision` and `lifecycle_revision`. A stale anchor conflicts. Catalog
entries also expose lifecycle revision and admission, so management clients do
not have to activate a session to construct requests. An observation is data,
not permission to execute.

Clients that negotiate `sessions.retained_lifecycle.v1` can invoke
`session.retained_delete` with that exact `expected` anchor, an `archive` or
`remove` policy, the session ID as explicit `confirmation`, and the original
`idempotency_key`. The target must still be stopped, indexed without a loaded
actor, and archived or gated by `explicit_resume_required`. A changed anchor,
loaded target or newly ineligible lifecycle calls for refreshing the selected
session. Active sessions with automatic admission retain the existing writer
path. The response is `Session_lifecycle.Result`, which preserves the original
host-qualified outcome, including the action, disposition and resulting
lifecycle revision. The desktop Session Library and Manage session can use this
method without acquiring a writer or starting retained work.

Restore changes an archived session to `active` with admission
`explicit_resume_required`. It preserves retained work and starts none of it.
Resume commits `automatic` admission; it does not start a runtime or change the
session's desired state to running. Attach/start remains a separate authorized
operation after resume. Automatic startup, background collection and delegation
respect the same admission gate.

Keep the exact original method, parameters and idempotency key when retrying.
An old archive/restore receipt replays its original outcome without undoing a
later resume. `command.receipt` reconciles the original bounded request without
executing it. Cached results and receipts recheck current session visibility;
the narrow exception after permanent removal is the original principal's retained
successful remove acknowledgement under current deletion policy. A pending
receipt following uncertain publication requires recovery; it is not proof that
physical cleanup finished.

Message content supports plain text or ChatMD plus blob attachments. Validate
content parts, tool-output/image encodings and size constraints against the
history/blob codecs. Untrusted tool result text is data, not a protocol command.

ChatMD message admission converts the first `<user>` element (including its
inline helpers), rather than appending arbitrary transcript roles or tool-call
records. Text not starting with `<` is wrapped in a user element; missing-user
or parse failures are returned as errors. Root prompt declarations still come
from the configured, pinned source, not from a client message.

`session.edit_history` carries `session_id`, `attachment_id`, nonnegative
`expected_generation` and `expected_revision`, `idempotency_key`, and `edit`.
The edit has the stable `history_id`, `expected_content_revision`, complete UTF-8
`text` (at most 1 MiB, including empty text), and `mode` (`save_only` or
`edit_and_continue`). Obtain IDs and revisions from current readable history.
Every history entry exposes a nonnegative `content_revision` as a canonical
decimal string; stream/session revisions remain separate. An accepted edit keeps
the occurrence ID, increments its content revision once, and replaces its text
completely. Retrying the original key replays the original result and archive.

Supported targets are ordinary canonical input user messages whose nonempty
content list contains only unannotated plain text segments without logprobs or
phase metadata. Initial prompt instructions, nontext/native entries, moderator
replacement or tombstone targets, and edits that would split a retained tool
call/result pair fail before mutation. Typed unsupported reasons are
`initial_instruction`, `not_plain_user_text`, `overlay_override`, and
`tool_pair_crosses_boundary`. A stale session/generation/content basis is a
conflict. An edit never executes or reverses tools.

The entire original saved document is retained in an independently checked edit
archive before the changed history is committed. Current history keeps the
prefix and edited occurrence and retires the later causal suffix; original
native payloads, unknown fields and effect evidence remain in the archive and
existing ledgers. The edited occurrence's envelope and unrelated retained
unknown fields remain current. Subscribers receive `history.replaced`; clients
must reconcile that replacement rather than optimistically changing local rows.

`save_only` requires a safe idle/stopped boundary, saves without provider/runtime
activation or invocation recovery, and returns continuation `not_requested`.
`edit_and_continue` additionally requires an empty pending-input queue and returns
`pending_input_conflict` when queued inputs require explicit selection. Save-only
preserves those inputs exactly. Enqueue and combined editing have one serialized
admission winner; a later enqueue remains pending without joining the admitted Turn. When an
already available runtime can continue, the edit and actual Starting Turn commit
once together and return `started` with its host operation ID. This records host
admission, not provider dispatch. Owner interruption follows existing durable
operation and command-receipt recovery. Stopped/unavailable sessions still save
and return `not_started` with `stopped` or `runtime_unavailable`, without a latent
future request. Real foreground/moderator/event/initialization or runtime
retirement owners block the operation; independent captured jobs and children
keep their original inputs.

`session.continue_history` uses the same session/attachment/generation/revision
and idempotency fields without an edit or new user message. At the safe boundary
with an empty pending queue (otherwise `pending_input_conflict`) it starts one actual Turn through the already
available runtime; stopped/unavailable results do not activate it. The caller
may explicitly start/resume first and then continue. If combined editing cannot
reconcile a retained invocation without appending an already recorded outcome,
it rejects with an actionable conflict: save first and then continue. Standalone
continuation can atomically include those retained outcomes and allocator changes
with its Turn, without reexecuting a tool or observation. `Edited_history` and
`Continued_history` command receipts retain the exact continuation disposition;
edit receipts also retain the occurrence/content/archive revisions. Current
scope and session visibility apply before fresh commands, replays and receipt
disclosure; mutation admission and replay also require the current writable
attachment. Receipt lookup remains available after the original attachment is
lost. A stopped/unavailable continuation has no state transaction. If its host
is interrupted after reserving the original idempotency key but before recording
the terminal cache reply, its receipt remains `pending` with no accepted sequence,
and duplicate execution is suppressed as an unknown outcome. The host never
infers a terminal `not_started` receipt merely from current stopped state.

`session.delete_history` requires `session_id`, `attachment_id`, `history_id`,
nonnegative `expected_revision`, and `idempotency_key`. Obtain the stable history
ID from a current snapshot, not a row index or provider item ID. It rejects
stale revisions, read-only attachments, foreground operations and borrowed
moderator/event/initialization/runtime-retirement publication owners. Independent
background jobs continue and commit their outcomes against the current state.
The result is a `Session_mutation`; committed `history.replaced` events update
subscribers. It removes the actual bound function/custom call-result pair, or
the nearest matching unresolved pair without crossing another same-direction
occurrence with the same call ID, preserving later unrelated entries. The exact
prior admitted document is retained as a `delete` archive, including unknown
fields on removed middle entries. Archive or journal failures publish no change.
It neither executes nor reverses tools.

`Snapshot.archived_revisions` lists pre-change archive revisions from compaction,
reset, rebuild, prompt upgrade, saved-history edits and ordinary deletions, newest
first (older peers may omit it; the decoder defaults to an empty list).
`session.export.revision` may be absent/current or one of those archived
revisions, not an arbitrary old journal revision. Historical export uses the
current principal projection and blob authorization. Missing/corrupt archive
files fail instead of falling back to current history. See
[history and archives](sessions-and-workspaces.md#history-and-synchronization).

Administrative methods carry explicit expected revisions where specified.
`session.reset` preservation flags are independent; inspect the current snapshot
before choosing them. `session.rebuild` is not an alias for restart. Session deletion
requires `confirmation` exactly equal to the session ID and can remove data;
prefer archive when recovery is needed. See [operations](operations.md).

## Errors, idempotency, and acknowledgement

Errors carry a typed code, message, retryable flag and data. The complete code set
is in `Protocol_error` in the [type reference](protocol-types.md). Typical classes:
invalid request/method/version, authentication/permission denial, unknown IDs,
attachment/lease conflicts, stale revision, capacity/resource limit, snapshot
required, persistence failure and server draining. Treat `retryable` as guidance,
not permission to retry a changed or irreversible operation blindly.

Generic writable-session mutations resolve the current session owner and validate
its attachment before claiming a fresh key. A retryable lifecycle-reservation
conflict at this admission stage leaves the receipt `missing`; retry the exact
original command after the reservation is released. After a key becomes `pending`,
terminal failures remain replayable and uncertain outcomes suppress duplicate
execution. The retryable flag does not erase an admitted receipt or permit a new
key to bypass an unresolved outcome. Specialized lifecycle, run, history and
pending-input controls retain their documented admission and recovery protocols.

For methods with `idempotency_key`, generate a new key for each new mutation and
retain it until the outcome is resolved. Retry the same payload/key after an
uncertain reply. A different payload under the same key is a conflict. The store
uses a fixed one-day expiry for Standard receipts; maintenance prunes them after
expiry. Protected receipts (including message submission, compaction, history
deletion, reset/rebuild/upgrade, session deletion and job/schedule mutations) do
not expire through that pruning. This is not a configurable retention interval
or an exactly-once external-execution guarantee. Keys are nonempty, up to 256 characters, using alphanumeric
characters or `-_.:/`. Revision preconditions and idempotency solve different
problems. Acknowledgement is not terminal model/tool completion, and durability
depends on selected flush mode. No exactly-once external side-effect guarantee.

## Read a session’s recovery notes

Negotiate `recovery.note_read` and attach to the source session with transcript
access. In the OCaml client, `Recovery_windows.Selected.Owned_notes.list` returns
the current catalog revision and each note’s virtual path, exact revision, ID,
and UTF-8 byte length. To open a note, pass its selection to `Owned_notes.read`.
A read-only attachment can perform both operations.

The host rechecks the original operator, attachment, session generation and
current catalog or note revision before releasing a response. After a revision
conflict, refresh the list and explicitly open the new revision. Reconnecting
requires a fresh attachment. Opening another session’s shared note requires its
separate grant.

## Explicit instruction selection

The `session.instructions_*` methods use the closed
[`Instruction_control` request/result types](../../lib/agent_protocol/instruction_control.mli).
Descriptors contain configured root labels, portable members and SHA-256 digests;
they are comparison data, never host paths or permission proofs. Capture responses
contain no file bodies. `instructions_get` denies the complete identity view if
any selected root is no longer readable. The ordinary `instruction_status`
snapshot/event summary remains counts-only and retains its existing compatibility
codec.

To review a file before activation, call `session.instructions_preview` with the current
session generation, your connection's attachment ID, the capture returned by
`instructions_capture` (source manifest and capture ID), and one member from that
manifest. The host checks current source access and reproduces the exact capture.
A changed file requires a fresh review. The reply contains the member identity,
capture ID and up to 256 KiB of exact UTF-8 file contents encoded in `contents_base64`.
The typed client's `Instruction_controls.preview` validates and decodes the bytes.
Preview leaves the session's instruction selection and tool permissions unchanged.

Nullable fields must be present: use `attachment_id: null` for
`session.instructions_get` without an attachment, `selection: null` for
`session.instructions_refresh` root discovery, and `scope: null` in a project
selection for the configured root scope. Omitting these keys is invalid.

Skill discovery reports an oversized individual file alongside valid candidates
when the scan has enough budget to finish. Exhausting the aggregate scan budget
or losing access to the root fails the entire discovery.

Activation/removal use `expected_generation`, `expected_revision` (canonical
nonnegative decimal **string**, the selection receipt frontier), and caller-retained
`key`. The attachment must belong to the actual authenticated connection and pass
the Actor's current writer/lease checks. A successful receipt records principal,
key, request digest, session, generation, new selection revision and acceptance
time. Exact accepted retry returns the same receipt; new attachment admission may
replace the transport attachment ID without changing that semantic request.
Generic response caching and `command.receipt` do not own these receipts. Repeat
the exact original request/key after an uncertain response under current authority;
never infer success or silently choose a new key. The current-root activation
check still applies to a retained retry; authorized removal needs no root read.

Complete parameter/result admission is fixed at 128 KiB/512 KiB, depth 12,
1024 fields and 2048 nodes, with at most 64 explicit roots/members. New
instruction-specific records reject unknown/duplicate fields; embedded
`Instruction_status` preserves its existing codec behavior. The server exposes no
mutable instruction-source registry, capture authority token or provider state
through this protocol. See [admitted instruction sources](../guide/admitted-instructions.md)
for discovery order, stored-byte limits and explicit replacement.

## Events and client projection

`session.event` carries a durable event with session ID, sequence, revision,
timestamp, kind, visibility and payload. `session.live_event` carries recoverable
operation-scoped data with operation sequence and durable anchor. Do not advance
the durable cursor with an operation sequence.

Durable families include session creation/state/update/error; owner changes;
deferred/appended/replaced history; moderator overlays/notices; requested/resolved
permissions; created/revoked grants; started/completed/failed/cancelled/interrupted
operations; job transitions; schedule creation/transitions/cancellation; prompt
upgrade; workspace state. Recoverable payloads contain typed `Transcript.Stream`
observations or `Activity.Tool` start/progress/finish observations with actual
source/attempt identity and optional parent attribution. Public durable payloads
are defined by `Public.Durable`; `Event.Recoverable` defines the live envelope.

Snapshots may carry an `instruction_status` summary containing only the stored
selection revision, project-selected flag and file, skill, retained-capture and
receipt counts. It includes no instruction text, paths, root identities or source
authority. The same optional extra is supported on the existing `session.updated`
event. A present extra replaces the client's previous summary at that event's
durable position; an absent extra preserves it. A replacement snapshot replaces
that state as well. When both the extra and a replacement snapshot are present,
the replacement must contain the same summary; contradictory values are rejected.
These are read projections, not instruction activation commands.

The field is omitted for legacy, unavailable or transcript-redacted state. A
current host with no selected instructions returns a present summary with zero
counts; omission does not mean that known empty state. Explicit JSON `null`,
malformed counts, duplicate fields and mismatched event anchors are rejected.
Bounded unknown annotations follow the existing read-DTO policy and may be
ignored. `session.transcript.read` controls disclosure in both snapshots and
events; security scope alone does not expose this summary.

Client synchronization:

1. Initialize and establish an attachment/projection.
2. Apply snapshot or bounded replay in sequence, then process notifications.
3. Track stable history and operation IDs; preserve local drafts separately.
4. Redacted/hidden durable events still advance sequence. Do not infer missing
   protected data by treating hidden payloads as deserialization failures.
5. Protocol 2.0 does not expose replay of recoverable deltas. They are live-only
   notifications; their operation sequence is not an accepted reconnect cursor.
   Recover through durable replay or a replacement snapshot, then resume live
   notifications. Finalized canonical state remains authoritative.
6. On replay loss, replace from a scoped snapshot, including active-call summaries;
   do not append duplicate rows or preserve a terminal stale loading indicator.
7. On reconnect, re-establish identity/connection/attachment as required, then
   replay after the last durable position or request replacement.

Transcript-only principals receive whitelisted messages and reasoning, with
explicitly redacted tool/unknown bodies. Full history and recoverable live content
require both transcript and security scopes. Permission summaries require
`security.read`, grants require `grant.manage`, and jobs/schedules require
`session.message.send`. Export and snapshot caching use the same principal
projection; no unscoped cache reuse.

Public history rows carry stable IDs and provenance with `Full`, `Visible`, or
`Redacted` bodies. Developer remains distinct from System in both canonical
semantics and visible message views. Readable or redacted views cannot become
canonical input. The older coarse role fields belong only to private persistence
codecs; clients use `Public.History`.

A subscription that cannot deliver an admitted durable event emits
`session.stream_error` with its session and attachment IDs. Clients mark that
attachment stale and recover through a fresh snapshot; this notification does
not consume a durable sequence.

## Pagination and history windows

List requests carry `limit` and optional `cursor`, plus method-specific filters.
Signed cursors bind identity/scopes, query, collection and host; changing any may
invalidate them. Session lists preserve the requested created/updated/name sort,
with ascending session-ID ties. Default order is created time ascending; default
archive selection is active records. Existing `owner_principal_id` is a deprecated
creator filter; `creator_principal_id` names that role explicitly, while
`active_owner_principal_id` filters the current unexpired owner lease. Conflicting
creator aliases are invalid. Catalog results extend session JSON with `archived`
and optional `active_owner_principal_id`; absent legacy fields mean false/none.

Session cursors whose signed result data changed return `conflict` with
`data.refresh_required=true`; query/principal/restart changes return an expired
or invalid cursor. Streaming updates can change `updated_at` and invalidate a
catalog cursor. Explicitly restart the listing after choosing to refresh; do not
edit a cursor or silently combine pages from different catalog observations.
`Admin.list_sessions_page` returns one rich catalog page, and
`Admin.enumerate_sessions` completes all pages within explicit session/page bounds
or returns an error. Legacy `Admin.list_sessions` maps entries to sessions and
uses documented bounds of 100000 sessions and 100 pages.

Prompt and workspace discovery also share the existing connection.
`Catalog.prompts_page` and `workspaces_page` expose every server filter and the
opaque continuation. `enumerate_prompts` and `enumerate_workspaces` accept explicit
item/page bounds and complete the fresh query or return an error. An empty page
with a continuation is not the end. The convenience `prompts`, `workspaces` and
name-resolution functions enumerate at most 100000 items over 100 pages; they
report bound exhaustion or cross-page name ambiguity instead of selecting an
incomplete first-page result. Enumeration does not automatically retry a changed
catalog cursor or take ownership of notifications. `Catalog.get_prompt` and
`get_workspace` inspect the current host-admitted definition by stable ID without
enumeration or runtime activation. They return path-redacted summaries and retain
host availability, permission, not-found and unsupported errors.

Metadata edits carry `expected_metadata_revision`, independently of streaming
transaction revisions. Patches can set/clear names and set/remove labels, reject
ambiguous duplicate/overlapping keys, and commit both persisted identity and
public spec mirrors together. A metadata no-op preserves that metadata revision
while recording its command receipt. Membership implementations share this
organization revision. Names/labels never change the execution workspace, provider
selection or tool grants. Archived records are listed without runtime activation;
restoration remains a lifecycle operation.

Configuration reads and updates do not start a stopped session or dispatch a
provider request. An update supplies `expected_generation`,
`expected_revision` (the independent configuration revision), a writable
`attachment_id` and its original `idempotency_key`. The patch can supply a
nonempty model, an explicitly authorized compatible profile, and validated
named settings with omitted/null/value distinctions. Unknown retained target
fields survive updates. Credentials are resolved only by the runtime host and
never appear in these views or patches; profile selection cannot switch paid
account, endpoint or credential binding.

Each accepted fresh update advances configuration revision once, including a
repeated identical intent. Retrying the exact original command replays its
original result; `command.receipt` returns the committed session ID and
configuration revision. A fresh command with stale generation/revision returns
`conflict`. Profile patches require `provider.select` on fresh admission, replay
and original receipt lookup; ordinary model/settings reads do not require broad
diagnostics permission.

With `sessions.configuration_options.v1` selected at Initialize,
`session.configuration_options` checks the current physical attachment and the
exact session generation and configuration revision. A changed basis returns
`conflict`. The host offers only its declared model and reasoning combinations
that pass the same provider policy, retained history check and preparation used
by a configuration update. `choices: null` means there is no applicable
declaration or the caller cannot edit configuration. `choices: []` means no
declared combination currently passes preparation. Older peers still support the
ordinary configuration view.

The optional provider readiness signal describes the exact selected binding. It
requires `provider.view` and the host's provider status permission. Its values
are `unknown`, `configured`, `action_required` and `unavailable`. It checks
metadata only. A configured binding does not confirm that authentication or an
inference request would succeed. The response carries no profile/account
identity, endpoint, credential or provider diagnostic. For a save, construct the
patch from a returned option and use the existing revisioned update and
original-key receipt.

The returned view separates selected intent from a root capture. `preparing`
means resolution/preparation is in progress; `effective` identifies a currently
dispatched immutable root request; `retained` is historical capture evidence.
`pending` flags selected intent that differs from an existing retained capture;
a stopped session with no capture has no pending flag. An admitted request,
nested execution or job keeps its original context. Changes take effect at the
next root request preparation boundary, including after an active native tool;
they do not rewrite an already dispatched request. Failed/cancelled preparation
clears preparing ownership and does not invent a dispatch. Restored sessions
retain selection but have no process-local currently effective capture.

Restart other list methods on `invalid_request` rather than editing a cursor. History windows support bounded before/after/tail/cursor selectors and
canonical/effective views. Partial windows advertise structural incompleteness;
complete them before using them as model context.

All types and generated inventories are refreshed with `@agent-docs-check`;
see [testing](testing.md). The [wire implementations](../../lib/agent_protocol/command.ml)
remain authoritative for exact encoding and validation.

## Reconcile an uncertain command

`command.receipt` is a read-only lookup of an original generic idempotent request.
Supply its original method and bounded original parameter object. The server
decodes the original command, rechecks its current requested-mode permissions,
computes the original canonical digest and looks up the current authenticated
principal's receipt. It never executes the original command. Current session
visibility is checked before any stored outcome is disclosed, including the
session created by a lost create reply.

Outcomes are `missing`, `pending`, `failed`, `committed` or `unavailable`.
Missing/expired receipts do not establish noncommit. Unavailable discloses no
deleted session identity when current visibility cannot be proved. Committed
results contain narrow nonsecret effect references, not a replay of the original
history/result. Create returns the session identity. Attach returns its session
identity with `reattach_required`, never an old lease or reclaim token.

Client connections retain original uncertain intents before submission, with
64-intent and 16 MiB aggregate bounds. Capacity exhaustion rejects before effects;
unknown intents are never silently evicted. An equivalent fresh-key request is
blocked until reconciliation or explicit operator abandonment, while independent
requests remain possible. Reconnect transfers intents only after confirming the
same server and principal. Malformed successful transport responses remain
uncertain even if their decoder reports invalid input; authenticated server
errors retain their separate meaning. No exactly-once guarantee is implied.

Host-qualified references pair the persisted server ID with a session ID.
Client-owned named connection profiles persist nonsecret endpoint descriptions,
optional server pins and daemon credential-file references in versioned documents.
They contain no provider credentials or authority. Profile connection initializes
and checks its server pin before sensitive operations. Provider profile selection
is a separate host service.

## Provider operator privacy and recovery

Shared clients use `Agent_client.Provider_login` for status, begin, challenge,
cancel, logout and profile selection over their existing `Connection`. Only `challenge` accepts the
private challenge result; ordinary `request_without_history` still rejects it.
These helpers do not poll, consume session notifications or create a client
credential store. Failed mutation replies retain the connection's original
command identity for reconciliation. `select_profile` uses the caller's exact
selection revision and original idempotency key; setup and credential revisions
cannot substitute for selection CAS. Selecting a host profile does not update
session configuration or grant session ownership.

Provider methods require an explicitly installed trusted host service. Protocol
support alone does not provision a registry or discover a login. The host owns
credentials; requests never forward keys, filesystem roots or arbitrary environment
bindings. View, management and selection scopes are independent of session ownership
and configuration administration. Per-profile policy and exact authenticated flow
ownership apply in addition to the method scope. An incoming flow reference is
untrusted; the service must compare its host/profile/ID/expiry with its owner record.

A login begin result and every command receipt contain nonsecret references only.
Fetch a live challenge through the separate owner-private method after current
scope, ownership and expiry checks. `Public.Result.Private_provider_challenge` has
an authorized transport codec and redacted sexp. Generic internal `Method_result`
codecs and `Non_history` consumers refuse it. Do not serialize a challenge into
receipts, events, history, audit or debug output; render it only to the authorized
interactive operator sink. Restart reports interrupted acquisition rather than
resuming code exchange. An uncertain mutation reply must reconcile the original
operation; a missing receipt does not prove noncommit and must not trigger a fresh
key or exchange retry.

`Setup_result.revision` identifies the host registry incarnation. Selection CAS
uses the distinct revision returned in `Status_result.selection`; it is not an
auth epoch or secret revision. Status never includes an authorization URI, device
code or raw provider response, and it does not infer a failure from readiness.


Logical projects and collections are private organization owned by their creator
on one initialized host. They carry names and revisions; they configure no execution
workspace, provider, prompt, grants or session authority. Organization reads require
`organization.view`; mutations and receipt reconciliation require `organization.manage`.
Each operation also requires creator ownership or the existing host configuration
administrator authority. Trusted local principals explicitly carry both scopes;
configured network principals must receive deliberate grants. Names need not be unique.

Create generates a distinct opaque ID. Update/delete require the current nonnegative
revision; a successful name change/delete advances it. A no-op rename preserves that
revision and still records its receipt. Delete retains a permanent tombstone, never
reuses the ID, and performs no session cascade. Membership is a separate service.
Lists exclude tombstones, sort by creation time then typed ID ascending, expose every
page and offer explicitly bounded client enumeration. Signed cursors bind current
principal/scopes, query and visible data; changed data returns refresh-required conflict.

The authoritative host organization document commits mutation and exact terminal
idempotency receipt together. Same key/params replays the original result after current
authorization; changed params conflict. Standard receipts expire after 24 hours;
4096 unexpired receipts and 4096 retained IDs per kind are maximums, with a shared
16 MiB complete-document limit. Capacity exhaustion rejects rather than evicting retry
evidence. `command.receipt` returns narrow group ID/revision references and never executes
or retries the original command. Root schema 2 requires organization authority. An older
schema 1 host installs or preserves that document before publishing schema 2, retaining
unknown fields and creation time. A schema 2 host missing authority fails admission;
uncertain replacement acknowledgements make organization reads unavailable until reopen.

The cross-transport conformance scenario exercises all ten organization methods
over Unix, HTTP, and both stdio gateway routes. It checks exact idempotent
results, conflicting key reuse, compare-and-swap conflicts, ordered continuation
pages, cursor invalidation after rename, deletion visibility and retained
historical receipts. A separate daemon restart scenario retains project and
collection identity and original create receipts. A principal granted only
organization view/manage cannot inspect another creator's groups or read
sessions; these operations leave the session catalog empty.

### Session project and collection membership

`session.update_organization` changes logical organization IDs without changing
execution workspace, prompt, provider, content permissions or running operations.
Its request includes `host_id`, `session_id`, `attachment_id`,
`expected_metadata_revision`, `patch` and `idempotency_key`. In the patch,
`project_id` omitted means keep, null means clear and an ID means set;
`add_collections` and `remove_collections` are optional distinct ID lists.
Each list and the resulting collection membership are bounded to 128 IDs.
A collection can contain sessions from different projects.

The host checks current writer authority and `organization.manage` before an
ordinary retry returns its original receipt. Every requested set/add group must
belong to this host and be owned by the principal or accessible to a configuration
administrator. Retained tombstoned IDs can be repeated without changing state;
new references must be live when admitted with the session commit. Membership
shares the metadata revision with rename/label updates. A changed membership
increments it once; a no-op preserves it; a stale revision conflicts. An exact
idempotency retry returns the original result rather than applying the patch again.

`command.receipt` permits reconciliation from a fresh authenticated transport after
a lost reply. It checks current principal, scopes, session visibility, retained
group authorization and the original request digest, without requiring the old
connection's attachment. Revoked scopes or group access deny this read.

The session's `organization` contains historical project and collection IDs.
Deleting a group leaves these durable references intact and never deletes a
session. Catalog entries additionally expose `effective_organization`: live groups
visible to the caller. Without `organization.view`, this projection is empty;
no organization scope grants access to session content. Explicit `project_filter`
(`unassigned` or a project ID) and `collection_all_of` filters require
`organization.view` and visibility of referenced groups. Catalog cursors bind the
checked host organization revision as well as query, principal authority and
session data; an organization mutation invalidates a cursor with an explicit
refresh conflict. Listing does not activate stopped or archived sessions.


## Activity and attention observations

`activity.list` embeds the ordinary catalog filters, sort and page fields at the
request's top level and additionally requires `server_id`, `reasons` and
`scan_limit` (1–4096). An empty reason list returns all matching sessions. A
nonempty list selects sessions with at least one matching attention reason.
The server rejects an authorized matching catalog larger than the scan bound
before immutable state reads; narrow the query rather than assuming a truncated
result is complete. Current visibility and both read scopes are checked on every
request. Explicit organization filters retain `organization.view` requirements.

Activity rows carry a `summary` built from `Session_activity_summary`: host-qualified
session identity, display metadata, creator/timestamps, revision counters, desired
and closed observed status, explicit execution host/liveness/persistence policy,
organization/archive metadata and optional operation
ID/generation/kind/closed status. Foreground operation statuses preserve starting,
running, cancelling, completed, failed, cancelled and interrupted as distinct
states; work-only waiting/unsupported states are rejected. The wire contains no full session specification,
prompt/workspace configuration, raw failure object or interruption text. The
checked catalog is an internal authorization/projection input.

`session.work` requires a host-qualified `session` and ordinary page fields. Rows
contain generation, typed work key, sanitized status, delivery state and revision;
job keys additionally contain the retained attempt. Payloads, results, errors,
arguments and credentials are absent. Rich existing job/schedule methods keep
`session.message.send` requirements. These queries never attach or load execution
resources, invoke a provider, schedule work, acknowledge completion or answer an
approval. Unloaded and restarted immutable reads report transient state
`unavailable`; this does not assert zero active calls or completed work.

Attention is an observation of retained owners, with Approval, Input_required,
Failure and Completion_pending reasons. Reading does not resolve an attention
row or record a human-seen acknowledgement. Session failure and foreground
operation failure are separate source facts and may both appear; each entity/reason
key appears once. Failed or interrupted retained operations contribute operation
failure attention even when the snapshot failure field is absent. Client bookmarks may be local display
state, but must not conceal unresolved owner state. Pending expired approvals are
reported as expired; fresh answers at or after the deadline are rejected before
choice/grant resolution. A historical successful idempotent reply remains an
historical outcome and is not a new approval.

Paging preserves catalog sort (activity) or typed work key order (work). Cursors
bind the current principal/scopes, host/query, exact observations and organization
revision for activity. Changed observations or organization revision require
refresh with an explicit conflict; another principal/query or host restart
invalidates the cursor. No cursor grants authority or retains server resources.

`job.cancel` accepts optional `expected_generation` and `expected_attempt`, both
or neither; `schedule.cancel` accepts optional `expected_generation`. Fresh actor
admission compares supplied occurrence witnesses atomically with cancellation.
Omission keeps established cancel-current-ID semantics. The typed
`Agent_client.Activity_views` helpers require a retained row, verify the
connection's initialized host and always supply witnesses. A successful retry
returns its original receipt after current authorization; it must not cancel a
new attempt that happens to share a work ID.

## Explicit run admission

`session.run.start` admits a `single_turn` or `workflow` run through the session's
existing runtime. The request includes the current writable attachment,
generation, expected session revision, input and idempotency key. The host captures
the actual compiled orchestration source and current authorization; clients do not
provide executable source identities or reconstruct authority from receipts.

Input is either a user submission or `authored_start`. The latter requires the
genuine, unconsumed `Session_start` capability; it cannot replay initialization of
an existing runtime. The host checks the original revision before loading a cold
runtime. Only constructor and input reservations belonging to that admission may
advance its tracked revision. Unrelated changes invalidate the attempt.

Admission returns a durable `Run_receipt`. Retry and `command.receipt` lookup use
the exact original principal, key and request, with current authorization checked
again. Matching receipt lookup precedes input parsing and history allocation.
An uncertain write remains subject to receipt reconciliation; an unavailable or
pending result does not authorize a new key or a repeated execution.

The admitted workflow's authority belongs to the host and remains subject to its
original authentication and current policy. Disconnecting a client does not grant
new authority or itself finish the workflow. ChatML orchestration determines its
subsequent run actions through the native run operations. Admission is not proof
of successful completion; clients must inspect subsequent retained outcomes.

### Manual authored Runs in a fresh child

Negotiate `sessions.fresh_authored_runs.v1` on a configured authored runtime.
`session.run.fresh_query` with `offers` enumerates the current parent's
eligible, already installed authored workers. The request names the exact
host-qualified parent and generation. The current writer must also be allowed
to create a session and send messages. Offers identify the parent revision,
declared worker, captured revision and digest, and one supported Run mode.
The host keeps source bytes, paths and private capability pins inside its
actual source lease. The offer is data and does not grant permission.

Select one exact offer and generate an original request key. Preserve both
before sending `session.run.start_fresh`. The intent binds the captured
source, chosen mode and explicit `authored_start` input. It has no ordinary
message text. Supply the current physical parent writer separately. The host
rechecks its permission and exact source, reserves the child's identity
durably, and publishes the reciprocal parent/child association. It then uses
the child's own Run admission with that child's current expected revision.
Once the child commits Run admission, an interrupted parent connection does
not cancel the child's authorized startup. The parent keeps its own separate
operation and Run state.

The result is `admitted`, `partial`, `rejected`, or `uncertain`. A
partial receipt distinguishes a reserved identity from a durably created
and linked child. Only `run_admitted` supplies a positive original Run
admission. Its eventual terminal evidence describes the same child and Run.
A rejected request was refused before durable reservation. An uncertain
request needs reconciliation. Reusing a key with another selection returns
an idempotency conflict.

After loss of the original reply, read `session.run.fresh_query` with
`receipt` on a currently authenticated connection to the same host. Send
only the original parent, key and intent digest. The host checks the original
principal, current visibility, parent generation and pinned source revision,
then reads its creation ledger and the child's original durable Run evidence.
This query never attaches, recovers
for execution, creates, or activates a child. An unavailable receipt is
insufficient grounds to start again. The same key cannot create a different
child or restart an uncertain earlier admission.

## Inspect and control persistent Goals

After initializing a connection, check its advertised features. A host offering
`sessions.goals` accepts `session.goals` and `session.goal`. Supply the host
and session reference returned by that connection. These reads work without
attaching or starting a Workflow. They return the Goal's objective, progress
and disposition, with available accounting for its own and descendant work.
Unknown usage and pending reservations remain visible. A missing account means
that accounting is unavailable. Current Run details have their own visibility
requirements. On an inspection-only host, a recorded stop is reported as
`stopped`. A last-known idle or running session without a current execution
owner is reported as `unavailable`. Its retained Goal data can still be read.
On an execution-enabled host, an authorized reader may see a stopped Goal's
nonterminal Run as `retained`, with its saved Run ID and revision. An attached
writer can use those values to request Resume when the host offers that action.

On a host advertising `sessions.goal_control`, attach a writer to the session,
then read the Goal again using that attachment. Attaching advances the session
revision. Use the resulting revisions, source and permitted actions to prepare
the command. The host checks authorization and the recorded state again when
handling it.

| Method | What the acknowledgement tells you |
| --- | --- |
| `session.goal.command` | The host committed a metadata change, such as progress, Hold or Abandon. Hold pauses future Goal continuation. Cancellation of work already admitted uses its own control. |
| `session.goal.start` | Start requests a new Workflow episode. Its admission receipt identifies that Run. Read the Goal or Run again to observe its eventual outcome. |
| `session.goal.resume` | Resume targets the existing held episode. The result distinguishes a retained acknowledgement, a continuation that started or is waiting, and a settled Run. |

Keep the original key and immutable command before sending a mutation. If the
reply is lost, reconnect to the same host, acquire a writer for the same
session and resend the original command with that attachment. Preserve the
original revisions and source. A new key describes a new intent.

For an acknowledged Start, the reply includes the Run admission receipt and
`association_sha256`. The typed client checks that the receipt matches the
original session, generation, session revision, workflow input, key and
principal. It also checks that the association matches the selected Goal, Goal
and catalog revisions, and source. An uncertain admission carries no receipt.
Use `Agent_client.Goal_controls` for these checks in a headless or interactive
client.

ChatMD authors can manage the same Goals from a moderator callback. See
[selected native Goal tools](../guide/native-goal-metadata.md).

### Supply input to a waiting Goal Run

A current writer that also has transcript access can use Goal operator input
after negotiating `sessions.goal_operator_input.v1`. The two operations use the
same verified host, session and current writer attachment as the other Goal
controls. A peer without this feature offers no operator input action. Legacy
Goal Start, Hold, Resume and automatic wakes retain their existing behavior.

| Method | Contract |
| --- | --- |
| `session.goal.input_query` | Read either an exact Goal's input offer or the current principal's receipt for an original, unchanged input intent. Neither query starts the runtime or changes the session. |
| `session.goal.submit_input` | Admit one prepared plain-text input at the exact offered checkpoint. The host writes its canonical user item, owned Turn and checkpoint disposition together. |

An offer carries the bounded authored reason and the exact host-qualified
session, Goal, Run, installed source and moderator execution. It includes the
observed durable event sequence and configuration, Goal catalog, Goal and Run
revisions. Only a settled, enabled existing Goal with its exact pending operator
checkpoint can offer this action. An automatic job, timer or subscription wait,
a held Goal or a superseded checkpoint supplies no offer. This action continues
the same Run through a new canonical user Turn. The authored callback has
already committed its checkpoint when the host makes the offer.

Create an immutable intent with `Goal_operator_input.Intent.create`. Keep its
exact UTF-8 text, including whitespace, its offered selection and original
idempotency key. The input is nonblank and at most 16 KiB. Retrying on a fresh
attachment keeps the original intent. The host rejects reuse of its key with
different bytes. It rechecks current authorization, the actual writer, source,
checkpoint, settled work and current Goal policy at serialized admission.
Existing inherited Turn accounting still applies.

An admitted acknowledgement records the principal, key, exact intent digest,
canonical history ID, operation ID and session revision. This proves admission
only. Observe the Run and operation for execution progress or completion.
A retained result describes the original successful write. A rejection is
definitive before admission. An interrupted transport or uncertain
acknowledgement leaves the original outcome unresolved. Use
`Agent_client.Goal_controls.operator_input_receipt` after verified reconnect
to recover the original operation without repeating it. The original receipt
remains authoritative after another checkpoint or Turn under the same Run.
A missing receipt leaves the original outcome unconfirmed. Refusal on a later
attempt, including because authority was lost, does not settle the first attempt.

## Inspect and control recurring schedules

A host advertising `sessions.recurrences` accepts four read methods on the
controller session. `session.recurrences` lists its definitions and
`session.recurrence` reads one definition. Use `session.recurrence.status` to
inspect the planner and next due time. Use `session.recurrence.history` to see
which occurrences reached a Run and what happened to them. Each read checks
current visibility, including separate access to the target.

`sessions.recurrence_control` enables `session.recurrence.command`. Obtain a
writer attachment before sending Create, Edit, Enable, Pause or Retire. Create
leaves a schedule paused. On a lost reply, reconnect as the same principal and
resubmit the original intent, revisions and key with a current writer attachment.
The receipt acknowledges the definition change. With
`sessions.recurrence_acknowledgement` also negotiated, a response error can carry
`data.reason = "recurrence_acknowledgement_unavailable"`. This means the host
could not verify or disclose the original receipt after processing. Preserve
the original intent even when the error is nonretryable. See the [headless
client example](recurring-automation.md#inspect-a-controller-from-a-headless-client)
for the typed OCaml interface.

## Retained run inspection

`session.runs` lists immutable, payload-free run views for a host-qualified session;
`session.run` looks up one exact run ID. Both are reads: they do not attach, load a
runtime, start work or replay orchestration. Current transcript and security scopes
and session visibility are required on every request. Full run views additionally
require the original run principal or actual session administrator authority.
Foreign-principal rows are filtered before paging. Signed cursors bind the current
principal, scopes, host/session, query and observed data; changed authority or data
requires a fresh page rather than reuse of cached disclosure.

A view contains the committed lifecycle, source generation/installation epoch,
owned occurrence proofs, pending action intent and retained admission/terminal
receipts when available. Receipt absence does not rewrite the committed lifecycle.
An unavailable lookup is not evidence that the host terminated a run.

A client can request `sessions.run_operator_input_checkpoint.v1` in Initialize.
A selected connection can read a waiting Run with an `operator_input` occurrence
containing the host-issued checkpoint ID and bounded authored reason. Existing
Run scopes and visibility still apply. A client that does not select the feature
receives `unavailable` for a lookup of that Run and its listing omits the affected
row. Automatic waits keep their existing representation. Goal inspection still
reports the associated Run as Waiting. Ordinary Goal Resume preserves the wait
and supplies no operator input. On restart, the host preserves a passive wait
only while the same Goal, source installation, completed callback, and fully
settled owned work still prove it. Generation replacement retires the old wait.

Result references retain exact operation history IDs or job generation/attempt,
actual terminal outcome and artifact metadata. A failed first attempt can remain
referenced while a second attempt runs; it is not a successful run completion.
References contain no tool/provider payload and confer no content-read authority.
The owning result service rechecks current access; expired underlying content can
be unavailable while the immutable terminal evidence remains unchanged.

`Agent_client.Run_views` provides transport-neutral page and lookup helpers and a
scoped watch callback for the caller's existing subscribed `Session_handle`. Install
the callback before its initial snapshot. The supplied Eio switch owns one read
refresh fiber; revisions coalesce into one pending refresh. Stale projection and
fresh authorization failures go to `on_error`; callback failure and cancellation
propagate through that scope. Closing the scope makes its callback inert. The watch
does not acquire a second notification reader, attach, activate execution or retry
an uncertain mutation. Resnapshotting at the same revision still rechecks current
authority after a stale observation.

## Pending input timing and recovery

`session.send_message` optionally accepts `timing: "after_current_operation"`.
The omitted/default `safe_boundary` retains existing behavior. The host captures
the actual running turn identity and generation; after-current input becomes
eligible only after matching terminal or explicit recovery evidence. If there
is no active turn, after-current input waits for an idle-start boundary. The
single FIFO queue never skips a blocked earlier input, including direct idle
submission and notification starts. Stop or cancellation retains queued input;
source reset/replacement records explicit retirement under its selected policy.

Pending revision is independent of streaming session revision. Controls also
compare the occurrence's content revision. Cancellation, replacement and worker
adoption serialize through the actor. A known adopted winner returns its current
scoped canonical occurrence without editing or cancelling it. Unknown legacy
submitting provenance fails ownership checks; current writer permission cannot
supply missing provenance. Private ownership and storage custody never appear in
these public query results.

Disposition retention uses an independent 4096-outcome production limit, shared
by live admission and restart recovery. Notification, delegation and command
receipt settings do not change this policy. `unavailable` means retained outcome evidence
cannot establish the submission's outcome; it is never permission to resubmit.
An adopted result with no current occurrence still establishes known adoption.
The client connection retains the original control command and uses ordinary
command-receipt reconciliation for uncertain replies. It does not reconstruct a
submission from a public transcript or mint a replacement idempotency key during
reconciliation. Combined history edit-and-continue or continuation with pending input fails with
`pending_input_conflict`; callers may inspect/control that queue explicitly.

## Conversation text search

`session.search` combines the ordinary catalog filters with a host-qualified
`server_id`, `term`, and `scan_limit`. `page.limit` counts hits (1–100), while
`scan_limit` counts examined canonical positions (1–512), including excluded
entries and misses. Use `Created_at`/`Ascending`; equal timestamps use the catalog's
stable session-ID ordering, followed by chronological canonical entry order.
Project, collection, workspace, label and archived-session selectors retain their
ordinary intersection semantics.

Search is literal substring matching with ASCII case folding; non-ASCII text is
matched exactly. It is not regex, fuzzy, semantic or attachment-body search. The
term must be valid UTF-8 and at most 256 bytes. A canonical entry contributes at
most one hit, from its first matching readable text or refusal part. Multimodal
text captions are included, but image URLs and attachment contents are not read.
System/developer content, the initial authored prompt prefix, reasoning, tools,
provider metadata, runtime/moderator content, deferred drafts, and retired
edit/reset/compaction archives are excluded. An archived **session** may still be
selected: its current canonical conversation is different from a historical
conversation archive.

Each page examines at most 64 sessions and the requested position count. Raw
payload examination admits 6 MiB plus at most one 2 MiB boundary probe. Sources
are limited to 65536 canonical positions and each examined payload to 2 MiB;
malformed, oversized or unsupported source data produces an explicit error,
never an empty successful shard. Hits include host/session identity, generation,
canonical history ID, content revision, original content-part index, and a plain
UTF-8 snippet. Highlight offsets and lengths are UTF-8 **bytes**, both on Unicode
scalar boundaries. Service snippets are at most 512 bytes; clients must render
plain text without interpreting HTML or terminal escapes. Session revisions use
canonical decimal strings. There is no exact total-count claim.

Follow `next_cursor` even when `hits` is empty. Only `reached_end` means traversal
is complete. Signed cursors bind the principal, query, filters, organization
revision and observed source basis. Query/principal changes, tampering or host
restart expire a cursor; changed source state returns `Conflict` with
`refresh_required`. Clients explicitly restart a query rather than looping
indefinitely while a session is streaming. The host reauthorizes and revalidates
all candidate hits before disclosure.

`session.search.navigate` accepts the original query and a hit. The supplied
snippet grants no authority and is not reused; the query's pagination cursor is
ignored. The host reapplies current visibility and filters and looks up the
canonical ID. `Current` returns a freshly generated hit and at most five
chronological canonical positions centered on it, omitting excluded positions.
Each context entry contains at most 2048 UTF-8 bytes of selected text with an
explicit truncation flag. `Changed` reports a newer current content revision;
`Unavailable` means the original occurrence is no longer a readable matching
current target. Permission denial is a normal `Permission_denied` error. Neither
navigation nor search opens retained historical evidence as a fallback.

These reads never start inference or activate an unloaded session. The host's
private in-memory projection cache is disposable, bounded, and contains only
selected readable text. Defaults allow 8 MiB of conservative accounted storage,
256 entries total and 32 per session. Source revisions invalidate reuse;
authorization and current source identity are checked even for cache hits.
Restart or eviction rebuilds lazily without a new persistent transcript copy.
`Agent_client.Conversation_search` exposes the same page and navigation operations
through direct, socket, HTTP and stdio connections; desktop and TUI clients own
presentation and explicit refresh behavior.

### Shared client qualification boundaries

The shared client modules consume the same host contracts over direct, Unix,
HTTP and stdio connections. Feature transport conformance exercises the backend
methods across those transports; controlled-transport client expect tests exercise
helper dispatch, bounded paging, original uncertainty/receipt retention and the
exclusive notification-reader boundary. These are separate proofs. Client helpers
do not implement a second runtime, authority cache, local credential store or
frontend transcript mutation. Read-only and unsupported decisions remain typed
host errors, and reconnect never makes an unresolved receipt safe to replay.


## Explicit prompt dependency updates

`prompt.dependencies.status` accepts exactly `{}`. Its history is
`{"state":"tracked","generation":7}`, `{"state":"missing"}`, or
`{"state":"invalid"}`; publication is `available`, `busy`, `uncertain`, or
`closed`. The generation describes the last installed catalog history. During an
uncertain publication it does not prove the current durable generation or which
command caused it. Missing/invalid history is preserved, never treated as an empty
first admission.

An operator with `configuration.admin` can explicitly update 1..1024 distinct
prompt-definition IDs from the installed configuration. IDs are normalized into
canonical order. Empty sets, duplicate IDs, unknown fields and invalid generation
or key values reject; the host also rejects unknown/disabled targets, stale
history and missing/invalid history before source acquisition.

```json
{"jsonrpc":"2.0","id":"update-dependencies","method":"prompt.dependencies.update","params":{"definitions":["prd_main"],"expected_generation":7,"idempotency_key":"dependencies:main:7"}}
```

This is separate from organization `project.update`. The request supplies no
repository pins, source paths, credentials or tool grants. The host uses its
existing admitted source configuration and finite capture limits. A successful
result reports `previous_generation`, `generation` and the exact `targets` set.
Each target has an `outcome` of `{"state":"ready","revision":"prv_..."}` or
`{"state":"unavailable","reason":"source unavailable"}`. A published catalog
can mark a target unavailable while preserving its last successful dependency
history. The result advances the installed index generation once; existing
sessions retain their captured prompt revisions.

The client helpers are `Agent_client.Admin.dependency_selection_status` and
`Agent_client.Admin.update_dependencies`, over the existing typed connection and
all existing transports. Hosts without dependency administration return
`invalid_state`; wire support alone grants no administrative authority.

An interrupted update retains its exact method, normalized parameters and key.
Read `command.receipt` with that original request; it never executes the update.
A committed summary has kind `prompt_dependencies_updated` and the same bounded
result. Missing, unavailable or pending receipts do not establish noncommit and
must not trigger a new-key admission. Unknown publication leaves Protected
Pending, suppressing reexecution; current administrative authorization applies
to request, replay and receipt reads. Status reads remain useful while the result
is unknown, but cannot resolve an individual pending receipt from generation
alone. Do not automatically retry, initialize missing history or infer rollback
from cancellation. Durable baseline publication and terminal receipt completion
are separate writes; a lost receipt acknowledgment can follow a committed
catalog. See [operations](operations.md#explicit-dependency-selection) for operator
reconciliation.

## Seed a stopped conversation

`session.seed` accepts a complete validated `Session_seed.Request`: `spec`,
`code`, `transcript` and the original `idempotency_key`. The Spec names an authored
catalog definition and a currently permitted configured workspace, with
`start_immediately=false`. Catalog code selection names that same definition and
its exact expected prompt revision. Retained selection supplies the original
host/session/generation/canonical/lifecycle `Expected` anchor. A different key
creates a different conversation.

The transcript is already-converted neutral history, not ChatMD source. Its
canonical entries retain their supplied IDs, developer/user/assistant/tool roles,
ordered call relations, opaque provider fields, numeric spellings and high-water
mark. Redacted, malformed or nonzero-content-revision entries reject: retained
in-place edit metadata is not a fresh seed. A frontend may convert a user-edited
transcript into fresh neutral entries for this new conversation. Admission does
not execute transcript markup, reconstruct old tool receipts, rerun conversion or copy old
shell/moderator state. The existing 16 MiB encoded request ceiling remains; the
complete escaped first Created transaction must also fit the host's finite
journal profile before any layout allocation. Smaller structural/work limits
can reject a byte-valid request. There is no hidden upload or truncated-history
fallback. The reusable client entrypoint is `Agent_client.Session_handle.seed`.

A successful result is exactly `session_id`; the new session is stopped and
uninitialized. Attachment, explicit activation and authored/user run admission
remain separate authorized commands. Retained code may be used when current
source is unavailable, but its current definition metadata must exist and be
enabled. Its pinned profile digest and runtime policy must still match current
policy; drift rejects rather than retaining revoked privileges. Generated and
delegated Specs cannot become independent authored roots through this command.
The newly requested workspace is admitted under current policy; an old temporary
instance is never cloned by labels. Same-session resume remains a different
operation.

Hosts advertise `sessions.seed` only when their actual seed Factory is present.
An unsupported custom host omits it from initialize and server discovery and
returns `method_not_found`. Current original operator authorization governs
admission, replay and receipt reads, including retained-source visibility.

On interruption, preserve the complete original request and key. The existing
`command.receipt` returns `committed` with a `created_session` summary when the
exact durable Success is known. Pending, missing or unavailable receipts are not
permission to issue a new key or retry creation. A real audited first Created
can precede terminal receipt acknowledgment; bounded startup/receipt recovery
repairs only that exact initial creation and completes its original identity.
It does not activate a runtime. Unknown or conflicting evidence stays failed
closed. Original cancellation may follow publication and does not prove that
creation rolled back. See [operations](operations.md#stopped-transcript-admission).
