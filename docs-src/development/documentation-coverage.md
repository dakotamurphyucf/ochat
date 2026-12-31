# Documentation coverage ledger

Generated inventory for the current tree, not a claim that every historical code
example was executed. Regenerate with `docs_check --refresh ROOT`. Read the
[worklog](documentation-worklog.md) for actual verification and qualifications.
The [code/documentation audit](code-documentation-audit.md) records scope and boundaries.

## Specification sections

| Section | Source | Current owner | Disposition |
|---|---|---|---|
| Architecture: 1. Purpose | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 2. Normative language | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 3. Goals | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 4. Non-goals | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 5. Design principles | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 6. Terminology | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 7. System architecture | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 8. Execution modes | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 9. Workspace model | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 10. Prompt catalog and revisions | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 11. Server configuration | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 12. Session identity and persisted specification | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/operations.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 13. Session actor | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 14. Lifecycle operations | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 15. Runtime construction | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 16. History model | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 17. Foreground turn behavior | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 18. ChatML host behavior | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/chatml-orchestration.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 19. Permissions and approvals | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/permissions-and-security.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 20. Durable jobs and schedules | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/chatml-orchestration.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 21. Persistence architecture | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/operations.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 22. Event model | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 23. Command protocol | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 24. Attachments, ownership, and multi-client behavior | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 25. HTTP transport | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 26. Stdio transport | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 27. TUI integration | [spec](../design/ochat-agent-server-spec.md) | [guide](../guide/chat_tui.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 28. Common client library | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 29. MCP relationship | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 30. Authentication and authorization | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/permissions-and-security.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 31. Security boundaries | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/permissions-and-security.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 32. Resource limits and fairness | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 33. Observability and audit | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 34. Shutdown behavior | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 35. Failure behavior summary | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 36. End-to-end behavior examples | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 37. Proposed module organization | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 38. Implementation phases | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 39. Testing requirements | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 40. Acceptance criteria | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Architecture: 41. Required invariants summary | [spec](../design/ochat-agent-server-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 1. Purpose | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 2. Implementation rules | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 3. Current codebase baseline | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 4. Target library graph | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 5. Protocol foundation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 6. Configuration implementation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 7. Prompt catalog and revision artifacts | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 8. Workspace implementation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 9. Quotas and workspace leases | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 10. Durable session data model | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 11. Store layout and filesystem ownership | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/operations.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 12. Journal format and transaction protocol | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 13. Snapshots, replay, and recovery | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/operations.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 14. Store indexes and list operations | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/operations.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 15. Idempotency implementation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 16. Blob storage | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 17. Session actor implementation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 18. Lifecycle transition implementation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 19. Runtime builder | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 20. Extracting the shared session controller | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 21. Foreground turn worker | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 22. User message submission | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 23. Compaction worker | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 24. Cancellation repair | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 25. ChatML moderator integration | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/chatml-orchestration.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 26. Follow-up budgets and scheduling | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 27. Generic permission gate | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/permissions-and-security.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 28. Shell runtime adapters | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../guide/chatmd-shell-host-integration.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 29. Durable job service | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/chatml-orchestration.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 30. Durable schedules | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/chatml-orchestration.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 31. Session registry | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/sessions-and-workspaces.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 32. Attachments and owner leases | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 33. Event implementation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 34. Protocol dispatcher | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 35. Exact command-handler behavior | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 36. Unix-socket transport | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 37. Stdio transport | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 38. HTTP transport | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 39. Common client library | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 40. Embedded server mode | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 41. TUI implementation and migration | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/operations.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 42. Daemon composition | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 43. Authentication | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/permissions-and-security.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 44. Authorization | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/permissions-and-security.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 45. Security implementation | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/permissions-and-security.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 46. Observability | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 47. Resource limits and fairness | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 48. Cache and artifact handling | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 49. Legacy session migration | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/operations.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 50. Configuration and protocol compatibility | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/protocol.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 51. Failure mapping | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 52. Testing architecture | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 53. Implementation phases | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 54. File-by-file change inventory | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 55. Operational CLI specification | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 56. Documentation deliverables | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 57. Architecture traceability | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 58. Implementation acceptance checklist | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 59. Non-negotiable implementation invariants | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |
| Implementation: 60. Final delivery artifacts | [spec](../design/ochat-agent-server-implementation-spec.md) | [guide](../agent-server/concepts.md) | Cross-reference; exact subcontracts also in protocol/interfaces. |

## Acceptance criteria

The 35 implementation acceptance criteria remain normative in
[section 58](../design/ochat-agent-server-implementation-spec.md#58-implementation-acceptance-checklist).
Documentation ownership follows: 1–4 concepts/path and shell host guides; 5–13
sessions/workspaces and operations; 14–19 orchestration and permissions; 20–21
operations; 22–27 protocol and transports; 28–29 TUI; 30–31 tools/MCP compatibility;
32–34 embedding, security and operations; 35 testing. This is documentation
coverage, not a fresh assertion that every historical acceptance gate ran here.

## Contract inventories

All supported methods, scopes, events and typed payloads are indexed in the
[protocol](../agent-server/protocol.md) and generated [types](../agent-server/protocol-types.md).
All eight routes are in [HTTP](../agent-server/transports/http.md).
[Configuration](../agent-server/configuration.md), [environment](../agent-server/environment.md),
and [executable references](../bin/chat_tui.doc.md) own operator settings.


## Public agent interfaces

| Surface | Source | Guide | Coverage |
|---|---|---|---|
| `lib/agent_client/activity_views.mli` | [contract](../../lib/agent_client/activity_views.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/admin.mli` | [contract](../../lib/agent_client/admin.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/authoring.mli` | [contract](../../lib/agent_client/authoring.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_client/authoring_bundle.mli` | [contract](../../lib/agent_client/authoring_bundle.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_client/authoring_connection.mli` | [contract](../../lib/agent_client/authoring_connection.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_client/blob_download.mli` | [contract](../../lib/agent_client/blob_download.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/canonical_export.mli` | [contract](../../lib/agent_client/canonical_export.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/catalog.mli` | [contract](../../lib/agent_client/catalog.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/completion_view.mli` | [contract](../../lib/agent_client/completion_view.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/connection.mli` | [contract](../../lib/agent_client/connection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/conversation_search.mli` | [contract](../../lib/agent_client/conversation_search.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/developer_connection.mli` | [contract](../../lib/agent_client/developer_connection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/developer_repl_connection.mli` | [contract](../../lib/agent_client/developer_repl_connection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/developer_trace_connection.mli` | [contract](../../lib/agent_client/developer_trace_connection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/fresh_runs.mli` | [contract](../../lib/agent_client/fresh_runs.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/goal_controls.mli` | [contract](../../lib/agent_client/goal_controls.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/in_memory.mli` | [contract](../../lib/agent_client/in_memory.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/inference_views.mli` | [contract](../../lib/agent_client/inference_views.mli) | [integration](../lib/inference-observations.md) | Public interface + current host guide. |
| `lib/agent_client/ingress.mli` | [contract](../../lib/agent_client/ingress.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/instruction_controls.mli` | [contract](../../lib/agent_client/instruction_controls.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/live_projection.mli` | [contract](../../lib/agent_client/live_projection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/page_enumeration.mli` | [contract](../../lib/agent_client/page_enumeration.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/projection.mli` | [contract](../../lib/agent_client/projection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/provider_login.mli` | [contract](../../lib/agent_client/provider_login.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/provider_observation.mli` | [contract](../../lib/agent_client/provider_observation.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/reconnect.mli` | [contract](../../lib/agent_client/reconnect.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/recovery_windows.mli` | [contract](../../lib/agent_client/recovery_windows.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/recurrence_controls.mli` | [contract](../../lib/agent_client/recurrence_controls.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/run_receipt_guard.mli` | [contract](../../lib/agent_client/run_receipt_guard.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/run_views.mli` | [contract](../../lib/agent_client/run_views.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/session_commands.mli` | [contract](../../lib/agent_client/session_commands.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/session_handle.mli` | [contract](../../lib/agent_client/session_handle.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_client/transport.mli` | [contract](../../lib/agent_client/transport.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/activity.mli` | [contract](../../lib/agent_protocol/activity.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/activity_query.mli` | [contract](../../lib/agent_protocol/activity_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/audit.mli` | [contract](../../lib/agent_protocol/audit.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring.mli` | [contract](../../lib/agent_protocol/authoring.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_analysis.mli` | [contract](../../lib/agent_protocol/authoring_analysis.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_assistance.mli` | [contract](../../lib/agent_protocol/authoring_assistance.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_bundle.mli` | [contract](../../lib/agent_protocol/authoring_bundle.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_bundle_basis.mli` | [contract](../../lib/agent_protocol/authoring_bundle_basis.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_bundle_basis_common.mli` | [contract](../../lib/agent_protocol/authoring_bundle_basis_common.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_bundle_basis_document.mli` | [contract](../../lib/agent_protocol/authoring_bundle_basis_document.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_bundle_basis_project.mli` | [contract](../../lib/agent_protocol/authoring_bundle_basis_project.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_codec.mli` | [contract](../../lib/agent_protocol/authoring_codec.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_common.mli` | [contract](../../lib/agent_protocol/authoring_common.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_context.mli` | [contract](../../lib/agent_protocol/authoring_context.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_context_core.mli` | [contract](../../lib/agent_protocol/authoring_context_core.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_document.mli` | [contract](../../lib/agent_protocol/authoring_document.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_guidance.mli` | [contract](../../lib/agent_protocol/authoring_guidance.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_reference.mli` | [contract](../../lib/agent_protocol/authoring_reference.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_source_read.mli` | [contract](../../lib/agent_protocol/authoring_source_read.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/authoring_wire.mli` | [contract](../../lib/agent_protocol/authoring_wire.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/blob.mli` | [contract](../../lib/agent_protocol/blob.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/bounded_history.mli` | [contract](../../lib/agent_protocol/bounded_history.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/chatml_identifier.mli` | [contract](../../lib/agent_protocol/chatml_identifier.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/command.mli` | [contract](../../lib/agent_protocol/command.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/command_receipt.mli` | [contract](../../lib/agent_protocol/command_receipt.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/completion.mli` | [contract](../../lib/agent_protocol/completion.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/completion_contract.mli` | [contract](../../lib/agent_protocol/completion_contract.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/completion_projection.mli` | [contract](../../lib/agent_protocol/completion_projection.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/delivery.mli` | [contract](../../lib/agent_protocol/delivery.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/delivery_subscription_binding.mli` | [contract](../../lib/agent_protocol/delivery_subscription_binding.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer.mli` | [contract](../../lib/agent_protocol/developer.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_agent_artifact.mli` | [contract](../../lib/agent_protocol/developer_agent_artifact.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_approval.mli` | [contract](../../lib/agent_protocol/developer_approval.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_codec.mli` | [contract](../../lib/agent_protocol/developer_codec.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_command_id.mli` | [contract](../../lib/agent_protocol/developer_command_id.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_common.mli` | [contract](../../lib/agent_protocol/developer_common.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_job.mli` | [contract](../../lib/agent_protocol/developer_job.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_model_call.mli` | [contract](../../lib/agent_protocol/developer_model_call.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_receipt.mli` | [contract](../../lib/agent_protocol/developer_receipt.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_repl_wire.mli` | [contract](../../lib/agent_protocol/developer_repl_wire.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_repl_wire_common.mli` | [contract](../../lib/agent_protocol/developer_repl_wire_common.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_repl_wire_completion.mli` | [contract](../../lib/agent_protocol/developer_repl_wire_completion.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_repl_wire_result.mli` | [contract](../../lib/agent_protocol/developer_repl_wire_result.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_repl_wire_task.mli` | [contract](../../lib/agent_protocol/developer_repl_wire_task.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_trace_wire.mli` | [contract](../../lib/agent_protocol/developer_trace_wire.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/developer_wire.mli` | [contract](../../lib/agent_protocol/developer_wire.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/envelope.mli` | [contract](../../lib/agent_protocol/envelope.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/error.mli` | [contract](../../lib/agent_protocol/error.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/event.mli` | [contract](../../lib/agent_protocol/event.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/execution_owner.mli` | [contract](../../lib/agent_protocol/execution_owner.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/extension_capabilities.mli` | [contract](../../lib/agent_protocol/extension_capabilities.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/extension_status.mli` | [contract](../../lib/agent_protocol/extension_status.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/fresh_run.mli` | [contract](../../lib/agent_protocol/fresh_run.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal.mli` | [contract](../../lib/agent_protocol/goal.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_achievement.mli` | [contract](../../lib/agent_protocol/goal_achievement.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_budget.mli` | [contract](../../lib/agent_protocol/goal_budget.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_capacity.mli` | [contract](../../lib/agent_protocol/goal_capacity.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_command.mli` | [contract](../../lib/agent_protocol/goal_command.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_command_receipt.mli` | [contract](../../lib/agent_protocol/goal_command_receipt.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_control.mli` | [contract](../../lib/agent_protocol/goal_control.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_edit.mli` | [contract](../../lib/agent_protocol/goal_edit.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_episode.mli` | [contract](../../lib/agent_protocol/goal_episode.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_native_action_intent.mli` | [contract](../../lib/agent_protocol/goal_native_action_intent.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_native_control_request.mli` | [contract](../../lib/agent_protocol/goal_native_control_request.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_native_create_request.mli` | [contract](../../lib/agent_protocol/goal_native_create_request.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_native_request_codec.mli` | [contract](../../lib/agent_protocol/goal_native_request_codec.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_native_resume_intent.mli` | [contract](../../lib/agent_protocol/goal_native_resume_intent.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_native_start_intent.mli` | [contract](../../lib/agent_protocol/goal_native_start_intent.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_native_start_request.mli` | [contract](../../lib/agent_protocol/goal_native_start_request.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_operator_input.mli` | [contract](../../lib/agent_protocol/goal_operator_input.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_projection.mli` | [contract](../../lib/agent_protocol/goal_projection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_query.mli` | [contract](../../lib/agent_protocol/goal_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_resume_request.mli` | [contract](../../lib/agent_protocol/goal_resume_request.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_state.mli` | [contract](../../lib/agent_protocol/goal_state.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/goal_text.mli` | [contract](../../lib/agent_protocol/goal_text.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/grant.mli` | [contract](../../lib/agent_protocol/grant.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/health.mli` | [contract](../../lib/agent_protocol/health.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/history.mli` | [contract](../../lib/agent_protocol/history.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/history_budget.mli` | [contract](../../lib/agent_protocol/history_budget.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/history_edit.mli` | [contract](../../lib/agent_protocol/history_edit.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/history_text.mli` | [contract](../../lib/agent_protocol/history_text.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/host_invocation.mli` | [contract](../../lib/agent_protocol/host_invocation.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/host_job.mli` | [contract](../../lib/agent_protocol/host_job.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/id.mli` | [contract](../../lib/agent_protocol/id.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/idempotency_key.mli` | [contract](../../lib/agent_protocol/idempotency_key.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/inference_origin.mli` | [contract](../../lib/agent_protocol/inference_origin.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/inference_query.mli` | [contract](../../lib/agent_protocol/inference_query.mli) | [integration](../lib/inference-observations.md) | Public interface + current host guide. |
| `lib/agent_protocol/ingress.mli` | [contract](../../lib/agent_protocol/ingress.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/initialize.mli` | [contract](../../lib/agent_protocol/initialize.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/inline_image.mli` | [contract](../../lib/agent_protocol/inline_image.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/instruction_control.mli` | [contract](../../lib/agent_protocol/instruction_control.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/instruction_status.mli` | [contract](../../lib/agent_protocol/instruction_status.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/invocation.mli` | [contract](../../lib/agent_protocol/invocation.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/job.mli` | [contract](../../lib/agent_protocol/job.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/job_artifact.mli` | [contract](../../lib/agent_protocol/job_artifact.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/job_progress.mli` | [contract](../../lib/agent_protocol/job_progress.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/job_result_reference.mli` | [contract](../../lib/agent_protocol/job_result_reference.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_protocol/json_codec.mli` | [contract](../../lib/agent_protocol/json_codec.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/method_result.mli` | [contract](../../lib/agent_protocol/method_result.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/model_spawn_request.mli` | [contract](../../lib/agent_protocol/model_spawn_request.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/moderator_execution.mli` | [contract](../../lib/agent_protocol/moderator_execution.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/moderator_observer.mli` | [contract](../../lib/agent_protocol/moderator_observer.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/mutation_result.mli` | [contract](../../lib/agent_protocol/mutation_result.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/native_goal_action_conversion.mli` | [contract](../../lib/agent_protocol/native_goal_action_conversion.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/operation.mli` | [contract](../../lib/agent_protocol/operation.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/organization_group.mli` | [contract](../../lib/agent_protocol/organization_group.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/organization_request.mli` | [contract](../../lib/agent_protocol/organization_request.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/organization_result.mli` | [contract](../../lib/agent_protocol/organization_result.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/page.mli` | [contract](../../lib/agent_protocol/page.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/pending_control.mli` | [contract](../../lib/agent_protocol/pending_control.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/pending_input.mli` | [contract](../../lib/agent_protocol/pending_input.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/pending_query.mli` | [contract](../../lib/agent_protocol/pending_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/permission.mli` | [contract](../../lib/agent_protocol/permission.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/ping.mli` | [contract](../../lib/agent_protocol/ping.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/principal.mli` | [contract](../../lib/agent_protocol/principal.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/projection_codec.mli` | [contract](../../lib/agent_protocol/projection_codec.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/prompt.mli` | [contract](../../lib/agent_protocol/prompt.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/prompt_dependency_selection.mli` | [contract](../../lib/agent_protocol/prompt_dependency_selection.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/protocol_error.mli` | [contract](../../lib/agent_protocol/protocol_error.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/provider_operator.mli` | [contract](../../lib/agent_protocol/provider_operator.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/public.mli` | [contract](../../lib/agent_protocol/public.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/public_durable_event.mli` | [contract](../../lib/agent_protocol/public_durable_event.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/public_history.mli` | [contract](../../lib/agent_protocol/public_history.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/public_result.mli` | [contract](../../lib/agent_protocol/public_result.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/public_snapshot.mli` | [contract](../../lib/agent_protocol/public_snapshot.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/queue_producer.mli` | [contract](../../lib/agent_protocol/queue_producer.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_asset_read.mli` | [contract](../../lib/agent_protocol/recovery_asset_read.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_attempt_evidence.mli` | [contract](../../lib/agent_protocol/recovery_attempt_evidence.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_context_facts.mli` | [contract](../../lib/agent_protocol/recovery_context_facts.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_followup.mli` | [contract](../../lib/agent_protocol/recovery_followup.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_history_page.mli` | [contract](../../lib/agent_protocol/recovery_history_page.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_history_request.mli` | [contract](../../lib/agent_protocol/recovery_history_request.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_item_version.mli` | [contract](../../lib/agent_protocol/recovery_item_version.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_note_delivery_control.mli` | [contract](../../lib/agent_protocol/recovery_note_delivery_control.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_note_read.mli` | [contract](../../lib/agent_protocol/recovery_note_read.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_note_share_control.mli` | [contract](../../lib/agent_protocol/recovery_note_share_control.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_note_shared_read.mli` | [contract](../../lib/agent_protocol/recovery_note_shared_read.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_query.mli` | [contract](../../lib/agent_protocol/recovery_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_rollover_control.mli` | [contract](../../lib/agent_protocol/recovery_rollover_control.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_text_range.mli` | [contract](../../lib/agent_protocol/recovery_text_range.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_window.mli` | [contract](../../lib/agent_protocol/recovery_window.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recovery_wire.mli` | [contract](../../lib/agent_protocol/recovery_wire.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recurrence_control.mli` | [contract](../../lib/agent_protocol/recurrence_control.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recurrence_policy.mli` | [contract](../../lib/agent_protocol/recurrence_policy.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recurrence_query.mli` | [contract](../../lib/agent_protocol/recurrence_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/recurrence_schedule.mli` | [contract](../../lib/agent_protocol/recurrence_schedule.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run.mli` | [contract](../../lib/agent_protocol/run.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_action.mli` | [contract](../../lib/agent_protocol/run_action.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_input.mli` | [contract](../../lib/agent_protocol/run_input.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_limits.mli` | [contract](../../lib/agent_protocol/run_limits.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_query.mli` | [contract](../../lib/agent_protocol/run_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_receipt.mli` | [contract](../../lib/agent_protocol/run_receipt.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_result_reference.mli` | [contract](../../lib/agent_protocol/run_result_reference.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_source.mli` | [contract](../../lib/agent_protocol/run_source.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_start.mli` | [contract](../../lib/agent_protocol/run_start.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_wake.mli` | [contract](../../lib/agent_protocol/run_wake.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/run_work.mli` | [contract](../../lib/agent_protocol/run_work.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/schedule.mli` | [contract](../../lib/agent_protocol/schedule.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/schedule_provenance.mli` | [contract](../../lib/agent_protocol/schedule_provenance.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/scope.mli` | [contract](../../lib/agent_protocol/scope.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/search_hit.mli` | [contract](../../lib/agent_protocol/search_hit.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/search_navigation.mli` | [contract](../../lib/agent_protocol/search_navigation.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/search_page.mli` | [contract](../../lib/agent_protocol/search_page.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/search_query.mli` | [contract](../../lib/agent_protocol/search_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/search_snippet.mli` | [contract](../../lib/agent_protocol/search_snippet.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/search_term.mli` | [contract](../../lib/agent_protocol/search_term.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session.mli` | [contract](../../lib/agent_protocol/session.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_activity.mli` | [contract](../../lib/agent_protocol/session_activity.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_activity_summary.mli` | [contract](../../lib/agent_protocol/session_activity_summary.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_catalog.mli` | [contract](../../lib/agent_protocol/session_catalog.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_catalog_query.mli` | [contract](../../lib/agent_protocol/session_catalog_query.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_configuration.mli` | [contract](../../lib/agent_protocol/session_configuration.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_configuration_options.mli` | [contract](../../lib/agent_protocol/session_configuration_options.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_lifecycle.mli` | [contract](../../lib/agent_protocol/session_lifecycle.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_metadata.mli` | [contract](../../lib/agent_protocol/session_metadata.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_organization.mli` | [contract](../../lib/agent_protocol/session_organization.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_ref.mli` | [contract](../../lib/agent_protocol/session_ref.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_seed.mli` | [contract](../../lib/agent_protocol/session_seed.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_storage_semantics.mli` | [contract](../../lib/agent_protocol/session_storage_semantics.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/session_work.mli` | [contract](../../lib/agent_protocol/session_work.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/snapshot.mli` | [contract](../../lib/agent_protocol/snapshot.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/stored_completion.mli` | [contract](../../lib/agent_protocol/stored_completion.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/stream_error.mli` | [contract](../../lib/agent_protocol/stream_error.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/subscription.mli` | [contract](../../lib/agent_protocol/subscription.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/timestamp.mli` | [contract](../../lib/agent_protocol/timestamp.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/version.mli` | [contract](../../lib/agent_protocol/version.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_protocol/workspace.mli` | [contract](../../lib/agent_protocol/workspace.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_server/activity_projection.mli` | [contract](../../lib/agent_server/activity_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/activity_service.mli` | [contract](../../lib/agent_server/activity_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/ancestry_cleanup.mli` | [contract](../../lib/agent_server/ancestry_cleanup.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/authenticator.mli` | [contract](../../lib/agent_server/authenticator.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/authored_resources.mli` | [contract](../../lib/agent_server/authored_resources.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_analysis_index.mli` | [contract](../../lib/agent_server/authoring_analysis_index.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_analysis_publication.mli` | [contract](../../lib/agent_server/authoring_analysis_publication.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_analysis_wire.mli` | [contract](../../lib/agent_server/authoring_analysis_wire.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_admission.mli` | [contract](../../lib/agent_server/authoring_assistance_admission.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_capture.mli` | [contract](../../lib/agent_server/authoring_assistance_capture.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_declaration.mli` | [contract](../../lib/agent_server/authoring_assistance_declaration.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_document.mli` | [contract](../../lib/agent_server/authoring_assistance_document.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_lexical.mli` | [contract](../../lib/agent_server/authoring_assistance_lexical.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_local.mli` | [contract](../../lib/agent_server/authoring_assistance_local.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_paths.mli` | [contract](../../lib/agent_server/authoring_assistance_paths.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_project.mli` | [contract](../../lib/agent_server/authoring_assistance_project.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_assistance_source.mli` | [contract](../../lib/agent_server/authoring_assistance_source.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_checked_template.mli` | [contract](../../lib/agent_server/authoring_checked_template.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_checked_template_cache.mli` | [contract](../../lib/agent_server/authoring_checked_template_cache.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_checked_template_suggestion.mli` | [contract](../../lib/agent_server/authoring_checked_template_suggestion.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_configured_project_policy.mli` | [contract](../../lib/agent_server/authoring_configured_project_policy.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_configured_upload_policy.mli` | [contract](../../lib/agent_server/authoring_configured_upload_policy.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_activity.mli` | [contract](../../lib/agent_server/authoring_context_activity.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_assistance_service.mli` | [contract](../../lib/agent_server/authoring_context_assistance_service.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_bundle_service.mli` | [contract](../../lib/agent_server/authoring_context_bundle_service.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_methods.mli` | [contract](../../lib/agent_server/authoring_context_methods.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_methods_common.mli` | [contract](../../lib/agent_server/authoring_context_methods_common.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_methods_context.mli` | [contract](../../lib/agent_server/authoring_context_methods_context.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_methods_source.mli` | [contract](../../lib/agent_server/authoring_context_methods_source.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_owner.mli` | [contract](../../lib/agent_server/authoring_context_owner.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_projection.mli` | [contract](../../lib/agent_server/authoring_context_projection.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_service.mli` | [contract](../../lib/agent_server/authoring_context_service.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_service_core.mli` | [contract](../../lib/agent_server/authoring_context_service_core.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_context_testing.mli` | [contract](../../lib/agent_server/authoring_context_testing.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_document_row_preparation.mli` | [contract](../../lib/agent_server/authoring_document_row_preparation.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_document_script_route.mli` | [contract](../../lib/agent_server/authoring_document_script_route.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_document_selection_rebind.mli` | [contract](../../lib/agent_server/authoring_document_selection_rebind.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_document_selection_rows.mli` | [contract](../../lib/agent_server/authoring_document_selection_rows.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_entry_recomposition.mli` | [contract](../../lib/agent_server/authoring_entry_recomposition.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_host_policy.mli` | [contract](../../lib/agent_server/authoring_host_policy.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_installation.mli` | [contract](../../lib/agent_server/authoring_installation.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_instruction_sources.mli` | [contract](../../lib/agent_server/authoring_instruction_sources.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_native_policy.mli` | [contract](../../lib/agent_server/authoring_native_policy.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_options.mli` | [contract](../../lib/agent_server/authoring_options.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_parent_scope.mli` | [contract](../../lib/agent_server/authoring_parent_scope.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_project_access_configuration.mli` | [contract](../../lib/agent_server/authoring_project_access_configuration.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_project_declaration.mli` | [contract](../../lib/agent_server/authoring_project_declaration.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_project_metadata.mli` | [contract](../../lib/agent_server/authoring_project_metadata.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_project_overlay.mli` | [contract](../../lib/agent_server/authoring_project_overlay.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_provisional_index.mli` | [contract](../../lib/agent_server/authoring_provisional_index.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_script_selection.mli` | [contract](../../lib/agent_server/authoring_script_selection.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_selected_script_overlay.mli` | [contract](../../lib/agent_server/authoring_selected_script_overlay.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_semantic_document.mli` | [contract](../../lib/agent_server/authoring_semantic_document.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_semantic_error.mli` | [contract](../../lib/agent_server/authoring_semantic_error.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_semantic_prefix.mli` | [contract](../../lib/agent_server/authoring_semantic_prefix.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_semantic_project.mli` | [contract](../../lib/agent_server/authoring_semantic_project.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_semantic_query.mli` | [contract](../../lib/agent_server/authoring_semantic_query.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_semantic_service.mli` | [contract](../../lib/agent_server/authoring_semantic_service.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_semantic_template.mli` | [contract](../../lib/agent_server/authoring_semantic_template.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_source_host.mli` | [contract](../../lib/agent_server/authoring_source_host.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_standard_contracts.mli` | [contract](../../lib/agent_server/authoring_standard_contracts.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_upload_access_configuration.mli` | [contract](../../lib/agent_server/authoring_upload_access_configuration.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_upload_host.mli` | [contract](../../lib/agent_server/authoring_upload_host.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_upload_policy.mli` | [contract](../../lib/agent_server/authoring_upload_policy.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_upload_rebind.mli` | [contract](../../lib/agent_server/authoring_upload_rebind.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authoring_upload_validation.mli` | [contract](../../lib/agent_server/authoring_upload_validation.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/authorization.mli` | [contract](../../lib/agent_server/authorization.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/callback_disposal.mli` | [contract](../../lib/agent_server/callback_disposal.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/catalog_builder.mli` | [contract](../../lib/agent_server/catalog_builder.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/catalog_identity.mli` | [contract](../../lib/agent_server/catalog_identity.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/catalog_projection.mli` | [contract](../../lib/agent_server/catalog_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/cleanup_original_view.mli` | [contract](../../lib/agent_server/cleanup_original_view.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/command_handler.mli` | [contract](../../lib/agent_server/command_handler.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/config.mli` | [contract](../../lib/agent_server/config.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/config_diff.mli` | [contract](../../lib/agent_server/config_diff.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/config_parser.mli` | [contract](../../lib/agent_server/config_parser.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/config_validator.mli` | [contract](../../lib/agent_server/config_validator.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/config_watcher.mli` | [contract](../../lib/agent_server/config_watcher.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/configuration_choices.mli` | [contract](../../lib/agent_server/configuration_choices.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/configuration_options_service.mli` | [contract](../../lib/agent_server/configuration_options_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/connection_context.mli` | [contract](../../lib/agent_server/connection_context.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/constructor_inference_graph.mli` | [contract](../../lib/agent_server/constructor_inference_graph.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/daemon.mli` | [contract](../../lib/agent_server/daemon.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/delegated_policy_call.mli` | [contract](../../lib/agent_server/delegated_policy_call.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/delegated_policy_vector.mli` | [contract](../../lib/agent_server/delegated_policy_vector.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/delegated_runtime.mli` | [contract](../../lib/agent_server/delegated_runtime.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/delegation_lifecycle.mli` | [contract](../../lib/agent_server/delegation_lifecycle.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/dependency_administration.mli` | [contract](../../lib/agent_server/dependency_administration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/dependency_update_receipt.mli` | [contract](../../lib/agent_server/dependency_update_receipt.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/descendant_accounting_host.mli` | [contract](../../lib/agent_server/descendant_accounting_host.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_agent_source_runtime.mli` | [contract](../../lib/agent_server/developer_agent_source_runtime.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_approval_owner.mli` | [contract](../../lib/agent_server/developer_approval_owner.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_background_job_runner.mli` | [contract](../../lib/agent_server/developer_background_job_runner.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_capture_host.mli` | [contract](../../lib/agent_server/developer_capture_host.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_change_hub.mli` | [contract](../../lib/agent_server/developer_change_hub.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_child_agent_runner.mli` | [contract](../../lib/agent_server/developer_child_agent_runner.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_child_content_projection.mli` | [contract](../../lib/agent_server/developer_child_content_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_child_remote_content.mli` | [contract](../../lib/agent_server/developer_child_remote_content.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_child_selection.mli` | [contract](../../lib/agent_server/developer_child_selection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_claim_deadline.mli` | [contract](../../lib/agent_server/developer_claim_deadline.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_budgets.mli` | [contract](../../lib/agent_server/developer_command_budgets.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_execution.mli` | [contract](../../lib/agent_server/developer_command_execution.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_fallback.mli` | [contract](../../lib/agent_server/developer_command_fallback.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_lifecycle.mli` | [contract](../../lib/agent_server/developer_command_lifecycle.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_original.mli` | [contract](../../lib/agent_server/developer_command_original.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_portable.mli` | [contract](../../lib/agent_server/developer_command_portable.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_projection_fallback.mli` | [contract](../../lib/agent_server/developer_command_projection_fallback.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_recovery.mli` | [contract](../../lib/agent_server/developer_command_recovery.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_source.mli` | [contract](../../lib/agent_server/developer_command_source.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_startup.mli` | [contract](../../lib/agent_server/developer_command_startup.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_store_custody.mli` | [contract](../../lib/agent_server/developer_command_store_custody.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/developer_command_wire_receipt.mli` | [contract](../../lib/agent_server/developer_command_wire_receipt.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_endpoint.mli` | [contract](../../lib/agent_server/developer_endpoint.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_external_model_job.mli` | [contract](../../lib/agent_server/developer_external_model_job.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_external_model_transaction.mli` | [contract](../../lib/agent_server/developer_external_model_transaction.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_historical_source.mli` | [contract](../../lib/agent_server/developer_historical_source.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_host.mli` | [contract](../../lib/agent_server/developer_host.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_job_selected.mli` | [contract](../../lib/agent_server/developer_job_selected.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_job_staging.mli` | [contract](../../lib/agent_server/developer_job_staging.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_job_worker.mli` | [contract](../../lib/agent_server/developer_job_worker.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_live_resources.mli` | [contract](../../lib/agent_server/developer_live_resources.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_managed_tool_executor.mli` | [contract](../../lib/agent_server/developer_managed_tool_executor.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_method_authorization.mli` | [contract](../../lib/agent_server/developer_method_authorization.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/developer_model_job_runner.mli` | [contract](../../lib/agent_server/developer_model_job_runner.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_native_executor.mli` | [contract](../../lib/agent_server/developer_native_executor.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_native_permission.mli` | [contract](../../lib/agent_server/developer_native_permission.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/developer_portable_admission.mli` | [contract](../../lib/agent_server/developer_portable_admission.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_queued_issuer.mli` | [contract](../../lib/agent_server/developer_queued_issuer.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_repl_epoch.mli` | [contract](../../lib/agent_server/developer_repl_epoch.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_repl_projection.mli` | [contract](../../lib/agent_server/developer_repl_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_repl_registry.mli` | [contract](../../lib/agent_server/developer_repl_registry.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_repl_task_execution.mli` | [contract](../../lib/agent_server/developer_repl_task_execution.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_repl_task_original.mli` | [contract](../../lib/agent_server/developer_repl_task_original.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_repl_task_receipt.mli` | [contract](../../lib/agent_server/developer_repl_task_receipt.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_result_disclosure.mli` | [contract](../../lib/agent_server/developer_result_disclosure.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_root_mutation_gate.mli` | [contract](../../lib/agent_server/developer_root_mutation_gate.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_root_owner.mli` | [contract](../../lib/agent_server/developer_root_owner.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_root_source.mli` | [contract](../../lib/agent_server/developer_root_source.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_script_job_execution.mli` | [contract](../../lib/agent_server/developer_script_job_execution.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_script_job_service.mli` | [contract](../../lib/agent_server/developer_script_job_service.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/developer_startup_configuration.mli` | [contract](../../lib/agent_server/developer_startup_configuration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_startup_limits.mli` | [contract](../../lib/agent_server/developer_startup_limits.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_startup_policy.mli` | [contract](../../lib/agent_server/developer_startup_policy.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_terminal_queue.mli` | [contract](../../lib/agent_server/developer_terminal_queue.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/agent_server/developer_trace_page.mli` | [contract](../../lib/agent_server/developer_trace_page.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/developer_trace_retention.mli` | [contract](../../lib/agent_server/developer_trace_retention.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/developer_workspace_lifetime.mli` | [contract](../../lib/agent_server/developer_workspace_lifetime.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/dispatcher.mli` | [contract](../../lib/agent_server/dispatcher.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/disposal_report_data.mli` | [contract](../../lib/agent_server/disposal_report_data.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/embedded.mli` | [contract](../../lib/agent_server/embedded.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/embedded_host_cleanup.mli` | [contract](../../lib/agent_server/embedded_host_cleanup.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/embedded_local_template.mli` | [contract](../../lib/agent_server/embedded_local_template.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/fresh_run_service.mli` | [contract](../../lib/agent_server/fresh_run_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/fresh_run_source.mli` | [contract](../../lib/agent_server/fresh_run_source.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/goal_native_resume_dispatcher.mli` | [contract](../../lib/agent_server/goal_native_resume_dispatcher.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/goal_operator_service.mli` | [contract](../../lib/agent_server/goal_operator_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/goal_read_service.mli` | [contract](../../lib/agent_server/goal_read_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/goal_run_service.mli` | [contract](../../lib/agent_server/goal_run_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/graph_tracking.mli` | [contract](../../lib/agent_server/graph_tracking.mli) | [integration](../lib/inference-observations.md) | Public interface + current host guide. |
| `lib/agent_server/independent_cleanup.mli` | [contract](../../lib/agent_server/independent_cleanup.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/independent_eligibility.mli` | [contract](../../lib/agent_server/independent_eligibility.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/independent_resources.mli` | [contract](../../lib/agent_server/independent_resources.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/inference_query_budget.mli` | [contract](../../lib/agent_server/inference_query_budget.mli) | [integration](../lib/inference-observations.md) | Public interface + current host guide. |
| `lib/agent_server/initialization_capture.mli` | [contract](../../lib/agent_server/initialization_capture.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/initialization_capture_data.mli` | [contract](../../lib/agent_server/initialization_capture_data.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/instruction_operator_service.mli` | [contract](../../lib/agent_server/instruction_operator_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/instruction_sources.mli` | [contract](../../lib/agent_server/instruction_sources.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/job_capacity.mli` | [contract](../../lib/agent_server/job_capacity.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/job_scheduler.mli` | [contract](../../lib/agent_server/job_scheduler.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/job_scheduler_developer.mli` | [contract](../../lib/agent_server/job_scheduler_developer.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/local_selection.mli` | [contract](../../lib/agent_server/local_selection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/local_storage.mli` | [contract](../../lib/agent_server/local_storage.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/maintenance.mli` | [contract](../../lib/agent_server/maintenance.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/managed_output_cursor.mli` | [contract](../../lib/agent_server/managed_output_cursor.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/managed_output_page.mli` | [contract](../../lib/agent_server/managed_output_page.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_server/native_cleanup_observation.mli` | [contract](../../lib/agent_server/native_cleanup_observation.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/native_resource_authority.mli` | [contract](../../lib/agent_server/native_resource_authority.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/native_resource_lifetime.mli` | [contract](../../lib/agent_server/native_resource_lifetime.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/observed_session_attach.mli` | [contract](../../lib/agent_server/observed_session_attach.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/operator_manifest_grant.mli` | [contract](../../lib/agent_server/operator_manifest_grant.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/organization_membership_projection.mli` | [contract](../../lib/agent_server/organization_membership_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/organization_service.mli` | [contract](../../lib/agent_server/organization_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/original_cleanup_report.mli` | [contract](../../lib/agent_server/original_cleanup_report.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/pagination.mli` | [contract](../../lib/agent_server/pagination.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/pending_projection.mli` | [contract](../../lib/agent_server/pending_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/pending_service.mli` | [contract](../../lib/agent_server/pending_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/permission_review_service.mli` | [contract](../../lib/agent_server/permission_review_service.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/permission_scheduler.mli` | [contract](../../lib/agent_server/permission_scheduler.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/principal_projection.mli` | [contract](../../lib/agent_server/principal_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/project_source_configuration.mli` | [contract](../../lib/agent_server/project_source_configuration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/project_source_header.mli` | [contract](../../lib/agent_server/project_source_header.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/project_source_host.mli` | [contract](../../lib/agent_server/project_source_host.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/project_source_policy.mli` | [contract](../../lib/agent_server/project_source_policy.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/prompt_catalog_host.mli` | [contract](../../lib/agent_server/prompt_catalog_host.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/prompt_catalog_publication.mli` | [contract](../../lib/agent_server/prompt_catalog_publication.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/prompt_dependency_projection.mli` | [contract](../../lib/agent_server/prompt_dependency_projection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/provider_operator_port.mli` | [contract](../../lib/agent_server/provider_operator_port.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_asset_submission.mli` | [contract](../../lib/agent_server/recovery_asset_submission.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_capacity_configuration.mli` | [contract](../../lib/agent_server/recovery_capacity_configuration.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_capacity_host.mli` | [contract](../../lib/agent_server/recovery_capacity_host.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_followup_operator.mli` | [contract](../../lib/agent_server/recovery_followup_operator.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_history_host.mli` | [contract](../../lib/agent_server/recovery_history_host.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_history_native_host.mli` | [contract](../../lib/agent_server/recovery_history_native_host.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_note_delivery_operator.mli` | [contract](../../lib/agent_server/recovery_note_delivery_operator.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_note_delivery_service.mli` | [contract](../../lib/agent_server/recovery_note_delivery_service.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_note_operator_selection.mli` | [contract](../../lib/agent_server/recovery_note_operator_selection.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_note_read_operator.mli` | [contract](../../lib/agent_server/recovery_note_read_operator.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_note_share_operator.mli` | [contract](../../lib/agent_server/recovery_note_share_operator.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_note_shared_operator.mli` | [contract](../../lib/agent_server/recovery_note_shared_operator.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_parent.mli` | [contract](../../lib/agent_server/recovery_parent.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_window_operator.mli` | [contract](../../lib/agent_server/recovery_window_operator.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recovery_work.mli` | [contract](../../lib/agent_server/recovery_work.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_authored_source.mli` | [contract](../../lib/agent_server/recurrence_authored_source.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_automation_configuration.mli` | [contract](../../lib/agent_server/recurrence_automation_configuration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_automation_host.mli` | [contract](../../lib/agent_server/recurrence_automation_host.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_dispatcher.mli` | [contract](../../lib/agent_server/recurrence_dispatcher.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_execution_configuration.mli` | [contract](../../lib/agent_server/recurrence_execution_configuration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_execution_host.mli` | [contract](../../lib/agent_server/recurrence_execution_host.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_operator_service.mli` | [contract](../../lib/agent_server/recurrence_operator_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_operator_target.mli` | [contract](../../lib/agent_server/recurrence_operator_target.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_parent_configuration.mli` | [contract](../../lib/agent_server/recurrence_parent_configuration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_read_service.mli` | [contract](../../lib/agent_server/recurrence_read_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/recurrence_run_service.mli` | [contract](../../lib/agent_server/recurrence_run_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/result_retention.mli` | [contract](../../lib/agent_server/result_retention.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/retained_job_artifacts.mli` | [contract](../../lib/agent_server/retained_job_artifacts.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/retained_session.mli` | [contract](../../lib/agent_server/retained_session.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/run_read_service.mli` | [contract](../../lib/agent_server/run_read_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/run_start_service.mli` | [contract](../../lib/agent_server/run_start_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/runtime_callback_data.mli` | [contract](../../lib/agent_server/runtime_callback_data.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/runtime_native_scope.mli` | [contract](../../lib/agent_server/runtime_native_scope.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/runtime_owner.mli` | [contract](../../lib/agent_server/runtime_owner.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/runtime_resource_testing.mli` | [contract](../../lib/agent_server/runtime_resource_testing.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/schedule_scheduler.mli` | [contract](../../lib/agent_server/schedule_scheduler.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/search_cache.mli` | [contract](../../lib/agent_server/search_cache.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/search_cursor.mli` | [contract](../../lib/agent_server/search_cursor.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/search_entry.mli` | [contract](../../lib/agent_server/search_entry.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/search_service.mli` | [contract](../../lib/agent_server/search_service.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/search_source.mli` | [contract](../../lib/agent_server/search_source.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/search_text.mli` | [contract](../../lib/agent_server/search_text.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/session_capacity.mli` | [contract](../../lib/agent_server/session_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_catalog_policy.mli` | [contract](../../lib/agent_server/session_catalog_policy.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_disposal_report.mli` | [contract](../../lib/agent_server/session_disposal_report.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_factory.mli` | [contract](../../lib/agent_server/session_factory.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_factory_catalogs.mli` | [contract](../../lib/agent_server/session_factory_catalogs.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_helper_policy.mli` | [contract](../../lib/agent_server/session_helper_policy.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_lifecycle_receipts.mli` | [contract](../../lib/agent_server/session_lifecycle_receipts.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_lifecycle_service.mli` | [contract](../../lib/agent_server/session_lifecycle_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_policy_resource.mli` | [contract](../../lib/agent_server/session_policy_resource.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_projection.mli` | [contract](../../lib/agent_server/session_projection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_recovery_owner.mli` | [contract](../../lib/agent_server/session_recovery_owner.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/session_registry.mli` | [contract](../../lib/agent_server/session_registry.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_retention.mli` | [contract](../../lib/agent_server/session_retention.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/session_seed_admission.mli` | [contract](../../lib/agent_server/session_seed_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_seed_command.mli` | [contract](../../lib/agent_server/session_seed_command.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_seed_layout.mli` | [contract](../../lib/agent_server/session_seed_layout.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_seed_receipt.mli` | [contract](../../lib/agent_server/session_seed_receipt.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/session_seed_recovery.mli` | [contract](../../lib/agent_server/session_seed_recovery.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_server/start_scheduler.mli` | [contract](../../lib/agent_server/start_scheduler.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_server/startup_cleanup.mli` | [contract](../../lib/agent_server/startup_cleanup.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_server/subscribed_history_response.mli` | [contract](../../lib/agent_server/subscribed_history_response.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_server/work_projection.mli` | [contract](../../lib/agent_server/work_projection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/agent_session/active_calls.mli` | [contract](../../lib/agent_session/active_calls.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/actor_reply.mli` | [contract](../../lib/agent_session/actor_reply.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/administration.mli` | [contract](../../lib/agent_session/administration.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/agent_authority_scope.mli` | [contract](../../lib/agent_session/agent_authority_scope.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/agent_source_code_view.mli` | [contract](../../lib/agent_session/agent_source_code_view.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/authored_agent_binding.mli` | [contract](../../lib/agent_session/authored_agent_binding.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/authored_agent_call.mli` | [contract](../../lib/agent_session/authored_agent_call.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/authored_agent_source.mli` | [contract](../../lib/agent_session/authored_agent_source.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/authored_code_preparation.mli` | [contract](../../lib/agent_session/authored_code_preparation.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/authored_native_contract.mli` | [contract](../../lib/agent_session/authored_native_contract.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/authored_source_preparation.mli` | [contract](../../lib/agent_session/authored_source_preparation.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/authoring_context_tool.mli` | [contract](../../lib/agent_session/authoring_context_tool.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/agent_session/authoring_reference_scope.mli` | [contract](../../lib/agent_session/authoring_reference_scope.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/authoring_runtime.mli` | [contract](../../lib/agent_session/authoring_runtime.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/authoring_services.mli` | [contract](../../lib/agent_session/authoring_services.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/authoring_validation_tool.mli` | [contract](../../lib/agent_session/authoring_validation_tool.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/automatic_turn_budget.mli` | [contract](../../lib/agent_session/automatic_turn_budget.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/background_execution.mli` | [contract](../../lib/agent_session/background_execution.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/background_job_event.mli` | [contract](../../lib/agent_session/background_job_event.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/callback_cleanup.mli` | [contract](../../lib/agent_session/callback_cleanup.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/callback_cleanup_data.mli` | [contract](../../lib/agent_session/callback_cleanup_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/canonical_backend_binding_data.mli` | [contract](../../lib/agent_session/canonical_backend_binding_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/canonical_usage_fold.mli` | [contract](../../lib/agent_session/canonical_usage_fold.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/canonical_usage_update.mli` | [contract](../../lib/agent_session/canonical_usage_update.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/capacity_depth.mli` | [contract](../../lib/agent_session/capacity_depth.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/capacity_growth.mli` | [contract](../../lib/agent_session/capacity_growth.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/captured_agent_runner.mli` | [contract](../../lib/agent_session/captured_agent_runner.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/captured_child_source.mli` | [contract](../../lib/agent_session/captured_child_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/captured_recurrence_source.mli` | [contract](../../lib/agent_session/captured_recurrence_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/chatmd_export.mli` | [contract](../../lib/agent_session/chatmd_export.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/child_accounting.mli` | [contract](../../lib/agent_session/child_accounting.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/child_contributions.mli` | [contract](../../lib/agent_session/child_contributions.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/child_usage_capacity.mli` | [contract](../../lib/agent_session/child_usage_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/child_usage_snapshot.mli` | [contract](../../lib/agent_session/child_usage_snapshot.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/claimed_child_runtime.mli` | [contract](../../lib/agent_session/claimed_child_runtime.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/cleanup_diagnostic.mli` | [contract](../../lib/agent_session/cleanup_diagnostic.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/close_observation.mli` | [contract](../../lib/agent_session/close_observation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/compaction_archive.mli` | [contract](../../lib/agent_session/compaction_archive.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/configuration_capture.mli` | [contract](../../lib/agent_session/configuration_capture.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/configuration_policy.mli` | [contract](../../lib/agent_session/configuration_policy.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/configuration_transition.mli` | [contract](../../lib/agent_session/configuration_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/configuration_update.mli` | [contract](../../lib/agent_session/configuration_update.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/constructor_callback_checkpoint.mli` | [contract](../../lib/agent_session/constructor_callback_checkpoint.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/constructor_invocation_checkpoint.mli` | [contract](../../lib/agent_session/constructor_invocation_checkpoint.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/constructor_job_handoff.mli` | [contract](../../lib/agent_session/constructor_job_handoff.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/constructor_model_producer.mli` | [contract](../../lib/agent_session/constructor_model_producer.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/constructor_permission_checkpoint.mli` | [contract](../../lib/agent_session/constructor_permission_checkpoint.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_policy_caller.mli` | [contract](../../lib/agent_session/delegated_policy_caller.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_policy_caller_custody.mli` | [contract](../../lib/agent_session/delegated_policy_caller_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_policy_claim_state.mli` | [contract](../../lib/agent_session/delegated_policy_claim_state.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_policy_governance_data.mli` | [contract](../../lib/agent_session/delegated_policy_governance_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_policy_seed.mli` | [contract](../../lib/agent_session/delegated_policy_seed.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_runtime_load.mli` | [contract](../../lib/agent_session/delegated_runtime_load.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_usage.mli` | [contract](../../lib/agent_session/delegated_usage.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/delegated_usage_state.mli` | [contract](../../lib/agent_session/delegated_usage_state.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/delegation_authority.mli` | [contract](../../lib/agent_session/delegation_authority.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/delivery_ownership.mli` | [contract](../../lib/agent_session/delivery_ownership.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/developer_child_preflight.mli` | [contract](../../lib/agent_session/developer_child_preflight.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/developer_claimed_resource_owner.mli` | [contract](../../lib/agent_session/developer_claimed_resource_owner.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/developer_invocation_owner.mli` | [contract](../../lib/agent_session/developer_invocation_owner.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/developer_job_scope.mli` | [contract](../../lib/agent_session/developer_job_scope.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/developer_root_job_admission.mli` | [contract](../../lib/agent_session/developer_root_job_admission.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/durable_event_document.mli` | [contract](../../lib/agent_session/durable_event_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/durable_event_log.mli` | [contract](../../lib/agent_session/durable_event_log.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/execution_custody.mli` | [contract](../../lib/agent_session/execution_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/extensibility_native_tools.mli` | [contract](../../lib/agent_session/extensibility_native_tools.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/extension_clock.mli` | [contract](../../lib/agent_session/extension_clock.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/extension_invariants.mli` | [contract](../../lib/agent_session/extension_invariants.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/extension_stop.mli` | [contract](../../lib/agent_session/extension_stop.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/external_delivery_checkpoint.mli` | [contract](../../lib/agent_session/external_delivery_checkpoint.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/external_ingress.mli` | [contract](../../lib/agent_session/external_ingress.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/failed_startup_data.mli` | [contract](../../lib/agent_session/failed_startup_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/failed_startup_release_data.mli` | [contract](../../lib/agent_session/failed_startup_release_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/fork_tool_dispatch.mli` | [contract](../../lib/agent_session/fork_tool_dispatch.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/generated_definition.mli` | [contract](../../lib/agent_session/generated_definition.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/generated_session_request.mli` | [contract](../../lib/agent_session/generated_session_request.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/generated_session_tool.mli` | [contract](../../lib/agent_session/generated_session_tool.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/goal_accounting.mli` | [contract](../../lib/agent_session/goal_accounting.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_accounting_counter.mli` | [contract](../../lib/agent_session/goal_accounting_counter.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_accounting_document.mli` | [contract](../../lib/agent_session/goal_accounting_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_accounting_state.mli` | [contract](../../lib/agent_session/goal_accounting_state.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_accounting_stored.mli` | [contract](../../lib/agent_session/goal_accounting_stored.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/goal_accounts.mli` | [contract](../../lib/agent_session/goal_accounts.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_activation_policy.mli` | [contract](../../lib/agent_session/goal_activation_policy.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_activation_request.mli` | [contract](../../lib/agent_session/goal_activation_request.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_admission_policy.mli` | [contract](../../lib/agent_session/goal_admission_policy.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_catalog.mli` | [contract](../../lib/agent_session/goal_catalog.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_catalog_source.mli` | [contract](../../lib/agent_session/goal_catalog_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_causal_admission_custody.mli` | [contract](../../lib/agent_session/goal_causal_admission_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_causal_root_route.mli` | [contract](../../lib/agent_session/goal_causal_root_route.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_charge_admission.mli` | [contract](../../lib/agent_session/goal_charge_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_command.mli` | [contract](../../lib/agent_session/goal_command.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_command_admission.mli` | [contract](../../lib/agent_session/goal_command_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_command_receipt.mli` | [contract](../../lib/agent_session/goal_command_receipt.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_command_transition.mli` | [contract](../../lib/agent_session/goal_command_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_continuation_phase.mli` | [contract](../../lib/agent_session/goal_continuation_phase.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_control_transition.mli` | [contract](../../lib/agent_session/goal_control_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendant_admission_custody.mli` | [contract](../../lib/agent_session/goal_descendant_admission_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendant_branch.mli` | [contract](../../lib/agent_session/goal_descendant_branch.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendant_included.mli` | [contract](../../lib/agent_session/goal_descendant_included.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendant_occurrence.mli` | [contract](../../lib/agent_session/goal_descendant_occurrence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendant_pending.mli` | [contract](../../lib/agent_session/goal_descendant_pending.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendant_root_route.mli` | [contract](../../lib/agent_session/goal_descendant_root_route.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendants.mli` | [contract](../../lib/agent_session/goal_descendants.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendants_canonical.mli` | [contract](../../lib/agent_session/goal_descendants_canonical.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendants_capacity.mli` | [contract](../../lib/agent_session/goal_descendants_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendants_data.mli` | [contract](../../lib/agent_session/goal_descendants_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_descendants_ordered.mli` | [contract](../../lib/agent_session/goal_descendants_ordered.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_document.mli` | [contract](../../lib/agent_session/goal_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_episode_admission.mli` | [contract](../../lib/agent_session/goal_episode_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_execution_selection.mli` | [contract](../../lib/agent_session/goal_execution_selection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_host_turn_admission.mli` | [contract](../../lib/agent_session/goal_host_turn_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_ledger_reconciliation.mli` | [contract](../../lib/agent_session/goal_ledger_reconciliation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_native_actions.mli` | [contract](../../lib/agent_session/goal_native_actions.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_native_admission.mli` | [contract](../../lib/agent_session/goal_native_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_native_metadata_service.mli` | [contract](../../lib/agent_session/goal_native_metadata_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_native_metadata_tool.mli` | [contract](../../lib/agent_session/goal_native_metadata_tool.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_native_metadata_view.mli` | [contract](../../lib/agent_session/goal_native_metadata_view.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_native_start_association.mli` | [contract](../../lib/agent_session/goal_native_start_association.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_native_start_tool.mli` | [contract](../../lib/agent_session/goal_native_start_tool.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_operator_checkpoint.mli` | [contract](../../lib/agent_session/goal_operator_checkpoint.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_operator_input_admission.mli` | [contract](../../lib/agent_session/goal_operator_input_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_operator_input_receipts.mli` | [contract](../../lib/agent_session/goal_operator_input_receipts.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_contributions.mli` | [contract](../../lib/agent_session/goal_policy_contributions.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_contributions_capacity.mli` | [contract](../../lib/agent_session/goal_policy_contributions_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_contributions_carrier.mli` | [contract](../../lib/agent_session/goal_policy_contributions_carrier.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_contributions_data.mli` | [contract](../../lib/agent_session/goal_policy_contributions_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_contributions_update.mli` | [contract](../../lib/agent_session/goal_policy_contributions_update.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_ordered.mli` | [contract](../../lib/agent_session/goal_policy_ordered.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_receipt.mli` | [contract](../../lib/agent_session/goal_policy_receipt.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_policy_totals.mli` | [contract](../../lib/agent_session/goal_policy_totals.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_resume_admission.mli` | [contract](../../lib/agent_session/goal_resume_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_resume_request.mli` | [contract](../../lib/agent_session/goal_resume_request.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_root_policy.mli` | [contract](../../lib/agent_session/goal_root_policy.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_run_evidence.mli` | [contract](../../lib/agent_session/goal_run_evidence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_run_resolution.mli` | [contract](../../lib/agent_session/goal_run_resolution.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_run_settlement.mli` | [contract](../../lib/agent_session/goal_run_settlement.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_run_transition.mli` | [contract](../../lib/agent_session/goal_run_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_usage.mli` | [contract](../../lib/agent_session/goal_usage.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_wake_selection.mli` | [contract](../../lib/agent_session/goal_wake_selection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/goal_work_attribution.mli` | [contract](../../lib/agent_session/goal_work_attribution.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/history_codec.mli` | [contract](../../lib/agent_session/history_codec.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/history_continuation.mli` | [contract](../../lib/agent_session/history_continuation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/history_deletion.mli` | [contract](../../lib/agent_session/history_deletion.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/history_edit.mli` | [contract](../../lib/agent_session/history_edit.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/history_edit_transition.mli` | [contract](../../lib/agent_session/history_edit_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/history_id_source.mli` | [contract](../../lib/agent_session/history_id_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/history_retirement.mli` | [contract](../../lib/agent_session/history_retirement.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/host_permission_subject.mli` | [contract](../../lib/agent_session/host_permission_subject.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/host_turn_tracking.mli` | [contract](../../lib/agent_session/host_turn_tracking.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/idle_completion_write.mli` | [contract](../../lib/agent_session/idle_completion_write.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/inference_allocation.mli` | [contract](../../lib/agent_session/inference_allocation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/inference_graph_owner.mli` | [contract](../../lib/agent_session/inference_graph_owner.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/inference_ledger.mli` | [contract](../../lib/agent_session/inference_ledger.mli) | [integration](../lib/inference-observations.md) | Public interface + current host guide. |
| `lib/agent_session/inference_usage_count.mli` | [contract](../../lib/agent_session/inference_usage_count.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/ingress_creator_custody.mli` | [contract](../../lib/agent_session/ingress_creator_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/ingress_submission.mli` | [contract](../../lib/agent_session/ingress_submission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/initial_lifecycle_startup.mli` | [contract](../../lib/agent_session/initial_lifecycle_startup.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_admission.mli` | [contract](../../lib/agent_session/instruction_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_capture.mli` | [contract](../../lib/agent_session/instruction_capture.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_clear_capacity.mli` | [contract](../../lib/agent_session/instruction_clear_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_command.mli` | [contract](../../lib/agent_session/instruction_command.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_command_admission.mli` | [contract](../../lib/agent_session/instruction_command_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_guidance_text.mli` | [contract](../../lib/agent_session/instruction_guidance_text.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_native_admission.mli` | [contract](../../lib/agent_session/instruction_native_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_native_request.mli` | [contract](../../lib/agent_session/instruction_native_request.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_native_tool.mli` | [contract](../../lib/agent_session/instruction_native_tool.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_selection.mli` | [contract](../../lib/agent_session/instruction_selection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_selection_capacity.mli` | [contract](../../lib/agent_session/instruction_selection_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_selection_record.mli` | [contract](../../lib/agent_session/instruction_selection_record.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_service.mli` | [contract](../../lib/agent_session/instruction_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_source_port.mli` | [contract](../../lib/agent_session/instruction_source_port.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_source_request.mli` | [contract](../../lib/agent_session/instruction_source_request.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/instruction_transition.mli` | [contract](../../lib/agent_session/instruction_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/invocation_capabilities.mli` | [contract](../../lib/agent_session/invocation_capabilities.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/invocation_history.mli` | [contract](../../lib/agent_session/invocation_history.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/invocation_inference_provenance.mli` | [contract](../../lib/agent_session/invocation_inference_provenance.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/invocation_recovery.mli` | [contract](../../lib/agent_session/invocation_recovery.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/job_custody.mli` | [contract](../../lib/agent_session/job_custody.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/job_dependency.mli` | [contract](../../lib/agent_session/job_dependency.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/job_inference_provenance.mli` | [contract](../../lib/agent_session/job_inference_provenance.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/job_launch.mli` | [contract](../../lib/agent_session/job_launch.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/job_progress_buffer.mli` | [contract](../../lib/agent_session/job_progress_buffer.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/legacy_callback_runtime.mli` | [contract](../../lib/agent_session/legacy_callback_runtime.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/legacy_job_delivery.mli` | [contract](../../lib/agent_session/legacy_job_delivery.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/legacy_moderator_checkpoint.mli` | [contract](../../lib/agent_session/legacy_moderator_checkpoint.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/legacy_queue_checkpoint.mli` | [contract](../../lib/agent_session/legacy_queue_checkpoint.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/legacy_queue_custody.mli` | [contract](../../lib/agent_session/legacy_queue_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/legacy_schedule_custody.mli` | [contract](../../lib/agent_session/legacy_schedule_custody.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/live_event_buffer.mli` | [contract](../../lib/agent_session/live_event_buffer.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/mailbox.mli` | [contract](../../lib/agent_session/mailbox.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/managed_moderator_dispatch.mli` | [contract](../../lib/agent_session/managed_moderator_dispatch.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/managed_read_tool.mli` | [contract](../../lib/agent_session/managed_read_tool.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_send_tool.mli` | [contract](../../lib/agent_session/managed_send_tool.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_session_service.mli` | [contract](../../lib/agent_session/managed_session_service.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_session_tool.mli` | [contract](../../lib/agent_session/managed_session_tool.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_stop.mli` | [contract](../../lib/agent_session/managed_stop.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_stop_tool.mli` | [contract](../../lib/agent_session/managed_stop_tool.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_submission.mli` | [contract](../../lib/agent_session/managed_submission.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_submission_tracking.mli` | [contract](../../lib/agent_session/managed_submission_tracking.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/managed_wait_tool.mli` | [contract](../../lib/agent_session/managed_wait_tool.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/memory_backend.mli` | [contract](../../lib/agent_session/memory_backend.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/model_job_admission.mli` | [contract](../../lib/agent_session/model_job_admission.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/model_job_event.mli` | [contract](../../lib/agent_session/model_job_event.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/model_job_target.mli` | [contract](../../lib/agent_session/model_job_target.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/agent_session/moderator_checkpoint.mli` | [contract](../../lib/agent_session/moderator_checkpoint.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/moderator_event.mli` | [contract](../../lib/agent_session/moderator_event.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/moderator_lifecycle.mli` | [contract](../../lib/agent_session/moderator_lifecycle.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/moderator_observation.mli` | [contract](../../lib/agent_session/moderator_observation.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/moderator_queue.mli` | [contract](../../lib/agent_session/moderator_queue.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/moderator_source_installation.mli` | [contract](../../lib/agent_session/moderator_source_installation.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/moderator_tool_dispatch.mli` | [contract](../../lib/agent_session/moderator_tool_dispatch.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/native_goal_action_capacity.mli` | [contract](../../lib/agent_session/native_goal_action_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/native_tool_dispatch.mli` | [contract](../../lib/agent_session/native_tool_dispatch.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/native_tool_invocation.mli` | [contract](../../lib/agent_session/native_tool_invocation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/native_tool_moderation.mli` | [contract](../../lib/agent_session/native_tool_moderation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/notification_delivery.mli` | [contract](../../lib/agent_session/notification_delivery.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/notification_history.mli` | [contract](../../lib/agent_session/notification_history.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/notification_readiness.mli` | [contract](../../lib/agent_session/notification_readiness.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/notification_wake_selection.mli` | [contract](../../lib/agent_session/notification_wake_selection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/observation_continuation.mli` | [contract](../../lib/agent_session/observation_continuation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/observation_follow_up.mli` | [contract](../../lib/agent_session/observation_follow_up.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/one_off_execution.mli` | [contract](../../lib/agent_session/one_off_execution.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/operation_worker.mli` | [contract](../../lib/agent_session/operation_worker.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/ordinary_runtime_basis.mli` | [contract](../../lib/agent_session/ordinary_runtime_basis.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_archive.mli` | [contract](../../lib/agent_session/pending_archive.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_archive_transition.mli` | [contract](../../lib/agent_session/pending_archive_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_carrier_admission.mli` | [contract](../../lib/agent_session/pending_carrier_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_disposition.mli` | [contract](../../lib/agent_session/pending_disposition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_disposition_document.mli` | [contract](../../lib/agent_session/pending_disposition_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_eligibility.mli` | [contract](../../lib/agent_session/pending_eligibility.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_input_document.mli` | [contract](../../lib/agent_session/pending_input_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_inspection.mli` | [contract](../../lib/agent_session/pending_inspection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_metadata_custody.mli` | [contract](../../lib/agent_session/pending_metadata_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_mutation.mli` | [contract](../../lib/agent_session/pending_mutation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_plan.mli` | [contract](../../lib/agent_session/pending_plan.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_transition.mli` | [contract](../../lib/agent_session/pending_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/pending_turn.mli` | [contract](../../lib/agent_session/pending_turn.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/permission_policy.mli` | [contract](../../lib/agent_session/permission_policy.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/permission_reviewer.mli` | [contract](../../lib/agent_session/permission_reviewer.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/persistence_codec.mli` | [contract](../../lib/agent_session/persistence_codec.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/policy_caller_source.mli` | [contract](../../lib/agent_session/policy_caller_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage.mli` | [contract](../../lib/agent_session/policy_canonical_usage.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_carrier.mli` | [contract](../../lib/agent_session/policy_canonical_usage_carrier.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_data.mli` | [contract](../../lib/agent_session/policy_canonical_usage_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_forwarding.mli` | [contract](../../lib/agent_session/policy_canonical_usage_forwarding.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_ordered.mli` | [contract](../../lib/agent_session/policy_canonical_usage_ordered.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_projection.mli` | [contract](../../lib/agent_session/policy_canonical_usage_projection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_selection.mli` | [contract](../../lib/agent_session/policy_canonical_usage_selection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_source.mli` | [contract](../../lib/agent_session/policy_canonical_usage_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_canonical_usage_update.mli` | [contract](../../lib/agent_session/policy_canonical_usage_update.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_cause_data.mli` | [contract](../../lib/agent_session/policy_cause_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_cause_leaf.mli` | [contract](../../lib/agent_session/policy_cause_leaf.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_forwarding.mli` | [contract](../../lib/agent_session/policy_forwarding.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_forwarding_frame.mli` | [contract](../../lib/agent_session/policy_forwarding_frame.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_forwarding_route.mli` | [contract](../../lib/agent_session/policy_forwarding_route.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_native_ancestry.mli` | [contract](../../lib/agent_session/policy_native_ancestry.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/policy_restore_basis.mli` | [contract](../../lib/agent_session/policy_restore_basis.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/policy_standalone_source.mli` | [contract](../../lib/agent_session/policy_standalone_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/preparation_tracking.mli` | [contract](../../lib/agent_session/preparation_tracking.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/product_callback_data.mli` | [contract](../../lib/agent_session/product_callback_data.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_catalog.mli` | [contract](../../lib/agent_session/prompt_catalog.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_child_source.mli` | [contract](../../lib/agent_session/prompt_child_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_content_custody.mli` | [contract](../../lib/agent_session/prompt_content_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_definition.mli` | [contract](../../lib/agent_session/prompt_definition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_parser_boundary.mli` | [contract](../../lib/agent_session/prompt_parser_boundary.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_program_custody.mli` | [contract](../../lib/agent_session/prompt_program_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_project_baseline.mli` | [contract](../../lib/agent_session/prompt_project_baseline.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_project_baseline_document.mli` | [contract](../../lib/agent_session/prompt_project_baseline_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_project_baseline_record.mli` | [contract](../../lib/agent_session/prompt_project_baseline_record.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_project_baseline_store.mli` | [contract](../../lib/agent_session/prompt_project_baseline_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_project_preparation.mli` | [contract](../../lib/agent_session/prompt_project_preparation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_project_route.mli` | [contract](../../lib/agent_session/prompt_project_route.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_revision.mli` | [contract](../../lib/agent_session/prompt_revision.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_revision_builder.mli` | [contract](../../lib/agent_session/prompt_revision_builder.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_script_preparation.mli` | [contract](../../lib/agent_session/prompt_script_preparation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_script_roles.mli` | [contract](../../lib/agent_session/prompt_script_roles.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_script_sources.mli` | [contract](../../lib/agent_session/prompt_script_sources.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_source_entry.mli` | [contract](../../lib/agent_session/prompt_source_entry.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_source_lease.mli` | [contract](../../lib/agent_session/prompt_source_lease.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/prompt_source_owner.mli` | [contract](../../lib/agent_session/prompt_source_owner.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/protected_delivery_queue.mli` | [contract](../../lib/agent_session/protected_delivery_queue.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/protected_native_call.mli` | [contract](../../lib/agent_session/protected_native_call.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/queue_payload.mli` | [contract](../../lib/agent_session/queue_payload.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/queue_producer.mli` | [contract](../../lib/agent_session/queue_producer.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/queue_provenance_semantics.mli` | [contract](../../lib/agent_session/queue_provenance_semantics.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/queue_provenance_validation.mli` | [contract](../../lib/agent_session/queue_provenance_validation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/queued_moderator_event.mli` | [contract](../../lib/agent_session/queued_moderator_event.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/quota_key.mli` | [contract](../../lib/agent_session/quota_key.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/quota_manager.mli` | [contract](../../lib/agent_session/quota_manager.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_asset.mli` | [contract](../../lib/agent_session/recovery_asset.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_authored_checkpoint.mli` | [contract](../../lib/agent_session/recovery_authored_checkpoint.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_checkpoint_candidate.mli` | [contract](../../lib/agent_session/recovery_checkpoint_candidate.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_checkpoint_cut.mli` | [contract](../../lib/agent_session/recovery_checkpoint_cut.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_checkpoint_opportunity.mli` | [contract](../../lib/agent_session/recovery_checkpoint_opportunity.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_context_facts_projection.mli` | [contract](../../lib/agent_session/recovery_context_facts_projection.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_context_native_tool.mli` | [contract](../../lib/agent_session/recovery_context_native_tool.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_context_service.mli` | [contract](../../lib/agent_session/recovery_context_service.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_archive.mli` | [contract](../../lib/agent_session/recovery_effective_archive.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_attempt.mli` | [contract](../../lib/agent_session/recovery_effective_attempt.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_capture.mli` | [contract](../../lib/agent_session/recovery_effective_capture.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_ledger.mli` | [contract](../../lib/agent_session/recovery_effective_ledger.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_projection.mli` | [contract](../../lib/agent_session/recovery_effective_projection.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_receipts.mli` | [contract](../../lib/agent_session/recovery_effective_receipts.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_record.mli` | [contract](../../lib/agent_session/recovery_effective_record.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_effective_release.mli` | [contract](../../lib/agent_session/recovery_effective_release.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_history_native_request.mli` | [contract](../../lib/agent_session/recovery_history_native_request.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_history_native_service.mli` | [contract](../../lib/agent_session/recovery_history_native_service.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_history_native_tool.mli` | [contract](../../lib/agent_session/recovery_history_native_tool.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_history_query.mli` | [contract](../../lib/agent_session/recovery_history_query.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_history_query_basis.mli` | [contract](../../lib/agent_session/recovery_history_query_basis.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_image.mli` | [contract](../../lib/agent_session/recovery_image.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_installed_originals.mli` | [contract](../../lib/agent_session/recovery_installed_originals.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_item_text.mli` | [contract](../../lib/agent_session/recovery_item_text.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_native_result.mli` | [contract](../../lib/agent_session/recovery_native_result.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_access.mli` | [contract](../../lib/agent_session/recovery_note_access.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_change.mli` | [contract](../../lib/agent_session/recovery_note_change.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_native_request.mli` | [contract](../../lib/agent_session/recovery_note_native_request.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_native_service.mli` | [contract](../../lib/agent_session/recovery_note_native_service.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_native_tool.mli` | [contract](../../lib/agent_session/recovery_note_native_tool.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_query.mli` | [contract](../../lib/agent_session/recovery_note_query.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_session.mli` | [contract](../../lib/agent_session/recovery_note_session.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_share.mli` | [contract](../../lib/agent_session/recovery_note_share.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_note_share_change.mli` | [contract](../../lib/agent_session/recovery_note_share_change.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_ordinary_selection.mli` | [contract](../../lib/agent_session/recovery_ordinary_selection.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_query_cursor.mli` | [contract](../../lib/agent_session/recovery_query_cursor.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_reminder.mli` | [contract](../../lib/agent_session/recovery_reminder.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_reminder_preparation.mli` | [contract](../../lib/agent_session/recovery_reminder_preparation.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover.mli` | [contract](../../lib/agent_session/recovery_rollover.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_batch.mli` | [contract](../../lib/agent_session/recovery_rollover_batch.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_batch_cut.mli` | [contract](../../lib/agent_session/recovery_rollover_batch_cut.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_capacity.mli` | [contract](../../lib/agent_session/recovery_rollover_capacity.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_capacity_cut.mli` | [contract](../../lib/agent_session/recovery_rollover_capacity_cut.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_checkpoint.mli` | [contract](../../lib/agent_session/recovery_rollover_checkpoint.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_continuation.mli` | [contract](../../lib/agent_session/recovery_rollover_continuation.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_evidence.mli` | [contract](../../lib/agent_session/recovery_rollover_evidence.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_hint_ref.mli` | [contract](../../lib/agent_session/recovery_rollover_hint_ref.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_hook_policy.mli` | [contract](../../lib/agent_session/recovery_rollover_hook_policy.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_hook_snapshot.mli` | [contract](../../lib/agent_session/recovery_rollover_hook_snapshot.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_hooks.mli` | [contract](../../lib/agent_session/recovery_rollover_hooks.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_input.mli` | [contract](../../lib/agent_session/recovery_rollover_input.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_rollover_projection.mli` | [contract](../../lib/agent_session/recovery_rollover_projection.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_source_reader.mli` | [contract](../../lib/agent_session/recovery_source_reader.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_source_work.mli` | [contract](../../lib/agent_session/recovery_source_work.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_successor_guidance.mli` | [contract](../../lib/agent_session/recovery_successor_guidance.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_visibility.mli` | [contract](../../lib/agent_session/recovery_visibility.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_window_capture.mli` | [contract](../../lib/agent_session/recovery_window_capture.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_window_ledger.mli` | [contract](../../lib/agent_session/recovery_window_ledger.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_window_location.mli` | [contract](../../lib/agent_session/recovery_window_location.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_window_page.mli` | [contract](../../lib/agent_session/recovery_window_page.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_window_record.mli` | [contract](../../lib/agent_session/recovery_window_record.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recovery_window_seal.mli` | [contract](../../lib/agent_session/recovery_window_seal.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_activation_custody.mli` | [contract](../../lib/agent_session/recurrence_activation_custody.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_alarm.mli` | [contract](../../lib/agent_session/recurrence_alarm.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_catalog.mli` | [contract](../../lib/agent_session/recurrence_catalog.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_child_association.mli` | [contract](../../lib/agent_session/recurrence_child_association.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_child_origin.mli` | [contract](../../lib/agent_session/recurrence_child_origin.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_child_reservation.mli` | [contract](../../lib/agent_session/recurrence_child_reservation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_command.mli` | [contract](../../lib/agent_session/recurrence_command.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_command_admission.mli` | [contract](../../lib/agent_session/recurrence_command_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_command_receipt.mli` | [contract](../../lib/agent_session/recurrence_command_receipt.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_command_transition.mli` | [contract](../../lib/agent_session/recurrence_command_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_control_capacity.mli` | [contract](../../lib/agent_session/recurrence_control_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_controller.mli` | [contract](../../lib/agent_session/recurrence_controller.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_creation_admission.mli` | [contract](../../lib/agent_session/recurrence_creation_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_cursor.mli` | [contract](../../lib/agent_session/recurrence_cursor.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_definition.mli` | [contract](../../lib/agent_session/recurrence_definition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_delay_basis.mli` | [contract](../../lib/agent_session/recurrence_delay_basis.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_due_plan.mli` | [contract](../../lib/agent_session/recurrence_due_plan.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_entry.mli` | [contract](../../lib/agent_session/recurrence_entry.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_execution.mli` | [contract](../../lib/agent_session/recurrence_execution.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_execution_admission.mli` | [contract](../../lib/agent_session/recurrence_execution_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_execution_attempt.mli` | [contract](../../lib/agent_session/recurrence_execution_attempt.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_execution_capacity.mli` | [contract](../../lib/agent_session/recurrence_execution_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_execution_intent.mli` | [contract](../../lib/agent_session/recurrence_execution_intent.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_execution_record.mli` | [contract](../../lib/agent_session/recurrence_execution_record.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_executions.mli` | [contract](../../lib/agent_session/recurrence_executions.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_frontier.mli` | [contract](../../lib/agent_session/recurrence_frontier.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_frontier_codec.mli` | [contract](../../lib/agent_session/recurrence_frontier_codec.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_frontier_records.mli` | [contract](../../lib/agent_session/recurrence_frontier_records.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_frontier_settlement.mli` | [contract](../../lib/agent_session/recurrence_frontier_settlement.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_frontier_transition.mli` | [contract](../../lib/agent_session/recurrence_frontier_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_goal_capture.mli` | [contract](../../lib/agent_session/recurrence_goal_capture.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_identity.mli` | [contract](../../lib/agent_session/recurrence_identity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_native_admission.mli` | [contract](../../lib/agent_session/recurrence_native_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_native_request.mli` | [contract](../../lib/agent_session/recurrence_native_request.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_native_schema.mli` | [contract](../../lib/agent_session/recurrence_native_schema.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_native_tool.mli` | [contract](../../lib/agent_session/recurrence_native_tool.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_nominal.mli` | [contract](../../lib/agent_session/recurrence_nominal.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_parent.mli` | [contract](../../lib/agent_session/recurrence_parent.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_phase.mli` | [contract](../../lib/agent_session/recurrence_phase.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_planning_host.mli` | [contract](../../lib/agent_session/recurrence_planning_host.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_planning_status.mli` | [contract](../../lib/agent_session/recurrence_planning_status.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_policy.mli` | [contract](../../lib/agent_session/recurrence_policy.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_query.mli` | [contract](../../lib/agent_session/recurrence_query.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_reconciliation.mli` | [contract](../../lib/agent_session/recurrence_reconciliation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_recovery.mli` | [contract](../../lib/agent_session/recurrence_recovery.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_retry_admission.mli` | [contract](../../lib/agent_session/recurrence_retry_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_retry_resolution.mli` | [contract](../../lib/agent_session/recurrence_retry_resolution.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_run_evidence.mli` | [contract](../../lib/agent_session/recurrence_run_evidence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_run_origin.mli` | [contract](../../lib/agent_session/recurrence_run_origin.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_run_reference.mli` | [contract](../../lib/agent_session/recurrence_run_reference.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_runtime.mli` | [contract](../../lib/agent_session/recurrence_runtime.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_selection_grace.mli` | [contract](../../lib/agent_session/recurrence_selection_grace.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_service.mli` | [contract](../../lib/agent_session/recurrence_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_settlement.mli` | [contract](../../lib/agent_session/recurrence_settlement.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_settlement_admission.mli` | [contract](../../lib/agent_session/recurrence_settlement_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_source.mli` | [contract](../../lib/agent_session/recurrence_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_target.mli` | [contract](../../lib/agent_session/recurrence_target.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_target_view.mli` | [contract](../../lib/agent_session/recurrence_target_view.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_view.mli` | [contract](../../lib/agent_session/recurrence_view.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/recurrence_zone_loader.mli` | [contract](../../lib/agent_session/recurrence_zone_loader.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/retained_history.mli` | [contract](../../lib/agent_session/retained_history.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/retained_job_producer.mli` | [contract](../../lib/agent_session/retained_job_producer.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/retirement_cleanup_completion.mli` | [contract](../../lib/agent_session/retirement_cleanup_completion.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_action_service.mli` | [contract](../../lib/agent_session/run_action_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_admission.mli` | [contract](../../lib/agent_session/run_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_admission_outcome.mli` | [contract](../../lib/agent_session/run_admission_outcome.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_admission_request.mli` | [contract](../../lib/agent_session/run_admission_request.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_authorities.mli` | [contract](../../lib/agent_session/run_authorities.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/run_callback_evidence.mli` | [contract](../../lib/agent_session/run_callback_evidence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_chatml_tool.mli` | [contract](../../lib/agent_session/run_chatml_tool.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/run_child_work.mli` | [contract](../../lib/agent_session/run_child_work.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_command_authorization.mli` | [contract](../../lib/agent_session/run_command_authorization.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/run_delivery_evidence.mli` | [contract](../../lib/agent_session/run_delivery_evidence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_event_ancestry.mli` | [contract](../../lib/agent_session/run_event_ancestry.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_event_scope.mli` | [contract](../../lib/agent_session/run_event_scope.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_goal_link.mli` | [contract](../../lib/agent_session/run_goal_link.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_goal_links.mli` | [contract](../../lib/agent_session/run_goal_links.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_input_handoff.mli` | [contract](../../lib/agent_session/run_input_handoff.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_intent.mli` | [contract](../../lib/agent_session/run_intent.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_job_capacity.mli` | [contract](../../lib/agent_session/run_job_capacity.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/run_job_completion.mli` | [contract](../../lib/agent_session/run_job_completion.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/run_job_deliveries.mli` | [contract](../../lib/agent_session/run_job_deliveries.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/run_job_delivery.mli` | [contract](../../lib/agent_session/run_job_delivery.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/run_job_occurrence.mli` | [contract](../../lib/agent_session/run_job_occurrence.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/run_preparation.mli` | [contract](../../lib/agent_session/run_preparation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_producer_settlement.mli` | [contract](../../lib/agent_session/run_producer_settlement.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_recurrence_origins.mli` | [contract](../../lib/agent_session/run_recurrence_origins.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_retirement.mli` | [contract](../../lib/agent_session/run_retirement.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_rollover_work.mli` | [contract](../../lib/agent_session/run_rollover_work.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_scope.mli` | [contract](../../lib/agent_session/run_scope.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_source_change.mli` | [contract](../../lib/agent_session/run_source_change.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_source_installation.mli` | [contract](../../lib/agent_session/run_source_installation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_state.mli` | [contract](../../lib/agent_session/run_state.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_subscription_evidence.mli` | [contract](../../lib/agent_session/run_subscription_evidence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_terminal_capacity.mli` | [contract](../../lib/agent_session/run_terminal_capacity.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/agent_session/run_terminal_document.mli` | [contract](../../lib/agent_session/run_terminal_document.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/agent_session/run_transition.mli` | [contract](../../lib/agent_session/run_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_wake_owner.mli` | [contract](../../lib/agent_session/run_wake_owner.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/run_work_settlement.mli` | [contract](../../lib/agent_session/run_work_settlement.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_activity.mli` | [contract](../../lib/agent_session/runtime_activity.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_builder.mli` | [contract](../../lib/agent_session/runtime_builder.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_close.mli` | [contract](../../lib/agent_session/runtime_close.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_input_preparation.mli` | [contract](../../lib/agent_session/runtime_input_preparation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_model_services.mli` | [contract](../../lib/agent_session/runtime_model_services.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_paths.mli` | [contract](../../lib/agent_session/runtime_paths.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_script_preparation.mli` | [contract](../../lib/agent_session/runtime_script_preparation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_source_owner.mli` | [contract](../../lib/agent_session/runtime_source_owner.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_source_preparation.mli` | [contract](../../lib/agent_session/runtime_source_preparation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/runtime_unmoderated_source.mli` | [contract](../../lib/agent_session/runtime_unmoderated_source.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/schedule_ownership.mli` | [contract](../../lib/agent_session/schedule_ownership.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/script_ingress_service.mli` | [contract](../../lib/agent_session/script_ingress_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/script_job_kernel.mli` | [contract](../../lib/agent_session/script_job_kernel.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/script_job_request.mli` | [contract](../../lib/agent_session/script_job_request.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/script_job_service.mli` | [contract](../../lib/agent_session/script_job_service.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/script_notification_service.mli` | [contract](../../lib/agent_session/script_notification_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/script_schedule_service.mli` | [contract](../../lib/agent_session/script_schedule_service.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/script_subscription_service.mli` | [contract](../../lib/agent_session/script_subscription_service.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/script_tool_calls.mli` | [contract](../../lib/agent_session/script_tool_calls.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/security_grant.mli` | [contract](../../lib/agent_session/security_grant.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/agent_session/selected_agent_depth.mli` | [contract](../../lib/agent_session/selected_agent_depth.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_actor.mli` | [contract](../../lib/agent_session/session_actor.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_commit_attempt.mli` | [contract](../../lib/agent_session/session_commit_attempt.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_commit_observation.mli` | [contract](../../lib/agent_session/session_commit_observation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_context_capacity.mli` | [contract](../../lib/agent_session/session_context_capacity.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_decode_evidence.mli` | [contract](../../lib/agent_session/session_decode_evidence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_delta.mli` | [contract](../../lib/agent_session/session_delta.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_delta_document.mli` | [contract](../../lib/agent_session/session_delta_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_descendant_projection.mli` | [contract](../../lib/agent_session/session_descendant_projection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_document_transition.mli` | [contract](../../lib/agent_session/session_document_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_goal_policy_projection.mli` | [contract](../../lib/agent_session/session_goal_policy_projection.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_management.mli` | [contract](../../lib/agent_session/session_management.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/session_management_channel.mli` | [contract](../../lib/agent_session/session_management_channel.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/session_management_native.mli` | [contract](../../lib/agent_session/session_management_native.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/session_metadata_transition.mli` | [contract](../../lib/agent_session/session_metadata_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_organization_admission.mli` | [contract](../../lib/agent_session/session_organization_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_organization_transition.mli` | [contract](../../lib/agent_session/session_organization_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_persistence.mli` | [contract](../../lib/agent_session/session_persistence.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/session_record_shapes.mli` | [contract](../../lib/agent_session/session_record_shapes.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_recovery_cpu.mli` | [contract](../../lib/agent_session/session_recovery_cpu.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_session/session_replacement_delta.mli` | [contract](../../lib/agent_session/session_replacement_delta.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_state.mli` | [contract](../../lib/agent_session/session_state.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_state_decode_evidence.mli` | [contract](../../lib/agent_session/session_state_decode_evidence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_state_document.mli` | [contract](../../lib/agent_session/session_state_document.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_state_presence.mli` | [contract](../../lib/agent_session/session_state_presence.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_storage_semantics.mli` | [contract](../../lib/agent_session/session_storage_semantics.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/session_terminal_capacity.mli` | [contract](../../lib/agent_session/session_terminal_capacity.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/agent_session/session_terminal_journal.mli` | [contract](../../lib/agent_session/session_terminal_journal.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/agent_session/session_transition.mli` | [contract](../../lib/agent_session/session_transition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/staged_ingress.mli` | [contract](../../lib/agent_session/staged_ingress.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/staged_jobs.mli` | [contract](../../lib/agent_session/staged_jobs.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/staged_mutations.mli` | [contract](../../lib/agent_session/staged_mutations.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/staged_notifications.mli` | [contract](../../lib/agent_session/staged_notifications.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/staged_schedules.mli` | [contract](../../lib/agent_session/staged_schedules.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/agent_session/staged_subscriptions.mli` | [contract](../../lib/agent_session/staged_subscriptions.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/standalone_completion_contract.mli` | [contract](../../lib/agent_session/standalone_completion_contract.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/standalone_delivery.mli` | [contract](../../lib/agent_session/standalone_delivery.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_session/standalone_tool_dispatch.mli` | [contract](../../lib/agent_session/standalone_tool_dispatch.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/start_queue.mli` | [contract](../../lib/agent_session/start_queue.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/stream_invocation.mli` | [contract](../../lib/agent_session/stream_invocation.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/subscriber.mli` | [contract](../../lib/agent_session/subscriber.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/turn_admission.mli` | [contract](../../lib/agent_session/turn_admission.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/turn_admission_staging.mli` | [contract](../../lib/agent_session/turn_admission_staging.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/turn_worker.mli` | [contract](../../lib/agent_session/turn_worker.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/workspace_catalog.mli` | [contract](../../lib/agent_session/workspace_catalog.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/workspace_cleanup.mli` | [contract](../../lib/agent_session/workspace_cleanup.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/workspace_definition.mli` | [contract](../../lib/agent_session/workspace_definition.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/workspace_instance.mli` | [contract](../../lib/agent_session/workspace_instance.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/workspace_lease.mli` | [contract](../../lib/agent_session/workspace_lease.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/workspace_ownership.mli` | [contract](../../lib/agent_session/workspace_ownership.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/workspace_resolver.mli` | [contract](../../lib/agent_session/workspace_resolver.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_session/writer_attachment.mli` | [contract](../../lib/agent_session/writer_attachment.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/agent_store/audit_event_document.mli` | [contract](../../lib/agent_store/audit_event_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/audit_evidence_document.mli` | [contract](../../lib/agent_store/audit_evidence_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/audit_store.mli` | [contract](../../lib/agent_store/audit_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/authoring_root_recovery_key.mli` | [contract](../../lib/agent_store/authoring_root_recovery_key.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_store/authoring_upload_files.mli` | [contract](../../lib/agent_store/authoring_upload_files.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_store/authoring_upload_publication.mli` | [contract](../../lib/agent_store/authoring_upload_publication.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_store/authoring_upload_store.mli` | [contract](../../lib/agent_store/authoring_upload_store.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_store/blob_developer_namespace.mli` | [contract](../../lib/agent_store/blob_developer_namespace.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/blob_metadata.mli` | [contract](../../lib/agent_store/blob_metadata.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/blob_metadata_document.mli` | [contract](../../lib/agent_store/blob_metadata_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/blob_reference_scan.mli` | [contract](../../lib/agent_store/blob_reference_scan.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/blob_retention.mli` | [contract](../../lib/agent_store/blob_retention.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/blob_stage_documents.mli` | [contract](../../lib/agent_store/blob_stage_documents.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/blob_store.mli` | [contract](../../lib/agent_store/blob_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/bounded_tree_cleanup.mli` | [contract](../../lib/agent_store/bounded_tree_cleanup.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/captured_prompt_artifact.mli` | [contract](../../lib/agent_store/captured_prompt_artifact.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/captured_source_kind.mli` | [contract](../../lib/agent_store/captured_source_kind.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/commit_writer.mli` | [contract](../../lib/agent_store/commit_writer.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/data_root.mli` | [contract](../../lib/agent_store/data_root.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/delegation_captured_origin.mli` | [contract](../../lib/agent_store/delegation_captured_origin.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/delegation_document.mli` | [contract](../../lib/agent_store/delegation_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/delegation_goal_origin.mli` | [contract](../../lib/agent_store/delegation_goal_origin.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/delegation_record.mli` | [contract](../../lib/agent_store/delegation_record.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/delegation_store.mli` | [contract](../../lib/agent_store/delegation_store.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_command_diagnostic.mli` | [contract](../../lib/agent_store/developer_command_diagnostic.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_command_fixture.mli` | [contract](../../lib/agent_store/developer_command_fixture.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_command_limits.mli` | [contract](../../lib/agent_store/developer_command_limits.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_command_receipt.mli` | [contract](../../lib/agent_store/developer_command_receipt.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_command_row.mli` | [contract](../../lib/agent_store/developer_command_row.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_command_rows.mli` | [contract](../../lib/agent_store/developer_command_rows.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_inference_row.mli` | [contract](../../lib/agent_store/developer_inference_row.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_inference_transition.mli` | [contract](../../lib/agent_store/developer_inference_transition.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_owner_document.mli` | [contract](../../lib/agent_store/developer_owner_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_result_intent.mli` | [contract](../../lib/agent_store/developer_result_intent.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_result_intent_document.mli` | [contract](../../lib/agent_store/developer_result_intent_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_result_inventory.mli` | [contract](../../lib/agent_store/developer_result_inventory.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_result_publisher.mli` | [contract](../../lib/agent_store/developer_result_publisher.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_result_recovery.mli` | [contract](../../lib/agent_store/developer_result_recovery.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_result_reference.mli` | [contract](../../lib/agent_store/developer_result_reference.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_run_cpu.mli` | [contract](../../lib/agent_store/developer_run_cpu.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_run_document.mli` | [contract](../../lib/agent_store/developer_run_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_run_store.mli` | [contract](../../lib/agent_store/developer_run_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/developer_run_transition.mli` | [contract](../../lib/agent_store/developer_run_transition.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/document_fields.mli` | [contract](../../lib/agent_store/document_fields.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/document_record.mli` | [contract](../../lib/agent_store/document_record.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/durable_file.mli` | [contract](../../lib/agent_store/durable_file.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/frame.mli` | [contract](../../lib/agent_store/frame.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/history_revision_conversion.mli` | [contract](../../lib/agent_store/history_revision_conversion.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/idempotency_capacity.mli` | [contract](../../lib/agent_store/idempotency_capacity.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/idempotency_outcome.mli` | [contract](../../lib/agent_store/idempotency_outcome.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/idempotency_outcome_cleanup.mli` | [contract](../../lib/agent_store/idempotency_outcome_cleanup.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/idempotency_outcome_projection.mli` | [contract](../../lib/agent_store/idempotency_outcome_projection.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/idempotency_outcome_store.mli` | [contract](../../lib/agent_store/idempotency_outcome_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/idempotency_removal.mli` | [contract](../../lib/agent_store/idempotency_removal.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/idempotency_store.mli` | [contract](../../lib/agent_store/idempotency_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/installed_document_originals.mli` | [contract](../../lib/agent_store/installed_document_originals.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/job_result_intent.mli` | [contract](../../lib/agent_store/job_result_intent.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/job_result_intent_document.mli` | [contract](../../lib/agent_store/job_result_intent_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/job_result_store.mli` | [contract](../../lib/agent_store/job_result_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/journal.mli` | [contract](../../lib/agent_store/journal.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/journal_initial_creation.mli` | [contract](../../lib/agent_store/journal_initial_creation.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/journal_segment.mli` | [contract](../../lib/agent_store/journal_segment.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/local_operator.mli` | [contract](../../lib/agent_store/local_operator.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/lock.mli` | [contract](../../lib/agent_store/lock.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/migration.mli` | [contract](../../lib/agent_store/migration.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/organization_document.mli` | [contract](../../lib/agent_store/organization_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/organization_root.mli` | [contract](../../lib/agent_store/organization_root.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/organization_state.mli` | [contract](../../lib/agent_store/organization_state.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/organization_store.mli` | [contract](../../lib/agent_store/organization_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/prompt_artifact_staging.mli` | [contract](../../lib/agent_store/prompt_artifact_staging.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/prompt_artifact_store.mli` | [contract](../../lib/agent_store/prompt_artifact_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/prompt_manifest.mli` | [contract](../../lib/agent_store/prompt_manifest.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/prompt_manifest_document.mli` | [contract](../../lib/agent_store/prompt_manifest_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/prompt_program_bundle.mli` | [contract](../../lib/agent_store/prompt_program_bundle.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/prompt_source_receipt.mli` | [contract](../../lib/agent_store/prompt_source_receipt.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/protected_approval_key.mli` | [contract](../../lib/agent_store/protected_approval_key.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/recovery.mli` | [contract](../../lib/agent_store/recovery.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/recovery_asset_inventory.mli` | [contract](../../lib/agent_store/recovery_asset_inventory.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/recovery_asset_record.mli` | [contract](../../lib/agent_store/recovery_asset_record.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/recovery_asset_reference.mli` | [contract](../../lib/agent_store/recovery_asset_reference.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/recovery_asset_store.mli` | [contract](../../lib/agent_store/recovery_asset_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/recovery_note_inbox.mli` | [contract](../../lib/agent_store/recovery_note_inbox.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/recovery_restoration_cache.mli` | [contract](../../lib/agent_store/recovery_restoration_cache.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/result_intent_file.mli` | [contract](../../lib/agent_store/result_intent_file.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/result_publication_lock.mli` | [contract](../../lib/agent_store/result_publication_lock.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/result_publication_phase.mli` | [contract](../../lib/agent_store/result_publication_phase.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/retention_reader.mli` | [contract](../../lib/agent_store/retention_reader.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_archive_document.mli` | [contract](../../lib/agent_store/session_archive_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_archive_record.mli` | [contract](../../lib/agent_store/session_archive_record.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_index.mli` | [contract](../../lib/agent_store/session_index.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_index_document.mli` | [contract](../../lib/agent_store/session_index_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_index_entry.mli` | [contract](../../lib/agent_store/session_index_entry.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_index_recovery_document.mli` | [contract](../../lib/agent_store/session_index_recovery_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_lifecycle_documents.mli` | [contract](../../lib/agent_store/session_lifecycle_documents.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_metadata.mli` | [contract](../../lib/agent_store/session_metadata.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_metadata_document.mli` | [contract](../../lib/agent_store/session_metadata_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_projection_update.mli` | [contract](../../lib/agent_store/session_projection_update.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_record_document.mli` | [contract](../../lib/agent_store/session_record_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_removal_directory.mli` | [contract](../../lib/agent_store/session_removal_directory.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_removal_workspace.mli` | [contract](../../lib/agent_store/session_removal_workspace.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/session_store.mli` | [contract](../../lib/agent_store/session_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/snapshot.mli` | [contract](../../lib/agent_store/snapshot.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/store_error.mli` | [contract](../../lib/agent_store/store_error.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/store_schema_document.mli` | [contract](../../lib/agent_store/store_schema_document.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_store/transaction.mli` | [contract](../../lib/agent_store/transaction.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/agent_transport_client/connection_profile.mli` | [contract](../../lib/agent_transport_client/connection_profile.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_client/endpoint.mli` | [contract](../../lib/agent_transport_client/endpoint.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_http/agent_transport_http.mli` | [contract](../../lib/agent_transport_http/agent_transport_http.mli) | [integration](../agent-server/embedding.md#client-integration) | Client aliases and server entry points. |
| `lib/agent_transport_http/client.mli` | [contract](../../lib/agent_transport_http/client.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_http/client_lifetime.mli` | [contract](../../lib/agent_transport_http/client_lifetime.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_http/request_contract.mli` | [contract](../../lib/agent_transport_http/request_contract.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_http/rpc_body.mli` | [contract](../../lib/agent_transport_http/rpc_body.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_http/server.mli` | [contract](../../lib/agent_transport_http/server.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_ndjson/client.mli` | [contract](../../lib/agent_transport_ndjson/client.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_socket/agent_transport_socket.mli` | [contract](../../lib/agent_transport_socket/agent_transport_socket.mli) | [integration](../agent-server/embedding.md#client-integration) | Client aliases and server entry points. |
| `lib/agent_transport_socket/client.mli` | [contract](../../lib/agent_transport_socket/client.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_socket/peer_credentials.mli` | [contract](../../lib/agent_transport_socket/peer_credentials.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_socket/server.mli` | [contract](../../lib/agent_transport_socket/server.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_stdio/agent_transport_stdio.mli` | [contract](../../lib/agent_transport_stdio/agent_transport_stdio.mli) | [integration](../agent-server/embedding.md#client-integration) | Client aliases and server entry points. |
| `lib/agent_transport_stdio/client.mli` | [contract](../../lib/agent_transport_stdio/client.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_stdio/gateway.mli` | [contract](../../lib/agent_transport_stdio/gateway.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/agent_transport_stdio/server.mli` | [contract](../../lib/agent_transport_stdio/server.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/authoring_sources/authoring_corpus.mli` | [contract](../../lib/authoring_sources/authoring_corpus.mli) | [integration](../guide/authoring-topic-corpus.md) | Public interface + current host guide. |
| `lib/authoring_sources/authoring_sources.mli` | [contract](../../lib/authoring_sources/authoring_sources.mli) | [integration](../guide/authoring-source-bundle.md) | Public interface + current host guide. |
| `lib/chat_response/agent_guidance.mli` | [contract](../../lib/chat_response/agent_guidance.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/agent_response_loop.mli` | [contract](../../lib/chat_response/agent_response_loop.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/agent_runtime.mli` | [contract](../../lib/chat_response/agent_runtime.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/agent_tool_contract.mli` | [contract](../../lib/chat_response/agent_tool_contract.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/agent_trace.mli` | [contract](../../lib/chat_response/agent_trace.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_context.mli` | [contract](../../lib/chat_response/authoring_context.mli) | [integration](../guide/authoring-context-tool.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_fragment_coverage.mli` | [contract](../../lib/chat_response/authoring_fragment_coverage.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_materialization.mli` | [contract](../../lib/chat_response/authoring_materialization.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_package_file.mli` | [contract](../../lib/chat_response/authoring_package_file.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_policy.mli` | [contract](../../lib/chat_response/authoring_policy.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_presence.mli` | [contract](../../lib/chat_response/authoring_presence.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_publication.mli` | [contract](../../lib/chat_response/authoring_publication.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_rediscovery.mli` | [contract](../../lib/chat_response/authoring_rediscovery.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_reference_index.mli` | [contract](../../lib/chat_response/authoring_reference_index.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_registration.mli` | [contract](../../lib/chat_response/authoring_registration.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_tool_description.mli` | [contract](../../lib/chat_response/authoring_tool_description.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/authoring_validation.mli` | [contract](../../lib/chat_response/authoring_validation.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/automatic_turn_policy.mli` | [contract](../../lib/chat_response/automatic_turn_policy.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/background_delivery.mli` | [contract](../../lib/chat_response/background_delivery.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/background_job_operations.mli` | [contract](../../lib/chat_response/background_job_operations.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/background_request.mli` | [contract](../../lib/chat_response/background_request.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/capacity_rollover.mli` | [contract](../../lib/chat_response/capacity_rollover.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/captured_script.mli` | [contract](../../lib/chat_response/captured_script.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/chatml_moderation.mli` | [contract](../../lib/chat_response/chatml_moderation.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/chatml_moderator.mli` | [contract](../../lib/chat_response/chatml_moderator.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/chatml_turn_driver.mli` | [contract](../../lib/chat_response/chatml_turn_driver.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/compact_history.mli` | [contract](../../lib/chat_response/compact_history.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/chat_response/context_rollover_hook.mli` | [contract](../../lib/chat_response/context_rollover_hook.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/converter_asset_capture.mli` | [contract](../../lib/chat_response/converter_asset_capture.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/converter_source.mli` | [contract](../../lib/chat_response/converter_source.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/ctx.mli` | [contract](../../lib/chat_response/ctx.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/driver.mli` | [contract](../../lib/chat_response/driver.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/effect_rejection.mli` | [contract](../../lib/chat_response/effect_rejection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/execution_gate.mli` | [contract](../../lib/chat_response/execution_gate.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/extension_compiler.mli` | [contract](../../lib/chat_response/extension_compiler.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/fetch.mli` | [contract](../../lib/chat_response/fetch.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/foreground_capacity.mli` | [contract](../../lib/chat_response/foreground_capacity.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/fork.mli` | [contract](../../lib/chat_response/fork.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/fork_history.mli` | [contract](../../lib/chat_response/fork_history.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/chat_response/generated_admission.mli` | [contract](../../lib/chat_response/generated_admission.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chat_response/goal_native_operations.mli` | [contract](../../lib/chat_response/goal_native_operations.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/goal_native_scope.mli` | [contract](../../lib/chat_response/goal_native_scope.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/history_stream_event.mli` | [contract](../../lib/chat_response/history_stream_event.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/chat_response/in_memory_stream.mli` | [contract](../../lib/chat_response/in_memory_stream.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/inference_config.mli` | [contract](../../lib/chat_response/inference_config.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/chat_response/ingress_delivery.mli` | [contract](../../lib/chat_response/ingress_delivery.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/ingress_operations.mli` | [contract](../../lib/chat_response/ingress_operations.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/initial_prompt_history.mli` | [contract](../../lib/chat_response/initial_prompt_history.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/chat_response/managed_code_contract.mli` | [contract](../../lib/chat_response/managed_code_contract.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/managed_tool_registry.mli` | [contract](../../lib/chat_response/managed_tool_registry.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/mcp_discovery_cache.mli` | [contract](../../lib/chat_response/mcp_discovery_cache.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/model_completion_drain.mli` | [contract](../../lib/chat_response/model_completion_drain.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/model_executor.mli` | [contract](../../lib/chat_response/model_executor.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/model_spawn_request.mli` | [contract](../../lib/chat_response/model_spawn_request.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/moderation.mli` | [contract](../../lib/chat_response/moderation.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/moderator_invocation.mli` | [contract](../../lib/chat_response/moderator_invocation.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/moderator_manager.mli` | [contract](../../lib/chat_response/moderator_manager.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/moderator_program.mli` | [contract](../../lib/chat_response/moderator_program.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/native_source_registration.mli` | [contract](../../lib/chat_response/native_source_registration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/native_tool_pool.mli` | [contract](../../lib/chat_response/native_tool_pool.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/neutral_turn.mli` | [contract](../../lib/chat_response/neutral_turn.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/chat_response/notification_operations.mli` | [contract](../../lib/chat_response/notification_operations.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/one_off_request.mli` | [contract](../../lib/chat_response/one_off_request.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/one_off_script.mli` | [contract](../../lib/chat_response/one_off_script.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/prepared_script.mli` | [contract](../../lib/chat_response/prepared_script.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/response_loop.mli` | [contract](../../lib/chat_response/response_loop.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/restored_programs.mli` | [contract](../../lib/chat_response/restored_programs.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/chat_response/retained_selection.mli` | [contract](../../lib/chat_response/retained_selection.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/root_binding.mli` | [contract](../../lib/chat_response/root_binding.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/root_context.mli` | [contract](../../lib/chat_response/root_context.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/run_operations.mli` | [contract](../../lib/chat_response/run_operations.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/runtime_request_scope.mli` | [contract](../../lib/chat_response/runtime_request_scope.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/runtime_semantics.mli` | [contract](../../lib/chat_response/runtime_semantics.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/schedule_delivery.mli` | [contract](../../lib/chat_response/schedule_delivery.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/schedule_operations.mli` | [contract](../../lib/chat_response/schedule_operations.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_response/script_contract_plan.mli` | [contract](../../lib/chat_response/script_contract_plan.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/script_program.mli` | [contract](../../lib/chat_response/script_program.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/settled_tool_batch.mli` | [contract](../../lib/chat_response/settled_tool_batch.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/shell_preparation.mli` | [contract](../../lib/chat_response/shell_preparation.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_response/shell_program.mli` | [contract](../../lib/chat_response/shell_program.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_response/shell_tool.mli` | [contract](../../lib/chat_response/shell_tool.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_response/soft_checkpoint.mli` | [contract](../../lib/chat_response/soft_checkpoint.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/source_launch.mli` | [contract](../../lib/chat_response/source_launch.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/sourced_response_event.mli` | [contract](../../lib/chat_response/sourced_response_event.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/startup_compilation.mli` | [contract](../../lib/chat_response/startup_compilation.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/subscription_operations.mli` | [contract](../../lib/chat_response/subscription_operations.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/tool.mli` | [contract](../../lib/chat_response/tool.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/tool_call.mli` | [contract](../../lib/chat_response/tool_call.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/tool_capability.mli` | [contract](../../lib/chat_response/tool_capability.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/tool_execution_event.mli` | [contract](../../lib/chat_response/tool_execution_event.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/tool_executor.mli` | [contract](../../lib/chat_response/tool_executor.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_response/utf8_ingest.mli` | [contract](../../lib/chat_response/utf8_ingest.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_event_apply.mli` | [contract](../../lib/chat_tui/agent_event_apply.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_history_layout.mli` | [contract](../../lib/chat_tui/agent_history_layout.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_page_layout.mli` | [contract](../../lib/chat_tui/agent_page_layout.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_page_selector.mli` | [contract](../../lib/chat_tui/agent_page_selector.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_permission_view.mli` | [contract](../../lib/chat_tui/agent_permission_view.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_projection.mli` | [contract](../../lib/chat_tui/agent_projection.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_security_projection.mli` | [contract](../../lib/chat_tui/agent_security_projection.mli) | [integration](../agent-server/permissions-and-security.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_session_client.mli` | [contract](../../lib/chat_tui/agent_session_client.mli) | [integration](../agent-server/protocol.md) | Public interface + current host guide. |
| `lib/chat_tui/agent_work_view.mli` | [contract](../../lib/chat_tui/agent_work_view.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app.mli` | [contract](../../lib/chat_tui/app.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_compaction.mli` | [contract](../../lib/chat_tui/app_compaction.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_context.mli` | [contract](../../lib/chat_tui/app_context.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_events.mli` | [contract](../../lib/chat_tui/app_events.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_reducer.mli` | [contract](../../lib/chat_tui/app_reducer.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_runtime.mli` | [contract](../../lib/chat_tui/app_runtime.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_stream_apply.mli` | [contract](../../lib/chat_tui/app_stream_apply.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_streaming.mli` | [contract](../../lib/chat_tui/app_streaming.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/app_submit.mli` | [contract](../../lib/chat_tui/app_submit.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/attachments.mli` | [contract](../../lib/chat_tui/attachments.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/chat_message_render_job.mli` | [contract](../../lib/chat_tui/chat_message_render_job.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_tui/chat_page_layout.mli` | [contract](../../lib/chat_tui/chat_page_layout.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/chat_render_worker.mli` | [contract](../../lib/chat_tui/chat_render_worker.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/chat_render_worker_runtime.mli` | [contract](../../lib/chat_tui/chat_render_worker_runtime.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/chat_startup_render.mli` | [contract](../../lib/chat_tui/chat_startup_render.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/cmd.mli` | [contract](../../lib/chat_tui/cmd.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/connection_status.mli` | [contract](../../lib/chat_tui/connection_status.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/controller.mli` | [contract](../../lib/chat_tui/controller.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/controller_agent.mli` | [contract](../../lib/chat_tui/controller_agent.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/controller_normal.mli` | [contract](../../lib/chat_tui/controller_normal.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/controller_shell_security.mli` | [contract](../../lib/chat_tui/controller_shell_security.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/controller_types.mli` | [contract](../../lib/chat_tui/controller_types.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/controller_work.mli` | [contract](../../lib/chat_tui/controller_work.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/conversation.mli` | [contract](../../lib/chat_tui/conversation.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_grammar_discovery.mli` | [contract](../../lib/chat_tui/highlight_grammar_discovery.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_grammars.mli` | [contract](../../lib/chat_tui/highlight_grammars.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_registry.mli` | [contract](../../lib/chat_tui/highlight_registry.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_source_code.mli` | [contract](../../lib/chat_tui/highlight_source_code.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_styles.mli` | [contract](../../lib/chat_tui/highlight_styles.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_theme.mli` | [contract](../../lib/chat_tui/highlight_theme.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_tm_engine.mli` | [contract](../../lib/chat_tui/highlight_tm_engine.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/highlight_tm_loader.mli` | [contract](../../lib/chat_tui/highlight_tm_loader.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/history_chunk.mli` | [contract](../../lib/chat_tui/history_chunk.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/history_materialization.mli` | [contract](../../lib/chat_tui/history_materialization.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/input_display.mli` | [contract](../../lib/chat_tui/input_display.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/live_scroll_trace.mli` | [contract](../../lib/chat_tui/live_scroll_trace.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/markdown_fences.mli` | [contract](../../lib/chat_tui/markdown_fences.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/model.mli` | [contract](../../lib/chat_tui/model.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/moderator_session_controller.mli` | [contract](../../lib/chat_tui/moderator_session_controller.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chat_tui/path_completion.mli` | [contract](../../lib/chat_tui/path_completion.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/persistence.mli` | [contract](../../lib/chat_tui/persistence.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/chat_tui/prepared_corridor.mli` | [contract](../../lib/chat_tui/prepared_corridor.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/projected_message.mli` | [contract](../../lib/chat_tui/projected_message.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/redraw_throttle.mli` | [contract](../../lib/chat_tui/redraw_throttle.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer.mli` | [contract](../../lib/chat_tui/renderer.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_component_history.mli` | [contract](../../lib/chat_tui/renderer_component_history.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_component_input_box.mli` | [contract](../../lib/chat_tui/renderer_component_input_box.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_component_loader.mli` | [contract](../../lib/chat_tui/renderer_component_loader.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_component_message.mli` | [contract](../../lib/chat_tui/renderer_component_message.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_component_status_bar.mli` | [contract](../../lib/chat_tui/renderer_component_status_bar.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_highlight_engine.mli` | [contract](../../lib/chat_tui/renderer_highlight_engine.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_json_highlight.mli` | [contract](../../lib/chat_tui/renderer_json_highlight.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_lang.mli` | [contract](../../lib/chat_tui/renderer_lang.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_page_agent.mli` | [contract](../../lib/chat_tui/renderer_page_agent.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_page_chat.mli` | [contract](../../lib/chat_tui/renderer_page_chat.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_page_shell_security.mli` | [contract](../../lib/chat_tui/renderer_page_shell_security.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_page_work.mli` | [contract](../../lib/chat_tui/renderer_page_work.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_pages.mli` | [contract](../../lib/chat_tui/renderer_pages.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_shell_approval.mli` | [contract](../../lib/chat_tui/renderer_shell_approval.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_shell_border.mli` | [contract](../../lib/chat_tui/renderer_shell_border.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_shell_security_palette.mli` | [contract](../../lib/chat_tui/renderer_shell_security_palette.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/renderer_virtual_list.mli` | [contract](../../lib/chat_tui/renderer_virtual_list.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/shell_management_service.mli` | [contract](../../lib/chat_tui/shell_management_service.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/shell_security_page_state.mli` | [contract](../../lib/chat_tui/shell_security_page_state.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/shell_security_snapshot.mli` | [contract](../../lib/chat_tui/shell_security_snapshot.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chat_tui/stream.mli` | [contract](../../lib/chat_tui/stream.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/type_ahead_config.mli` | [contract](../../lib/chat_tui/type_ahead_config.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/type_ahead_controller.mli` | [contract](../../lib/chat_tui/type_ahead_controller.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/type_ahead_provider.mli` | [contract](../../lib/chat_tui/type_ahead_provider.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/type_ahead_ui.mli` | [contract](../../lib/chat_tui/type_ahead_ui.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/types.mli` | [contract](../../lib/chat_tui/types.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/ui_helpers.mli` | [contract](../../lib/chat_tui/ui_helpers.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/utf8_edit.mli` | [contract](../../lib/chat_tui/utf8_edit.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chat_tui/util.mli` | [contract](../../lib/chat_tui/util.mli) | [integration](../guide/chat_tui.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_attribute_lex.mli` | [contract](../../lib/chatmd/chatmd_attribute_lex.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_attributes.mli` | [contract](../../lib/chatmd/chatmd_attributes.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_declaration_schema.mli` | [contract](../../lib/chatmd/chatmd_declaration_schema.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_document_occurrence.mli` | [contract](../../lib/chatmd/chatmd_document_occurrence.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_extension_declaration.mli` | [contract](../../lib/chatmd/chatmd_extension_declaration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_extraction_map.mli` | [contract](../../lib/chatmd/chatmd_extraction_map.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_import_expansion.mli` | [contract](../../lib/chatmd/chatmd_import_expansion.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_located_ast.mli` | [contract](../../lib/chatmd/chatmd_located_ast.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_moderator_runtime_declaration.mli` | [contract](../../lib/chatmd/chatmd_moderator_runtime_declaration.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_owned_parser.mli` | [contract](../../lib/chatmd/chatmd_owned_parser.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_parser_builder.mli` | [contract](../../lib/chatmd/chatmd_parser_builder.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_parser_input.mli` | [contract](../../lib/chatmd/chatmd_parser_input.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_read_file_declaration.mli` | [contract](../../lib/chatmd/chatmd_read_file_declaration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_read_file_spec.mli` | [contract](../../lib/chatmd/chatmd_read_file_spec.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_script_declaration.mli` | [contract](../../lib/chatmd/chatmd_script_declaration.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_shell_declaration.mli` | [contract](../../lib/chatmd/chatmd_shell_declaration.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_shell_schema.mli` | [contract](../../lib/chatmd/chatmd_shell_schema.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_shell_serialization.mli` | [contract](../../lib/chatmd/chatmd_shell_serialization.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_source_bundle.mli` | [contract](../../lib/chatmd/chatmd_source_bundle.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/chatmd_tag_scope.mli` | [contract](../../lib/chatmd/chatmd_tag_scope.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd/prompt.mli` | [contract](../../lib/chatmd/prompt.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/chatmd/source_loader.mli` | [contract](../../lib/chatmd/source_loader.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/authoring_metadata.mli` | [contract](../../lib/chatmd_shell_spec/authoring_metadata.mli) | [integration](../agent-server/extensibility-foundations.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/builtin_profile.mli` | [contract](../../lib/chatmd_shell_spec/builtin_profile.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/chatmd_script_spec.mli` | [contract](../../lib/chatmd_shell_spec/chatmd_script_spec.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/diagnostic.mli` | [contract](../../lib/chatmd_shell_spec/diagnostic.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/duration.mli` | [contract](../../lib/chatmd_shell_spec/duration.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/extension_spec.mli` | [contract](../../lib/chatmd_shell_spec/extension_spec.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/feature.mli` | [contract](../../lib/chatmd_shell_spec/feature.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/manifest.mli` | [contract](../../lib/chatmd_shell_spec/manifest.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/manifest_authorization.mli` | [contract](../../lib/chatmd_shell_spec/manifest_authorization.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/manifest_compiler.mli` | [contract](../../lib/chatmd_shell_spec/manifest_compiler.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/manifest_defaults.mli` | [contract](../../lib/chatmd_shell_spec/manifest_defaults.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/manifest_merge.mli` | [contract](../../lib/chatmd_shell_spec/manifest_merge.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/manifest_prepared_hook.mli` | [contract](../../lib/chatmd_shell_spec/manifest_prepared_hook.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/path_expr.mli` | [contract](../../lib/chatmd_shell_spec/path_expr.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/script_project.mli` | [contract](../../lib/chatmd_shell_spec/script_project.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/script_reference.mli` | [contract](../../lib/chatmd_shell_spec/script_reference.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/shell_element.mli` | [contract](../../lib/chatmd_shell_spec/shell_element.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/shell_spec.mli` | [contract](../../lib/chatmd_shell_spec/shell_spec.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/shell_tool_spec.mli` | [contract](../../lib/chatmd_shell_spec/shell_tool_spec.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/source_ref.mli` | [contract](../../lib/chatmd_shell_spec/source_ref.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatmd_shell_spec/tool_schema.mli` | [contract](../../lib/chatmd_shell_spec/tool_schema.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_alias_equivalence.mli` | [contract](../../lib/chatml/chatml_alias_equivalence.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_binding_pattern.mli` | [contract](../../lib/chatml/chatml_binding_pattern.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_binding_value.mli` | [contract](../../lib/chatml/chatml_binding_value.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_builtin_callback.mli` | [contract](../../lib/chatml/chatml_builtin_callback.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_builtin_composition.mli` | [contract](../../lib/chatml/chatml_builtin_composition.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_builtin_modules.mli` | [contract](../../lib/chatml/chatml_builtin_modules.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_builtin_spec.mli` | [contract](../../lib/chatml/chatml_builtin_spec.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_builtin_surface.mli` | [contract](../../lib/chatml/chatml_builtin_surface.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_checkpoint.mli` | [contract](../../lib/chatml/chatml_checkpoint.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_compilation.mli` | [contract](../../lib/chatml/chatml_compilation.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_compilation_checkpoint.mli` | [contract](../../lib/chatml/chatml_compilation_checkpoint.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_compiler_contract.mli` | [contract](../../lib/chatml/chatml_compiler_contract.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_configured_check.mli` | [contract](../../lib/chatml/chatml_configured_check.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_configured_resolution.mli` | [contract](../../lib/chatml/chatml_configured_resolution.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_context_rollover.mli` | [contract](../../lib/chatml/chatml_context_rollover.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_contract_encoding.mli` | [contract](../../lib/chatml/chatml_contract_encoding.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_debug_log.mli` | [contract](../../lib/chatml/chatml_debug_log.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_equality_requirement.mli` | [contract](../../lib/chatml/chatml_equality_requirement.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_eval.mli` | [contract](../../lib/chatml/chatml_eval.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_execution.mli` | [contract](../../lib/chatml/chatml_execution.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_extension_surface.mli` | [contract](../../lib/chatml/chatml_extension_surface.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_host_runtime.mli` | [contract](../../lib/chatml/chatml_host_runtime.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_inferred_type.mli` | [contract](../../lib/chatml/chatml_inferred_type.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_lang.mli` | [contract](../../lib/chatml/chatml_lang.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_lexer.mli` | [contract](../../lib/chatml/chatml_lexer.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_moderator_runtime.mli` | [contract](../../lib/chatml/chatml_moderator_runtime.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_module_reference.mli` | [contract](../../lib/chatml/chatml_module_reference.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_module_signature.mli` | [contract](../../lib/chatml/chatml_module_signature.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_module_visibility.mli` | [contract](../../lib/chatml/chatml_module_visibility.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_owned_source.mli` | [contract](../../lib/chatml/chatml_owned_source.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_parse.mli` | [contract](../../lib/chatml/chatml_parse.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_repl_completion.mli` | [contract](../../lib/chatml/chatml_repl_completion.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_repl_type_roots.mli` | [contract](../../lib/chatml/chatml_repl_type_roots.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_repl_typing.mli` | [contract](../../lib/chatml/chatml_repl_typing.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_resolver.mli` | [contract](../../lib/chatml/chatml_resolver.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_runtime.mli` | [contract](../../lib/chatml/chatml_runtime.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_semantic_binding.mli` | [contract](../../lib/chatml/chatml_semantic_binding.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_semantic_elaboration.mli` | [contract](../../lib/chatml/chatml_semantic_elaboration.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_semantic_host.mli` | [contract](../../lib/chatml/chatml_semantic_host.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_semantic_recorder.mli` | [contract](../../lib/chatml/chatml_semantic_recorder.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_semantic_scope.mli` | [contract](../../lib/chatml/chatml_semantic_scope.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_shape_kind.mli` | [contract](../../lib/chatml/chatml_shape_kind.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_signature_check.mli` | [contract](../../lib/chatml/chatml_signature_check.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_static_surface.mli` | [contract](../../lib/chatml/chatml_static_surface.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_surface_inventory.mli` | [contract](../../lib/chatml/chatml_surface_inventory.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_syntax_name.mli` | [contract](../../lib/chatml/chatml_syntax_name.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_syntax_sites.mli` | [contract](../../lib/chatml/chatml_syntax_sites.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_table_snapshot.mli` | [contract](../../lib/chatml/chatml_table_snapshot.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_task_array.mli` | [contract](../../lib/chatml/chatml_task_array.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_task_array_mode.mli` | [contract](../../lib/chatml/chatml_task_array_mode.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_tokens.mli` | [contract](../../lib/chatml/chatml_tokens.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_tuple.mli` | [contract](../../lib/chatml/chatml_tuple.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_type_alias.mli` | [contract](../../lib/chatml/chatml_type_alias.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_type_expr.mli` | [contract](../../lib/chatml/chatml_type_expr.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_type_graph_copy.mli` | [contract](../../lib/chatml/chatml_type_graph_copy.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_type_probe.mli` | [contract](../../lib/chatml/chatml_type_probe.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_type_scheme.mli` | [contract](../../lib/chatml/chatml_type_scheme.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_type_snapshot.mli` | [contract](../../lib/chatml/chatml_type_snapshot.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_type_validity.mli` | [contract](../../lib/chatml/chatml_type_validity.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_value_codec.mli` | [contract](../../lib/chatml/chatml_value_codec.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/chatml/chatml_value_scope.mli` | [contract](../../lib/chatml/chatml_value_scope.mli) | [integration](../agent-server/chatml-orchestration.md) | Public interface + current host guide. |
| `lib/credential_registry/credential_registry.mli` | [contract](../../lib/credential_registry/credential_registry.mli) | [integration](../lib/credential_registry.doc.md) | Public interface + current host guide. |
| `lib/credential_registry_model/credential_registry_model.mli` | [contract](../../lib/credential_registry_model/credential_registry_model.mli) | [integration](../lib/credential_registry_model.doc.md) | Public interface + current host guide. |
| `lib/history_chatmd/chatmd_output.mli` | [contract](../../lib/history_chatmd/chatmd_output.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/history_chatmd/history_chatmd.mli` | [contract](../../lib/history_chatmd/history_chatmd.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/history_entry.mli` | [contract](../../lib/history_entry.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/inference/event.mli` | [contract](../../lib/inference/event.mli) | [integration](../neutral-inference-contracts.md) | Public interface + current host guide. |
| `lib/inference/inference.mli` | [contract](../../lib/inference/inference.mli) | [integration](../neutral-inference-contracts.md) | Public interface + current host guide. |
| `lib/inference/observation.mli` | [contract](../../lib/inference/observation.mli) | [integration](../neutral-inference-contracts.md) | Public interface + current host guide. |
| `lib/inference/request.mli` | [contract](../../lib/inference/request.mli) | [integration](../neutral-inference-contracts.md) | Public interface + current host guide. |
| `lib/inference/request_guidance.mli` | [contract](../../lib/inference/request_guidance.mli) | [integration](../neutral-inference-contracts.md) | Public interface + current host guide. |
| `lib/inference/selection.mli` | [contract](../../lib/inference/selection.mli) | [integration](../neutral-inference-contracts.md) | Public interface + current host guide. |
| `lib/inference_client/inference_client.mli` | [contract](../../lib/inference_client/inference_client.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_host/compatible_profile.mli` | [contract](../../lib/inference_host/compatible_profile.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_host/credential_bridge.mli` | [contract](../../lib/inference_host/credential_bridge.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_host/inference_host.mli` | [contract](../../lib/inference_host/inference_host.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_host/provider_configuration.mli` | [contract](../../lib/inference_host/provider_configuration.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_host/provider_profiles.mli` | [contract](../../lib/inference_host/provider_profiles.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_runtime/context_capacity.mli` | [contract](../../lib/inference_runtime/context_capacity.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_runtime/inference_runtime.mli` | [contract](../../lib/inference_runtime/inference_runtime.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_runtime/protected_delivery.mli` | [contract](../../lib/inference_runtime/protected_delivery.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_runtime/recovery_input.mli` | [contract](../../lib/inference_runtime/recovery_input.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/inference_runtime/session.mli` | [contract](../../lib/inference_runtime/session.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/inference_adapter.mli` | [contract](../../lib/openai/inference_adapter.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/inference_capacity.mli` | [contract](../../lib/openai/inference_capacity.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/inference_input.mli` | [contract](../../lib/openai/inference_input.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/inference_output.mli` | [contract](../../lib/openai/inference_output.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/responses.mli` | [contract](../../lib/openai/responses.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/openai/responses_codec.mli` | [contract](../../lib/openai/responses_codec.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/openai/responses_driver.mli` | [contract](../../lib/openai/responses_driver.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/responses_history.mli` | [contract](../../lib/openai/responses_history.mli) | [integration](../agent-server/sessions-and-workspaces.md) | Public interface + current host guide. |
| `lib/openai/responses_json.mli` | [contract](../../lib/openai/responses_json.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/openai/responses_live.mli` | [contract](../../lib/openai/responses_live.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/openai/responses_replay.mli` | [contract](../../lib/openai/responses_replay.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/responses_request.mli` | [contract](../../lib/openai/responses_request.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/openai/responses_sse.mli` | [contract](../../lib/openai/responses_sse.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/openai/responses_websocket.mli` | [contract](../../lib/openai/responses_websocket.mli) | [integration](../lib/neutral-inference.md) | Public interface + current host guide. |
| `lib/openai/responses_wire.mli` | [contract](../../lib/openai/responses_wire.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |
| `lib/operator_authorization/operator_authorization.mli` | [contract](../../lib/operator_authorization/operator_authorization.mli) | [integration](../lib/operator_authorization.doc.md) | Public interface + current host guide. |
| `lib/private_storage/private_storage.mli` | [contract](../../lib/private_storage/private_storage.mli) | [integration](../lib/provider_secret_store.doc.md) | Public interface + current host guide. |
| `lib/provider_oauth/oauth_identity.mli` | [contract](../../lib/provider_oauth/oauth_identity.mli) | [integration](../lib/provider_oauth.doc.md) | Public interface + current host guide. |
| `lib/provider_oauth/oauth_transport.mli` | [contract](../../lib/provider_oauth/oauth_transport.mli) | [integration](../lib/provider_oauth.doc.md) | Public interface + current host guide. |
| `lib/provider_oauth/provider_oauth.mli` | [contract](../../lib/provider_oauth/provider_oauth.mli) | [integration](../lib/provider_oauth.doc.md) | Public interface + current host guide. |
| `lib/provider_oauth_protocol/provider_oauth_protocol.mli` | [contract](../../lib/provider_oauth_protocol/provider_oauth_protocol.mli) | [integration](../lib/provider_oauth.doc.md) | Public interface + current host guide. |
| `lib/provider_oauth_registry/provider_oauth_registry.mli` | [contract](../../lib/provider_oauth_registry/provider_oauth_registry.mli) | [integration](../lib/provider_oauth.doc.md) | Public interface + current host guide. |
| `lib/provider_operator/command_intents.mli` | [contract](../../lib/provider_operator/command_intents.mli) | [integration](../lib/provider_operator.doc.md) | Public interface + current host guide. |
| `lib/provider_operator/owner_records.mli` | [contract](../../lib/provider_operator/owner_records.mli) | [integration](../lib/provider_operator.doc.md) | Public interface + current host guide. |
| `lib/provider_operator/profile_admin.mli` | [contract](../../lib/provider_operator/profile_admin.mli) | [integration](../lib/provider_operator.doc.md) | Public interface + current host guide. |
| `lib/provider_operator/provider_operator.mli` | [contract](../../lib/provider_operator/provider_operator.mli) | [integration](../lib/provider_operator.doc.md) | Public interface + current host guide. |
| `lib/provider_runtime/provider_runtime.mli` | [contract](../../lib/provider_runtime/provider_runtime.mli) | [integration](../lib/provider_operator.doc.md) | Public interface + current host guide. |
| `lib/provider_runtime_host/profile_policy.mli` | [contract](../../lib/provider_runtime_host/profile_policy.mli) | [integration](../lib/provider_operator.doc.md) | Public interface + current host guide. |
| `lib/provider_runtime_host/provider_runtime_host.mli` | [contract](../../lib/provider_runtime_host/provider_runtime_host.mli) | [integration](../lib/provider_operator.doc.md) | Public interface + current host guide. |
| `lib/provider_secret_store/provider_secret_store.mli` | [contract](../../lib/provider_secret_store/provider_secret_store.mli) | [integration](../lib/provider_secret_store.doc.md) | Public interface + current host guide. |
| `lib/session_store.mli` | [contract](../../lib/session_store.mli) | [integration](../agent-server/operations.md) | Public interface + current host guide. |
| `lib/shell_access/bounded_process.mli` | [contract](../../lib/shell_access/bounded_process.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_access/process_control.mli` | [contract](../../lib/shell_access/process_control.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_access/process_spawn.mli` | [contract](../../lib/shell_access/process_spawn.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_access/request_channel.mli` | [contract](../../lib/shell_access/request_channel.mli) | [integration](../bin/ochat_agent_helper.doc.md) | Public interface + current host guide. |
| `lib/shell_access/shell_access.mli` | [contract](../../lib/shell_access/shell_access.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_access/shell_access_v2.mli` | [contract](../../lib/shell_access/shell_access_v2.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/activation_gate.mli` | [contract](../../lib/shell_runtime/activation_gate.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/admin_policy.mli` | [contract](../../lib/shell_runtime/admin_policy.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/admin_policy_loader.mli` | [contract](../../lib/shell_runtime/admin_policy_loader.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/approval_broker.mli` | [contract](../../lib/shell_runtime/approval_broker.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/approval_store.mli` | [contract](../../lib/shell_runtime/approval_store.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/audit_replay.mli` | [contract](../../lib/shell_runtime/audit_replay.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/audit_sink.mli` | [contract](../../lib/shell_runtime/audit_sink.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/call_context.mli` | [contract](../../lib/shell_runtime/call_context.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_approval_value.mli` | [contract](../../lib/shell_runtime/chatml_approval_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_audit_value.mli` | [contract](../../lib/shell_runtime/chatml_audit_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_codec.mli` | [contract](../../lib/shell_runtime/chatml_codec.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_context_value.mli` | [contract](../../lib/shell_runtime/chatml_context_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_effect_value.mli` | [contract](../../lib/shell_runtime/chatml_effect_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_extension.mli` | [contract](../../lib/shell_runtime/chatml_extension.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_interceptor_value.mli` | [contract](../../lib/shell_runtime/chatml_interceptor_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_policy_value.mli` | [contract](../../lib/shell_runtime/chatml_policy_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_result_value.mli` | [contract](../../lib/shell_runtime/chatml_result_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/chatml_value.mli` | [contract](../../lib/shell_runtime/chatml_value.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/environment.mli` | [contract](../../lib/shell_runtime/environment.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/executable_analyzer.mli` | [contract](../../lib/shell_runtime/executable_analyzer.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/executable_audit_filter.mli` | [contract](../../lib/shell_runtime/executable_audit_filter.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/executable_interceptor.mli` | [contract](../../lib/shell_runtime/executable_interceptor.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/executable_reviewer.mli` | [contract](../../lib/shell_runtime/executable_reviewer.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/hook_payload.mli` | [contract](../../lib/shell_runtime/hook_payload.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/hook_protocol.mli` | [contract](../../lib/shell_runtime/hook_protocol.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/hook_worker.mli` | [contract](../../lib/shell_runtime/hook_worker.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/host.mli` | [contract](../../lib/shell_runtime/host.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/interrupted_store.mli` | [contract](../../lib/shell_runtime/interrupted_store.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/lowering.mli` | [contract](../../lib/shell_runtime/lowering.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/manifest_authorizer.mli` | [contract](../../lib/shell_runtime/manifest_authorizer.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/manifest_grant_store.mli` | [contract](../../lib/shell_runtime/manifest_grant_store.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/manifest_security.mli` | [contract](../../lib/shell_runtime/manifest_security.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/manifest_signature.mli` | [contract](../../lib/shell_runtime/manifest_signature.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/model_reviewer.mli` | [contract](../../lib/shell_runtime/model_reviewer.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/moderator_process_adapter.mli` | [contract](../../lib/shell_runtime/moderator_process_adapter.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/registry.mli` | [contract](../../lib/shell_runtime/registry.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/registry_code_budget.mli` | [contract](../../lib/shell_runtime/registry_code_budget.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/registry_code_validation.mli` | [contract](../../lib/shell_runtime/registry_code_validation.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/registry_footprint_comparison.mli` | [contract](../../lib/shell_runtime/registry_footprint_comparison.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/registry_resource_footprint.mli` | [contract](../../lib/shell_runtime/registry_resource_footprint.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/registry_runtime_footprint.mli` | [contract](../../lib/shell_runtime/registry_runtime_footprint.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/result.mli` | [contract](../../lib/shell_runtime/result.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/runtime.mli` | [contract](../../lib/shell_runtime/runtime.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/shell_runtime/trusted_source.mli` | [contract](../../lib/shell_runtime/trusted_source.mli) | [integration](../guide/chatmd-shell-host-integration.md) | Public interface + current host guide. |
| `lib/transcript/transcript.mli` | [contract](../../lib/transcript/transcript.mli) | [integration](../agent-server/concepts.md) | Public interface + current host guide. |

## Document inventory

This includes retained historical and unrelated documentation; retention is not
a claim that all examples apply to native/daemon hosts. Changed host semantics
are qualified in entry points, with complete current tutorials in agent-server.

| Document | Path | Disposition |
|---|---|---|
| [page](../README.md) | `docs-src/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../agent-server/README.md) | `docs-src/agent-server/README.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/chatml-orchestration.md) | `docs-src/agent-server/chatml-orchestration.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/concepts.md) | `docs-src/agent-server/concepts.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/configuration.md) | `docs-src/agent-server/configuration.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/embedding.md) | `docs-src/agent-server/embedding.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/environment.md) | `docs-src/agent-server/environment.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/extensibility-foundations.md) | `docs-src/agent-server/extensibility-foundations.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/operations.md) | `docs-src/agent-server/operations.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/operator-contracts.md) | `docs-src/agent-server/operator-contracts.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/permissions-and-security.md) | `docs-src/agent-server/permissions-and-security.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/protocol-types.md) | `docs-src/agent-server/protocol-types.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/protocol.md) | `docs-src/agent-server/protocol.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/quickstart.md) | `docs-src/agent-server/quickstart.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/recurring-automation.md) | `docs-src/agent-server/recurring-automation.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/sessions-and-workspaces.md) | `docs-src/agent-server/sessions-and-workspaces.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/testing.md) | `docs-src/agent-server/testing.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/transports/http.md) | `docs-src/agent-server/transports/http.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/transports/stdio.md) | `docs-src/agent-server/transports/stdio.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/transports/unix.md) | `docs-src/agent-server/transports/unix.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/troubleshooting.md) | `docs-src/agent-server/troubleshooting.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/tutorials/background-agent.md) | `docs-src/agent-server/tutorials/background-agent.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/tutorials/http-client.md) | `docs-src/agent-server/tutorials/http-client.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/tutorials/local-tui.md) | `docs-src/agent-server/tutorials/local-tui.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/tutorials/shell-agent.md) | `docs-src/agent-server/tutorials/shell-agent.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/tutorials/stdio-client.md) | `docs-src/agent-server/tutorials/stdio-client.md` | Current reference/tutorial; offline checker applies. |
| [page](../agent-server/tutorials/unix-daemon.md) | `docs-src/agent-server/tutorials/unix-daemon.md` | Current reference/tutorial; offline checker applies. |
| [page](../applications/README.md) | `docs-src/applications/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/background-workflow.md) | `docs-src/applications/background-workflow.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/change-review.md) | `docs-src/applications/change-review.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/documentation-lab.md) | `docs-src/applications/documentation-lab.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/documentation-review.md) | `docs-src/applications/documentation-review.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/guarded-engineering.md) | `docs-src/applications/guarded-engineering.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/headless-report.md) | `docs-src/applications/headless-report.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/persistent-review-team.md) | `docs-src/applications/persistent-review-team.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/repository-onboarding.md) | `docs-src/applications/repository-onboarding.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../applications/research-brief.md) | `docs-src/applications/research-brief.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/README.md) | `docs-src/bin/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/chat_tui.doc.md) | `docs-src/bin/chat_tui.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/developer-utilities.md) | `docs-src/bin/developer-utilities.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/dsl_script.doc.md) | `docs-src/bin/dsl_script.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/eio_get.doc.md) | `docs-src/bin/eio_get.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/gpt.doc.md) | `docs-src/bin/gpt.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/key_dump.doc.md) | `docs-src/bin/key_dump.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/main.doc.md) | `docs-src/bin/main.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/mcp_server.doc.md) | `docs-src/bin/mcp_server.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/md_index.doc.md) | `docs-src/bin/md_index.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/md_search.doc.md) | `docs-src/bin/md_search.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/mp_prompt.doc.md) | `docs-src/bin/mp_prompt.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/mp_refine_run.doc.md) | `docs-src/bin/mp_refine_run.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/ochat_agent_helper.doc.md) | `docs-src/bin/ochat_agent_helper.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/ochat_agent_server.doc.md) | `docs-src/bin/ochat_agent_server.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/ochat_agent_stdio.doc.md) | `docs-src/bin/ochat_agent_stdio.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/odoc_index.doc.md) | `docs-src/bin/odoc_index.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../bin/odoc_search.doc.md) | `docs-src/bin/odoc_search.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/app.doc.md) | `docs-src/chat_tui/app.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/controller.doc.md) | `docs-src/chat_tui/controller.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/highlight_grammars.doc.md) | `docs-src/chat_tui/highlight_grammars.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/highlight_registry.doc.md) | `docs-src/chat_tui/highlight_registry.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/highlight_theme.doc.md) | `docs-src/chat_tui/highlight_theme.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/highlight_tm_engine.doc.md) | `docs-src/chat_tui/highlight_tm_engine.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/model.doc.md) | `docs-src/chat_tui/model.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/renderer.doc.md) | `docs-src/chat_tui/renderer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui/types.doc.md) | `docs-src/chat_tui/types.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chat_tui_renderer2_whitepaper.md) | `docs-src/chat_tui_renderer2_whitepaper.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chatmd/README.md) | `docs-src/chatmd/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chatml/README.md) | `docs-src/chatml/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chatml-async-completion-lifecycle.md) | `docs-src/chatml-async-completion-lifecycle.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chatml-budget-policy.md) | `docs-src/chatml-budget-policy.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chatml-host-session-controller-contract.md) | `docs-src/chatml-host-session-controller-contract.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chatml-safe-point-and-effective-history.md) | `docs-src/chatml-safe-point-and-effective-history.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../chatml-ui-host-capabilities.md) | `docs-src/chatml-ui-host-capabilities.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../cli/chat-completion.md) | `docs-src/cli/chat-completion.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../cli/shell-runtime-management.md) | `docs-src/cli/shell-runtime-management.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../concepts/how-ochat-works.md) | `docs-src/concepts/how-ochat-works.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../context_compaction/compactor.doc.md) | `docs-src/context_compaction/compactor.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../context_compaction/config.doc.md) | `docs-src/context_compaction/config.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../context_compaction/relevance_judge.doc.md) | `docs-src/context_compaction/relevance_judge.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../design/chatml-authoring-services.md) | `docs-src/design/chatml-authoring-services.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/chatml-developer-runtime.md) | `docs-src/design/chatml-developer-runtime.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/chatml-execution-tracing.md) | `docs-src/design/chatml-execution-tracing.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/chatml-type-display.md) | `docs-src/design/chatml-type-display.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/chatml-type-graph-copy.md) | `docs-src/design/chatml-type-graph-copy.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/composable-agent-goals.md) | `docs-src/design/composable-agent-goals.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/composable-agent-instructions-and-packages.md) | `docs-src/design/composable-agent-instructions-and-packages.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/composable-agent-recurrence.md) | `docs-src/design/composable-agent-recurrence.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-authoring-integration.md) | `docs-src/design/desktop-authoring-integration.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-macos-qualification.md) | `docs-src/design/desktop-macos-qualification.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-runtime-integration.md) | `docs-src/design/desktop-runtime-integration.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-session-workflows.md) | `docs-src/design/desktop-session-workflows.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-ui/README.md) | `docs-src/design/desktop-ui/README.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-ui/conversation.md) | `docs-src/design/desktop-ui/conversation.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-ui/foundation.md) | `docs-src/design/desktop-ui/foundation.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-ui/hosts.md) | `docs-src/design/desktop-ui/hosts.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-ui/library.md) | `docs-src/design/desktop-ui/library.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-ui/shell.md) | `docs-src/design/desktop-ui/shell.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/desktop-ui/studio.md) | `docs-src/design/desktop-ui/studio.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/developer-command-storage.md) | `docs-src/design/developer-command-storage.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/durable-moderator-queue.md) | `docs-src/design/durable-moderator-queue.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/local-context-recovery.md) | `docs-src/design/local-context-recovery.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/local-context-rollover.md) | `docs-src/design/local-context-rollover.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/ochat-agent-server-implementation-spec.md) | `docs-src/design/ochat-agent-server-implementation-spec.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../design/ochat-agent-server-spec.md) | `docs-src/design/ochat-agent-server-spec.md` | Canonical design; conceptual/compatibility qualifications retained. |
| [page](../development/admin-remediation-notes.md) | `docs-src/development/admin-remediation-notes.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/bounded-document-conversion.md) | `docs-src/development/bounded-document-conversion.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/captured-document-content.md) | `docs-src/development/captured-document-content.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatmd-content-custody.md) | `docs-src/development/chatmd-content-custody.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-authoring-context.md) | `docs-src/development/chatml-authoring-context.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-authoring-source-host.md) | `docs-src/development/chatml-authoring-source-host.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-developer-capture.md) | `docs-src/development/chatml-developer-capture.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-extensibility-handoff.md) | `docs-src/development/chatml-extensibility-handoff.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-program-custody.md) | `docs-src/development/chatml-program-custody.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-repl-submission.md) | `docs-src/development/chatml-repl-submission.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-semantic-queries.md) | `docs-src/development/chatml-semantic-queries.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/chatml-source-preparation.md) | `docs-src/development/chatml-source-preparation.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/code-documentation-audit.md) | `docs-src/development/code-documentation-audit.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/context-window-tools.md) | `docs-src/development/context-window-tools.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/documentation-coverage.md) | `docs-src/development/documentation-coverage.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/documentation-worklog.md) | `docs-src/development/documentation-worklog.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/final-audit-remediation.md) | `docs-src/development/final-audit-remediation.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/goal-accounting.md) | `docs-src/development/goal-accounting.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/gpuio-preview-qualification.md) | `docs-src/development/gpuio-preview-qualification.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/language-highlighting.md) | `docs-src/development/language-highlighting.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/library-reference-remediation.md) | `docs-src/development/library-reference-remediation.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/macos-core-build-and-distribution.md) | `docs-src/development/macos-core-build-and-distribution.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/operator-recovery-rollover.md) | `docs-src/development/operator-recovery-rollover.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/persistent-goal-domain.md) | `docs-src/development/persistent-goal-domain.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/project-source-host.md) | `docs-src/development/project-source-host.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/readme-content-audit.md) | `docs-src/development/readme-content-audit.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/recovery-history-tools.md) | `docs-src/development/recovery-history-tools.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/recovery-note-shares.md) | `docs-src/development/recovery-note-shares.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/recovery-note-tools.md) | `docs-src/development/recovery-note-tools.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/recovery-window-membership.md) | `docs-src/development/recovery-window-membership.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/script-project-baselines.md) | `docs-src/development/script-project-baselines.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/terminal-highlighting.md) | `docs-src/development/terminal-highlighting.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../development/typeahead-verification.md) | `docs-src/development/typeahead-verification.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/README.md) | `docs-src/examples/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/agent-server/README.md) | `docs-src/examples/agent-server/README.md` | Current reference/tutorial; offline checker applies. |
| [page](../examples/agent-server/config/README.md) | `docs-src/examples/agent-server/config/README.md` | Current reference/tutorial; offline checker applies. |
| [page](../examples/applications/documentation-lab/README.md) | `docs-src/examples/applications/documentation-lab/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/applications/documentation-lab/sample-project/tutorials/broken.md) | `docs-src/examples/applications/documentation-lab/sample-project/tutorials/broken.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/applications/documentation-lab/sample-project/tutorials/passing.md) | `docs-src/examples/applications/documentation-lab/sample-project/tutorials/passing.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/applications/guarded-engineering/README.md) | `docs-src/examples/applications/guarded-engineering/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/applications/persistent-review-team/README.md) | `docs-src/examples/applications/persistent-review-team/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/chatml/projects/shared-counter/README.md) | `docs-src/examples/chatml/projects/shared-counter/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/learning/context-recovery/README.md) | `docs-src/examples/learning/context-recovery/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/learning/goal-recurrence/README.md) | `docs-src/examples/learning/goal-recurrence/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/learning/goal-recurrence/guidance/AGENTS.md) | `docs-src/examples/learning/goal-recurrence/guidance/AGENTS.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/learning/goal-recurrence/guidance/release-review/SKILL.md) | `docs-src/examples/learning/goal-recurrence/guidance/release-review/SKILL.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/learning/goal-requests/README.md) | `docs-src/examples/learning/goal-requests/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/learning/lantern/sample-project/docs/reference.md) | `docs-src/examples/learning/lantern/sample-project/docs/reference.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/learning/lantern/sample-project/docs/setup.md) | `docs-src/examples/learning/lantern/sample-project/docs/setup.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../examples/prompt-patterns.md) | `docs-src/examples/prompt-patterns.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/admitted-instructions.md) | `docs-src/guide/admitted-instructions.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/authoring-context-tool.md) | `docs-src/guide/authoring-context-tool.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/authoring-source-bundle.md) | `docs-src/guide/authoring-source-bundle.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/authoring-topic-corpus.md) | `docs-src/guide/authoring-topic-corpus.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/build-troubleshooting.md) | `docs-src/guide/build-troubleshooting.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/builtin-instructions.md) | `docs-src/guide/builtin-instructions.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chat_tui.md) | `docs-src/guide/chat_tui.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-authoring-capabilities.md) | `docs-src/guide/chatmd-authoring-capabilities.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-authoring-definitions.md) | `docs-src/guide/chatmd-authoring-definitions.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-shell-examples.md) | `docs-src/guide/chatmd-shell-examples.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-shell-extensions.md) | `docs-src/guide/chatmd-shell-extensions.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-shell-host-integration.md) | `docs-src/guide/chatmd-shell-host-integration.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-shell-persistence-and-audit.md) | `docs-src/guide/chatmd-shell-persistence-and-audit.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-shell-runtime-internals.md) | `docs-src/guide/chatmd-shell-runtime-internals.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatmd-shell-security.md) | `docs-src/guide/chatmd-shell-security.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-authoring-background.md) | `docs-src/guide/chatml-authoring-background.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-authoring-children.md) | `docs-src/guide/chatml-authoring-children.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-authoring-goals.md) | `docs-src/guide/chatml-authoring-goals.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-authoring-language.md) | `docs-src/guide/chatml-authoring-language.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-authoring-primer.md) | `docs-src/guide/chatml-authoring-primer.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-authoring-runs.md) | `docs-src/guide/chatml-authoring-runs.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-authoring-runtime.md) | `docs-src/guide/chatml-authoring-runtime.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-background-values.md) | `docs-src/guide/chatml-background-values.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-collections.md) | `docs-src/guide/chatml-collections.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-development-services.md) | `docs-src/guide/chatml-development-services.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-development-workflow.md) | `docs-src/guide/chatml-development-workflow.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-evaluation.md) | `docs-src/guide/chatml-evaluation.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-execution-limits.md) | `docs-src/guide/chatml-execution-limits.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-global-helpers.md) | `docs-src/guide/chatml-global-helpers.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-host-effects.md) | `docs-src/guide/chatml-host-effects.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-implementation-architecture.md) | `docs-src/guide/chatml-implementation-architecture.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-inference.md) | `docs-src/guide/chatml-inference.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-installed-libraries.md) | `docs-src/guide/chatml-installed-libraries.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-invocation-context.md) | `docs-src/guide/chatml-invocation-context.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-json.md) | `docs-src/guide/chatml-json.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-language-spec.md) | `docs-src/guide/chatml-language-spec.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-lifecycle-composition.md) | `docs-src/guide/chatml-lifecycle-composition.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-match-semantics.md) | `docs-src/guide/chatml-match-semantics.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-moderator-data.md) | `docs-src/guide/chatml-moderator-data.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-moderator-runtime.md) | `docs-src/guide/chatml-moderator-runtime.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-native-requests.md) | `docs-src/guide/chatml-native-requests.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-ocaml-differences.md) | `docs-src/guide/chatml-ocaml-differences.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-parsing-and-diagnostics.md) | `docs-src/guide/chatml-parsing-and-diagnostics.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-runtime-control.md) | `docs-src/guide/chatml-runtime-control.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-session-lifecycle.md) | `docs-src/guide/chatml-session-lifecycle.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-strings.md) | `docs-src/guide/chatml-strings.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-surface-inventory.md) | `docs-src/guide/chatml-surface-inventory.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-tables.md) | `docs-src/guide/chatml-tables.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/chatml-task-effects.md) | `docs-src/guide/chatml-task-effects.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/delegated-tools.md) | `docs-src/guide/delegated-tools.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/desktop-studio.md) | `docs-src/guide/desktop-studio.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/desktop.md) | `docs-src/guide/desktop.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/general-agent-workflow.md) | `docs-src/guide/general-agent-workflow.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/native-goal-metadata.md) | `docs-src/guide/native-goal-metadata.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/search-and-indexing.md) | `docs-src/guide/search-and-indexing.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/search-examples/README.md) | `docs-src/guide/search-examples/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/search-examples/md-search.md) | `docs-src/guide/search-examples/md-search.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/search-examples/ochat-query.md) | `docs-src/guide/search-examples/ochat-query.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/search-examples/odoc-search.md) | `docs-src/guide/search-examples/odoc-search.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../guide/subagents.md) | `docs-src/guide/subagents.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/Io.doc.md) | `docs-src/lib/Io.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/README.md) | `docs-src/lib/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_client/architecture.doc.md) | `docs-src/lib/agent_client/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_protocol/architecture.doc.md) | `docs-src/lib/agent_protocol/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_server/architecture.doc.md) | `docs-src/lib/agent_server/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_server/run_start_service.doc.md) | `docs-src/lib/agent_server/run_start_service.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_session/architecture.doc.md) | `docs-src/lib/agent_session/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_session/compaction_archive.doc.md) | `docs-src/lib/agent_session/compaction_archive.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_session/goal_accounting.doc.md) | `docs-src/lib/agent_session/goal_accounting.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_session/goal_catalog.doc.md) | `docs-src/lib/agent_session/goal_catalog.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_session/goal_runs.doc.md) | `docs-src/lib/agent_session/goal_runs.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_session/run_terminal_capacity.doc.md) | `docs-src/lib/agent_session/run_terminal_capacity.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_store/architecture.doc.md) | `docs-src/lib/agent_store/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_store/captured_prompt_artifact.doc.md) | `docs-src/lib/agent_store/captured_prompt_artifact.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_transport_client/architecture.doc.md) | `docs-src/lib/agent_transport_client/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_transport_http/architecture.doc.md) | `docs-src/lib/agent_transport_http/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_transport_socket/architecture.doc.md) | `docs-src/lib/agent_transport_socket/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/agent_transport_stdio/architecture.doc.md) | `docs-src/lib/agent_transport_stdio/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/apply_patch.doc.md) | `docs-src/lib/apply_patch.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/apply_patch_error.doc.md) | `docs-src/lib/apply_patch_error.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/bin_prot_utils_eio.doc.md) | `docs-src/lib/bin_prot_utils_eio.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/bm25.doc.md) | `docs-src/lib/bm25.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/agent_runtime.doc.md) | `docs-src/lib/chat_response/agent_runtime.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/cache.doc.md) | `docs-src/lib/chat_response/cache.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/chatml_moderation.doc.md) | `docs-src/lib/chat_response/chatml_moderation.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/config.doc.md) | `docs-src/lib/chat_response/config.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/converter.doc.md) | `docs-src/lib/chat_response/converter.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/ctx.doc.md) | `docs-src/lib/chat_response/ctx.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/driver.doc.md) | `docs-src/lib/chat_response/driver.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/fetch.doc.md) | `docs-src/lib/chat_response/fetch.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/fork.doc.md) | `docs-src/lib/chat_response/fork.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/history_stream_event.doc.md) | `docs-src/lib/chat_response/history_stream_event.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/in_memory_stream.doc.md) | `docs-src/lib/chat_response/in_memory_stream.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/mcp_discovery_cache.doc.md) | `docs-src/lib/chat_response/mcp_discovery_cache.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/moderation.doc.md) | `docs-src/lib/chat_response/moderation.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/response_loop.doc.md) | `docs-src/lib/chat_response/response_loop.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_response/tool.doc.md) | `docs-src/lib/chat_response/tool.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/agent_event_apply.doc.md) | `docs-src/lib/chat_tui/agent_event_apply.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/agent_history_layout.doc.md) | `docs-src/lib/chat_tui/agent_history_layout.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/agent_permission_view.doc.md) | `docs-src/lib/chat_tui/agent_permission_view.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/agent_projection.doc.md) | `docs-src/lib/chat_tui/agent_projection.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/agent_security_projection.doc.md) | `docs-src/lib/chat_tui/agent_security_projection.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/agent_session_client.doc.md) | `docs-src/lib/chat_tui/agent_session_client.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/agent_work_view.doc.md) | `docs-src/lib/chat_tui/agent_work_view.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app.doc.md) | `docs-src/lib/chat_tui/app.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app_compaction.doc.md) | `docs-src/lib/chat_tui/app_compaction.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app_events.doc.md) | `docs-src/lib/chat_tui/app_events.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app_reducer.doc.md) | `docs-src/lib/chat_tui/app_reducer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app_runtime.doc.md) | `docs-src/lib/chat_tui/app_runtime.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app_stream_apply.doc.md) | `docs-src/lib/chat_tui/app_stream_apply.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app_streaming.doc.md) | `docs-src/lib/chat_tui/app_streaming.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/app_submit.doc.md) | `docs-src/lib/chat_tui/app_submit.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/cmd.doc.md) | `docs-src/lib/chat_tui/cmd.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/connection_status.doc.md) | `docs-src/lib/chat_tui/connection_status.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/controller.doc.md) | `docs-src/lib/chat_tui/controller.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/controller_cmdline.doc.md) | `docs-src/lib/chat_tui/controller_cmdline.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/controller_normal.doc.md) | `docs-src/lib/chat_tui/controller_normal.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/controller_shared.doc.md) | `docs-src/lib/chat_tui/controller_shared.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/controller_shell_security.doc.md) | `docs-src/lib/chat_tui/controller_shell_security.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/controller_types.doc.md) | `docs-src/lib/chat_tui/controller_types.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/conversation.doc.md) | `docs-src/lib/chat_tui/conversation.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/highlight_grammars.doc.md) | `docs-src/lib/chat_tui/highlight_grammars.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/highlight_registry.doc.md) | `docs-src/lib/chat_tui/highlight_registry.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/highlight_styles.doc.md) | `docs-src/lib/chat_tui/highlight_styles.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/highlight_theme.doc.md) | `docs-src/lib/chat_tui/highlight_theme.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/highlight_tm_engine.doc.md) | `docs-src/lib/chat_tui/highlight_tm_engine.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/highlight_tm_loader.doc.md) | `docs-src/lib/chat_tui/highlight_tm_loader.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/markdown_fences.doc.md) | `docs-src/lib/chat_tui/markdown_fences.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/model.doc.md) | `docs-src/lib/chat_tui/model.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/path_completion.doc.md) | `docs-src/lib/chat_tui/path_completion.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/persistence.doc.md) | `docs-src/lib/chat_tui/persistence.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer.doc.md) | `docs-src/lib/chat_tui/renderer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer2.doc.md) | `docs-src/lib/chat_tui/renderer2.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_component_history.doc.md) | `docs-src/lib/chat_tui/renderer_component_history.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_component_input_box.doc.md) | `docs-src/lib/chat_tui/renderer_component_input_box.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_component_message.doc.md) | `docs-src/lib/chat_tui/renderer_component_message.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_component_status_bar.doc.md) | `docs-src/lib/chat_tui/renderer_component_status_bar.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_highlight_engine.doc.md) | `docs-src/lib/chat_tui/renderer_highlight_engine.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_lang.doc.md) | `docs-src/lib/chat_tui/renderer_lang.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_page_chat.doc.md) | `docs-src/lib/chat_tui/renderer_page_chat.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_page_shell_security.doc.md) | `docs-src/lib/chat_tui/renderer_page_shell_security.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_pages.doc.md) | `docs-src/lib/chat_tui/renderer_pages.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_shell_approval.doc.md) | `docs-src/lib/chat_tui/renderer_shell_approval.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/renderer_shell_security_palette.doc.md) | `docs-src/lib/chat_tui/renderer_shell_security_palette.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/shell_management_service.doc.md) | `docs-src/lib/chat_tui/shell_management_service.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/shell_security_page_state.doc.md) | `docs-src/lib/chat_tui/shell_security_page_state.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/shell_security_snapshot.doc.md) | `docs-src/lib/chat_tui/shell_security_snapshot.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/snippet.doc.md) | `docs-src/lib/chat_tui/snippet.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/stream.doc.md) | `docs-src/lib/chat_tui/stream.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/type_ahead_provider.doc.md) | `docs-src/lib/chat_tui/type_ahead_provider.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/types.doc.md) | `docs-src/lib/chat_tui/types.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/ui_helpers.doc.md) | `docs-src/lib/chat_tui/ui_helpers.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/utf8_edit.doc.md) | `docs-src/lib/chat_tui/utf8_edit.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chat_tui/util.doc.md) | `docs-src/lib/chat_tui/util.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd/chatmd_ast.doc.md) | `docs-src/lib/chatmd/chatmd_ast.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd/chatmd_import_expansion.doc.md) | `docs-src/lib/chatmd/chatmd_import_expansion.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd/chatmd_lexer.doc.md) | `docs-src/lib/chatmd/chatmd_lexer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd/chatmd_parser.doc.md) | `docs-src/lib/chatmd/chatmd_parser.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd/chatmd_script_declaration.doc.md) | `docs-src/lib/chatmd/chatmd_script_declaration.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd/prompt.doc.md) | `docs-src/lib/chatmd/prompt.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd/source_loader.doc.md) | `docs-src/lib/chatmd/source_loader.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatmd_shell_spec/architecture.doc.md) | `docs-src/lib/chatmd_shell_spec/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatml/chatml_builtin_modules.doc.md) | `docs-src/lib/chatml/chatml_builtin_modules.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatml/chatml_lang.doc.md) | `docs-src/lib/chatml/chatml_lang.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatml/chatml_lexer.doc.md) | `docs-src/lib/chatml/chatml_lexer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatml/chatml_parser.doc.md) | `docs-src/lib/chatml/chatml_parser.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatml/chatml_resolver.doc.md) | `docs-src/lib/chatml/chatml_resolver.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatml/chatml_typechecker.doc.md) | `docs-src/lib/chatml/chatml_typechecker.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/chatml/frame_env.doc.md) | `docs-src/lib/chatml/frame_env.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/context_compaction/summarizer.doc.md) | `docs-src/lib/context_compaction/summarizer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/credential_registry.doc.md) | `docs-src/lib/credential_registry.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/credential_registry_model.doc.md) | `docs-src/lib/credential_registry_model.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/definitions.doc.md) | `docs-src/lib/definitions.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/dune_describe.doc.md) | `docs-src/lib/dune_describe.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/embed_service.doc.md) | `docs-src/lib/embed_service.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/embedding.md) | `docs-src/lib/embedding.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/environment.doc.md) | `docs-src/lib/environment.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/functions.doc.md) | `docs-src/lib/functions.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/github.doc.md) | `docs-src/lib/github.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/gpt_function.doc.md) | `docs-src/lib/gpt_function.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/indexer.doc.md) | `docs-src/lib/indexer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/inference-observations.md) | `docs-src/lib/inference-observations.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/jsonaf_ext.doc.md) | `docs-src/lib/jsonaf_ext.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/log.doc.md) | `docs-src/lib/log.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/lru_cache.doc.md) | `docs-src/lib/lru_cache.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/markdown_crawler.doc.md) | `docs-src/lib/markdown_crawler.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/markdown_indexer.doc.md) | `docs-src/lib/markdown_indexer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/markdown_snippet.doc.md) | `docs-src/lib/markdown_snippet.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_client.doc.md) | `docs-src/lib/mcp/mcp_client.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_prompt_agent.doc.md) | `docs-src/lib/mcp/mcp_prompt_agent.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_server_core.doc.md) | `docs-src/lib/mcp/mcp_server_core.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_server_http.doc.md) | `docs-src/lib/mcp/mcp_server_http.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_server_router.doc.md) | `docs-src/lib/mcp/mcp_server_router.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_tool.doc.md) | `docs-src/lib/mcp/mcp_tool.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_transport.doc.md) | `docs-src/lib/mcp/mcp_transport.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_transport_http.doc.md) | `docs-src/lib/mcp/mcp_transport_http.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_transport_interface.doc.md) | `docs-src/lib/mcp/mcp_transport_interface.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_transport_stdio.doc.md) | `docs-src/lib/mcp/mcp_transport_stdio.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mcp/mcp_types.doc.md) | `docs-src/lib/mcp/mcp_types.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/md_index_catalog.doc.md) | `docs-src/lib/md_index_catalog.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/merlin.doc.md) | `docs-src/lib/merlin.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/aggregator.doc.md) | `docs-src/lib/meta_prompting/aggregator.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/context.doc.md) | `docs-src/lib/meta_prompting/context.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/evaluator.doc.md) | `docs-src/lib/meta_prompting/evaluator.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/meta_prompting.doc.md) | `docs-src/lib/meta_prompting/meta_prompting.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/mp_flow.doc.md) | `docs-src/lib/meta_prompting/mp_flow.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/preprocessor.doc.md) | `docs-src/lib/meta_prompting/preprocessor.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/prompt_factory.doc.md) | `docs-src/lib/meta_prompting/prompt_factory.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/prompt_factory_online.doc.md) | `docs-src/lib/meta_prompting/prompt_factory_online.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/prompt_intf.doc.md) | `docs-src/lib/meta_prompting/prompt_intf.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/prompting_guides.doc.md) | `docs-src/lib/meta_prompting/prompting_guides.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/prompts.doc.md) | `docs-src/lib/meta_prompting/prompts.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/recursive_mp.doc.md) | `docs-src/lib/meta_prompting/recursive_mp.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting/task_intf.doc.md) | `docs-src/lib/meta_prompting/task_intf.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/meta_prompting.doc.md) | `docs-src/lib/meta_prompting.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/mime.doc.md) | `docs-src/lib/mime.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/neutral-inference.md) | `docs-src/lib/neutral-inference.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/notty-eio/notty_eio.doc.md) | `docs-src/lib/notty-eio/notty_eio.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/notty_scroll_box.doc.md) | `docs-src/lib/notty_scroll_box.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_client_credentials.doc.md) | `docs-src/lib/oauth/oauth2_client_credentials.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_client_store.doc.md) | `docs-src/lib/oauth/oauth2_client_store.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_http.doc.md) | `docs-src/lib/oauth/oauth2_http.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_manager.doc.md) | `docs-src/lib/oauth/oauth2_manager.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_pkce.doc.md) | `docs-src/lib/oauth/oauth2_pkce.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_pkce_flow.doc.md) | `docs-src/lib/oauth/oauth2_pkce_flow.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_server_client_storage.doc.md) | `docs-src/lib/oauth/oauth2_server_client_storage.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_server_routes.doc.md) | `docs-src/lib/oauth/oauth2_server_routes.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_server_storage.doc.md) | `docs-src/lib/oauth/oauth2_server_storage.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_server_types.doc.md) | `docs-src/lib/oauth/oauth2_server_types.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/oauth/oauth2_types.doc.md) | `docs-src/lib/oauth/oauth2_types.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/ocaml_parser.doc.md) | `docs-src/lib/ocaml_parser.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/odoc_crawler.doc.md) | `docs-src/lib/odoc_crawler.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/odoc_indexer.doc.md) | `docs-src/lib/odoc_indexer.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/odoc_snippet.doc.md) | `docs-src/lib/odoc_snippet.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/openai/completions.doc.md) | `docs-src/lib/openai/completions.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/openai/embeddings.doc.md) | `docs-src/lib/openai/embeddings.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/openai/responses.doc.md) | `docs-src/lib/openai/responses.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/openai-responses-codecs.md) | `docs-src/lib/openai-responses-codecs.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/openai-responses-driver.md) | `docs-src/lib/openai-responses-driver.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/operator_authorization.doc.md) | `docs-src/lib/operator_authorization.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/package_index.doc.md) | `docs-src/lib/package_index.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/parallel_tool_calls.doc.md) | `docs-src/lib/parallel_tool_calls.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/prompt_session.doc.md) | `docs-src/lib/prompt_session.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/provider_oauth.doc.md) | `docs-src/lib/provider_oauth.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/provider_operator.doc.md) | `docs-src/lib/provider_operator.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/provider_secret_store.doc.md) | `docs-src/lib/provider_secret_store.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/recurrence_rules.doc.md) | `docs-src/lib/recurrence_rules.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/session.doc.md) | `docs-src/lib/session.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/session_store.doc.md) | `docs-src/lib/session_store.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/shell_access/architecture.doc.md) | `docs-src/lib/shell_access/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/shell_access/process_spawn.doc.md) | `docs-src/lib/shell_access/process_spawn.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/shell_runtime/architecture.doc.md) | `docs-src/lib/shell_runtime/architecture.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/source.doc.md) | `docs-src/lib/source.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/template.doc.md) | `docs-src/lib/template.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/tikitoken.doc.md) | `docs-src/lib/tikitoken.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/ttl_lru_cache.doc.md) | `docs-src/lib/ttl_lru_cache.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/vector_db.doc.md) | `docs-src/lib/vector_db.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/webpage_markdown/driver.doc.md) | `docs-src/lib/webpage_markdown/driver.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/webpage_markdown/fetch.doc.md) | `docs-src/lib/webpage_markdown/fetch.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/webpage_markdown/html_to_md.doc.md) | `docs-src/lib/webpage_markdown/html_to_md.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/webpage_markdown/md_render.doc.md) | `docs-src/lib/webpage_markdown/md_render.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../lib/webpage_markdown/tool.doc.md) | `docs-src/lib/webpage_markdown/tool.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../meta_prompting/evaluator.doc.md) | `docs-src/meta_prompting/evaluator.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../meta_prompting/recursive_mp.doc.md) | `docs-src/meta_prompting/recursive_mp.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../meta_prompting/templates.doc.md) | `docs-src/meta_prompting/templates.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../neutral-history-persistence.md) | `docs-src/neutral-history-persistence.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../neutral-inference-contracts.md) | `docs-src/neutral-inference-contracts.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../neutral-transcript-protocol.md) | `docs-src/neutral-transcript-protocol.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../notty_examples_research.md) | `docs-src/notty_examples_research.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../notty_examples_research.md.report.md) | `docs-src/notty_examples_research.md.report.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../openai_responses_tool_output.md) | `docs-src/openai_responses_tool_output.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../overview/chatmd-language.md) | `docs-src/overview/chatmd-language.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../overview/chatmd-shell-runtime.md) | `docs-src/overview/chatmd-shell-runtime.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../overview/chatmd-shell-tools.md) | `docs-src/overview/chatmd-shell-tools.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../overview/project.md) | `docs-src/overview/project.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../overview/tools.md) | `docs-src/overview/tools.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../response_api_tool_output_image_support.md) | `docs-src/response_api_tool_output_image_support.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../shell/README.md) | `docs-src/shell/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../test/chat_tui_type_ahead_debounce_test.doc.md) | `docs-src/test/chat_tui_type_ahead_debounce_test.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../test/chat_tui_type_ahead_test.doc.md) | `docs-src/test/chat_tui_type_ahead_test.doc.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tools/README.md) | `docs-src/tools/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/README.md) | `docs-src/tutorials/README.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/background-results.md) | `docs-src/tutorials/background-results.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/chatml-program.md) | `docs-src/tutorials/chatml-program.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/chatml-tool.md) | `docs-src/tutorials/chatml-tool.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/file-tool.md) | `docs-src/tutorials/file-tool.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/generated-specialist.md) | `docs-src/tutorials/generated-specialist.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/goal-recurrence.md) | `docs-src/tutorials/goal-recurrence.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/persistent-specialist.md) | `docs-src/tutorials/persistent-specialist.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/shell-customization.md) | `docs-src/tutorials/shell-customization.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/shell-guardrails.md) | `docs-src/tutorials/shell-guardrails.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/specialist.md) | `docs-src/tutorials/specialist.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/stateful-workflow.md) | `docs-src/tutorials/stateful-workflow.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
| [page](../tutorials/workflow.md) | `docs-src/tutorials/workflow.md` | Retained reference; host-sensitive entry points reconciled; unrelated algorithms not rewritten. |
