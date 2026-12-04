# OChat Desktop

Use the provisioned OChat application on an Apple Silicon Mac. Open
`OChat.app` to see **Sessions**. You can run a conversation on **This Mac**
or use an account on a named runtime. The runtime you choose owns the
session, its provider settings and its tool permissions.

## Start a conversation on This Mac

1. Open **Runtime hosts**, select **This Mac**, and choose **Manage provider**
   if you need to sign in. Review the provider and account before completing
   authorization. The local runtime uses the same provider configuration as
   the terminal client.
2. Open **Sessions** and choose **New session**. Give the session a name,
   choose **This Mac**, select a workspace folder you intend the agent to work
   in, and choose its **Agent definition**. For example, select a small project
   and a trusted ChatMD definition that can read its files.
3. Enter a request such as “Summarize this project’s README.” Use **Send** or
   **⌘Return**. Return alone adds a line. Review any tool approval in context
   before granting it. Choose **Allow once** only if the specific action matches
   what you want to authorize.

See [provider setup](../agent-server/quickstart.md#provider-environment),
[writing an agent definition](../chatmd/README.md), and
[tool permissions](../agent-server/permissions-and-security.md).

## Work on a named runtime

If an operator has granted you a daemon account, open **Runtime hosts** →
**Pair runtime**. For example, enter the address your operator supplied, such as
`https://runtime.example.com/`, and select the local daemon credential file they
issued. Review the server identity and authenticated account before confirming.
Plain HTTP is for literal loopback addresses such as `127.0.0.1` or `[::1]`.
A local Unix socket is also supported.

Choose **Browse sessions** or select the paired runtime in **Sessions**.
Create a session using a workspace and definition from that runtime's catalog.
A read-only attachment lets you inspect authorized history. Sending uses a
writable attachment with the host's current grant. If disconnected, use
**Reconnect** and review any change in host identity or account before pairing
again. Quitting the desktop app releases its connection to a named runtime.
Work that runtime owns can continue.

See [sessions and workspaces](../agent-server/sessions-and-workspaces.md) and
[HTTP transport](../agent-server/transports/http.md).

## Return to a session or adopt source edits

To continue a conversation, open its row in **Sessions** under the same
runtime and account. Use **Start** for a stopped session when the app offers it.
**Continue saved history** starts another turn from its saved conversation when
the host admits it. Choose **⌘K** for session commands or use **Find** to locate
saved messages. **Organize** groups sessions into projects and collections
without changing their execution workspace. The row's **Manage session** panel
offers **Export text** and archive or restore actions where permitted.

An existing conversation keeps its pinned agent revision while you edit or
publish source in Studio. To adopt an updated revision that the runtime has
made available, use **Review prompt upgrade** in the session inspector on a
stopped writable session. Review the verified revision before confirming
**Upgrade prompt**. Review moderator replacement separately if it requires your
approval. The upgrade preserves conversation history and leaves the session
stopped until you start it. To change source independently of that conversation,
open [Agent Studio](desktop-studio.md).

If a Send reply is interrupted, open **Recovery** and use **Check receipt** for
the original message. A missing receipt leaves that outcome uncertain.

## Inspect a Run, set a Goal, or schedule work

- **Runs** shows the host's admission receipts and terminal outcomes. Where the
  runtime offers an authored worker, **New run** → **Fresh session** lets you
  review the worker and its captured revision before starting. Use **Open child
  Run** after admission to inspect the child separately.
- **Goals** → **Create goal** records an objective, success criteria and a turn
  budget. **Save goal** leaves it held. Use **Start goal work** to begin, then
  **View goal run** to see its exact receipt. [Goal lifecycle](chatml-authoring-goals.md)
- **Schedules** → **Create schedule** can send input to an existing session or
  start an authored worker. Choose an interval or a calendar rule. For a calendar,
  review the time zone, daylight-saving behavior and missed-occurrence policy.
  Choose **Save paused**, review the definition and use **Resume** when ready.
  **Occurrence details** shows retained attempts, including missed and failed
  occurrences. Stopping the controller pauses future occurrences. If an owned
  child prevents deletion, use **Manage session** → **Archive session** to
  remove the stopped controller from the active list and keep its history.
  [Recurring automation](../agent-server/recurring-automation.md)
