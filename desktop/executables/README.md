# Desktop executable selection

[Ochat_desktop_executables](ochat_desktop_executables.mli) is the shared entry point for local process adapters. The current Desktop session runtime still embeds local sessions. This library provides selection and admission for the installed adapters. It does not switch that runtime over or install any software.

## Consumers

| Consumer | Role | Automatic file | Responsibility |
| --- | --- | --- | --- |
| Ordinary local sessions and the Studio assistant | `Stdio` | `ochat-agent-stdio` | The child owner supplies `--local`, explicit session arguments and process supervision. |
| Validation and start of a managed local daemon | `Server` | `ochat-agent-server` | The service owner supplies the approved validation identity and configuration. |
| Reconnect, stop and operations on existing hosts | None | None | Use the original connection and ownership records. Leave software selection on the host. |

The [installed commands](../../bin/dune) also include `ochat` and `ochat-agent-helper`. Desktop does not invoke either directly. A tool invoked by a runtime, a shell session or a user following a Help example belongs to that caller.

## Settings and discovery

Create the resolver using the trusted local home. Load each role separately. Missing settings mean Automatic. The private files under `~/.ochat/desktop/` are `executable-stdio.json` and `executable-server.json`. Each has an independent lease and a versioned document with a nullable path. Invalid documents block that role. A damaged installation does not prevent reading the saved choice.

Automatic checks the installed name under `~/.local/bin`, `/opt/homebrew/bin`, `/usr/local/bin` and `~/.opam/default/bin`. Aliases of one file count once. With multiple distinct executable files, ask the user to choose one. For an isolated switch, a renamed build or a managed install elsewhere, choose its absolute file directly. The resolver never searches the checkout, current workspace, shell or PATH.

Use `Choice.explicit` for typed input. It preserves the absolute UTF-8 path including whitespace, up to 4096 bytes. Use `locate` to inspect the effective path without running anything. Check a deliberate draft with `verify`. Cancel by discarding the result. Pass the original preference as `expected` when saving the verified draft or resetting to Automatic. Reload a conflicting or uncertain update. An explicit choice prevents all automatic discovery for that role until changed or reset.

## Launch and ownership

Call `launch` with the appropriate target for each new process. Keep all executable choices and probes local to Desktop. Never derive them from project, ChatMD or host data. File preflight checks for a regular file with execute bits. The adapter's required probe checks effective execution access, role and compatibility on the selected absolute file, with bounded output, cancellation and cleanup. Dispatch promptly using `Eio.Process.spawn ~sw manager ~executable argv` with the consumer's scoped environment, working directory and streams. The resolver already inserted argv[0]. Keep secrets out of arguments and diagnostics.

For a managed server, persist `Verified.identity` alongside the approved configuration after explicit validation. On mismatch, review the proposed executable and revalidate before updating that approval. Changing the preference alone never approves a different executable for an existing service. Keep service identity, storage and process ownership separate from the executable choice.

The identity covers role, exact path, device, inode, size and modification and change times. This catches ordinary replacements, including retargeted package symlinks. A filesystem observation cannot prevent a concurrent change between the final check and process creation. Retain the consumer's runtime handshake and ownership checks. Changing a setting neither interrupts an admitted child nor requests a restart.

The integrated Desktop build runs `@desktop/executables/test/runtest`. The expect tests use isolated homes, synthetic probes and local child fixtures.
