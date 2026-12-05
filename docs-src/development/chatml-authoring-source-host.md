# Authoring source host

`Authoring_source_host` is the host-only read and capture adapter for M5 editor
contexts. The installed authoring service uses this adapter behind its shared
direct, HTTP and stdio methods. Portable editor revisions and overlay closure
validation remain with their separate context and project owners.

The adapter borrows `Project_source_host`'s **already admitted** configured
`external_roots`, paired with their original host prefixes. It borrows the exact
`Chatml_project_prepare.Policy` and `Limits` built at startup. Ordinary authoring operations use those retained handles throughout. A prompt
receipt's private original source root remains under `Prompt_source_owner.Scope`;
it is not an editor grant. Logical organization projects and runtime workspaces
also grant no source access.

The operator supplies a mandatory `Read_policy` callback. The default
`deny_all` policy admits no root. This callback decides access to a configured
root index for an authenticated actor; there is currently no generic
`Agent_protocol.Scope` that implicitly permits source reads. Only roots allowed
for that actor are listed. A selected root is host-incarnation-local and retains
the original actor lifetime. Opening a context, reading, browsing and capturing
recheck the original proof, the current request actor and the operator policy
for both actors.
An explicit `server.authoring_project_access` declaration can provide this policy
for selected Project contexts. It names an admitted administrative root, an exact
principal ID and authentication kind, and an exact portable project member plus
Entry/Library environment request mapped to a Standard compiler target. The
configuration is validated without opening another root. Daemon startup binds
the root names to the ordered anchors of one physical `Project_source_host`
and installs the finite native semantic service when authoring is enabled; the
bound policy retains only that host's comparison identity and immutable target
contracts. Installation rejects another host incarnation before opening source
or upload children, even when its path list and indices are identical. Every
later selection checks the current actor, while the source owner still checks
the original and current actors and physical root issuer. No configured root,
target name, protocol feature or equal path alone authorizes a read. Changing
these startup grants or target mappings requires restart; the config watcher
rejects a changed Server record before publication.
The context explicitly selects any additional permitted dependency roots;
unselected configured roots never enter its resolver attempt. Connection cleanup
calls `Context.close_and_wait` before the source host is closed.

The installed context owner bounds and fingerprints the exact immutable Project
contract before retaining comparison evidence beside its admitted Ledger view.
Repeated checks can reuse that evidence when both newly selected contracts are
the same physical value as the source context's admitted contract and the view
still has its verified fingerprint. A separately constructed equivalent contract
uses the bounded semantic comparison. Every check still repeats source/Root,
original and current actor, and current selection-policy admission. This evidence
grants no authority. Refresh can carry it only with the same source owner; a
retained REPL selection keeps its independently charged source owner and the same
comparison evidence. Yielding work still requires the current entry, view and
cache heads before publication, so an edit or revocation cannot publish an old
result.

The initial host capture is deliberately local-only. It calls the existing
`Chatml_project_prepare.prepare_sources` with only selected admitted anchors,
`Build_without_previous`, and **no** Git store or Git grants. A project that
needs Git acquisition is unavailable through this live host capture. An exact
previously captured Git/lock closure can use the separate immutable bundle
validation path; authoring capture never silently fetches or updates it. A
successful result retains `Chatml_project_build.t` and its exact
`Chatml_prepared_program` graph, with no live file descriptor, actor proof, run
permission or initializer execution. The source bytes are an immutable
observation, not an all-file atomic filesystem snapshot.

`list_directory` uses the selected retained root and the existing nonrecursive
`Chatml_local_source.fold_directory` operation. Every native directory entry is
charged before filtering names that cannot become portable source members; the
result contains path candidates, not proofs that files are readable. An explicit
`read_member` repeats descriptor-relative, no-follow regular-file admission and
returns exact bounded bytes. Neither operation writes a host file.

Host limits cap simultaneous contexts, attempts per context, returned manifest
rows, native directory entries per browse, bytes per explicit read and aggregate
explicit read bytes per context. The source preparation policy continues to cap
its own complete source count/bytes and work in each attempt. Attempts consume a
context allowance before work, even on failure or cancellation. A new context
starts a new allowance under current operator policy; these counters are a
host-selected lifetime bound, not a hidden global rate limit. Concurrent or
reentrant methods on one context reject `Busy`; root enumeration also admits
one active call and returns `Busy` to overlapping callers. Closing revokes admission,
cancels the active source operation and waits for its joined cleanup. The
owner's Eio switch release cancels and joins root enumeration and every retained
context; an explicit
close unregisters the release hook. Closing from the context's own active
operation or root enumeration is rejected to avoid self-join. The private
fiber-local activity stack keeps that guard through nested calls. Expected errors are finite typed
values; caller cancellation and unexpected checkpoint exceptions preserve
their original identity. Trusted operator policy callbacks are pure and
non-yielding; their exceptions also preserve identity and backtrace.

An authorized host-member document can explicitly capture its ChatMD import
closure for analysis. The current editor revision supplies the root bytes, so
unsaved edits are parsed without rereading the root file. The existing Generated
parser and source resolver discover imports, and the same retained local source
owner reads each new member descriptor-relative with no symlink following. A
loader-local cache returns the first exact bytes on repeated reads; parser read
and work limits still count those reads. Source, total bundle byte, file and
portable path/collision limits are installed before any new member is read or
retained, then the immutable bundle is validated again. The host also applies
its remaining per-context read allowance. The result pairs the genuine parser
inputs with the captured source IDs and bytes that supplied them; it retains no
owner, loader or further read capability. A missing import, malformed document,
limit or cancellation returns no partial closure. Supplied documents have no
host import grant. The language-service handler must adopt a fresh closure only
on explicit analysis or rebuild; ordinary prefix and query requests use a
previously adopted immutable closure and never reread imports. The captured
files are exact individual observations, not an atomic filesystem snapshot.

A selected document script can be prepared from that same immutable parser
capture and an independently authorized project declaration. The source owner
requires the exact parsed declaration and project capture, resolves the project
relative to the declaration's genuine parser input, and checks the current
operator's configured Standard contract for the selected Library environment.
Inline bodies become bounded captured fragments. External `src` bodies must
match a member of the retained import bundle byte for byte; an unambiguous
same-project path can be reconciled with the project catalog, while an external
path outside that project remains a captured file without an inferred catalog
route. Both cases use the same joined local project preparation pipeline as a
project context. The retained result is Build and contract comparison evidence;
the selected-script checker still validates the script surface and kind before
serving semantic facts. No new dependency read, Git acquisition or execution
grant follows from the prepared result.

## Re-admitting a root after reconnect

A client can negotiate `authoring.root_recovery.v1` alongside
`authoring.core.v1` to compare a named Studio working-copy origin after
reconnect. Call `authoring.roots` on the current connection, then call
`authoring.root.recovery` with one of those fresh root IDs. The result echoes
the root ID and may contain a host-issued opaque binding. Existing roots,
list, read and context requests retain their original formats and authorization.
Continue to use the current connection's root ID for any subsequent request.

The host checks the current root read grant and the original and current
authentication. It retains the issuing Store directory and checks the live
daemon lock and current path before issuing a binding. The binding covers the
persistent Store, the exact admitted
root's private physical identity, its configured locator and the authenticated
credential's identity. The filesystem observation compares the original
admitted descriptor with the directory presently at that configuration. It
only corroborates a directory when its device, inode and creation time can be
observed. An unchanged Store, directory and authorized static credential or
same-user Unix peer yield the same binding after a normal daemon restart.
Configured paths and credential details stay on the host.

An unsupported peer, changed credential or directory, unavailable grant, or
unusable issuer key prevents a client from matching its previous binding.
Custom proxy and bearer identities lack a durable credential witness. A
successful match describes the current grant. The server does not retain a
history of past deny/allow configuration changes, so an identical grant and
credential reinstated before the next observation compares as that current
identity. The root binding carries no Project or member permission. Clients must still
re-admit the exact Project selection, read the requested members and verify
the captured inventory under current access before exposing kept draft content.
