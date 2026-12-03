# macOS ARM64 core build and distribution

This contract covers the CLI, daemon, TUI, session stdio, and private agent
helper. The source baseline is
[`83e72b290`](https://github.com/dakotamurphyucf/ochat/tree/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a).
The foundation delivers reproducible development builds. Staging qualifies a
relocatable install. Release qualification establishes which signed candidate
works on a clean target machine.

## Build inputs

Use a native Apple Silicon process and an explicit SDK. The starting compiler
and OCaml tool versions are **OCaml 5.3.0**, **opam 2.5.2**, **Dune 3.24.2** and
the repository's **Eio 1.3+ochat.1** overlay. Use **ocamlformat 0.28.1**, the
version exercised in prior local qualification work, as the first pin to
verify with the existing Jane Street profile. Record the selected version in
both the development closure and `.ocamlformat`. Inventory existing format
drift before enforcing a repository-wide gate. Keep any reformatting in an
independently reviewable change. The selected executable-source check with
0.28.1 found existing drift in `bin/chat_tui.ml`.

Start from the repository commit and exact `piaf` and `textmate-language` source
pins recorded in [the CI toolchain configuration](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/.github/ci-toolchain.json).
The verified Apple Silicon opam 2.5.2 binary has SHA-256
`407e53416cfb49b41ce80e6d3c67a3df08df7f5028f407311f457f4e2a19004b`.
[opam 2.5.2 release](https://github.com/ocaml/opam/releases/tag/2.5.2).
Reuse its Eio metadata and patch verification on the Darwin family
`eio`, `eio_posix`, and `eio_main`. Keep the Ubuntu
[`ochat.opam.locked`](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/ochat.opam.locked) and current Ubuntu setup in use.
Generate and check a target-specific Darwin lock with the same reviewed pins
and corresponding package versions. Version the input and generation method.

The earlier isolated Apple Silicon switch has 282 installed packages. Its
275 packages shared with the 278-package Ubuntu contract all match version for
version. Ubuntu-only `eio_linux`, `uring`, and `inotify` are absent. The
historical Darwin switch includes `conf-openblas-macOS-env.1`. It also
contains `afl-persistent`, `crowbar`, `dscheck`, `mdx`, `ocaml-version` and
`result` from the wider Eio qualification and its tools. Resolve which
packages the project and selected tests need in an empty Darwin switch.
`fsevents` and `fsevents-lwt` already appear in the Ubuntu contract and
also appear in the Darwin switch. The installed package inventory, actual
platform conditions and Dune linkage each answer different questions.

Reuse [the isolated bootstrap](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/scripts/bootstrap-opam.mjs) and the
reviewed Eio overlay. The [Ubuntu setup and cache script](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/.github/scripts/toolchain.mjs)
has an Ubuntu runner allowlist and makes GNU GCC-specific queries. Add a
Darwin setup that reuses portable reconciliation and evidence functions.
Use an explicitly supported ARM64 image, for example `macos-15` after
confirming its availability and the selected Xcode. Record image revision,
`sw_vers`, architecture and Rosetta status, `DEVELOPER_DIR`, SDK build/version,
Clang build and target, linker identity, deployment target, compiler/opam/Dune,
formatter, opam repository commit, archive/pin/overlay digests, and the
versions, architectures, provenance and hashes of non-system native inputs.
Keep the native inputs and flags in the cache identity. Homebrew repository
state and the current contents of an `opt` symlink can change independently
of the opam lock. Use exact cache prefixes for compatible Dune objects and
exact keys for installed dependency restores. Reconcile restored packages and
provenance before use. A cold audit creates a new opam root and switch, bypasses
installed-dependency and Dune caches, and records any reused verified input
archives separately. [GitHub-hosted runner reference](https://docs.github.com/en/actions/reference/runners/github-hosted-runners).

### CPU and minimum operating system

Use generic AArch64 baseline instructions for project code and native
dependencies, with a release check on the oldest supported Apple Silicon
generation. Owl 1.2 defaults to `-march=native` on Darwin/AArch64. Its complete
`OWL_CFLAGS` override takes effect in the configurator. Use explicit
`-march=armv8-a`, retain the required `-DSFMT_MEXP=19937` and preserve
required upstream flags for the selected compiler. Inspect generated
`c_flags.sexp` and native build commands. When OpenBLAS uses dynamic dispatch,
require a baseline-safe common build and verify the runtime dispatch path.
Any architecture-specific compiler defaults or prebuilt native bottles also
require evidence. [OpenBLAS CPU targeting](https://github.com/OpenMathLib/OpenBLAS/blob/v0.3.31/README.md#support-for-multiple-targets-in-a-single-library).

Use **macOS 14.0** as a provisional deployment target for core builds. The
existing observation is macOS **14.5 (23F79)** with Command Line Tools
SDK **14.4 (23E208)** and Apple Clang **15.0.0 (clang-1500.3.9.4)**. The
observed OpenBLAS and GCC-runtime images, plus the inspected Homebrew GMP,
Oniguruma, PCRE and OpenSSL libraries, have Mach-O `minos 14.0`. Choose a
CI SDK build explicitly and set `MACOSX_DEPLOYMENT_TARGET` for the compiler
bootstrap, native source builds and final link. A flag on the main executable
cannot lower the deployment target of a bundled dylib. Compare every final
payload's load command and run the exact candidate on the minimum OS before
advertising support. Record a different floor if qualification establishes one.

## Native and installed dependency inventory

| Input or consumer | Source-build role | Installed contract |
| --- | --- | --- |
| Apple toolchain, opam, OCaml, Dune, OCaml PPX and Menhir, formatter, Node for repository CI evidence, Git for checkout/source pins, make and pkg-config | Bootstrap, package selection, native linking, code generation and checks | The core executable does not require a development switch or source tree. Ship tooling only when a separately named product feature requires it. |
| Owl and OpenBLAS | Owl 1.2 needs OpenBLAS headers, CBLAS and LAPACKE. The observed Homebrew bottle uses GNU Fortran and OpenMP runtimes. | Inventory the final `libopenblas.0.dylib` and its transitive dependencies. In the observed build these include `libgfortran.5`, `libgomp.1`, `libquadmath.0` and `libgcc_s.1.1`. Turning Owl's optional OpenMP support off does not remove a dependency brought by OpenBLAS. |
| PCRE 8, Oniguruma, GMP, libffi, OpenSSL, zlib and zstd | The opam closure has configuration packages for regex, libffi, GMP, SSL and zlib. PCRE and Oniguruma are distinct dependencies. Validate discovery against the selected SDK and native prefix. | Use the final native link and runtime loading evidence to choose bundled libraries. The build used Apple's zlib and Homebrew zstd. Inspect static linkage as well for origin and license attribution. |
| Apple dylibs and frameworks | Eio POSIX and native stubs use platform APIs. The source tree includes C implementations for private storage, directory custody, process spawning and resource observation, Git host operations, and Unix peer credentials. | Use the system libraries and frameworks from macOS. Test the Darwin branches of the native code, including failure behavior. |
| TLS trust roots | OCaml TLS/provider paths call `Ca_certs.authenticator`; its pinned version discovers macOS trust anchors using system `uname` and `security` when no CA file override is set. | Provide an explicit trusted system `PATH` for these invocations and exercise an actual TLS trust handshake. Support the existing `SSL_CERT_FILE` and `OCAML_EXTRA_CA_CERTS` contract and useful errors. Git HTTPS has its own trust path to verify. |
| Shell confinement, configured Git acquisition and external tools | macOS uses the existing `/usr/bin/sandbox-exec` backend. Git tests require a separate admitted Git 2.56.0 test inventory. The existing provisioning script targets Linux and records the immutable source inputs. | Verify availability and confinement on each supported macOS version. The Git source host admits a scoped inventory of `git`, `git-upload-pack` and `git-remote-https`, with version and identity checks. Qualify a pinned Darwin build for tests and decide its distribution separately for enabled Git workflows. For browser launch and operator-configured commands, document the supported system tools, explicit admission, and missing-tool behavior. |

The existing Owl archive used by opam is `owl-1.2.tbz`, SHA-256
`3817a2e4391922c8a2225b4e33ca95da6809246994e6bf291a300c82d8cac6c5`.
The historical Darwin install logs show the stock `owl.1.2` package and
`conf-openblas-macOS-env.1` from the selected repository. The configuration
package sets the Homebrew OpenBLAS pkg-config directory for the isolated
switch. For a task-owned native prefix, set the discovery path explicitly
and verify it resolves to that prefix. The focused probe ran the stock
configurator with the observed OpenBLAS 0.3.31 and exercised matrix
multiplication and inversion through the already installed native Owl
library. The portable flags were tested at configuration time. A clean
Owl build with the selected flags and native inputs belongs to foundation
qualification. Start with stock Owl 1.2 and revisit the old branch only
to diagnose a concrete upstream regression.
[Owl ARM64 release history](https://github.com/owlbarn/owl/issues/684),
[Owl 1.2 release](https://github.com/owlbarn/owl/releases/tag/1.2),
[OpenBLAS 0.3.31 release](https://github.com/OpenMathLib/OpenBLAS/releases/tag/v0.3.31).

### Measured executable closure

An empty Dune build directory and the earlier isolated Darwin dependency switch
were used to link these targets on the source baseline:

```sh
dune build --root=. --profile=release -j 2 \
  bin/main.exe bin/chat_tui.exe bin/ochat_agent_server.exe \
  bin/ochat_agent_stdio.exe bin/ochat_agent_helper.exe bin/chatml_repl.exe
```

`file`, `otool -L`, `otool -l` and `xcrun vtool -show-build` reported
ARM64, macOS minos 14.0, SDK 14.4 and no executable rpaths for all six outputs.
The main command, daemon and session stdio linked OpenSSL 3.6.2, OpenBLAS
0.3.31, PCRE 8.45, zstd 1.5.7_1 and GMP 6.3.0 from Homebrew, and Apple
`libc++`, `libSystem` and zlib. TUI and REPL added Oniguruma 6.9.10.
The private helper linked only `libSystem`. The selected executable load
commands contained no separate libffi dylib.

Running the TUI help under `DYLD_PRINT_LIBRARIES=1` confirmed that dyld loaded
eleven Homebrew dylibs. OpenBLAS loaded the GCC 15.2.0 runtimes. The
`libgfortran.5` rpath `@loader_path` resolved `libquadmath.0` and
`libgcc_s.1.1`. `libssl.3` referenced the Cellar name of the same
`libcrypto.3` image that the executable referenced by its opt path.
Stage that image once and rewrite both references. Verify runtime loading
after relocation and include configuration-selected providers or other
delayed loads if exercised by enabled features.

With a fresh HOME, system-only PATH and a working directory under
`/private/tmp`, help passed on all five public executables. All five
`-version` invocations returned `NO_VERSION_UTIL`. The private helper
rejected an invocation without inherited request channels with exit 1 and
empty stdout. The Owl probe confirmed arithmetic and nonempty macOS CA
discovery. Homebrew libraries remained available to dyld. These observations
establish source linkage and limited startup behavior on the measured host.

## Command and resource layout

The source currently installs separate `ochat`, `chat-tui`,
`ochat-agent-server`, `ochat-agent-stdio` and `ochat-agent-helper`
executables. `chatml-repl` and the other development utilities also have
current install entries. Follow the unified command design for the new
`bin/ochat` and document which current tools move, retain a dedicated
install, or retire. Keep session stdio distinct from the deprecated
`mcp_server`; deprecated prompt serving is not needed for session stdio.
The product payload is an explicit selection with a manifest. A Dune
package install also includes development libraries, scripts and utilities.
See [executable declarations](../../bin/dune), [script installation](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/scripts/dune)
and [current command documentation](../bin/README.md).

The unified executable should select private helper mode before unrelated
runtime initialization. The current helper grant pins canonical executable
path, SHA-256 and exact arguments. Retain inherited FIFO request and response
channels, bounded protocol, operator-owned scope, allowed roots/environment
and fail-closed behavior. Test the final path, bytes and invocation chosen by
the application and its operator. Complete any install-name patching and signing
before calculating the executable digest used by the policy. A symlink in a
user's PATH does not become a new trusted path. Test relocation and PATH
invocation with an authored grant for the new canonical path. Existing grants
must fail upon identity changes and require an explicit approved migration.
If helper startup for the larger binary requires unauthorized filesystem or
environment access, mark consolidation incomplete. A temporarily qualified
private helper can preserve the current functionality pending that work.
See [the existing grant contract](../../lib/agent_server/session_helper_policy.mli).

Keep build-time embedded assets embedded. OChat currently generates builtin
instruction documents and pinned capability project sources, embeds the
authoring corpus and grammar data, compiles ChatML builtin modules, and
embeds the tokenizer and TextMate grammars with `ppx_blob`.
[Asset examples](../../lib/builtin_instructions/dune),
[capability sources](../../lib/capability_sources/dune),
[authoring sources](../../lib/authoring_sources/dune),
[tokenizer](../../lib/tiktoken_data.ml),
[highlighting grammars](../../lib/terminal_highlighting/highlight_grammars.ml).
Record logical asset identifiers, versions and content digests in the
candidate evidence. For external immutable assets, resolve a validated
release-relative `share/ochat` from the canonical installation location.
For operator-selected templates, zone data, configuration, captures and
similar inputs, retain existing explicit path and ownership semantics.
Exercise actual parsing and lookup from a working directory outside the
checkout and the install. Keep runtime configuration, credentials, sessions,
durable state and user files outside immutable releases.

Provide `ochat --version` and build information from embedded build metadata.
The releaser inputs an approved version and immutable Git revision. Bind the
release manifest to those values, architecture, deployment target, toolchain
and lock digests, and per-entry hashes, link targets, and mode bits. Distinguish
a development build identity from release identity and reject dirty or
unidentified release inputs. Keep release version distinct from wire, storage
and asset schema versions.

## Distribution recommendation

Start with a relocatable native payload containing `bin/ochat`, an
explicitly selected private `lib/` closure, and any required
`share/ochat/` assets and legal notices. Use a single user-owned versioned
root, such as `~/Library/Application Support/OChat/versions/<version>`,
and an explicitly selected PATH entry such as `~/.local/bin/ochat`.
Publish one activated version at a time. Install into a fresh sibling
directory, check identity and completeness, then atomically replace only
the installer-owned activation link. An interrupted install keeps the old
activation. Refuse to replace unrelated files and handle upgrade with a
running daemon or local session through an explicit quiesce and restart.
On update, verify the whole new payload, require approval to change helper
identity, and keep the previous artifact separate. Rollback requires
compatible durable state. On uninstall, remove only the activation link and
selected installation-owned versions. Keep durable state, configuration,
credentials and user files unless the operator requests their removal
through their existing workflows.

Use an archive for local staging. Recommend a Developer ID-signed,
notarized and stapled read-only disk image for direct public delivery of the
relocatable directory. A ZIP is convenient but a standalone tool or ZIP
cannot carry its notarization ticket for offline assessment. A signed
installer package can be stapled and provides receipts, while adding
installation and removal policy to own. Source builds remain a contributor
path. The chosen activation model is a manual user-local installation.
Channel policy, an updater, and a privileged service remain separate
decisions.
[Apple packaging guidance](https://developer.apple.com/documentation/xcode/packaging-mac-software-for-distribution),
[Apple standalone notarization guidance](https://developer.apple.com/documentation/security/customizing-the-notarization-workflow/).

Before signing, rewrite every bundled dylib's install name and all
non-system references to approved `@loader_path` / `@rpath` locations.
Inventory the recursive dependency graph, including weak or delayed loads
and feature-dependent tools. Reject resolved Homebrew, checkout, opam and
temporary paths and unexpected rpaths. Apply required license and notice
obligations to each distributed library, including GCC runtimes. Use
Developer ID Application signing for the executable and shipped libraries.
Enable hardened runtime on the executable and sign the final disk image
with the selected identity. Sign dependencies before dependents. Record notarization and
staple validation on the outer container and validate the downloaded
payload with quarantine in a clean environment, without removing quarantine
or globally changing Gatekeeper policy. Exact package provenance does not
require timestamped signatures to be byte-identical across rebuilds.
[Apple code signing guide](https://developer.apple.com/documentation/xcode/creating-distribution-signed-code-for-the-mac).

## Qualification by deliverable

| Deliverable | Required evidence |
| --- | --- |
| Darwin development foundation | From the exact source and immutable inputs, create a cold, isolated opam root and switch, reconcile the Darwin lock, verify overlay metadata and source pins, record discovered native paths and rebuild Owl with explicit CPU/SDK flags. Build `@install` and verify selected binary and resource generation. Use the repository's `@agent-docs-check`, deterministic normal tests and `@agent-e2e-pr` with sanitized credentials. Cover helper confinement and the native Git, bounded process and private storage aliases with the proper fixtures. Run the pinned formatter check. Record actual invocation, targets/case selection, timings and outcomes, including failures and explicit exclusions. Test that altered lock, SDK, architecture, CPU/native inputs, or overlay cannot restore a matching cache. |
| Staged core installation | Run `file`, `otool -L`, `otool -l` and `xcrun vtool -show-build` over the complete Mach-O inventory. Exercise relocation, PATH symlink launch and an unrelated cwd on a clean system with system-only PATH and fresh HOME, no checkout, switch, injected dyld paths or provider credentials. Verify help/version, authoring assets, tokenization/highlighting, daemon start/stop and cwd handling, TUI via a PTY, headless local and remote deterministic flows, session-stdio framing, TLS and exact granted helper identity. Negative coverage includes incompatible OS/dependencies, invalid invocation or missing resources, changed helper identity and unauthorized channels. |
| Signed release candidate | Verify the exact downloaded payload after signing, container creation and notarization. Retain checksums of final bytes, recursive linkage and minimum OS evidence, signatures and clean-machine install/upgrade/restart/uninstall results. Verify an Apple Silicon machine at the supported CPU and OS floor, including every selected core feature path and installed helper authorization. Use a native application candidate workflow distinct from website publication. |

The existing Linux [framework runner](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/.github/scripts/framework-tests.mjs)
has `normal`, `e2e` and `git-native` tiers. `git-native` covers
`@test/chatml_git_host/runtest`, `@test/bounded_process/runtest` and
`@test/private_storage/runtest`. The normal tier also requires a pinned Git
test input. Its existing [provisioner](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/.github/scripts/provision-git-host.sh)
remains specific to Ubuntu. Exercise `@test/helper_qualification/runtest`
with the real macOS sandbox as well. Report unavailable native targets and
their reasons alongside passing tests.

### Darwin Git test fixture

Use an existing private work directory without whitespace or shell
metacharacters in its path. Supply the absolute developer directory for the
selected Xcode or Command Line Tools. The provisioner stages the pinned
Git 2.56.0 source, builds only the required C executables and checks their
arm64 Mach-O load commands and Apple system libraries. An optional third
argument points to a retained source archive. Both input paths check the same
SHA-256 before extraction. [Upstream archive checksums](https://www.kernel.org/pub/software/scm/git/sha256sums.asc)

```sh
helpers=$(.github/scripts/provision-git-host-darwin.sh \
  "$private_work_root" "$developer_dir")
(
  cd "${helpers%/*}"
  LC_ALL=C /usr/bin/shasum -a 256 -c SHA256SUMS
  test "$(/usr/bin/readlink helpers/git-upload-pack)" = git
)

env -i PATH=/usr/bin:/bin LC_ALL=C HOME="$test_home" TMPDIR="$test_tmp" \
  DEVELOPER_DIR="$developer_dir" DUNE_CACHE=disabled \
  OCHAT_TEST_GIT_2_56_DIRECTORY="$helpers" \
  "$opam_binary" exec --root "$opam_root" --switch "$opam_switch" -- \
  dune build --root "$PWD" --build-dir "$private_dune_build" --force -j 2 \
  @test/chatml_git_host/runtest @test/bounded_process/runtest \
  @test/private_storage/runtest @test/project_source_host/runtest
```

The helper directory contains read-only `git` and `git-remote-https` plus
`git-upload-pack` linked to `git`. Use its absolute path for tests. Git's
compiled default helper directory is empty. The fixture receipt in the parent
directory identifies the archive, compiler, SDK, deployment target, effective
flags, executable hashes and link target. Keep those files with the test
result. A new attempt builds into a fresh directory. A source archive can be
reused by digest. Build and runtime receipts are tied to the private path.

The remaining build choices are the reproducible Darwin native dependency
source or bottle intake, exact CI image and SDK selection, and a clean build and
test of the CPU/OS baseline with the admitted Darwin Git tool inventory.
Staging owns the final dylib and resource manifest. Release preparation owns
the signing identity, signing service access and verification of the selected
download format. The minimum OS remains provisional until installed evidence
exists.

## Protected Darwin development checks

On ready-for-review changes that select framework tests, the Website workflow
qualifies Darwin ARM64 alongside its existing Ubuntu jobs. Darwin skips proven
prose and strictly Ubuntu-only changes, and qualifies changes to the Node
version file as toolchain changes. Drafts allocate no runners. The Darwin jobs
select GitHub's hosted `macos-15` runner, Xcode 16.4 build `16F6` and macOS
SDK 15.5 for a deployment target of 14.0. They verify
the Apple compiler and linker signatures and measure the selected tools, SDK
and aliases. Each job records the actual runner image and toolchain fingerprint.
The local Command Line Tools profile still uses its pinned SDK fingerprint.
Runtime qualification on macOS 14 is a separate release check.

A ready pull request can reuse an exact dependency setup from a successful
manual cold audit on an ancestor of its `main` base. Both jobs independently
check the host, dependency inputs and canonical paths. The warm job verifies
the source and attempt of the dependency artifact and checks GitHub's archive
digest before parsing ZIP or tar metadata. Each successful audit attempt has
its own artifact name. The warm job builds the selected source in a fresh Dune
directory with the Dune cache disabled. The combined gate requires current-attempt
results for the selected jobs, including normal and deterministic E2E tests,
installation and documentation, the sealed Git 2.56.0 fixture, helper
confinement and the pinned formatter. Pull requests provision the formatter
when tracked OCaml sources, formatter settings or its toolchain inputs change.
The explicit audit always provisions it. The cold producer first passes its
own `@check`, `@install`, and staged executable smoke checks. The evidence
records results for each selected normal Dune alias and small sanitized
diagnostics on failure. Retry both Darwin jobs together if an attempt changes.

The warm script has a 165-minute shared deadline within a 180-minute hosted
job. Cache transfer and test tiers consume the same budget. The separate cold
preparation and audit budgets are 125 and 210 minutes. Authoritative elapsed
times appear in the `budget.json` and tier reports for each run.

A missing or ineligible seed starts a checked cold bootstrap and an
authenticated same-attempt handoff to the warm job. The preparation report
records the exact key and miss reason. `no-exact-key-seed` can mean that
there has been no matching audit, an expired seed was removed, or the runner
or dependency inputs changed. `exact-key-seed-expired` means GitHub still
reports an expired artifact. A failed archive integrity check stops the run.

To establish or refresh a seed, use the Website workflow's manual `cold`
mode on `main` and explicitly enable `darwin_audit`. The Darwin audit
rebuilds from freshly retrieved, checked inputs with empty opam and Dune
directories and runs the deterministic tiers. It checks formatting against
the selected revision's first parent. A successful run makes a matching
dependency setup available for 14 days. A runner image or dependency input
change can invalidate eligibility earlier. The opt-in audit never deploys.
The dependency transfer and compact test reports are separate Actions artifacts.
