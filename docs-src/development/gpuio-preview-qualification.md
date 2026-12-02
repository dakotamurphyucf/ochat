# GPUIO developer preview qualification for Ochat

The Ochat development gate for GPUIO `v0.1.0-preview.1` is **open**. On macOS
Apple Silicon, the released source hits a clean-build defect in the default
native backend's Dune rule. With that build input supplied explicitly, the
unmodified source also fails against Ochat's installed `ppxlib` version. The
matching release source, staged native package and public runtime contracts are
recorded here to make both failures independently reproducible. [OCH-140](https://linear.app/ochat/issue/OCH-140/m6-g0-qualify-the-pinned-gpuio-developer-preview-for-desktop)

## Released source and development baseline

| Input | Verified identity |
| --- | --- |
| Ochat source under qualification | `83e72b290b1e03d2597a5d9b0cf1ca71beedca9a` |
| GPUIO source | `v0.1.0-preview.1`, commit `e404e09649cc773b0c5517102401529236be50c1`, tree `1fdc17fa82ac46b34884910b07b135ddb1162cfe` |
| Source archive SHA-256 | `1140e128de18d7417fe1a7fa119440c435900ada5b745e5c7b3642fc544aa3e7` |
| Validation archive SHA-256 | `092b8d24c93e3c997f3707a5bc82c774cf57bfcd68062840ecac0c55cb63e897` |
| `SHA256SUMS` SHA-256 | `1a46b7aa3b2a57b39d2da8d6827b60bc89ddb9b9929ca8dc7cccf63fe046f7f9` |
| GPUIO native Bonsai vendor | v0.17.0, commit `e929674585a67818734b06e12ea328872d185970`, patch SHA-256 `4121a7e06578b9747e42eefb37cb3a363b69d1c34b98080dd90ef0da9b76e98b`; companion source and patch identities in `third_party/sources.json` |
| GPUIO native backend | `rust/native` / `gpuio-native`, built from the same source tree and root `Cargo.lock` with Rust 1.97.1; vendored GPUI core/referenced Zed commit `a57ba9b17c433ea1ebfdec8f649f4fa5a402d03b` |
| Official GPUIO compiler environment | Stock OCaml 5.3.0, Base v0.17.3, Core v0.17.1, Eio/Eio_posix/Eio_main 1.3, Dune 3.24.2, `ppx_jane` v0.17.0, `ppx_let` v0.17.0 and `ppxlib` 0.35.0 |
| Ochat compiler environment | Stock OCaml 5.3.0, Base v0.17.3, Core v0.17.2, Eio/Eio_posix/Eio_main `1.3+ochat.1`, Dune 3.24.2, `ppx_jane` v0.17.0, `ppx_let` v0.17.1 and `ppxlib` 0.38.0 |
| Host and SDK | MacBook Pro, Apple M1 Max, `arm64`, macOS 14.5 build `23F79`, Command Line Tools SDK 14.4, active Retina display |

The prerelease is published as source. The three assets matched GitHub's release
metadata. The 430,216,898-byte source archive contained all 8,182 tracked Git
blobs with matching executable bits and no build artifacts. The lockfiles and
vendor adaptations are part of the pin, including the patches already carried
by GPUIO. Ochat's Eio package is its repository overlay, including the
`Switch.run_reported` release reporting patch. The qualification used separate,
existing isolated switches read-only and wrote artifacts to private build and
installation directories. [GPUIO release](https://github.com/dakotamurphyucf/gpuio/releases/tag/v0.1.0-preview.1), [GPUIO source and vendor pins](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/third_party/sources.json), [Ochat toolchain](../../.github/ci-toolchain.json)

## Official starter build and install

Run from an independent GPUIO checkout or an extracted source release outside
any parent Dune project. From a fresh checkout, `./scripts/gpuio bootstrap`
creates the isolated GPUIO switch. Unset inherited `OCAMLPATH`, `OCAMLLIB`,
`CAML_LD_LIBRARY_PATH`, `OPAMROOT` and `OPAMSWITCH` before invoking the selected
switch. Use the original release commands to reproduce the failure in a fresh
build context and fresh consumer directory.

```sh
git clone --branch v0.1.0-preview.1 https://github.com/dakotamurphyucf/gpuio.git
cd gpuio
test "$(git rev-parse HEAD)" = e404e09649cc773b0c5517102401529236be50c1
./scripts/gpuio bootstrap
GPUIO_JOBS=3 ./scripts/gpuio build examples/getting_started/main.exe
GPUIO_JOBS=3 python3 scripts/test_extension_consumer.py \
  --example getting_started --workspace "$consumer_workspace"
```

The direct starter build and the independent starter's `@install` stage both
fail before compilation of the Rust archive. The same installed-consumer
failure reproduced when run against the extracted, checksum-verified published
source archive. Cargo cannot open
`_build/default/examples/extension_package/rust/Cargo.toml`. The manifest exists
in the checkout and archive. The root `Cargo.toml` lists that directory and
`examples/document_profile_package/rust` as workspace members. The
`lib/native_default/dune` rule runs Cargo in the Dune context without declaring
either tree. Foundation builds the broad target set before testing the installed
starter. [Starter guide](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/docs/getting-started.md), [Pinned Dune rule](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/lib/native_default/dune), [Pinned Foundation workflow](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/.github/workflows/foundation.yml)

Supply the missing tracked files to the same Dune context before the official
installed-consumer command. This preparation leaves the tracked GPUIO source
unchanged. Choose a fresh absolute path for `consumer_workspace`.

```sh
GPUIO_JOBS=3 ./scripts/gpuio build \
  examples/extension_package/rust/Cargo.toml \
  examples/extension_package/rust/src/lib.rs \
  examples/document_profile_package/rust/Cargo.toml \
  examples/document_profile_package/rust/src/lib.rs
GPUIO_JOBS=3 python3 scripts/test_extension_consumer.py \
  --example getting_started --workspace "$consumer_workspace"
(cd "$(mktemp -d)" && "$consumer_workspace/consumer/_build/default/main.exe")
```

The official installed consumer passed with the preparation step. The starter
ran from an empty directory on the Mac. Native accessibility actions and reads
on the child window verified `Hello from OCaml`, `Count: 0` → `Count: 1` →
`Count: 2` → `Count: 0` after Reset, and an exit code of 0 after Close. The
child's source and staged library packages were unmodified. The check observed
native button behavior and the close path. Physical presentation timing and
product accessibility acceptance remain unqualified.

`file` reports a Mach-O 64-bit arm64 executable and `otool -l` reports minimum
OS and SDK 14.4 with no `LC_RPATH`. `otool -L` lists Apple system libraries and
frameworks only. The local starter executable SHA-256 was
`3c1adc7cbb7900cc4abe106548ae6d82aa49ab46f69989e7173211d1576b382d`; its staged
native archive SHA-256 was
`43aefe5bc396d03eba21f1752a110490c5e1dcabdfcd4b8174557229ad6e927e`.
These digests identify the observed local artifacts. The upstream release
publishes no native artifact for reuse.

The upstream correction records the complete Cargo workspace in a shared Dune
alias used by the default native backend and the Foundation example. The
Foundation workflow also checks the official starter before broad build targets
can stage workspace members incidentally. The local candidate evidence is below.

## Ochat dependency compatibility

Use Ochat's isolated macOS ARM64 switch with the actual package versions above.
After preparing the four source paths in an empty GPUIO Dune context, build the
same `@install` target and vendored install files as the official consumer
script. A separate `--build-dir` prevents OCaml compilation artifacts from
different switches from being combined. `CARGO_TARGET_DIR` can point to a
private build cache for the pinned Rust sources.

```sh
# In GPUIO, with the isolated Ochat environment selected
export GPUIO_JOBS=3 MACOSX_DEPLOYMENT_TARGET=14.4
export CARGO_TARGET_DIR="$work/cargo-target"
dune build --build-dir "$work/ochat-gpuio-build" -j 3 \
  examples/extension_package/rust/Cargo.toml \
  examples/extension_package/rust/src/lib.rs \
  examples/document_profile_package/rust/Cargo.toml \
  examples/document_profile_package/rust/src/lib.rs
dune build --build-dir "$work/ochat-gpuio-build" -j 3 @install \
  vendor/abstract_algebra/abstract_algebra.install vendor/bonsai/bonsai.install \
  vendor/incr_dom/incr_dom.install vendor/incr_map/incr_map.install \
  vendor/incr_select/incr_select.install vendor/incremental/incremental.install \
  vendor/ppx_pattern_bind/ppx_pattern_bind.install vendor/virtual_dom/virtual_dom.install
```

The vendored `ppx_pattern_bind` and `ppx_bonsai` call `pexp_function` with a list
of pattern cases. The builder in `ppxlib` 0.38.0 takes a list of `function_param`
first. The compiler reports `case` where `function_param` was expected in
`vendor/ppx_pattern_bind/src/ppx_pattern_bind.ml:226` and
`vendor/bonsai/ppx_bonsai/src/expander/ppx_bonsai_expander.ml:63`.
GPUIO must qualify its vendored native Bonsai and PPX with the Ochat dependency
baseline in an immutable release before the Ochat gate closes. Building an
archive against the GPUIO switch and pointing the Ochat switch at its OCaml
prefix mixes different compiler package interfaces and assumptions. Rebuild
and stage the entire OCaml closure against one compatible environment.

The independent consumer workflow stages `gpuio` and the vendored Bonsai-family
packages with `dune install --prefix <prefix>`. The intended external application
links its native executable with `OCAMLPATH=<prefix>/lib` under the same compiler
and package family. Its Dune libraries are `core`, `bonsai`, `gpuio`,
`gpuio.bonsai` and `gpuio.eio`, with `ppx_jane` and `bonsai.ppx_bonsai`. Dune
selects the `gpuio.native.default` implementation of `gpuio.native` through the
runner. This pairs the installed OCaml modules and the locally built static
`libgpuio_native.a`; the Dune rule obtains platform link flags from Cargo. Use
native executables and the same GPUIO checkout for the native, OCaml and vendor
packages. The bridge's exact protocol epoch is 3. [Independent consumer script](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/scripts/test_extension_consumer.py), [Compatibility contract](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/docs/api-compatibility.md), [Bridge contract](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/docs/design/bridge-v1.md)

## Runtime contracts for a future Ochat consumer

| Boundary | Public application contract |
| --- | --- |
| Process and domain ownership | Enter through `Gpuio_eio.App.run` on the OS main thread; the runner owns GPUI there and runs Eio, Bonsai initialization, window drivers, callbacks and controller operations on its OCaml UI domain. Pass explicit Eio capabilities from the entry callback. Use worker domains only for immutable inputs and results. |
| Event delivery | Native input updates native focus/editing/layout policies and queues events to the UI domain. A native button activation triggers the OCaml effect, the Bonsai model recomputes and a native transaction is acknowledged asynchronously. Update admission, native acknowledgement, render callbacks and physical presentation are separate milestones. `App.Window.is_open` confirms native opening acknowledgement. |
| Producers and streams | Put window work under `App.Window.scope` and conversation/application work under explicit longer-lived child scopes of `App.scope`. `Scope.start` runs a producer fiber and delivers an `Or_error` via its UI effect. Cancellation survives as cancellation and suppresses queued results, including a completed producer's undelivered result. `Stream.push` preserves input order, reports capacity without admitting a rejected value, and closing discards outstanding batches. Capacity counts values, so bound bytes separately. |
| Native resources | Resolve files via an explicit Eio directory or application resource path. Give encoded bytes to `Asset.register`, or owned UTF-8 snapshots to `Document.create`, on the UI loop. Keep source-of-truth bytes and durable conversation state in Ochat. A registration is scoped, and a borrowed handle cannot extend that scope or work in another application. Encoded asset publication precedes decode; the image observer reports readiness. Registered document creation and `is_published` concern native data acceptance; further updates may coalesce before upload. Handle typed errors and keep content available for recreation. |
| Closure and shutdown | `request_close` asks for an asynchronous close decision; a pending decision leaves window work active. Force-close fences delayed decisions, cancels the window scope, and queues native close. Destruction/acknowledgement is asynchronous. Use `exit_on_last_window:false` only if background work should survive the last window, then end with `App.shutdown`. Pending operation completion and cancellation follow the specific API. Let `App.run` return after native cleanup and Eio joining. |

Graph construction returns descriptions. Start I/O in scoped Eio fibers from
application lifecycle or event effects. Keep native IDs, controller leases and
wire records out of durable Ochat data. Ochat owns sessions, tools, recovery,
credential authority, and provider and workspace policy. GPUIO owns native view,
input, focus, rendering and the generation-checked native lifetimes. Protocol
and `Expert` plumbing remain within GPUIO's runtime and adapters. [API layers](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/docs/api-layers.md), [Application API](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/lib/eio/app.mli), [Runtime contract](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/docs/design/runtime.md), [Asset API](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/lib/eio/asset.mli), [Document API](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/lib/eio/document.mli)

### Native smoke on the preview switch

The following upstream examples were built from the pinned release following the
same source preparation. Each ran in an empty working directory, with stdout
and stderr captured through pipes and a 35-second process deadline.

```sh
GPUIO_JOBS=3 ./scripts/gpuio build \
  examples/runtime/main.exe examples/images/main.exe examples/documents/main.exe
# Run each absolute executable path under an empty temporary directory.
"$gpuio_root/_build/default/examples/runtime/main.exe" --self-test
"$gpuio_root/_build/default/examples/runtime/main.exe" --shutdown-test
"$gpuio_root/_build/default/examples/runtime/main.exe" --last-window-test
"$gpuio_root/_build/default/examples/runtime/main.exe" --worker-backtrace-test
"$gpuio_root/_build/default/examples/images/main.exe" --self-test
"$gpuio_root/_build/default/examples/images/main.exe" --self-test --svg
"$gpuio_root/_build/default/examples/documents/main.exe" --self-test
```

All seven processes exited 0. `RUNTIME_PASS` accompanied the two-window run,
including cancellation, continued conversation scope, reopening, close during
and before activation, clock and asynchronous result delivery. Other runtime
runs exercised explicit shutdown, ordinary last-window exit and cleanup before
propagating a worker failure with its original backtrace.
`GPUIO_IMAGES_PUBLIC_OK` accompanied both PNM and SVG runs, covering scoped
encoded upload, native decode, a mounted reader retaining its lease across
retirement and rejection of a new binding. `GPUIO_DOCUMENT_PUBLIC_OK` covered
scoped document publication, byte-split Unicode streaming, an exact terminal
snapshot and a native render callback. The format fixtures supply their own
resource bytes, so the runs cover the default backend without a checkout-relative
runtime asset directory. Ochat's eventual installed product will need its own
resource lookup and bundle tests.

## Local compatibility candidate

GPUIO candidate `1068fe6161b3bd1cd522d71f1e40b27783469687`, tree
`029ffe72b5ede4214bb6458ec704b3f448ae1413`, combines two upstream corrections
on the pinned preview source. Commit `dc808356e89d2f9fea5e32d09bd81849821adbf0`
stages the Cargo workspace for targeted Dune commands. Commit
`5bf47fd09442049855a022b2a27e9b51abaf8ae2` changes the vendored Bonsai pattern
expansion to use function and match builders supported by both `ppxlib`
versions. Both patched vendor trees matched a reconstruction from authenticated
upstream archive and patch hashes. The local candidate passed the following
macOS `arm64` checks.

| Check | Standalone GPUIO switch | Ochat switch |
| --- | --- | --- |
| Fresh Dune build and staged installation outside the switch | Official `test_extension_consumer.py --example getting_started` installed and linked successfully | `@install`, all eight pinned vendor install targets and `dune install --prefix` succeeded |
| Official starter from independent consumer checkout, using only the staged GPUIO package path | Native Accessibility read and clicked the installed starter from an empty directory. Count changed 0 → 1 → 2 → 0 and Close exited 0 | The same starter source and build stanza linked in a separate workspace using only the Ochat-built GPUIO package prefix. The same Accessibility smoke passed |
| `dune runtest test/runtime test/virtual_list test/lifecycle` | Passed, including the new Bonsai projection and branch switch expect test | Passed the same native test suites against `ppxlib` 0.38.0 and Ochat's Eio overlay |
| Native public examples | All seven runtime, image and document invocations above passed on the candidate | Ochat-specific probe below |

Both starter executables are arm64 Mach-O files with deployment and SDK 14.4,
Apple system dependencies and no RPATH. The fingerprints identify local build
outputs.

| Artifact | Standalone SHA-256 | Ochat SHA-256 |
| --- | --- | --- |
| Installed starter executable | `116571bac051669e3027ddcbab1f0065aa853aa8f312b5735a76cf52aae25977` | `fb51f05d412c2579febebd1f50b16f835244b2d88899e483db9ceaa69afd577b` |
| Staged GPUIO native archive | `02140b625207b151747e561dba34ea9fe2240398219232bd10085be47882f8d1` | `dd12d5adf0196ae6998d944769fa6583c3d00dea0bf239ab44696c3700fa0115` |

Use a fresh Dune build directory for each switch and a different absolute
installation prefix for each. The standalone official consumer command works
without the workaround used for the released preview. On the Ochat switch,
build the candidate `@install` and vendor targets listed above, then install
with `dune install --build-dir "$gpuio_build" --prefix "$prefix" gpuio
abstract_algebra bonsai incr_dom incr_map incr_select incremental
ppx_pattern_bind virtual_dom`. To reproduce the independent starter, copy its
`main.ml` and `dune` to a separate Dune 3.21 project and build `main.exe` there
with `OCAMLPATH="$prefix/lib"` on the same Ochat switch.

The [Ochat compatibility probe](../../tooling/gpuio-preview/macos_probe.ml)
links `ochat.private_storage` with the candidate's independently staged
libraries. Copy its [Dune stanza](../../tooling/gpuio-preview/dune.probe) to
`tooling/gpuio-preview/dune` in the isolated Ochat checkout for the run, then
remove that optional local activation. This keeps the probe outside the default
Ochat build. From the Ochat package environment run:

```sh
OCAMLPATH="$prefix/lib" dune build --root "$ochat_checkout" \
  --build-dir "$ochat_build" -j 3 tooling/gpuio-preview/macos_probe.exe
(cd "$(mktemp -d)" && "$ochat_build/default/tooling/gpuio-preview/macos_probe.exe")
```

The probe writes and reads an immutable image fixture using Ochat's private
storage, observes the completed `Eio.Switch.run_reported` release report, and
registers the image through the native GPUIO bridge. Its window closes and
retires the asset and scope while the application remains active. It then
calls `App.shutdown` and exits 0 after reporting
`OCHAT_GPUIO_PASS storage=true release_report=true publication=true
scope_retirement=true shutdown=true`.

This qualifies the local source candidate for the macOS checks above. The
Ochat dependency gate remains open while `v0.1.0-preview.1` is the published
pin. A corrected release needs its own publication and source archive
verification before Ochat consumes it.

## Follow-through

- OCH-144 owns Ochat-specific macOS behavior and quality criteria, including
  accessibility, focus, IME, cross-window behavior, performance and shutdown
  under the product's workloads. Upstream command, editor, queue and resource
  limits belong in that qualification and its eventual desktop design.
- OCH-147 owns macOS distribution research. OCH-151 owns installation, resource
  location from the installed product, signing/Gatekeeper/notarization and notice
  evidence. Retain this source development recipe separately from the product
  bundle's actual runtime path and dependency audit.
- OCH-152 owns installed-product regression coverage. Linux desktop behavior,
  Intel macOS and Windows have no coverage in this qualification. A full native
  code editor and language assistance arrive through separately pinned GPUIO
  deliverables under OCH-171 and OCH-172. [GPUIO preview scope](https://github.com/dakotamurphyucf/gpuio/releases/tag/v0.1.0-preview.1), [GPUIO reference packaging](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/docs/distribution.md)
