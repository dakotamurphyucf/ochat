# GPUIO developer preview qualification for Ochat

For Ochat development on macOS Apple Silicon, pin GPUIO
**`v0.1.0-preview.2`** at commit `ac6f67de76be298e7e79f4796d1292c0a4b1bb83`. Build the OCaml libraries,
vendored Bonsai packages, static native archive and any extensions from that
source revision in a compatible package environment. GPUIO distributes this
preview as source and its OCaml APIs remain experimental. [Release and downloads](https://github.com/dakotamurphyucf/gpuio/releases/tag/v0.1.0-preview.2) · [Developer preview guide](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/developer-preview.md)

## Build the starter

Install the GPUIO prerequisites, then clone the tag outside any parent Dune
project. Initialize its checkout-local opam root with opam’s default package-build sandbox. The GPUIO bootstrap reuses that root to install its pinned switch.
[Prerequisites](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/development.md)

```sh
git clone --branch v0.1.0-preview.2 --depth 1 https://github.com/dakotamurphyucf/gpuio.git
cd gpuio
test "$(git rev-parse HEAD)" = "ac6f67de76be298e7e79f4796d1292c0a4b1bb83"
unset OPAMROOT OPAMSWITCH OCAMLPATH OCAMLLIB CAML_LD_LIBRARY_PATH
opam init --root "$PWD/.opam-root" --bare --no-setup -y gpuio \
  "https://github.com/ocaml/opam-repository.git#90442ec7e20a2a7bbcb6fb102faf2a34b792f2a7"
./scripts/gpuio bootstrap
GPUIO_JOBS=3 ./scripts/gpuio build examples/getting_started/main.exe
_build/default/examples/getting_started/main.exe
```

For an independent installed consumer, run the official harness from a fresh
GPUIO build context. The commands below create an empty workspace, build the starter, and run it from a separate directory. The harness builds and
stages the public packages in a private prefix and links a separate Dune
project. Open the resulting executable from an empty directory to exercise its
runtime startup. [Official installation guide](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/getting-started.md)

```sh
consumer_workspace=$(mktemp -d "${TMPDIR:-/tmp}/gpuio-consumer.XXXXXX")
GPUIO_JOBS=3 python3 scripts/test_extension_consumer.py \
  --example getting_started --workspace "$consumer_workspace"
mkdir "$consumer_workspace/run"
(cd "$consumer_workspace/run" && "$consumer_workspace/consumer/_build/default/main.exe")
```

## Published artifact and hosted evidence

| Input | Verified identity |
| --- | --- |
| Annotated tag target | `v0.1.0-preview.2` → `ac6f67de76be298e7e79f4796d1292c0a4b1bb83` |
| GitHub release | ID `466362816`, published at `2026-12-02T13:41:16Z` |
| Protected merge tree | `acbaf63d53ad7e987d4ce875ab6038645883303d` |
| [Reviewed PR head](https://github.com/dakotamurphyucf/gpuio/pull/17) and hosted checkout | `bb0a6a8b18b851153b507356c290c367b3d302d1` and `56b33dd440b36bc2d4025dfbb5ec037b2f9a662d`, both with the same tree as the protected merge |
| `gpuio-v0.1.0-preview.2-source.tar.gz` | Asset ID `822419572`, SHA-256 `3da36ff2120051f805221a124b787190333efaf7c79a81e9e3675db552c12365`, `430,218,766` bytes, `8,183` tracked blobs with matching executable modes |
| `gpuio-v0.1.0-preview.2-validation.tar.gz` | Asset ID `822419581`, SHA-256 `6e0ed9f69866a7dced71ec002d6bed79f46ac6157d20faba3feaeb9ed8b1c835` |
| `SHA256SUMS` | Asset ID `822419576`, SHA-256 `6d0d3358b9635173ce1c1005dfa1f33569c6c62e698ad3ad3dc6588a88f6109d` |

To use the source archive, download both archives and `SHA256SUMS` from the
release into the same directory. Run `shasum -a 256 SHA256SUMS` and compare
it to the digest above. Then run `shasum -a 256 -c SHA256SUMS` before extracting
the source. The validation archive contains the release revision binding,
archive verification, scoped CI reports and packaged-source admission.
[Release validation archive](https://github.com/dakotamurphyucf/gpuio/releases/download/v0.1.0-preview.2/gpuio-v0.1.0-preview.2-validation.tar.gz)

| Check | Scope and observed outcome |
| --- | --- |
| GPUIO starter from the packaged source on macOS Apple Silicon | Passed on macOS 14.5 arm64 with SDK 14.4. The standalone starter built. A separate project linked against the installed packages, then ran from an empty directory. Accessibility exercised two increments, Reset and Close with exit 0. |
| Ochat opt-in probe from the public source download on macOS Apple Silicon | Passed from the verified public source archive on macOS 14.5 arm64 with SDK 14.4. The probe exited 0 within 35 seconds with all five checks passing. |
| Foundation macOS engineering checks | Passed on macOS 15 arm64 in attempt 2, including the four-cycle native resource lifecycle run. [macOS job](https://github.com/dakotamurphyucf/gpuio/actions/runs/46846754501/job/143418935442) |
| Foundation Linux engineering checks | Passed on Ubuntu 24.04 x86-64 in attempt 1. The successful retry retained that result. [Linux job](https://github.com/dakotamurphyucf/gpuio/actions/runs/46846754501/job/143340891794) |
| Fresh-runner macOS extracted Gallery, Agent Workspace and Signal Studio | All three passed in attempt 2 after the receiver verified the producer revision and transferred archive and executable hashes. [Fresh-runner job](https://github.com/dakotamurphyucf/gpuio/actions/runs/46846754501/job/143496584228) |
| Informational Linux desktop smoke | X11 failed when the highlight fixture requested unsupported render-to-image. Wayland failed a native control input assertion. |
| Hosted Metal timing availability | Unavailable on the hosted Mac. Both the GPUI hook and the independent Metal API reported unavailable timing. |

The local two-switch integration below identifies its own implementation
revision and output hashes. The GPUIO packaged-source starter check identifies the release revision
and archive independently. For the Ochat replay, use the checksum-verified source
archive from the public release. Extract it into a fresh directory and use that
directory as `gpuio_root` in the [installation steps](#install-under-ochats-package-environment).
The replay uses the Ochat probe source at
`8f2f9b6db5505b61f24c256f7aad0206a9cb342a`, a fresh Dune context for each project,
and a private GPUIO installation prefix. The receipt verifies that the native
probe links the staged GPUIO and Bonsai libraries from that prefix and records
the source archive, native archive and executable hashes. Linux desktop
acceptance, physical timing and
signed application distribution each have separate qualification. [Foundation run](https://github.com/dakotamurphyucf/gpuio/actions/runs/46846754501/attempts/2) · [Platform policy](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/platform-release-policy.md)

## Local macOS compatibility evidence

GPUIO implementation `1068fe6161b3bd1cd522d71f1e40b27783469687`, tree
`029ffe72b5ede4214bb6458ec704b3f448ae1413`, was used for the local two-switch
checks on December 2, 2026. It combines `dc808356e89d2f9fea5e32d09bd81849821adbf0`
for targeted Cargo workspace staging and
`5bf47fd09442049855a022b2a27e9b51abaf8ae2` for portable Bonsai PPX builders.
The reviewed release tree adds the preview docs and a Dune formatting line.
The Ochat probe linked source baseline
`83e72b290b1e03d2597a5d9b0cf1ca71beedca9a` with its optional verification
source. [GPUIO integration evidence](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/evidence/preview-2-compatibility.md) · [Ochat toolchain manifest](https://github.com/dakotamurphyucf/ochat/blob/83e72b290b1e03d2597a5d9b0cf1ca71beedca9a/.github/ci-toolchain.json)

| Shared input | Identity |
| --- | --- |
| Mac and SDK | Apple M1 Max `arm64`, macOS 14.5 build `23F79`, Command Line Tools SDK 14.4, deployment target 14.4, active Retina display |
| OCaml toolchain | Stock OCaml 5.3.0, Dune 3.24.2, Base v0.17.3, `ppx_jane` v0.17.0 |
| Rust and bridge | Rust 1.97.1, root `Cargo.lock`, `rust/native` / `gpuio-native`, vendored GPUI source from Zed commit `a57ba9b17c433ea1ebfdec8f649f4fa5a402d03b`, OCaml/Rust protocol epoch 3 |
| Standalone opam repository pin | `90442ec7e20a2a7bbcb6fb102faf2a34b792f2a7` |

| Package | GPUIO locked switch | Ochat isolated switch |
| --- | --- | --- |
| Core | v0.17.1 | v0.17.2 |
| Eio, Eio_posix and Eio_main | 1.3 | `1.3+ochat.1` with Ochat's `Eio.Switch.run_reported` overlay |
| `ppx_let` | v0.17.0 | v0.17.1 |
| `ppxlib` | 0.35.0 | 0.38.0 |

Both changed vendor trees matched reconstruction from their verified upstream
archives and patches. The release source manifest also records the other six
vendored packages and remaining Rust input pins. [Source and vendor manifest](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/third_party/sources.json)

| v0.17.0 vendor package | Upstream commit | Upstream archive SHA-256 | Applied patch SHA-256 |
| --- | --- | --- | --- |
| Bonsai | `e929674585a67818734b06e12ea328872d185970` | `11de33880bb22cff4c95966b21c108773255ba8ccb1c46fb1f071eb337a59ab4` | `694269bb4395acdbde6a6897403ab5865c91dad7d31f10a3a0f809d09248f546` |
| `ppx_pattern_bind` | `cd6d4da39d4d1023241e503689d98f8547868c31` | `0d118897e6e7b32bbf41aef0b367c60d0aab2a41f414bb58d4641044be64d9e0` | `a0be61d7f83881ff3a20ab1b46e3738d58bf9506cb926dde7e532407e0b67247` |

### Results from independent installations

Both package environments used read-only isolated switches and their own clean
Dune contexts and private installation prefixes. The official harness installed
and linked the standalone starter. The separate Ochat build installed GPUIO and
all eight vendored packages, then linked the exact same starter source and Dune
stanza in an independent project. Both native executables opened from empty
working directories. macOS Accessibility read `Hello from OCaml`, drove
`Count: 0` → `1` → `2` → `0` with Increment and Reset, and observed Close exit
0. Both binaries were arm64 Mach-O with minimum OS and SDK 14.4, Apple system
links and no `LC_RPATH`.

`dune runtest test/runtime test/virtual_list test/lifecycle` passed in both
switches, including the Bonsai projection and branch selection regression.
The standalone switch also passed all seven public runtime, image and document
invocations below. The Ochat switch passed the private-storage probe.

| Local artifact | Standalone SHA-256 | Ochat SHA-256 |
| --- | --- | --- |
| Installed starter | `116571bac051669e3027ddcbab1f0065aa853aa8f312b5735a76cf52aae25977` | `fb51f05d412c2579febebd1f50b16f835244b2d88899e483db9ceaa69afd577b` |
| Staged `libgpuio_native.a` | `02140b625207b151747e561dba34ea9fe2240398219232bd10085be47882f8d1` | `dd12d5adf0196ae6998d944769fa6583c3d00dea0bf239ab44696c3700fa0115` |

The Ochat probe executable SHA-256 was
`834ed488e7a25e2e89db255c5549a1676857e9b15222610103fcb81f2240ecfd`.
These fingerprints identify observed local outputs. Consumers build their own
native executables and archives from the release source.

## Install under Ochat's package environment

Select the isolated Ochat macOS ARM64 switch with the versions above and
clear inherited OCaml package paths before activating it. Start from the
directory containing the verified source archive, outside other Dune projects.
Extract a fresh GPUIO source tree for each run. Dune builds and installs GPUIO
from that root with the relative build directory `_build`. The private install
prefix and the separate Ochat build directory live outside both source roots.
Use the same isolated Ochat compiler and package versions during install and
linking.

```sh
work=$(mktemp -d "${TMPDIR:-/tmp}/ochat-gpuio.XXXXXX")
tar -xzf gpuio-v0.1.0-preview.2-source.tar.gz -C "$work"
gpuio_root="$work/gpuio-v0.1.0-preview.2"
prefix="$work/prefix"
ochat_build="$work/ochat-build"
export GPUIO_JOBS=3 MACOSX_DEPLOYMENT_TARGET=14.4
export CARGO_TARGET_DIR="$work/cargo-target"
(
  cd "$gpuio_root" || exit 1
  test ! -e _build || exit 1
  dune build --root "$gpuio_root" --build-dir _build --no-config --cache=disabled -j 3 @install \
    vendor/abstract_algebra/abstract_algebra.install vendor/bonsai/bonsai.install \
    vendor/incr_dom/incr_dom.install vendor/incr_map/incr_map.install \
    vendor/incr_select/incr_select.install vendor/incremental/incremental.install \
    vendor/ppx_pattern_bind/ppx_pattern_bind.install vendor/virtual_dom/virtual_dom.install || exit 1
  dune install --root "$gpuio_root" --build-dir _build --no-config --cache=disabled --prefix "$prefix" gpuio \
    abstract_algebra bonsai incr_dom incr_map incr_select incremental ppx_pattern_bind virtual_dom
)
```

For an independent starter, copy `examples/getting_started/main.ml` and `dune`
into a fresh Dune 3.21 project and build `main.exe` there with
`OCAMLPATH="$prefix/lib"` under that same switch. The starter links `core`,
`bonsai`, `gpuio`, `gpuio.bonsai` and `gpuio.eio`. It uses `ppx_jane` and
`bonsai.ppx_bonsai`. Dune selects `gpuio.native.default` through the runner,
pairing the OCaml modules with the staged static native library and Cargo's
platform linker flags. [Independent consumer script](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/scripts/test_extension_consumer.py) · [Compatibility contract](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/api-compatibility.md) · [Bridge contract](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/design/bridge-v1.md)

### Run the opt-in Ochat probe

Use the current Ochat checkout with the committed opt-in Dune stanza. Set
`ochat_checkout` to its absolute path. Ordinary Ochat builds skip this
executable. [Probe source](../../tooling/gpuio-preview/macos_probe.ml) · [Dune stanza](../../tooling/gpuio-preview/dune)

```sh
OCHAT_GPUIO_PROBE=true OCAMLPATH="$prefix/lib" dune build --root "$ochat_checkout" \
  --build-dir "$ochat_build" --no-config --cache=disabled -j 3 tooling/gpuio-preview/macos_probe.exe
(cd "$(mktemp -d)" && "$ochat_build/default/tooling/gpuio-preview/macos_probe.exe")
```

The probe writes and reads an immutable image fixture with `ochat.private_storage`
and checks the completed `Eio.Switch.run_reported` release report. It registers
the image over the native bridge, closes the window and observes the scope and
asset retire while the app stays active. It then calls `App.shutdown` and exits
0 with the following result.

```text
+OCHAT_GPUIO_PASS storage=true release_report=true publication=true scope_retirement=true shutdown=true
```

The public-source replay produced an arm64 Mach-O executable with SHA-256
`ae20c69eeb8eaa1a3b56877c9c3b7e745f0c1a8644f908d29e5fefc138653931`.
The staged native archive matched the fresh GPUIO context at SHA-256
`ecc132934a2de75c6d72e8f84e2531f3d23ee952dd4e5452b9b243e6118c060a`.

### Run the GPUIO native examples

Use the locked GPUIO switch for these commands. Run each executable by absolute
path in a fresh empty working directory. The qualification used a 35-second
process deadline for each invocation.

```sh
GPUIO_JOBS=3 ./scripts/gpuio build \
  examples/runtime/main.exe examples/images/main.exe examples/documents/main.exe
"$gpuio_root/_build/default/examples/runtime/main.exe" --self-test
"$gpuio_root/_build/default/examples/runtime/main.exe" --shutdown-test
"$gpuio_root/_build/default/examples/runtime/main.exe" --last-window-test
"$gpuio_root/_build/default/examples/runtime/main.exe" --worker-backtrace-test
"$gpuio_root/_build/default/examples/images/main.exe" --self-test
"$gpuio_root/_build/default/examples/images/main.exe" --self-test --svg
"$gpuio_root/_build/default/examples/documents/main.exe" --self-test
```

`RUNTIME_PASS` covered two windows, cancellation, a surviving conversation
scope, reopening, close during and before activation, clocks and result
delivery. The other runtime modes covered explicit shutdown, last-window exit
and cleanup before propagating a worker failure with its original backtrace.
`GPUIO_IMAGES_PUBLIC_OK` covered PNM and SVG upload and native decode. A mounted
reader retained its lease after retirement and a new binding was rejected.
`GPUIO_DOCUMENT_PUBLIC_OK` covered scoped publication, byte-split Unicode,
exact terminal content and a native render callback. The examples supply their
own resource bytes. Installed-product resource discovery needs its own checks.

## Runtime contracts for Ochat callers

| Boundary | Public application contract |
| --- | --- |
| Process and domain ownership | Enter through `Gpuio_eio.App.run` on the OS main thread. The runner owns GPUI there and runs Eio, Bonsai initialization, window drivers, callbacks and controller operations on its OCaml UI domain. Pass explicit Eio capabilities from the entry callback. Use worker domains for immutable inputs and results. |
| Event delivery | Native input updates native focus, editing and layout policies and queues events to the UI domain. Button activation triggers the OCaml effect, Bonsai recomputes and the native transaction is acknowledged asynchronously. Update admission, native acknowledgement, render callbacks and physical presentation are separate milestones. `App.Window.is_open` confirms native opening acknowledgement. |
| Producers and streams | Put window work under `App.Window.scope`. Put conversation or application work under explicit longer-lived child scopes of `App.scope`. `Scope.start` runs a producer fiber and delivers an `Or_error` through a UI effect. Cancellation stays cancellation and suppresses queued results, including a producer's completed but undelivered result. `Stream.push` preserves input order, reports capacity without admitting a rejected value, and closing discards pending batches. Capacity counts values, so bound bytes separately. |
| Native resources | Resolve files through an explicit Eio directory or application resource path. Give encoded bytes to `Asset.register` or an owned UTF-8 snapshot to `Document.create` on the UI loop. Keep source bytes and durable state in Ochat. A registration belongs to its scope and app. A borrowed handle cannot extend the scope or cross applications. Asset publication precedes native decode and the image observer reports readiness. Document creation and `is_published` describe native data acceptance. Later updates can coalesce before upload. Handle typed errors and keep content available for recreation. |
| Closure and shutdown | `request_close` asks for an asynchronous decision and leaves window work active while the decision is pending. Force-close fences delayed decisions, cancels the scope and queues native close. Destruction and acknowledgement are asynchronous. Use `exit_on_last_window:false` when background work should survive the last window, then call `App.shutdown`. Follow each API's pending-operation rules and let `App.run` return after native cleanup and Eio joining. |

Graph construction returns descriptions. Start I/O in scoped Eio fibers from
lifecycle or event effects. Ochat owns sessions, tools, recovery, credential
authority and provider and workspace policy. GPUIO owns native view, input,
focus, rendering and generation-checked native lifetimes. Protocol and
`Expert` plumbing stay within GPUIO's runtime and adapters. Keep native IDs,
controller leases and wire records out of durable Ochat data. [API layers](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/api-layers.md) · [Application API](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/lib/eio/app.mli) · [Runtime contract](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/design/runtime.md) · [Asset API](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/lib/eio/asset.mli) · [Document API](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/lib/eio/document.mli)

## Historical preview.1 findings

The original published `v0.1.0-preview.1` resolves to
`e404e09649cc773b0c5517102401529236be50c1`, tree
`1fdc17fa82ac46b34884910b07b135ddb1162cfe`. Two issues blocked its adoption.

- From a fresh Dune context, the official starter and independent install
  failed because Cargo could not open
  `_build/default/examples/extension_package/rust/Cargo.toml`. The issue
  reproduced in the checksum-verified published source archive. The root Cargo
  manifest declared both extension and document-profile member trees, and the
  native Dune rule omitted those inputs. Staging both members' `Cargo.toml`
  and `src/lib.rs` in advance let the unchanged source install and run on the
  locked GPUIO switch. That diagnostic starter and its library matched SHA-256
  `3c1adc7cbb7900cc4abe106548ae6d82aa49ab46f69989e7173211d1576b382d` and
  `43aefe5bc396d03eba21f1752a110490c5e1dcabdfcd4b8174557229ad6e927e`.
- With those inputs staged, the Ochat switch failed to compile the vendored
  `pexp_function` calls at `vendor/ppx_pattern_bind/src/ppx_pattern_bind.ml:226`
  and `vendor/bonsai/ppx_bonsai/src/expander/ppx_bonsai_expander.ml:63`.
  `ppxlib` 0.35.0 accepted a list of cases and 0.38.0 expected function
  parameters first. The preview.2 patch uses shared function and match builders.
  Preview.1 used Bonsai v0.17.0 at the same upstream commit listed above with
  patch SHA-256 `4121a7e06578b9747e42eefb37cb3a363b69d1c34b98080dd90ef0da9b76e98b`.

| Original asset | Verified SHA-256 |
| --- | --- |
| Source archive, 430,216,898 bytes, 8,182 tracked blobs | `1140e128de18d7417fe1a7fa119440c435900ada5b745e5c7b3642fc544aa3e7` |
| Validation archive | `092b8d24c93e3c997f3707a5bc82c774cf57bfcd68062840ecac0c55cb63e897` |
| `SHA256SUMS` | `1a46b7aa3b2a57b39d2da8d6827b60bc89ddb9b9929ca8dc7cccf63fe046f7f9` |

See the original consumption path and Dune rule for historical reproduction.
[Preview.1 release](https://github.com/dakotamurphyucf/gpuio/releases/tag/v0.1.0-preview.1) · [Native Dune rule](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.1/lib/native_default/dune)

## Product and editor qualification

Ochat's desktop product still needs macOS acceptance for accessibility, focus,
IME, cross-window behavior, performance and shutdown with application
workloads. Its installed-product tests cover resource lookup, dependency
loading, signing, Gatekeeper, notarization and third-party notices. Validate
the installed product on its minimum OS as part of that work. Broader
screen-reader support and Linux desktop acceptance have separate criteria.
[GPUIO platform scope](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/platform-release-policy.md) · [GPUIO packaging reference](https://github.com/dakotamurphyucf/gpuio/blob/v0.1.0-preview.2/docs/distribution.md)

The native code editor and service-neutral language-assistance work will need
their own GPUIO revisions and Ochat integration evidence for editing, IME,
undo, save and service behavior. This preview pin covers the source-library and
installed-consumer checks above.
