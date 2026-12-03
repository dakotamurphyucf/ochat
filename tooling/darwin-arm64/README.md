# Darwin ARM64 development bootstrap

Use native Apple Silicon Node.js 22 and the Command Line Tools configuration
declared in [inputs.json](inputs.json). The local profile selects macOS SDK
14.4 build 23E208, Apple clang 15.0.0 (clang-1500.3.9.4), Apple ld 1053.12
and deployment target 14.0. The bootstrap uses process-local tool selection
and checks the pinned digest of the selected SDK tree, compiler tools and
compiler resource directory. The local receipt records the observed identity.

From a clean, committed checkout, choose a new directory outside the checkout
whose parent already exists. Use a path without spaces.

```sh
task_dir=/tmp/ochat-darwin-dev
node scripts/bootstrap-darwin.mjs create "$task_dir"
node scripts/bootstrap-darwin.mjs exec "$task_dir" -- dune build --root=. @check
```

`create` exports the exact Git commit and builds
`dune build --root=. --profile=release -j 4 @install` in that snapshot.
The opam root, local switch, native prefix, HOME, temporary files and
qualification build all belong to the task directory. `exec` runs a command
against your working checkout and gives it a separate `work-build` directory.
It uses the qualified runtime/build switch and preserves the launched
command's exit status. Use the dedicated formatter tooling for format checks.
Pass a deliberate test input as part of the command, for example
`exec "$task_dir" -- env OCHAT_TEST_GIT_2_56_DIRECTORY=/absolute/fixture dune …`.

By default the bootstrap fetches the pinned opam executable and the pinned OCI
bottle layers. You can use previously downloaded files for this phase by
adding `--archives /absolute/archive/directory`. Name the opam file by its
SHA-256 and each bottle file by its SHA-256 followed by `.tar.gz`. The bootstrap
copies, size-checks and hashes each archive before consumption. The archive
directory handles native inputs only. Opam still fetches the pinned repository and
package archives over the network. The Darwin lock selects two
[archive-backed package definitions](opam-sources/packages) at the same
commits used by the shared Git pins. Opam checks SHA-256 for each archive
and runs its normal sandbox. The Piaf recipe adds the exact Multipart Form
submodule from a second checksummed archive before running the upstream build
commands. The same Darwin repository applies a checksummed patch to the
locked Owl release. It retains opam's original Owl source archive and
checksums, removes ambient GCC and OpenBLAS searches on macOS ARM64, and
requires OpenBLAS from the private pkg-config database. Bootstrap checks
all three package definitions against the installed metadata.

When updating these package definitions, compare every file and executable
mode in each downloaded archive against the reviewed Git tree. For Piaf,
check its Git link and the submodule tree separately. Update the archive
checksums, repository digests and Darwin lock together. The
[opam repository manual](https://opam.ocaml.org/doc/Manual.html#Repositories)
describes ranked repositories and archive checksums. GitHub may regenerate
compressed archive bytes. A changed digest requires fresh verification. See
[GitHub archive stability](https://docs.github.com/en/repositories/working-with-files/using-files/downloading-source-code-archives#stability-of-source-code-archives).

The local Sonoma bottle transform re-signs the selected ARM64 library images
after relocation into the task directory. Package-config prefixes resolve
to the pinned bottles, and their search directories resolve inside the
private native tree or the selected SDK. The toolchain also selects the
SDK's zlib and portable Owl C flags.
Bootstrap checks that the probe and the installed Owl stub link the private
OpenBLAS library. The probe verifies a BLAS matrix multiplication and a
finite LAPACKE inverse.
The install receipt distinguishes scripts with their shebang and file mode
from Mach-O executables with their architecture, deployment floor and native
dependencies. It records installed files and generated authoring resources.

`environment.json` is written last, after `native.json`,
`dependencies.json` and `install.json`. Together they record the source
commit, tree, exported content, lock and overlay identity, Git package pins,
linked native images and sealed compiler inputs, including headers, static
archives and aliases. Keep the task and checkout at their original paths.
`exec` checks the receipts and selected inputs before running a command.
If a create attempt fails, inspect its output and retain the partial directory
as needed for diagnosis. For a retry, pass a different new directory. The
bootstrap does not resume a partial create.

This procedure qualifies the local development inputs and install build.
Hosted cache and runner qualification, framework test tiers, the sealed Git
fixture and installed release acceptance have their own checks.

Local source-level tests can run without provisioning any dependencies.

```sh
node --test tooling/darwin-arm64/evidence.test.mjs .github/tests/toolchain.test.mjs
```
