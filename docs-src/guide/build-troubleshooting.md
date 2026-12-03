# Build & installation troubleshooting

Use the repository's documented toolchain for source builds. On Apple Silicon,
build from a native arm64 terminal and use an isolated opam switch. Check
`uname -m` and `ocamlc -config` when a dependency reports an architecture mismatch.

## Owl / OpenBLAS on Apple Silicon (macOS arm64)

The vector and search libraries use [Owl](https://github.com/owlbarn/owl), which
finds OpenBLAS through `pkg-config`. The repository dependency baseline uses
stock Owl 1.2. Earlier instructions for Owl 1.1.0 referred to a mutable
workaround branch. For the current baseline, check OpenBLAS discovery and
architecture before making changes to your task's switch.

If the OpenBLAS dependency comes from an arm64 Homebrew installation, check
what Owl's configurator will see:

```sh
openblas_prefix="$(brew --prefix openblas)"
export PKG_CONFIG_PATH="$openblas_prefix/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
pkg-config --modversion openblas
pkg-config --cflags --libs openblas
file "$openblas_prefix/lib/libopenblas.0.dylib"
```

Use the matching pkg-config directory if OpenBLAS is installed under another
prefix. Inspect the reported include and library paths for stale or Intel
installations. The opam Homebrew configuration package can add the OpenBLAS
pkg-config path in the selected switch. Keep build-specific overrides local to
that switch or build shell. [Owl ARM64 release history](https://github.com/owlbarn/owl/issues/684).

Owl 1.2 defaults to host-specific instructions on Apple Silicon. A dependency
that links on a development Mac still needs a portable CPU target and a check
of its Mach-O library dependencies before redistribution.
