#!/usr/bin/env node
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import {
  checkInstalled, checkOverlay, checkOverlayInventory,
  checkOverlayMetadata, checkOverlayRepository, overlayInventory, overlayRoot,
} from "../.github/scripts/toolchain.mjs";
import {
  commandStatus, describeInstalled, fingerprintTree, reportedOsDistribution, stagedHelpPrograms, trustedApplePath,
} from "../tooling/darwin-arm64/evidence.mjs";
import { acquireArchive, describeImage, provisionNative, sha256 } from "../tooling/darwin-arm64/native.mjs";
import { checkSourceRepository, sourceRepository } from "../tooling/darwin-arm64/opam-sources.mjs";
import { bootstrapCommands } from "./bootstrap-opam.mjs";

const checkout = path.resolve(fileURLToPath(new URL("../", import.meta.url)));
const nativeInputs = "tooling/darwin-arm64/inputs.json";
const ciInputs = ".github/ci-toolchain.json";
const lockSuffix = "darwin-arm64.locked";
const lock = `ochat.opam.${lockSuffix}`;
const opamFile = "ochat.opam";
const systemPath = "/usr/bin:/bin:/usr/sbin:/sbin";
const darwinEio = ["eio", "eio_posix", "eio_main"];
const linuxOnly = ["eio_linux", "uring", "inotify"];

const read = (file) => fs.readFileSync(path.join(checkout, file));
const json = (file) => JSON.parse(fs.readFileSync(file, "utf8"));
const digest = (value) => createHash("sha256").update(value).digest("hex");
const receipt = (file, value) => fs.writeFileSync(file, JSON.stringify(value, null, 2) + "\n", { flag: "wx" });

function run(command, args, { returnStatus = false, ...options } = {}) {
  const result = spawnSync(command, args, { encoding: "utf8", maxBuffer: 2 * 1024 * 1024, ...options });
  if (returnStatus) return commandStatus(result);
  if (result.error) throw result.error;
  if (result.status !== 0) {
    throw new Error(`${[command, ...args].join(" ")} failed (${result.signal ?? result.status})` +
      (result.stderr?.trim() ? `\n${result.stderr.trim()}` : ""));
  }
  return result.stdout?.trim() ?? "";
}

function baseEnvironment(home, tmp, sdk) {
  return {
    HOME: home, TMPDIR: tmp, LANG: "C", LC_ALL: "C", PATH: systemPath,
    DEVELOPER_DIR: sdk.developerDirectory, GIT_CONFIG_NOSYSTEM: "1",
    GIT_CONFIG_GLOBAL: "/dev/null", GIT_CONFIG_COUNT: "2",
    GIT_CONFIG_KEY_0: "maintenance.auto", GIT_CONFIG_VALUE_0: "false",
    GIT_CONFIG_KEY_1: "gc.auto", GIT_CONFIG_VALUE_1: "0",
  };
}

function readInputs() {
  const shared = JSON.parse(read(ciInputs));
  const platform = JSON.parse(read(nativeInputs));
  if (shared.opam !== platform.opam.version) throw new Error("Shared and Darwin opam versions disagree");
  if (digest(read(opamFile)) !== shared.opamFileSha256)
    throw new Error("ochat.opam changed: regenerate and verify the Darwin lock");
  const locked = read(lock);
  if (digest(locked) !== platform.opamLockSha256)
    throw new Error(`Darwin lock SHA-256 mismatch: ${lock}`);
  if (/^pin-depends\s*:/m.test(locked.toString()))
    throw new Error("Darwin lock cannot override archive-backed sources with pins");
  const packagePins = Object.fromEntries(Object.entries(shared.packages)
    .filter(([name]) => !linuxOnly.includes(name)));
  const pairs = [...locked.toString().matchAll(/^  "([^"]+)" \{= "([^"]+)"\}$/gm)]
    .map(([, name, version]) => [name, version]);
  if (pairs.length !== Object.keys(packagePins).length ||
      JSON.stringify(Object.fromEntries(pairs.sort())) !==
      JSON.stringify(Object.fromEntries(Object.entries(packagePins).sort()))) {
    throw new Error("Darwin locked packages disagree with the shared pins and reviewed platform delta");
  }
  checkOverlayInventory(overlayInventory(checkout));
  const overlay = checkOverlay(shared, read);
  const sources = checkSourceRepository(checkout, platform.opamSourceRepository, shared.sourcePins, packagePins);
  const identity = Object.fromEntries([
    ciInputs, nativeInputs, lock, opamFile, "scripts/bootstrap-darwin.mjs", "scripts/bootstrap-opam.mjs",
    ".github/scripts/toolchain.mjs", "tooling/darwin-arm64/native.mjs",
    "tooling/darwin-arm64/evidence.mjs", "tooling/darwin-arm64/owl_probe.ml",
    "tooling/darwin-arm64/opam-sources.mjs",
    ...sources.files.map((file) => `${sourceRepository.path}/${file}`),
  ].map((file) => [file, digest(read(file))]));
  return { shared, platform, packagePins, overlay, identity, sources };
}

function selectProfile(platform) {
  const profile = process.env.OCHAT_DARWIN_PROFILE ?? "local";
  const jobs = process.env.OCHAT_DARWIN_JOBS ?? "4";
  if (!/^[1-4]$/.test(jobs)) throw new Error("Darwin jobs must be between 1 and 4");
  if (profile === "local") return { sdk: platform.sdk, profile, jobs };
  if (profile !== "github" || process.env.GITHUB_ACTIONS !== "true" ||
      process.env.RUNNER_ENVIRONMENT !== "github-hosted" || process.env.ImageOS !== "macos15")
    throw new Error("The GitHub Darwin profile requires a hosted macOS 15 runner");
  return { sdk: platform.githubSdk, profile, jobs };
}

async function validateHost({ sdk, profile, jobs }) {
  if (process.platform !== "darwin" || process.arch !== "arm64")
    throw new Error("Darwin bootstrap requires a native macOS arm64 Node process");
  const options = { env: baseEnvironment("/var/empty", "/tmp", sdk) };
  const system = (command, ...args) => run(command, args, options);
  if (system("/usr/bin/uname", "-m") !== "arm64") throw new Error("Expected macOS arm64 host");
  const developer = sdk.developerDirectory;
  if (fs.realpathSync(developer) !== developer)
    throw new Error("Apple developer directory must use its selected canonical path");
  const hosted = profile === "github";
  const owners = new Set(hosted ? [0, process.getuid()] : [0]);
  const ownedApp = hosted ? path.dirname(path.dirname(developer)) : developer;
  // The runner image installs Xcode before the job. Its Apple-signed bundle may
  // be owned by the image user. The outer /Applications directory is root/admin.
  trustedApplePath(ownedApp, developer, "directory", owners);
  for (let item = path.dirname(ownedApp); ; item = path.dirname(item)) {
    const info = fs.lstatSync(item);
    const writable = hosted && item === "/Applications" && info.gid === 80 ? 0o002 : 0o022;
    if (!info.isDirectory() || info.uid !== 0 || (info.mode & writable) !== 0)
      throw new Error(`Untrusted Apple developer directory ancestor: ${item}`);
    if (item === "/") break;
  }
  const verifySignature = (file) =>
    system("/usr/bin/codesign", "--verify", "--strict", "-R=anchor apple", file);
  let runner;
  let xcodebuild;
  if (hosted) {
    xcodebuild = path.join(developer, "usr/bin/xcodebuild");
    verifySignature(trustedApplePath(developer, xcodebuild, "executable", owners));
    const xcode = system(xcodebuild, "-version");
    if (xcode !== `Xcode ${sdk.xcode}\nBuild version ${sdk.xcodeBuild}` ||
        !/^[0-9]{8}\.[0-9]{4}\.[0-9]+$/.test(process.env.ImageVersion ?? ""))
      throw new Error("Unapproved hosted Xcode or missing runner image version");
    runner = { image: process.env.ImageOS, version: process.env.ImageVersion, xcode,
      architecture: process.arch };
  }

  const tool = (...args) => system("/usr/bin/xcrun", "--sdk", "macosx", ...args);
  const version = tool("--show-sdk-version");
  const build = tool("--show-sdk-build-version");
  if (version !== sdk.version || (sdk.build && build !== sdk.build) ||
      !/^[0-9]{2}[A-Z][0-9]+[a-z]?$/.test(build))
    throw new Error(`Unapproved Apple SDK: ${version} (${build})`);
  const sdkPath = tool("--show-sdk-path");
  trustedApplePath(developer, sdkPath, "directory", owners);
  const cc = tool("--find", "clang");
  const cxx = tool("--find", "clang++");
  const ld = tool("--find", "ld");
  const verified = new Set([cc, cxx, ld].map((file) => trustedApplePath(developer, file, "executable", owners)));
  for (const file of verified) verifySignature(file);

  const clang = system(cc, "--version").split("\n")[0];
  // Apple ld reports its version on stderr.
  const linkerCommand = spawnSync(ld, ["-v"], { ...options, encoding: "utf8" });
  if (linkerCommand.error) throw linkerCommand.error;
  const linker = linkerCommand.stderr?.trim().split("\n")[0];
  const resourceDir = system(cc, "--print-resource-dir");
  trustedApplePath(developer, resourceDir, "directory", owners);
  if ((sdk.clang && clang !== sdk.clang) || !clang.startsWith("Apple clang version ") ||
      linkerCommand.status !== 0 || (sdk.linker && linker !== sdk.linker) ||
      !linker?.startsWith("@(#)PROGRAM:ld ")) {
    throw new Error(`Unapproved Apple compiler or linker: ${clang}, ${linker}`);
  }
  const measured = [sdkPath, cc, cxx, ld, resourceDir, ...(xcodebuild ? [xcodebuild] : [])];
  const fingerprint = await fingerprintTree(developer, [
    ...new Set(measured.flatMap((file) =>
      [path.relative(developer, file), path.relative(developer, fs.realpathSync(file))])),
  ]);
  if (sdk.sha256 && fingerprint.sha256 !== sdk.sha256)
    throw new Error(`Apple SDK/compiler content SHA-256 mismatch: ${fingerprint.sha256}`);
  return {
    developer, version, build, cc, cxx, ld, clang, linker, resourceDir, fingerprint,
    node: process.version, git: system("/usr/bin/git", "--version"),
    path: sdkPath, target: sdk.deploymentTarget,
    os: system("/usr/bin/sw_vers", "-productVersion"),
    osBuild: system("/usr/bin/sw_vers", "-buildVersion"),
    ...(runner ? { runner, jobs, nodeSha256: await sha256(process.execPath) } : {}),
  };
}

function context(directory, inputs, sku, archives) {
  const { owlCFlags, bottles } = inputs.platform;
  const { sdk, jobs } = selectProfile(inputs.platform);
  const root = path.join(directory, "root");
  const localSwitch = path.join(directory, "switch");
  const prefix = path.join(localSwitch, "_opam");
  const native = path.join(directory, "native");
  const opam = path.join(native, "bin/opam");
  const home = path.join(directory, "home");
  const tmp = path.join(directory, "tmp");
  const downloads = path.join(directory, "archives");
  const build = path.join(directory, "build");
  const source = path.join(directory, "source");
  const workBuild = path.join(directory, "work-build");
  const kegs = bottles.filter(({ formula }) => formula !== "gcc")
    .map(({ formula, packageVersion }) => path.join(native, "Cellar", formula, packageVersion));
  const pc = path.join(native, "pkgconfig");
  const ssl = kegs.find((keg) => keg.includes("/openssl@3/"));
  const openblas = kegs.find((keg) => keg.includes("/openblas/"));
  const include = kegs.map((keg) => path.join(keg, "include"));
  const libraries = kegs.map((keg) => path.join(keg, "lib"));
  const env = {
    ...baseEnvironment(home, tmp, sdk),
    PATH: `${path.join(native, "bin")}:${systemPath}`,
    SDKROOT: sku.path, MACOSX_DEPLOYMENT_TARGET: sku.target, CC: sku.cc, CXX: sku.cxx, LD: sku.ld,
    CPATH: include.join(":"), LIBRARY_PATH: libraries.join(":"),
    PKG_CONFIG: path.join(native, "bin/pkg-config"), PKG_CONFIG_LIBDIR: pc,
    OPENSSL_CONF: "/dev/null", OPENSSL_MODULES: path.join(ssl, "lib/ossl-modules"),
    SSL_CERT_FILE: "/etc/ssl/cert.pem",
    OWL_CFLAGS: owlCFlags, DUNE_CACHE: "disabled",
    OPAMROOT: root, OPAMSWITCH: localSwitch, OPAMCOLOR: "never", OPAMUTF8: "never",
    OPAMJOBS: jobs,
  };
  const execute = (command, args, options) => run(command, args, { cwd: checkout, env, ...options });
  const inSwitch = (args, options) => execute(opam, [...args, `--root=${root}`, `--switch=${localSwitch}`], options);
  const opamExec = (args, options) => execute(opam,
    ["exec", `--root=${root}`, `--switch=${localSwitch}`, "--set-root", "--set-switch", "--", ...args], options);
  return { directory, root, localSwitch, prefix, native, openblas, opam, sku, home, tmp,
    downloads, archives, build, source, workBuild, env, execute, inSwitch, opamExec };
}

function assertSet(expected, actual, message) {
  const wanted = [...expected].sort();
  if (JSON.stringify(wanted) !== JSON.stringify([...actual].sort())) {
    const added = actual.filter((item) => !wanted.includes(item));
    const missing = wanted.filter((item) => !actual.includes(item));
    throw new Error(`${message}. Missing: ${missing.join(", ")}. Unexpected: ${added.join(", ")}.`);
  }
}

function git(ctx, repository, ...args) {
  return ctx.execute("/usr/bin/git", ["--no-optional-locks", "-C", repository, ...args]);
}

function verifyBaseRepository(ctx, inputs) {
  const url = inputs.shared.repository;
  const directory = path.join(ctx.root, "repo/default");
  if (git(ctx, directory, "rev-parse", "HEAD") !== new URL(url).hash.slice(1) ||
      git(ctx, directory, "status", "--porcelain=v1", "--untracked-files=all"))
    throw new Error(`Wrong or modified base opam repository: ${directory}`);
  const owl = inputs.platform.opamSourceRepository.owl;
  const recipe = path.join(directory, `packages/owl/owl.${owl.version}/opam`);
  if (digest(fs.readFileSync(recipe)) !== owl.upstreamOpamSha256)
    throw new Error("Pinned base opam repository does not have the reviewed Owl recipe");
}

function verifySwitch(ctx, inputs) {
  const { shared, packagePins, overlay } = inputs;
  const { inSwitch, opamExec, prefix } = ctx;
  if (inSwitch(["var", "prefix"]) !== prefix) throw new Error("Wrong active opam prefix");
  const versions = { opam: ctx.execute(ctx.opam, ["--version"]),
    ocaml: opamExec(["ocamlc", "-version"]), dune: opamExec(["dune", "--version"]) };
  if (versions.opam !== shared.opam || versions.ocaml !== shared.compiler ||
      versions.dune !== packagePins.dune) throw new Error("Wrong opam, OCaml or Dune version");
  const installed = inSwitch(["list", "--installed", "--columns=name,version", "--color=never"]);
  checkInstalled(packagePins, installed);
  const names = installed.split("\n").filter((line) => line.trim() && !line.startsWith("#"))
    .map((line) => line.trim().split(/\s+/)[0]);
  assertSet(Object.keys(packagePins), names, "Unexpected installed packages");
  const pins = inSwitch(["pin", "list", "--short", "--safe", "--color=never"]);
  if (pins) throw new Error(`Unexpected opam source pins: ${pins}`);
  verifyBaseRepository(ctx, inputs);
  const repositories = inSwitch(["repository", "list", "--short", "--color=never"]).split(/\s+/);
  if (repositories.join(" ") !== `${shared.eioOverlay.name} ${sourceRepository.name} default`)
    throw new Error("Expected Eio, Darwin archive and base repositories in that order");
  const repositoryListing = inSwitch(["repository", "list", "--all", "--safe", "--color=never"]);
  const base = repositoryListing.split("\n").find((line) => line.trim().startsWith("default "));
  if (!base?.split(/\s+/).includes(shared.repository)) throw new Error("Wrong base opam repository revision");
  checkOverlayRepository(shared.eioOverlay.name, path.join(ctx.source, overlayRoot), repositoryListing);
  const archiveRoot = path.join(ctx.source, sourceRepository.path);
  const archiveRepository = checkOverlayRepository(sourceRepository.name, archiveRoot, repositoryListing);
  checkSourceRepository(ctx.source, inputs.platform.opamSourceRepository, shared.sourcePins, packagePins);
  const metadata = {};
  const canonical = (file) => ctx.execute(ctx.opam, ["show", "--safe", "--just-file", "--raw", "--normalise", "--sort", file]);
  for (const name of darwinEio) {
    const id = `${name}.${overlay.version}`;
    const expected = canonical(path.join(ctx.source, overlayRoot, "packages", name, id, "opam"));
    const actual = canonical(path.join(prefix, ".opam-switch", "packages", id, "opam"));
    checkOverlayMetadata(name, expected, actual);
    metadata[id] = digest(actual);
  }
  const archives = inputs.sources.packages.map(({ file, id, ...provenance }) => {
    const expected = canonical(path.join(archiveRoot, file));
    const installed = canonical(path.join(prefix, ".opam-switch", "packages", id, "opam"));
    if (expected !== installed) throw new Error(`Installed Darwin archive metadata differs: ${id}`);
    return { id, ...provenance, metadataSha256: digest(installed) };
  });
  const osDistribution = reportedOsDistribution(() => ctx.execute(ctx.opam,
    ["var", "--global", `--root=${ctx.root}`, "--safe", "--color=never"]));
  return { versions, packages: packagePins, repository: shared.repository,
    overlay: { ...overlay, metadata }, archiveRepository, archives, osDistribution };
}

async function qualifyInstall(ctx, inputs, native) {
  const { opamExec, sku, build, directory, source } = ctx;
  const probe = path.join(directory, "probe");
  fs.mkdirSync(probe, { mode: 0o700 });
  const owl = path.join(ctx.prefix, `.opam-switch/build/owl.${inputs.packagePins.owl}/_build/default/src/owl`);
  const compilerFlags = fs.readFileSync(path.join(owl, "c_flags.sexp"), "utf8").trim();
  const linkerFlags = fs.readFileSync(path.join(owl, "c_library_flags.sexp"), "utf8").trim();
  const flagList = (flags) => `(${flags.map((flag) => JSON.stringify(flag)).join(" ")})`;
  const expectedCompiler = flagList([
    ...inputs.platform.owlCFlags.split(" "), `-I${path.join(ctx.openblas, "include")}`,
  ]);
  const expectedLinker = flagList(["-lm", `-L${path.join(ctx.openblas, "lib")}`, "-lopenblas"]);
  if (compilerFlags !== expectedCompiler || linkerFlags !== expectedLinker)
    throw new Error("Installed Owl did not configure the private portable OpenBLAS closure");
  fs.copyFileSync(path.join(source, "tooling/darwin-arm64/owl_probe.ml"), path.join(probe, "owl_probe.ml"));
  opamExec(["ocamlfind", "ocamlopt", "-package", "owl", "-linkpkg", "-o", "owl_probe", "owl_probe.ml"],
    { cwd: probe, stdio: "inherit" });
  const openblas = (file) => file.startsWith(path.join(ctx.openblas, "lib") + "/");
  const binary = path.join(probe, "owl_probe");
  const nativeImages = new Set(native.images.map(({ path: file }) => path.join(ctx.native, file)));
  const allowed = (file) => file.startsWith(ctx.native + "/") && fs.existsSync(file) &&
    nativeImages.has(fs.realpathSync(file));
  const owlImage = describeImage(binary, ctx.execute, sku.target, allowed);
  const stub = path.join(ctx.prefix, "lib/stublibs/dllowl_stubs.so");
  const stubId = ctx.execute("/usr/bin/otool", ["-D", stub]).split("\n")[1]?.trim();
  const stubImage = describeImage(stub, ctx.execute, sku.target, (file) => file === stubId || allowed(file));
  if (!owlImage.dependencies.some(openblas) || !stubImage.dependencies.some(openblas))
    throw new Error("Owl probe or installed stub did not link the private OpenBLAS");
  const owlResult = opamExec([binary], { cwd: probe });
  console.log(owlResult);
  const invocation = ["dune", "build", "--root=.", "--profile=release", "-j", ctx.env.OPAMJOBS, "@install"];
  if (sku.runner) invocation.push("@check");
  opamExec(invocation, { cwd: source, env: { ...ctx.env, DUNE_BUILD_DIR: build }, stdio: "inherit" });
  const bins = path.join(build, "install/default/bin");
  const executables = [];
  for (const name of fs.readdirSync(bins).sort()) {
    executables.push(await describeInstalled(path.join(bins, name), directory, ctx.execute, sku.target, allowed));
  }
  const smoke = sku.runner ? stagedHelpPrograms.map((name) => {
    const exit = ctx.execute(path.join(bins, name), ["--help"], { cwd: ctx.tmp, returnStatus: true, timeout: 60_000 });
    if (exit !== 0) throw new Error(`Cold installed ${name} --help failed with exit ${exit}`);
    return { name, args: ["--help"], exit };
  }) : undefined;
  const resources = {};
  const collect = async (directory) => {
    for (const entry of fs.readdirSync(directory, { withFileTypes: true }).sort((a, b) => a.name.localeCompare(b.name))) {
      const file = path.join(directory, entry.name);
      if (entry.isDirectory()) await collect(file);
      else resources[path.relative(path.join(build, "install/default"), file)] = await sha256(file);
    }
  };
  for (const folder of ["doc", "lib", "share"]) {
    const base = path.join(build, "install/default", folder);
    if (fs.existsSync(base)) await collect(base);
  }
  const embeddedResources = {};
  for (const file of ["lib/authoring_sources/bundled_documents.ml", "lib/authoring_sources/bundled_grammar.ml",
    "lib/authoring_sources/bundled_implementation.ml", "lib/builtin_instructions/bundled_instructions.ml"]) {
    embeddedResources[file] = await sha256(path.join(build, "default", file));
  }
  const installedManifest = path.join(build, "default/ochat.install");
  return {
    invocation, manifestSha256: await sha256(installedManifest), executables, resources, embeddedResources,
    ...(smoke ? { smoke } : {}),
    owl: { compilerFlags, linkerFlags, image: owlImage, stub: { ...stubImage, id: stubId }, result: owlResult,
      openblas: native.versions.openblas },
  };
}

async function snapshotSource(ctx) {
  if (git(ctx, checkout, "status", "--porcelain=v1", "--untracked-files=all"))
    throw new Error("Commit local changes before qualifying an exact source snapshot");
  const revision = git(ctx, checkout, "rev-parse", "HEAD");
  const tree = git(ctx, checkout, "rev-parse", `${revision}^{tree}`);
  const archive = path.join(ctx.directory, "source.tar");
  git(ctx, checkout, "archive", "--format=tar", `--output=${archive}`, revision);
  fs.mkdirSync(ctx.source, { mode: 0o700 });
  ctx.execute("/usr/bin/tar", ["--no-same-owner", "-xf", archive, "-C", ctx.source]);
  return { revision, tree, archiveSha256: await sha256(archive), content: await fingerprintTree(ctx.source) };
}

async function create(directory, archives) {
  const inputs = readInputs();
  if (path.relative(fs.realpathSync(checkout), directory).split(path.sep)[0] !== "..")
    throw new Error("Use a new bootstrap directory outside the checkout");
  const sku = await validateHost(selectProfile(inputs.platform));
  fs.mkdirSync(directory, { mode: 0o700 });
  const ctx = context(directory, inputs, sku, archives);
  for (const child of [ctx.home, ctx.tmp, ctx.downloads, ctx.native])
    fs.mkdirSync(child, { mode: 0o700 });
  for (const child of ["bin", "Cellar", "pkgconfig"]) fs.mkdirSync(path.join(ctx.native, child));
  const source = await snapshotSource(ctx);
  for (const [file, expected] of Object.entries(inputs.identity)) {
    if (await sha256(path.join(ctx.source, file)) !== expected)
      throw new Error(`Live toolchain input differs from source snapshot: ${file}`);
  }
  checkOverlay(inputs.shared, (file) => fs.readFileSync(path.join(ctx.source, file)));
  checkSourceRepository(ctx.source, inputs.platform.opamSourceRepository, inputs.shared.sourcePins, inputs.packagePins);
  const opamArchive = path.join(ctx.downloads, inputs.platform.opam.archiveSha256);
  await acquireArchive(inputs.platform.opam, opamArchive, archives);
  fs.copyFileSync(opamArchive, ctx.opam, fs.constants.COPYFILE_EXCL);
  fs.chmodSync(ctx.opam, 0o755);
  const native = await provisionNative(inputs.platform.bottles, ctx, ctx.execute);
  native.content = await fingerprintTree(ctx.native);
  receipt(path.join(directory, "native.json"), { sku, native });
  if (ctx.execute(ctx.opam, ["--version"]) !== inputs.shared.opam) throw new Error("Unexpected opam executable version");
  for (const args of bootstrapCommands(inputs.shared, directory, ctx.source)) {
    const command = args[0] === "switch" ? [...args, "--require-checksums"] : args;
    ctx.execute(ctx.opam, command, { stdio: "inherit" });
    if (args[0] === "init") {
      verifyBaseRepository(ctx, inputs);
      ctx.execute(ctx.opam, ["option", `--root=${ctx.root}`, "--global",
        'archive-mirrors=["https://opam.ocaml.org/cache"]']);
    }
  }
  ctx.inSwitch(["repository", "add", sourceRepository.name, path.join(ctx.source, sourceRepository.path),
    "--this-switch", "--rank=2", "--yes"], { stdio: "inherit" });
  const transaction = ["install", ".", "--deps-only", "--with-test", "--locked",
    `--lock-suffix=${lockSuffix}`, "--no-depexts", "--require-checksums", "--keep-build-dir", "--yes"];
  ctx.inSwitch(transaction, { cwd: ctx.source, stdio: "inherit" });
  const ocaml = verifySwitch(ctx, inputs);
  const switchRoots = ["bin", "lib", "share"].filter((name) => fs.existsSync(path.join(ctx.prefix, name)));
  const switchContent = await fingerprintTree(ctx.prefix, switchRoots);
  receipt(path.join(directory, "dependencies.json"), { transaction, ocaml, switchRoots, switchContent });
  const install = await qualifyInstall(ctx, inputs, native);
  await verifyContent(ctx.source, source.content, "Source snapshot");
  await verifyContent(ctx.native, native.content, "Native toolchain");
  await verifyContent(ctx.prefix, switchContent, "OCaml toolchain", switchRoots);
  receipt(path.join(directory, "install.json"), { source, ...install });
  receipt(path.join(directory, "environment.json"), {
    directory, checkout, root: ctx.root, switch: ctx.localSwitch, prefix: ctx.prefix,
    source,
    inputSha256: inputs.identity, sku, opam: inputs.platform.opam.archiveSha256,
    reports: Object.fromEntries(await Promise.all(["native.json", "dependencies.json", "install.json"]
      .map(async (file) => [file, await sha256(path.join(directory, file))]))),
  });
  console.log(`Qualified Darwin development environment: ${directory}`);
}

async function verifyContent(root, expected, label, roots) {
  const actual = await fingerprintTree(root, roots);
  if (expected.sha256 !== actual.sha256) throw new Error(`${label} inventory SHA-256 mismatch: ${root}`);
}

async function exec(directory, argv) {
  const inputs = readInputs();
  const sku = await validateHost(selectProfile(inputs.platform));
  const report = json(path.join(directory, "environment.json"));
  if (report.directory !== directory || report.checkout !== checkout ||
      JSON.stringify(report.inputSha256) !== JSON.stringify(inputs.identity) ||
      JSON.stringify(report.sku) !== JSON.stringify(sku)) {
    throw new Error("Darwin environment input, SDK or location changed; create a fresh environment");
  }
  const ctx = context(directory, inputs, sku);
  if (await sha256(ctx.opam) !== inputs.platform.opam.archiveSha256)
    throw new Error("Darwin opam executable SHA-256 mismatch");
  for (const name of ["native.json", "dependencies.json", "install.json"]) {
    if (report.reports[name] !== await sha256(path.join(directory, name)))
      throw new Error(`Darwin environment report SHA-256 mismatch: ${name}`);
  }
  if (report.source.archiveSha256 !== await sha256(path.join(directory, "source.tar")))
    throw new Error("Source archive SHA-256 mismatch");
  await verifyContent(ctx.source, report.source.content, "Source snapshot");
  const { native } = json(path.join(directory, "native.json"));
  const { switchContent, switchRoots } = json(path.join(directory, "dependencies.json"));
  await verifyContent(ctx.native, native.content, "Native toolchain");
  await verifyContent(ctx.prefix, switchContent, "OCaml toolchain", switchRoots);
  verifySwitch(ctx, inputs);
  return ctx.opamExec(argv, {
    env: { ...ctx.env, DUNE_BUILD_DIR: ctx.workBuild }, stdio: "inherit", returnStatus: true,
  });
}

function resolveDirectory(input) {
  if (!input) throw new Error("Missing Darwin bootstrap directory");
  const requested = path.resolve(input);
  const resolved = path.join(fs.realpathSync(path.dirname(requested)), path.basename(requested));
  if (!/^[-/._@+a-zA-Z0-9]+$/.test(resolved))
    throw new Error("Use a bootstrap path without spaces or shell metacharacters");
  return resolved;
}

async function main() {
  const [mode, requested, ...args] = process.argv.slice(2);
  if (mode === "identity" && requested && !args.length) {
    const inputs = readInputs();
    const sku = await validateHost(selectProfile(inputs.platform));
    process.stdout.write(JSON.stringify({ checkout, directory: resolveDirectory(requested),
      sku, inputs: inputs.identity }) + "\n");
    return;
  }
  if (mode === "create" && (!args.length || (args.length === 2 && args[0] === "--archives"))) {
    return create(resolveDirectory(requested), args.length ? fs.realpathSync(args[1]) : undefined);
  }
  if (mode === "exec" && args[0] === "--" && args.length > 1)
    return exec(resolveDirectory(requested), args.slice(1));
  throw new Error("Usage: node scripts/bootstrap-darwin.mjs create NEW_DIRECTORY [--archives DIRECTORY]\n" +
    "       node scripts/bootstrap-darwin.mjs identity DIRECTORY\n" +
    "       node scripts/bootstrap-darwin.mjs exec DIRECTORY -- COMMAND [ARG ...]");
}

if (process.argv[1] === fileURLToPath(import.meta.url)) main().then((status) => {
  process.exitCode = status ?? 0;
}, (error) => {
  console.error(error.message);
  process.exitCode = 1;
});
