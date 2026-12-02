import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import { commandStatus, describeInstalled, fingerprintTree, reportedOsDistribution, trustedApplePath } from "./evidence.mjs";
import { checkPackageSearchDirectories, relocatePackageConfig, verifyArchive } from "./native.mjs";
import { checkSourceRepository, sourceRepository } from "./opam-sources.mjs";

test("Apple tool admission checks custody, executable type and alias confinement", (t) => {
  const directory = fs.realpathSync(fixture(t));
  const owner = process.getuid();
  const tools = path.join(directory, "Tools");
  fs.mkdirSync(tools, { mode: 0o755 });
  const compiler = path.join(tools, "clang");
  fs.writeFileSync(compiler, "fixture", { mode: 0o555 });
  const alias = path.join(tools, "clang++");
  fs.symlinkSync("clang", alias);
  assert.equal(trustedApplePath(directory, alias, "executable", new Set([owner])), compiler);
  assert.throws(() => trustedApplePath(directory, compiler, "executable", new Set([owner + 1])), /Untrusted owner/);
  assert.throws(() => trustedApplePath(directory, tools, "executable", new Set([owner])), /Unexpected Apple tool path object/);
  fs.chmodSync(compiler, 0o775);
  assert.throws(() => trustedApplePath(directory, alias, "executable", new Set([owner])), /Untrusted owner or permissions/);
  fs.chmodSync(compiler, 0o555);
  fs.chmodSync(tools, 0o777);
  assert.throws(() => trustedApplePath(directory, alias, "executable", new Set([owner])), /Untrusted owner or permissions/);
  fs.chmodSync(tools, 0o755);
  const staging = path.join(directory, "staging");
  fs.mkdirSync(staging);
  fs.chmodSync(staging, 0o777);
  fs.symlinkSync("../Tools/clang", path.join(staging, "intermediate"));
  fs.symlinkSync("../staging/intermediate", path.join(tools, "indirect"));
  assert.throws(() => trustedApplePath(directory, path.join(tools, "indirect"), "executable", new Set([owner])),
    /Untrusted owner or permissions/);
  fs.symlinkSync("/usr/bin/true", path.join(tools, "outside"));
  assert.throws(() => trustedApplePath(directory, path.join(tools, "outside"), "executable", new Set([owner])),
    /resolves outside/);
});

function fixture(t) {
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), "ochat-darwin-evidence-"));
  t.after(() => fs.rmSync(directory, { recursive: true }));
  return directory;
}

test("input fingerprint covers changed headers, static archives, modes and alias identity", async (t) => {
  const root = fixture(t);
  fs.mkdirSync(path.join(root, "include"));
  fs.mkdirSync(path.join(root, "lib"));
  const header = path.join(root, "include/api.h");
  const library = path.join(root, "lib/libapi.a");
  const alias = path.join(root, "lib/libcurrent.a");
  fs.writeFileSync(header, "#define ABI 1\n");
  fs.writeFileSync(library, "archive");
  fs.symlinkSync("libapi.a", alias);
  const original = await fingerprintTree(root, ["include", "lib"]);
  assert.deepEqual(original, await fingerprintTree(root, ["lib", "include"]));
  assert.deepEqual([original.files, original.links], [2, 1]);

  fs.writeFileSync(header, "#define ABI 2\n");
  assert.notEqual((await fingerprintTree(root, ["include", "lib"])).sha256, original.sha256);
  fs.writeFileSync(header, "#define ABI 1\n");
  fs.writeFileSync(library, "another");
  assert.notEqual((await fingerprintTree(root, ["include", "lib"])).sha256, original.sha256);
  fs.writeFileSync(library, "archive");
  fs.chmodSync(library, 0o700);
  assert.notEqual((await fingerprintTree(root, ["include", "lib"])).sha256, original.sha256);

  fs.unlinkSync(alias);
  fs.symlinkSync("./libapi.a", alias);
  assert.notEqual((await fingerprintTree(root, ["include", "lib"])).sha256, original.sha256);
  fs.writeFileSync(path.join(root, "outside.a"), "archive");
  fs.unlinkSync(alias);
  fs.symlinkSync("../outside.a", alias);
  await assert.rejects(fingerprintTree(root, ["include", "lib"]), /Unsealed input alias/);
});

test("installed scripts retain shebang and alias evidence without Mach-O tooling", async (t) => {
  const root = fixture(t);
  const script = path.join(root, "pretty.sh");
  const alias = path.join(root, "pretty");
  fs.writeFileSync(script, "#!/usr/bin/env bash\nprintf hello\\n\n");
  fs.chmodSync(script, 0o644);
  fs.symlinkSync("pretty.sh", alias);
  const result = await describeInstalled(alias, root, () => assert.fail("called Mach-O tool"), "14.0",
    () => false);
  assert.equal(result.kind, "script");
  assert.equal(result.interpreter, "/usr/bin/env bash");
  assert.equal(result.alias, "pretty.sh");
  assert.equal(result.mode, 0o644);
  fs.writeFileSync(script, "binary without a recognized header");
  await assert.rejects(describeInstalled(alias, root, () => assert.fail("called Mach-O tool"),
    "14.0", () => false), /Unrecognized installed bin entry/);
});

test("installed native binaries retain architecture, minimum OS and links", async (t) => {
  const root = fixture(t);
  const executable = path.join(root, "ochat");
  fs.writeFileSync(executable, Buffer.from([0xcf, 0xfa, 0xed, 0xfe]));
  const outputs = new Map([
    ["/usr/bin/lipo", "arm64"],
    ["/usr/bin/vtool", "          cmd LC_BUILD_VERSION\n        minos 14.0"],
    ["/usr/bin/otool", "ochat:\n\t/usr/lib/libSystem.B.dylib (compatibility version 1.0.0)"],
  ]);
  const image = await describeInstalled(executable, root, (command) => outputs.get(command),
    "14.0", () => false);
  assert.deepEqual([image.kind, image.arch, image.minimum, image.dependencies],
    ["mach-o", "arm64", "14.0", ["/usr/lib/libSystem.B.dylib"]]);
  outputs.set("/usr/bin/lipo", "x86_64");
  await assert.rejects(describeInstalled(executable, root, (command) => outputs.get(command),
    "14.0", () => false), /Expected native arm64/);
});

test("opam distribution readback preserves failures and represents an unset distribution", () => {
  const row = (value) => `os-distribution   ${value}       # Inferred from system\n`;
  assert.equal(reportedOsDistribution(() => row("macos")), "macos");
  assert.equal(reportedOsDistribution(() => row("")), null);
  assert.equal(reportedOsDistribution(() => "os  macos\n"), null);
  assert.throws(() => reportedOsDistribution(() => row("not a distribution")), /Unexpected os-distribution/);
  assert.throws(() => reportedOsDistribution(() => row("one") + row("two")), /Unexpected os-distribution/);
  const failure = new Error("could not read opam root");
  assert.throws(() => reportedOsDistribution(() => { throw failure; }), (error) => error === failure);
});

test("a launched command retains explicit exits and conventional signal exits", () => {
  const node = (program) => spawnSync(process.execPath, ["-e", program]);
  assert.equal(commandStatus(node("process.exit(0)")), 0);
  assert.equal(commandStatus(node("process.exit(37)")), 37);
  assert.equal(commandStatus(node("process.kill(process.pid, 'SIGTERM')")), 143);
  assert.throws(() => commandStatus({ error: new Error("could not launch") }), /could not launch/);
});

test("archive checksum rejects different bytes of the same size", async (t) => {
  const archive = path.join(fixture(t), "native.tar.gz");
  const bytes = "abc";
  fs.writeFileSync(archive, bytes);
  const input = { archiveBytes: bytes.length, archiveSha256: createHash("sha256").update(bytes).digest("hex") };
  await verifyArchive(archive, input);
  fs.writeFileSync(archive, "bbc");
  await assert.rejects(verifyArchive(archive, input), /size or SHA-256 mismatch/);
});


test("Darwin repository admits only the reviewed Git equivalents and Owl patch", (t) => {
  const temporary = fixture(t);
  const checkout = fileURLToPath(new URL("../../", import.meta.url));
  const root = path.join(temporary, sourceRepository.path);
  fs.mkdirSync(path.dirname(root), { recursive: true });
  fs.cpSync(path.join(checkout, sourceRepository.path), root, { recursive: true });
  const { sourcePins, packages } = JSON.parse(fs.readFileSync(path.join(checkout, ".github/ci-toolchain.json")));
  const { opamSourceRepository } = JSON.parse(fs.readFileSync(new URL("./inputs.json", import.meta.url)));
  const check = (pins = sourcePins, versions = packages) =>
    checkSourceRepository(temporary, opamSourceRepository, pins, versions);
  const owlPatch = "packages/owl/owl.1.2/files/darwin-private-openblas.patch";
  assert.deepEqual(check().packages.map(({ id }) => id), ["piaf.0.2.0", "textmate-language.0.4.0", "owl.1.2"]);
  assert.ok(check().files.includes(owlPatch));
  assert.throws(() => check(sourcePins, { ...packages, owl: "1.3" }), /must match the locked Owl version/);
  const patchPath = path.join(root, owlPatch);
  const patch = fs.readFileSync(patchPath);
  fs.appendFileSync(patchPath, "\n");
  assert.throws(check, /repository SHA-256 mismatch: .*darwin-private-openblas/);
  fs.writeFileSync(patchPath, patch);
  assert.throws(() => check({ ...sourcePins, piaf: "git+https://example.org/piaf.git#other" }),
    /must match the shared source pin: piaf/);

  const piaf = path.join(root, "packages/piaf/piaf.0.2.0/opam");
  const original = fs.readFileSync(piaf);
  fs.appendFileSync(piaf, "\n");
  assert.throws(check, /repository SHA-256 mismatch/);
  fs.writeFileSync(piaf, original);
  const extra = path.join(root, "packages/piaf/piaf.0.2.0/extra");
  fs.writeFileSync(extra, "");
  assert.throws(check, /Unexpected Darwin archive repository entry/);
  fs.unlinkSync(extra);
  fs.unlinkSync(piaf);
  fs.symlinkSync(path.join(checkout, sourceRepository.path, "packages/piaf/piaf.0.2.0/opam"), piaf);
  assert.throws(check, /Unexpected Darwin archive repository entry/);
});

test("package-config opt prefixes resolve to the selected keg and only sealed search directories", (t) => {
  const temporary = fixture(t);
  const native = path.join(temporary, "private native");
  const sdk = path.join(temporary, "sdk");
  const zstd = path.join(native, "Cellar/zstd/1.5.7_1");
  const include = path.join(zstd, "include");
  const lib = path.join(zstd, "lib");
  for (const directory of [include, lib, sdk]) fs.mkdirSync(directory, { recursive: true });
  const kegs = new Map([["zstd", zstd]]);
  const original = "prefix=@@HOMEBREW_PREFIX@@/opt/zstd\nLibs: -L${prefix}/lib -lzstd\n";
  assert.equal(relocatePackageConfig(original, kegs, native),
    `prefix=${zstd}\nLibs: -L\${prefix}/lib -lzstd\n`);
  assert.throws(() => relocatePackageConfig(original.replace("opt/zstd", "opt/zstd-dev"), kegs, native),
    /Unselected opt keg.*zstd-dev/);
  const escape = (directory) => directory.replaceAll(" ", "\\ ");
  const verify = (flags) => checkPackageSearchDirectories("libzstd", flags, [native, sdk]);
  assert.doesNotThrow(() => verify(`-I${escape(include)} -L${escape(lib)} -L${sdk} -lzstd`));
  assert.throws(() => verify(`-L${escape(path.join(native, "opt/zstd/lib"))}`),
    /Unapproved pkg-config search directory/);
  const escapingAlias = path.join(native, "escaping");
  fs.symlinkSync(temporary, escapingAlias);
  assert.throws(() => verify(`-L${escape(escapingAlias)}`), /Unapproved pkg-config search directory/);
});
