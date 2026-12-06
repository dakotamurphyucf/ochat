import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import test from "node:test";
import { artifactDigest, auditName, cacheKey, findProtected, handoffName, protectedProducer, saveVerifiedArchive } from "../scripts/darwin-cache.mjs";
import { darwinInputs, requireDarwin, selectDarwin } from "../scripts/darwin-policy.mjs";
import { preparedHandoff, verifyEnvironment } from "../scripts/darwin-qualification.mjs";
import { diagnosticExcerpt, formatterInputs, normalTargets, prScenarios, remainingBudget } from "../scripts/darwin-tiers.mjs";
import { discoverInventory, parseDune } from "../scripts/framework-inventory.mjs";

const revision = "a".repeat(40);
const key = cacheKey({ input: "test" });
const digest = "b".repeat(64);
const warehouse = { repository: 12, isAncestor: (value) => value === revision };
const artifact = {
  id: 34, name: key, size_in_bytes: 100, expired: false, digest: "sha256:" + digest,
  workflow_run: { id: 56, repository_id: 12, head_repository_id: 12, head_branch: "main", head_sha: revision },
};
const producer = {
  id: 56, event: "workflow_dispatch", head_branch: "main", head_sha: revision,
  repository: { id: 12 }, head_repository: { id: 12 }, status: "completed", conclusion: "success",
  path: ".github/workflows/website.yml", run_attempt: 3,
};

test("Darwin qualifies selected PRs and only opts into cold main audits", () => {
  assert.equal(selectDarwin({ event: "pull_request", framework: "true" }), "pair");
  assert.equal(selectDarwin({ event: "pull_request", framework: "false" }), "skip");
  assert.equal(selectDarwin({ event: "push", framework: "true" }), "skip");
  assert.equal(selectDarwin({ event: "schedule", framework: "true" }), "skip");
  assert.equal(selectDarwin({ event: "workflow_dispatch", framework: "true", mode: "cold" }), "skip");
  assert.equal(selectDarwin({ event: "workflow_dispatch", ref: "refs/heads/main", mode: "cold", audit: "true" }), "audit");
  assert.throws(() => selectDarwin({ event: "workflow_dispatch", ref: "refs/heads/other", mode: "cold", audit: "true" }), /requires main/);
});

test("the gate binds both results to the revision, attempt and compatible cache", () => {
  const output = { revision, attempt: "3", cache: "protected-main", key };
  const needs = {
    changes: { outputs: { darwin: "pair" } },
    "darwin-prepare": { result: "success", outputs: { ...output } },
    "darwin-qualify": { result: "success", outputs: { ...output, tiers: "pass", rejections: "pass" } },
  };
  assert.match(requireDarwin(needs, "pair", revision, "3"), /pair/);
  assert.throws(() => requireDarwin(needs, "pair", revision, "4"), /current revision and attempt/);
  needs["darwin-prepare"].outputs.cache = "same-run";
  needs["darwin-qualify"].outputs.cache = "same-run";
  assert.throws(() => requireDarwin(needs, "pair", revision, "3"), /Missing independent cold/);
  needs["darwin-prepare"].outputs.coldSmoke = "pass";
  assert.match(requireDarwin(needs, "pair", revision, "3"), /pair/);
  needs["darwin-qualify"].outputs.key = cacheKey({ input: "old" });
  assert.throws(() => requireDarwin(needs, "pair", revision, "3"), /Missing verified/);
  needs["darwin-qualify"].result = "skipped";
  assert.throws(() => requireDarwin(needs, "pair", revision, "3"), /expected success/);
  needs.changes.outputs.darwin = "audit";
  assert.throws(() => requireDarwin(needs, "audit", revision, "3"), /Missing no-cache/);
  needs["darwin-prepare"].outputs.coldAudit = "pass";
  assert.match(requireDarwin(needs, "audit", revision, "3"), /audit/);
});

test("main cache lookup admits only an exact, successful, same-repository audit of an ancestor", async () => {
  assert.ok(protectedProducer(producer, artifact, warehouse));
  for (const changed of [
    { event: "pull_request" }, { path: ".github/workflows/other.yml" }, { head_branch: "test" },
    { conclusion: "cancelled" }, { repository: { id: 11 } }, { head_sha: "c".repeat(40) },
  ]) assert.equal(protectedProducer({ ...producer, ...changed }, artifact, warehouse), false);
  assert.equal(protectedProducer(producer, artifact, { ...warehouse, isAncestor: () => false }), false);
  const expected = { id: 34, name: key, run: 56, repository: 12, protectedRevision: revision };
  assert.equal(artifactDigest(artifact, expected), digest);
  assert.throws(() => artifactDigest(artifact, { ...expected, protectedRevision: "c".repeat(40) }),
    /Protected Darwin artifact revision or branch changed/);
  for (const changed of [{ expired: true }, { size_in_bytes: 0 }, { digest: "no" }])
    assert.throws(() => artifactDigest({ ...artifact, ...changed }, { id: 34, name: key, run: 56, repository: 12 }));

  const current = { ...artifact, name: auditName(key, 3) };
  const get = (objects, runs = [producer]) => async (route) => {
    if (route.startsWith("workflows/")) return Response.json({ workflow_runs: runs });
    assert.equal(route, `runs/56/artifacts?name=${current.name}&per_page=2`);
    return Response.json({ artifacts: objects });
  };
  assert.deepEqual(await findProtected(key, warehouse, get([current]), warehouse.isAncestor), {
    artifact: { id: 34, digest, run: 56, attempt: 3, revision },
  });
  assert.deepEqual(await findProtected(key, warehouse, get([]), warehouse.isAncestor),
    { reason: "no-exact-key-seed" });
  assert.deepEqual(await findProtected(key, warehouse, get([{ ...current, expired: true }]), warehouse.isAncestor),
    { reason: "exact-key-seed-expired" });
  assert.deepEqual(await findProtected(key, warehouse, get([current]), () => false),
    { reason: "no-exact-key-seed" });
  const old = { ...current, name: auditName(key, 2) };
  assert.deepEqual(await findProtected(key, warehouse, get([old]), warehouse.isAncestor),
    { reason: "exact-key-seed-ineligible" });
  assert.deepEqual(await findProtected(key, warehouse, get([current, current]), warehouse.isAncestor),
    { reason: "exact-key-seed-ineligible" });
  assert.notEqual(auditName(key, 2), auditName(key, 3));
});

test("a fork PR cold fallback admits only its own repository, run, attempt and digest", async () => {
  const fork = 89;
  const name = handoffName("3");
  const handoff = { ...artifact, name, workflow_run: { ...artifact.workflow_run, head_repository_id: fork } };
  const expected = { id: 34, name, run: 56, repository: 12, headRepository: fork, expectedDigest: digest };
  assert.equal(artifactDigest(handoff, expected), digest);
  assert.equal(artifactDigest(artifact, { ...expected, name: key, headRepository: 12 }), digest);
  for (const changed of [
    { repository: fork }, { headRepository: 12 }, { headRepository: 0 },
    { run: 57 }, { name: handoffName("2") }, { id: 35 }, { expectedDigest: "c".repeat(64) },
  ]) assert.throws(() => artifactDigest(handoff, { ...expected, ...changed }));
  assert.throws(() => handoffName(""), /Invalid Darwin handoff attempt/);
  const get = async (route) => route.startsWith("workflows/")
    ? Response.json({ workflow_runs: [producer] })
    : Response.json({ artifacts: [{ ...handoff, name: auditName(key, 3) }] });
  assert.deepEqual(await findProtected(key, warehouse, get, warehouse.isAncestor), { reason: "exact-key-seed-ineligible" });
});

test("identity keys are canonical and a restored report depends on literal host, path, inputs and source", () => {
  const identity = { directory: "/absolute", checkout: "/src", inputs: { lock: "a", native: "b" },
    sku: { sdk: "15.5", fingerprint: "a", architecture: "arm64" } };
  assert.equal(cacheKey(identity), cacheKey({ ...identity, inputs: { native: "b", lock: "a" } }));
  const source = { revision, tree: "c".repeat(40) };
  const report = { directory: identity.directory, checkout: identity.checkout, sku: identity.sku,
    inputSha256: identity.inputs, source };
  verifyEnvironment(report, identity, source);
  for (const changed of [
    { directory: "/different" }, { checkout: "/different" },
    { sku: { ...identity.sku, fingerprint: "b" } },
    { sku: { ...identity.sku, architecture: "x64" } },
    { inputSha256: { ...identity.inputs, native: "altered" } },
    { source: { ...source, revision: "d".repeat(40) } },
    { source: { ...source, tree: "d".repeat(40) } },
  ]) assert.throws(() => verifyEnvironment({ ...report, ...changed }, identity, source), /does not match/);
});

test("both Darwin consumers bind the authenticated artifact to the current prepared handoff", () => {
  const head = { revision: "c".repeat(40), tree: "d".repeat(40), attempt: "3" };
  const context = { repository: 12, run: 56 };
  const sameRun = {
    CI_DARWIN_CACHE: "same-run", CI_DARWIN_KEY: key, CI_DARWIN_REVISION: head.revision,
    CI_DARWIN_ATTEMPT: head.attempt, CI_DARWIN_ARTIFACT: "34", CI_DARWIN_PRODUCER_RUN: "56",
    CI_DARWIN_DIGEST: digest, CI_HEAD_REPOSITORY_ID: "89",
  };
  const selected = preparedHandoff(head, key, context, sameRun);
  assert.deepEqual(selected.source, head);
  assert.equal(artifactDigest({ ...artifact, name: handoffName("3"),
    workflow_run: { ...artifact.workflow_run, head_repository_id: 89 } }, selected.metadata), digest);
  for (const changes of [
    { CI_DARWIN_REVISION: revision }, { CI_DARWIN_ATTEMPT: "2" }, { CI_DARWIN_PRODUCER_RUN: "57" },
    { CI_HEAD_REPOSITORY_ID: "" }, { CI_DARWIN_ARTIFACT: "" }, { CI_DARWIN_DIGEST: "" },
    { CI_DARWIN_CACHE: "cold" }, { CI_DARWIN_KEY: cacheKey({ input: "different SDK" }) },
  ]) assert.throws(() => preparedHandoff(head, key, context, { ...sameRun, ...changes }), /incompatible/);
  const protectedMain = preparedHandoff(head, key, { ...context, run: 57 }, {
    ...sameRun, CI_DARWIN_CACHE: "protected-main",
    CI_DARWIN_PRODUCER_REVISION: revision, CI_DARWIN_PRODUCER_ATTEMPT: "2",
  });
  assert.deepEqual(protectedMain.source, { revision });
  assert.equal(artifactDigest({ ...artifact, name: auditName(key, "2") }, protectedMain.metadata), digest);
});

function fixture(t) {
  const owned = fs.mkdtempSync(path.join(os.tmpdir(), "ochat-darwin-ci-test-"));
  t.after(() => fs.rmSync(owned, { recursive: true, force: true }));
  return owned;
}

test("transport requires the independently authenticated byte hash", async (t) => {
  const root = fixture(t);
  const expected = createHash("sha256").update("same length").digest("hex");
  await saveVerifiedArchive(new Response("same length"), expected, path.join(root, "positive"));
  await assert.rejects(saveVerifiedArchive(new Response("same lenght"), expected,
    path.join(root, "tampered")), /SHA-256 mismatch/);
});

test("archive round trip keeps modes and internal aliases and omits scratch state", (t) => {
  const root = fixture(t);
  const payload = path.join(root, "darwin-environment.tar.gz");
  const zip = path.join(root, "artifact.zip");
  const source = path.join(root, "source");
  const target = path.join(root, "restored");
  const tool = "tooling/darwin-arm64/cache-archive.py";
  const state = "switch/_opam/.opam-switch";
  for (const dir of ["native", "root/opam-init", "root/repo", "source", "switch/_opam/bin",
    "switch/_opam/lib", "switch/_opam/share", ...["config", "install", "packages"].map((name) => `${state}/${name}`),
    "build", "tmp"]) fs.mkdirSync(path.join(source, dir), { recursive: true });
  for (const name of ["environment.json", "dependencies.json", "native.json", "install.json",
    "root/config", "source.tar", "build/omit", ...["environment", "switch-config", "switch-state"]
      .map((name) => `${state}/${name}`)])
    fs.writeFileSync(path.join(source, name), "receipt");
  const file = path.join(source, "switch/_opam/bin/compiler");
  fs.writeFileSync(file, "compiler");
  fs.chmodSync(file, 0o555);
  fs.symlinkSync("compiler", path.join(source, "switch/_opam/bin/ocamlc"));
  const library = `switch/_opam/lib/${"nested".repeat(12)}/${"library".repeat(10)}`;
  // Cross a copy chunk and put the two tar end blocks in separate records.
  const libraryBytes = Buffer.alloc(1024 ** 2 + 17 * 512 + 3, "library");
  fs.mkdirSync(path.dirname(path.join(source, library)), { recursive: true });
  fs.writeFileSync(path.join(source, library), libraryBytes);
  execFileSync("python3", [tool, "pack", source, payload]);
  execFileSync("python3", ["-m", "zipfile", "-c", zip, payload]);
  execFileSync("python3", [tool, "hydrate", zip, target]);
  assert.equal(fs.readlinkSync(path.join(target, "switch/_opam/bin/ocamlc")), "compiler");
  assert.equal(fs.statSync(path.join(target, "switch/_opam/bin/compiler")).mode & 0o777, 0o555);
  assert.equal(fs.readFileSync(path.join(target, library)).equals(libraryBytes), true);
  assert.equal(fs.existsSync(path.join(target, "build")), false);
  // Invalid blobs are authenticated in the transport tests. This separately
  // exercises the extraction boundary before the canonical directory exists.
  for (const name of ["../escape", "/absolute", "source/../../escape", "native/escape"]) {
    const bad = path.join(root, "bad.zip");
    execFileSync("python3", ["-c", [
      "import io, sys, tarfile, zipfile",
      "with tarfile.open(sys.argv[1], 'w:gz') as tar:",
      "    info = tarfile.TarInfo(sys.argv[3])",
      "    if sys.argv[3] == 'native/escape':",
      "        info.type, info.linkname = tarfile.SYMTYPE, '../../escape'",
      "    tar.addfile(info, io.BytesIO(b''))",
      "with zipfile.ZipFile(sys.argv[2], 'w') as zipped:",
      "    zipped.write(sys.argv[1], 'darwin-environment.tar.gz')",
    ].join("\n"), payload, bad, name]);
    const rejected = path.join(root, "rejected");
    const result = spawnSync("python3", [tool, "hydrate", bad, rejected]);
    assert.notEqual(result.status, 0);
    assert.match(String(result.stderr), /Invalid cache archive path|Cache alias leaves/);
    assert.equal(fs.existsSync(rejected), false);
  }
});

test("archive rejects oversized raw metadata, sparse entries and incorrect root types", (t) => {
  const root = fixture(t);
  const tool = "tooling/darwin-arm64/cache-archive.py";
  const generate = [
    "import gzip, struct, sys, tarfile, zipfile",
    "zip_path, mode = sys.argv[1:]",
    "if mode == 'zip-directory':",
    "    with open(zip_path, 'wb') as output:",
    "        output.write(struct.pack('<4s4H2LH', b'PK\\x05\\x06', 0, 0, 1, 1, 2**31, 0, 0))",
    "else:",
    "    info = tarfile.TarInfo('source.tar')",
    "    if mode == 'pax': info.type, info.size = tarfile.XHDTYPE, 2**31",
    "    if mode == 'sparse': info.type = tarfile.GNUTYPE_SPARSE",
    "    if mode == 'regular': info.size = 2**31",
    "    if mode == 'type': info.type = tarfile.DIRTYPE",
    "    with zipfile.ZipFile(zip_path, 'w') as zipped:",
    "        entry = zipfile.ZipInfo('darwin-environment.tar.gz')",
    "        if mode == 'zip-link': entry.external_attr = 0o120777 << 16",
    "        zipped.writestr(entry, gzip.compress(info.tobuf() + bytes(1024)))",
  ].join("\n");
  for (const [kind, error] of [
    ["zip-directory", /Unexpected cache ZIP directory/], ["zip-link", /Unexpected cache ZIP payload/],
    ["pax", /sparse or special entry/],
    ["sparse", /sparse or special entry/], ["regular", /cache entry size/], ["type", /Unexpected cache entry/],
  ]) {
    const bad = path.join(root, `${kind}.zip`);
    execFileSync("python3", ["-c", generate, bad, kind]);
    const rejected = path.join(root, "rejected");
    const result = spawnSync("python3", [tool, "hydrate", bad, rejected], { timeout: 5000 });
    assert.notEqual(result.status, 0);
    assert.match(String(result.stderr), error);
    assert.equal(fs.existsSync(rejected), false);
  }
});

test("diagnostics emit bounded allowlisted details and all stages share a deadline", () => {
  assert.equal(remainingBudget(50000, 10000, 45000), 5000);
  assert.equal(remainingBudget(50000, 10000, 20000), 10000);
  assert.throws(() => remainingBudget(50000, 10000, 50000), /budget exhausted/);
  assert.deepEqual(diagnosticExcerpt([
    'File "test/orchestrator/entry.ml", line 12, characters 3-7:',
    'File "/Users/runner/private.key", line 1:',
    "docker Authorization: Bearer secret",
    "Error: failed with https://u:secret@example.invalid/private",
    "Error: Unbound module Example",
    "[ERROR] The compilation of eio.1.3 failed at run SECRET=prefix",
  ].join("\n")), ['File "test/orchestrator/entry.ml", line 12, characters 3-7:',
    "Dune or compiler reported an error", "Unbound module Example", "Compilation of eio.1.3 failed"]);
});

test("Darwin scope keeps tooling on the gate and excludes only established Linux and prose inputs", () => {
  const select = (report, framework = "true") => selectDarwin({
    event: "pull_request", framework, inputs: darwinInputs(report),
  });
  assert.equal(select({ paths: ["ochat.opam.locked", "docs-src/readme.md"],
    documentationPaths: ["docs-src/readme.md"] }), "skip");
  assert.equal(select({ paths: ["website/.nvmrc"] }, "false"), "pair");
  assert.equal(select({ paths: ["ochat.opam.locked", "unknown/path"] }), "pair");
  assert.equal(select({ paths: ["ochat.opam.locked"], fallback: "Cannot read base" }), "pair");
});

test("formatter provisioning is selected only for source and formatter inputs on PRs", () => {
  assert.equal(formatterInputs(["docs/release.md", "scripts/bootstrap-darwin.mjs", "lib/dune"]), false);
  for (const file of ["lib/model.ml", "lib/interface.mli", ".ocamlformat", "lib/.ocamlformat-ignore",
    ".github/ci-toolchain.json", ".github/scripts/darwin-tiers.mjs", "tooling/formatter/formatter.opam",
    "scripts/check-ocamlformat.py"]) assert.ok(formatterInputs([file]), file);
});

test("each real normal target belongs to exactly one native or normal invocation", () => {
  const aliases = discoverInventory().map(({ alias }) => alias);
  const plan = normalTargets(aliases);
  assert.deepEqual(plan.map(({ alias }) => alias), aliases);
  assert.equal(plan.filter(({ tier }) => tier === "native").length, 5);
  assert.ok(plan.every((entry) => entry.result === "not-run"));
  assert.throws(() => normalTargets([...aliases, aliases[0]]), /Normal inventory/);
});

test("deterministic E2E inventory follows the nested PR aliases and names explicit cases", () => {
  const cases = prScenarios(parseDune(fs.readFileSync("test/agent_server_e2e/dune", "utf8")));
  assert.ok(cases.some(({ alias }) => alias === "agent-e2e-developer-trace-client"));
  assert.ok(cases.some(({ scenario, subcase }) => scenario === "harness-isolation" && subcase === "artifact.redaction"));
  assert.ok(cases.every(({ scenario }) => !["live-openai", "soak", "load"].includes(scenario)));
});
