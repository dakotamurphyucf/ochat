import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import test from "node:test";
import { artifactDigest, cacheKey, findProtected, handoffName, protectedProducer, saveVerifiedArchive } from "../scripts/darwin-cache.mjs";
import { requireDarwin, selectDarwin } from "../scripts/darwin-policy.mjs";
import { verifyEnvironment } from "../scripts/darwin-qualification.mjs";
import { prScenarios } from "../scripts/darwin-tiers.mjs";
import { parseDune } from "../scripts/framework-inventory.mjs";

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
  path: ".github/workflows/website.yml",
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
  assert.equal(artifactDigest(artifact, { id: 34, name: key, run: 56, repository: 12 }), digest);
  for (const changed of [{ expired: true }, { size_in_bytes: 0 }, { digest: "no" }])
    assert.throws(() => artifactDigest({ ...artifact, ...changed }, { id: 34, name: key, run: 56, repository: 12 }));

  const get = (objects) => async (route) => Response.json(route.startsWith("artifacts") ? { artifacts: objects } : producer);
  assert.deepEqual(await findProtected(key, warehouse, get([artifact]), warehouse.isAncestor), {
    artifact: { id: 34, digest, run: 56, revision },
  });
  assert.deepEqual(await findProtected(key, warehouse, get([]), warehouse.isAncestor),
    { reason: "no-exact-key-seed" });
  assert.deepEqual(await findProtected(key, warehouse, get([{ ...artifact, expired: true }]), warehouse.isAncestor),
    { reason: "exact-key-seed-expired" });
  assert.deepEqual(await findProtected(key, warehouse, get([artifact]), () => false),
    { reason: "exact-key-seed-ineligible" });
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
  const get = async () => Response.json({ artifacts: [{ ...handoff, name: key }] });
  assert.deepEqual(await findProtected(key, warehouse, get, warehouse.isAncestor), { reason: "no-exact-key-seed" });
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
  for (const dir of ["native", "root", "source", "switch/_opam/bin", "build", "tmp"])
    fs.mkdirSync(path.join(source, dir), { recursive: true });
  for (const name of ["environment.json", "dependencies.json", "native.json", "install.json", "root/config", "source.tar", "build/omit"])
    fs.writeFileSync(path.join(source, name), "receipt");
  const file = path.join(source, "switch/_opam/bin/compiler");
  fs.writeFileSync(file, "compiler");
  fs.chmodSync(file, 0o555);
  fs.symlinkSync("compiler", path.join(source, "switch/_opam/bin/ocamlc"));
  execFileSync("python3", [tool, "pack", source, payload]);
  execFileSync("python3", ["-m", "zipfile", "-c", zip, payload]);
  execFileSync("python3", [tool, "hydrate", zip, target]);
  assert.equal(fs.readlinkSync(path.join(target, "switch/_opam/bin/ocamlc")), "compiler");
  assert.equal(fs.statSync(path.join(target, "switch/_opam/bin/compiler")).mode & 0o777, 0o555);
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

test("deterministic E2E inventory follows the nested PR aliases and names explicit cases", () => {
  const cases = prScenarios(parseDune(fs.readFileSync("test/agent_server_e2e/dune", "utf8")));
  assert.ok(cases.some(({ alias }) => alias === "agent-e2e-developer-trace-client"));
  assert.ok(cases.some(({ scenario, subcase }) => scenario === "harness-isolation" && subcase === "artifact.redaction"));
  assert.ok(cases.every(({ scenario }) => !["live-openai", "soak", "load"].includes(scenario)));
});
