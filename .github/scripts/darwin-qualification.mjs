import { execFileSync, spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import {
  artifactDigest, auditName, cacheKey, downloadArchive, findProtected, handoffName, request,
} from "./darwin-cache.mjs";
import { darwinInputs, selectDarwin } from "./darwin-policy.mjs";
import { failureDiagnostics, remainingBudget } from "./darwin-tiers.mjs";
import { stagedHelpPrograms } from "../../tooling/darwin-arm64/evidence.mjs";
import { sha256 } from "../../tooling/darwin-arm64/native.mjs";

const working = "/private/tmp/ochat-darwin-ci-v1";
const directory = path.join(working, "bootstrap");
const bootstrap = "scripts/bootstrap-darwin.mjs";
const archiveTool = "tooling/darwin-arm64/cache-archive.py";
const evidence = path.resolve(".ci-evidence/darwin");
const started = Date.now();
let deadline;
const timeLeft = () => remainingBudget(deadline, Number.MAX_SAFE_INTEGER);

const read = (file) => JSON.parse(fs.readFileSync(file));
const git = (...args) => execFileSync("/usr/bin/git", ["--no-optional-locks", ...args],
  { encoding: "utf8", timeout: timeLeft() }).trim();
const node = (args, capture = false) => execFileSync(process.execPath, args, {
  encoding: "utf8", timeout: timeLeft(), stdio: capture ? ["ignore", "pipe", "inherit"] : "inherit",
});
const writeOutputs = (outputs) => {
  for (const [name, value] of Object.entries(outputs)) {
    if (typeof value !== "string" || !/^[a-zA-Z0-9._-]+$/.test(value))
      throw new Error("Invalid Darwin workflow output");
    fs.appendFileSync(process.env.GITHUB_OUTPUT, `${name}=${value}\n`);
  }
};
const report = (name, value) =>
  fs.writeFileSync(path.join(evidence, name + ".json"), JSON.stringify(value, null, 2) + "\n");

function candidate() {
  const revision = git("rev-parse", "HEAD");
  if (revision !== process.env.CI_HEAD_SHA ||
      git("status", "--porcelain=v1", "--untracked-files=all"))
    throw new Error("Darwin qualification needs a clean checkout of the selected revision");
  return { revision, tree: git("rev-parse", "HEAD^{tree}"), attempt: process.env.GITHUB_RUN_ATTEMPT };
}

async function identify() {
  if (fs.realpathSync("/tmp") !== "/private/tmp")
    throw new Error("Unexpected Darwin runner temporary directory");
  fs.mkdirSync(working, { mode: 0o700 });
  fs.mkdirSync(evidence, { recursive: true, mode: 0o700 });
  const identity = JSON.parse(node([bootstrap, "identity", directory], true));
  execFileSync("/usr/bin/sandbox-exec", ["-p", "(version 1) (allow default)", "/usr/bin/true"],
    { stdio: "ignore", timeout: Math.min(10_000, timeLeft()) });
  const archive = await sha256(archiveTool);
  return { identity, key: cacheKey({ ...identity, archive }) };
}

export function verifyEnvironment(receipt, identity, source) {
  if (receipt.directory !== identity.directory || receipt.checkout !== identity.checkout ||
      JSON.stringify(receipt.sku) !== JSON.stringify(identity.sku) ||
      JSON.stringify(receipt.inputSha256) !== JSON.stringify(identity.inputs) ||
      receipt.source?.revision !== source.revision || (source.tree && receipt.source.tree !== source.tree))
    throw new Error("Darwin cache receipt does not match the actual host, path, inputs or producer");
}

function verifyRejections(receipt, identity, source) {
  const checks = {
    "path": { ...receipt, directory: receipt.directory + ".other" },
    "sdk": { ...receipt, sku: { ...receipt.sku, version: "other" } },
    "architecture": { ...receipt, sku: { ...receipt.sku, arch: "x64" } },
    "lock": { ...receipt, inputSha256: { ...receipt.inputSha256, "ochat.opam.darwin-arm64.locked": "other" } },
    "producer": { ...receipt, source: { ...receipt.source, revision: "other" } },
  };
  return Object.entries(checks).map(([name, altered]) => {
    try { verifyEnvironment(altered, identity, source); }
    catch { return { name, result: "rejected" }; }
    throw new Error(`Darwin cache accepted changed ${name}`);
  });
}

function archive(args) {
  execFileSync("/usr/bin/python3", [archiveTool, ...args], { stdio: "inherit", timeout: timeLeft() });
}

function runTests(identity, selection, candidate, key) {
  const gitRoot = path.join(working, "git");
  fs.mkdirSync(gitRoot, { mode: 0o700 });
  const logfile = path.join(working, "git-provision.log");
  const stderr = fs.openSync(logfile, "wx", 0o600);
  let fixture;
  const began = Date.now();
  try {
    fixture = execFileSync("/bin/bash",
      [".github/scripts/provision-git-host-darwin.sh", gitRoot, identity.sku.developer],
      { encoding: "utf8", timeout: timeLeft(), stdio: ["ignore", "pipe", stderr] }).trim();
  } catch (error) {
    report("git-failure", { exit: error.status, signal: error.signal, error: error.code,
      diagnostics: failureDiagnostics(logfile) });
    throw new Error("Could not provision the sealed Darwin Git fixture");
  } finally {
    fs.closeSync(stderr);
  }
  const receipt = path.dirname(fixture);
  if (!fixture.startsWith(gitRoot + "/") || fs.readlinkSync(path.join(fixture, "git-upload-pack")) !== "git")
    throw new Error("Darwin Git fixture custody or upload-pack alias is invalid");
  execFileSync("/usr/bin/shasum", ["-a", "256", "-c", "SHA256SUMS"], { cwd: receipt, stdio: "inherit", timeout: timeLeft() });
  report("git", {
    sha256sums: fs.readFileSync(path.join(receipt, "SHA256SUMS"), "utf8").trim().split("\n"),
    nativeVersion: "2.56.0", uploadPack: "git", selectedSdk: identity.sku.version,
    seconds: Math.round((Date.now() - began) / 1000),
  });
  node([bootstrap, "exec", directory, "--", "/usr/bin/env",
    `OCHAT_TEST_GIT_2_56_DIRECTORY=${fixture}`, process.execPath, ".github/scripts/darwin-tiers.mjs",
    evidence, selection, candidate.revision, key, process.env.CI_BASE_SHA, String(deadline)]);
}

function githubContext() {
  const repository = Number(process.env.GITHUB_REPOSITORY_ID);
  const run = Number(process.env.GITHUB_RUN_ID);
  if (![repository, run].every((value) => Number.isSafeInteger(value) && value > 0))
    throw new Error("Invalid GitHub Actions repository or run identity");
  const get = (route) => request(process.env.GITHUB_REPOSITORY, route,
    process.env.DARWIN_ACTIONS_TOKEN, Math.min(15_000, timeLeft()));
  return { repository, run, get };
}

function assertCommit(sha) {
  if (!/^[a-f0-9]{40}$/.test(sha ?? "")) throw new Error("Invalid GitHub base revision");
  return sha;
}

async function prepare(selection) {
  const head = candidate();
  const { identity, key } = await identify();
  report("host", { candidate: head, key, sku: identity.sku });
  let miss = null;
  if (selection === "pair") {
    const { repository, get } = githubContext();
    const base = assertCommit(process.env.CI_BASE_SHA);
    const { artifact: cached, reason } = await findProtected(key, { repository }, get, (revision) => {
      try { git("merge-base", "--is-ancestor", revision, base); return true; }
      catch { return false; }
    });
    if (cached) {
      report("prepare", { candidate: head, key, cache: "protected-main", artifact: cached });
      writeOutputs({ ...head, key, cache: "protected-main", artifactId: String(cached.id),
        digest: cached.digest, producerRun: String(cached.run), producerRevision: cached.revision,
        producerAttempt: String(cached.attempt) });
      return;
    }
    miss = reason;
    report("prepare", { candidate: head, key, cache: "none", miss });
    console.log(`Darwin cache miss for ${key} (${miss}). Creating from checked inputs.`);
  }

  const coldLog = path.join(working, "cold.log");
  const output = fs.openSync(coldLog, "wx", 0o600);
  let cold;
  try {
    cold = spawnSync(process.execPath, [bootstrap, "create", directory], {
      stdio: ["ignore", output, output], timeout: timeLeft(),
    });
  } finally {
    fs.closeSync(output);
  }
  if (cold.status !== 0 || cold.error) {
    report("cold-failure", { candidate: head, key, exit: cold.status, signal: cold.signal,
      error: cold.error?.code, diagnostics: failureDiagnostics(coldLog) });
    throw new Error("Cold Darwin bootstrap or staged qualification failed");
  }
  const receipt = read(path.join(directory, "environment.json"));
  verifyEnvironment(receipt, identity, head);
  const install = read(path.join(directory, "install.json"));
  if (!["@check", "@install"].every((target) => install.invocation?.includes(target)) ||
      !stagedHelpPrograms.every((name) => install.smoke?.some((result) => result.name === name && result.exit === 0)))
    throw new Error("Cold Darwin receipt misses a staged check or executable smoke result");
  const dependencies = read(path.join(directory, "dependencies.json"));
  report("cold", { candidate: head, key, cache: "none", source: receipt.source,
    compiled: { versions: dependencies.ocaml.versions, packages: Object.keys(dependencies.ocaml.packages).length },
    install: { invocation: install.invocation, staging: install.executables, resources: install.embeddedResources,
      smoke: install.smoke, owl: install.owl.result },
    seconds: Math.round((Date.now() - started) / 1000), miss });
  if (selection === "audit") runTests(identity, "audit", head, key);
  candidate();

  const payload = path.join(working, "darwin-environment.tar.gz");
  archive(["pack", directory, payload]);
  writeOutputs({ ...head, key, cache: "same-run", coldSmoke: "pass",
    artifactName: selection === "audit" ? auditName(key, head.attempt) : handoffName(head.attempt),
    ...(selection === "pair" ? { producerRun: String(githubContext().run) } : {}),
    ...(selection === "audit" ? { coldAudit: "pass" } : {}),
  });
}

export function preparedHandoff(head, key, { repository, run }, env) {
  const cache = env.CI_DARWIN_CACHE;
  const sameRun = cache === "same-run";
  const artifact = Number(env.CI_DARWIN_ARTIFACT);
  const producer = Number(env.CI_DARWIN_PRODUCER_RUN);
  const producerAttempt = sameRun ? head.attempt : env.CI_DARWIN_PRODUCER_ATTEMPT;
  // Only this attempt's cold build can have a fork as its head repository.
  // A protected-main producer always has the workflow repository as its head.
  const headRepository = sameRun ? Number(env.CI_HEAD_REPOSITORY_ID) : repository;
  if ((!sameRun && cache !== "protected-main") || key !== env.CI_DARWIN_KEY ||
      env.CI_DARWIN_REVISION !== head.revision || env.CI_DARWIN_ATTEMPT !== head.attempt ||
      !/^[a-f0-9]{64}$/.test(env.CI_DARWIN_DIGEST ?? "") || (sameRun && producer !== run) ||
      ![artifact, producer, headRepository].every((value) => Number.isSafeInteger(value) && value > 0))
    throw new Error("Darwin warm VM has incompatible identity or artifact handoff");
  const name = sameRun ? handoffName(producerAttempt) : auditName(key, producerAttempt);
  const source = sameRun ? head : { revision: assertCommit(env.CI_DARWIN_PRODUCER_REVISION) };
  return { cache, artifact, producer, producerAttempt, source, metadata: {
    id: artifact, name, run: producer, repository, headRepository,
    expectedDigest: env.CI_DARWIN_DIGEST,
    protectedRevision: sameRun ? undefined : source.revision,
  } };
}

async function restorePrepared() {
  const head = candidate();
  const { identity, key } = await identify();
  report("host", { candidate: head, key, sku: identity.sku });
  const context = githubContext();
  const { get } = context;
  const { cache, artifact, producer, producerAttempt, source, metadata: expected } =
    preparedHandoff(head, key, context, process.env);
  const metadata = await get(`artifacts/${artifact}`);
  if (metadata.status !== 200) throw new Error("Selected Darwin artifact expired or disappeared");
  const digest = artifactDigest(await metadata.json(), expected);
  const downloaded = path.join(working, "authenticated.zip");
  const transferStarted = Date.now();
  await downloadArchive(get, artifact, digest, downloaded, () => Math.min(10 * 60_000, timeLeft()));
  const transferred = fs.statSync(downloaded).size;
  archive(["hydrate", downloaded, directory]);
  fs.unlinkSync(downloaded);

  const receipt = read(path.join(directory, "environment.json"));
  verifyEnvironment(receipt, identity, source);
  if (fs.existsSync(path.join(directory, "work-build"))) throw new Error("Warm Dune build directory is not fresh");
  const evidence = { candidate: head, key, cache, artifact, producer, producerAttempt,
    digest, restoredSource: source,
    transfer: { bytes: transferred, seconds: Math.round((Date.now() - transferStarted) / 1000) } };
  return { identity, head, key, cache, source, receipt, evidence };
}

async function restore() {
  const { key, cache, evidence } = await restorePrepared();
  report("desktop-restore", evidence);
  candidate();
  writeOutputs({ key, cache, artifactId: String(evidence.artifact), digest: evidence.digest });
}

async function warm() {
  const { identity, head, key, cache, source, receipt, evidence } = await restorePrepared();
  const rejected = verifyRejections(receipt, identity, source);
  const nativeReceipt = path.join(directory, "native.json");
  const original = fs.readFileSync(nativeReceipt);
  const changed = Buffer.from(original);
  changed[0] ^= 1;
  try {
    fs.writeFileSync(nativeReceipt, changed);
    const result = spawnSync(process.execPath, [bootstrap, "exec", directory, "--", "/usr/bin/true"],
      { encoding: "utf8", timeout: Math.min(180_000, timeLeft()) });
    if (result.status !== 1 || !result.stderr.includes("Darwin environment report SHA-256 mismatch: native.json"))
      throw new Error("The restored environment did not reject its altered native receipt");
    rejected.push({ name: "native-receipt-bytes", result: "rejected" });
  } finally {
    fs.writeFileSync(nativeReceipt, original);
  }
  report("warm", { ...evidence, rejected });
  runTests(identity, cache, head, key);
  candidate();
  writeOutputs({ ...head, key, cache, tiers: "pass", rejections: "pass" });
}

async function main() {
  process.umask(0o077);
  const mode = process.argv[2];
  const audit = process.env.CI_DARWIN_SELECTION === "audit";
  const budgetMinutes = mode === "warm" ? 165 : audit ? 210 : 125;
  deadline = started + budgetMinutes * 60_000;
  if (mode === "select") {
    const inputs = darwinInputs(read(".ci-evidence/selection.json"));
    writeOutputs({ inputs, selection: selectDarwin({ inputs, event: process.env.GITHUB_EVENT_NAME, ref: process.env.GITHUB_REF,
      framework: process.env.CI_FRAMEWORK, mode: process.env.CI_MODE, audit: process.env.CI_DARWIN_AUDIT }) });
    return;
  }

  let completed = false;
  try {
    if (mode === "warm") await warm();
    else if (mode === "restore") await restore();
    else if (mode === "prepare" && ["pair", "audit"].includes(process.env.CI_DARWIN_SELECTION))
      await prepare(process.env.CI_DARWIN_SELECTION);
    else throw new Error("Invalid Darwin CI phase");
    completed = true;
  } finally {
    if (fs.existsSync(evidence)) {
      const disk = fs.statfsSync(working);
      report("budget", { mode, limitSeconds: budgetMinutes * 60,
        elapsedSeconds: Math.round((Date.now() - started) / 1000),
        availableBytes: disk.bavail * disk.bsize, completed });
    }
  }
}

if (process.argv[1] && path.resolve(process.argv[1]) === new URL(import.meta.url).pathname)
  await main();
