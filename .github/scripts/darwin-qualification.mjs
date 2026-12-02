import { execFileSync, spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import {
  artifactDigest, cacheKey, downloadArchive, findProtected, handoffName, request,
} from "./darwin-cache.mjs";
import { selectDarwin } from "./darwin-policy.mjs";
import { sha256 } from "../../tooling/darwin-arm64/native.mjs";

const working = "/private/tmp/ochat-darwin-ci-v1";
const directory = path.join(working, "bootstrap");
const bootstrap = "scripts/bootstrap-darwin.mjs";
const archiveTool = "tooling/darwin-arm64/cache-archive.py";
const evidence = path.resolve(".ci-evidence/darwin");

const read = (file) => JSON.parse(fs.readFileSync(file));
const git = (...args) => execFileSync("/usr/bin/git", ["--no-optional-locks", ...args],
  { encoding: "utf8" }).trim();
const node = (args, capture = false) => execFileSync(process.execPath, args, {
  encoding: "utf8", stdio: capture ? ["ignore", "pipe", "inherit"] : "inherit",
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
    { stdio: "ignore", timeout: 10_000 });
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
  execFileSync("/usr/bin/python3", [archiveTool, ...args], { stdio: "inherit" });
}

function runTests(identity, selection, candidate, key) {
  const gitRoot = path.join(working, "git");
  fs.mkdirSync(gitRoot, { mode: 0o700 });
  const fixture = execFileSync("/bin/bash",
    [".github/scripts/provision-git-host-darwin.sh", gitRoot, identity.sku.developer],
    { encoding: "utf8" }).trim();
  const receipt = path.dirname(fixture);
  if (!fixture.startsWith(gitRoot + "/") || fs.readlinkSync(path.join(fixture, "git-upload-pack")) !== "git")
    throw new Error("Darwin Git fixture custody or upload-pack alias is invalid");
  execFileSync("/usr/bin/shasum", ["-a", "256", "-c", "SHA256SUMS"], { cwd: receipt, stdio: "inherit" });
  report("git", {
    sha256sums: fs.readFileSync(path.join(receipt, "SHA256SUMS"), "utf8").trim().split("\n"),
    nativeVersion: "2.56.0", uploadPack: "git", selectedSdk: identity.sku.version,
  });
  node([bootstrap, "exec", directory, "--", "/usr/bin/env",
    `OCHAT_TEST_GIT_2_56_DIRECTORY=${fixture}`, process.execPath, ".github/scripts/darwin-tiers.mjs",
    evidence, selection, candidate.revision, key, process.env.CI_BASE_SHA]);
}

function githubContext() {
  const repository = Number(process.env.GITHUB_REPOSITORY_ID);
  const run = Number(process.env.GITHUB_RUN_ID);
  if (![repository, run].every((value) => Number.isSafeInteger(value) && value > 0))
    throw new Error("Invalid GitHub Actions repository or run identity");
  const get = (route) => request(process.env.GITHUB_REPOSITORY, route, process.env.DARWIN_ACTIONS_TOKEN);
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
        artifactName: key });
      return;
    }
    miss = reason;
    report("prepare", { candidate: head, key, cache: "none", miss });
    console.log(`Darwin cache miss for ${key} (${miss}). Creating from checked inputs.`);
  }

  node([bootstrap, "create", directory]);
  const receipt = read(path.join(directory, "environment.json"));
  verifyEnvironment(receipt, identity, head);
  const install = read(path.join(directory, "install.json"));
  const dependencies = read(path.join(directory, "dependencies.json"));
  report("cold", { candidate: head, key, cache: "none", source: receipt.source,
    compiled: { versions: dependencies.ocaml.versions, packages: Object.keys(dependencies.ocaml.packages).length },
    install: { staging: install.executables, resources: install.embeddedResources, owl: install.owl.result },
    miss });
  if (selection === "audit") runTests(identity, "audit", head, key);
  candidate();

  const payload = path.join(working, "darwin-environment.tar.gz");
  archive(["pack", directory, payload]);
  writeOutputs({ ...head, key, cache: "same-run",
    artifactName: selection === "audit" ? key : handoffName(head.attempt),
    ...(selection === "pair" ? { producerRun: String(githubContext().run) } : {}),
    ...(selection === "audit" ? { coldAudit: "pass" } : {}),
  });
}

async function warm() {
  const head = candidate();
  const { identity, key } = await identify();
  report("host", { candidate: head, key, sku: identity.sku });
  const { repository, run, get } = githubContext();
  const cache = process.env.CI_DARWIN_CACHE;
  const sameRun = cache === "same-run";
  const artifact = Number(process.env.CI_DARWIN_ARTIFACT);
  const producer = Number(process.env.CI_DARWIN_PRODUCER_RUN);
  const name = sameRun ? handoffName(head.attempt) : key;
  // Only this attempt's cold build can have a fork as its head repository.
  // A protected-main producer always has the workflow repository as its head.
  const headRepository = sameRun ? Number(process.env.CI_HEAD_REPOSITORY_ID) : repository;
  if ((!sameRun && cache !== "protected-main") || key !== process.env.CI_DARWIN_KEY ||
      process.env.CI_DARWIN_ATTEMPT !== head.attempt || (sameRun && producer !== run) ||
      ![artifact, producer, headRepository].every((value) => Number.isSafeInteger(value) && value > 0))
    throw new Error("Darwin warm VM has incompatible identity or artifact handoff");
  const metadata = await get(`artifacts/${artifact}`);
  if (metadata.status !== 200) throw new Error("Selected Darwin artifact expired or disappeared");
  const digest = artifactDigest(await metadata.json(), {
    id: artifact, name, run: producer, repository, headRepository,
    expectedDigest: process.env.CI_DARWIN_DIGEST ?? "",
  });
  const downloaded = path.join(working, "authenticated.zip");
  const transferStarted = Date.now();
  await downloadArchive(get, artifact, digest, downloaded);
  const transferred = fs.statSync(downloaded).size;
  archive(["hydrate", downloaded, directory]);
  fs.unlinkSync(downloaded);

  const receipt = read(path.join(directory, "environment.json"));
  const source = sameRun ? head : { revision: assertCommit(process.env.CI_DARWIN_PRODUCER_REVISION) };
  verifyEnvironment(receipt, identity, source);
  const rejected = verifyRejections(receipt, identity, source);
  const nativeReceipt = path.join(directory, "native.json");
  const original = fs.readFileSync(nativeReceipt);
  const changed = Buffer.from(original);
  changed[0] ^= 1;
  try {
    fs.writeFileSync(nativeReceipt, changed);
    const result = spawnSync(process.execPath, [bootstrap, "exec", directory, "--", "/usr/bin/true"],
      { encoding: "utf8", timeout: 180_000 });
    if (result.status !== 1 || !result.stderr.includes("Darwin environment report SHA-256 mismatch: native.json"))
      throw new Error("The restored environment did not reject its altered native receipt");
    rejected.push({ name: "native-receipt-bytes", result: "rejected" });
  } finally {
    fs.writeFileSync(nativeReceipt, original);
  }
  if (fs.existsSync(path.join(directory, "work-build"))) throw new Error("Warm Dune build directory is not fresh");
  report("warm", { candidate: head, key, cache, artifact, producer, digest, restoredSource: source,
    transfer: { bytes: transferred, seconds: Math.round((Date.now() - transferStarted) / 1000) }, rejected });
  runTests(identity, cache, head, key);
  candidate();
  writeOutputs({ ...head, key, cache, tiers: "pass", rejections: "pass" });
}

async function main() {
  process.umask(0o077);
  const mode = process.argv[2];
  if (mode === "select") {
    writeOutputs({ selection: selectDarwin({ event: process.env.GITHUB_EVENT_NAME, ref: process.env.GITHUB_REF,
      framework: process.env.CI_FRAMEWORK, mode: process.env.CI_MODE, audit: process.env.CI_DARWIN_AUDIT }) });
  } else if (mode === "warm") {
    await warm();
  } else if (mode === "prepare" && ["pair", "audit"].includes(process.env.CI_DARWIN_SELECTION)) {
    await prepare(process.env.CI_DARWIN_SELECTION);
  } else {
    throw new Error("Invalid Darwin CI phase");
  }
}

if (process.argv[1] && path.resolve(process.argv[1]) === new URL(import.meta.url).pathname)
  await main();
