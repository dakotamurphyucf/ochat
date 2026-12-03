import { createHash } from "node:crypto";
import fs from "node:fs";
import { Transform, Readable } from "node:stream";
import { pipeline } from "node:stream/promises";

const limit = 3 * 1024 ** 3;
const sha = /^[a-f0-9]{64}$/;
const commit = /^[a-f0-9]{40}$/;

// Only dependency inputs are shared across commits. The source snapshot and
// candidate revision are checked independently at their respective boundaries.
function canonical(value) {
  if (Array.isArray(value)) return value.map(canonical);
  return value && typeof value === "object"
    ? Object.fromEntries(Object.keys(value).sort().map((key) => [key, canonical(value[key])]))
    : value;
}

export function cacheKey(identity) {
  const digest = createHash("sha256").update(JSON.stringify(canonical(identity))).digest("hex");
  return `darwin-dependencies-v1-${digest}`;
}

export function handoffName(attempt) {
  if (!/^[1-9][0-9]*$/.test(attempt)) throw new Error("Invalid Darwin handoff attempt");
  return `darwin-handoff-attempt-${attempt}`;
}

export function artifactDigest(artifact, {
  id, name, run, repository, headRepository = repository, expectedDigest, protectedRevision,
}) {
  const provenance = artifact?.workflow_run;
  if (![id, run, repository, headRepository].every((value) => Number.isSafeInteger(value) && value > 0) ||
      artifact?.id !== id || artifact.name !== name || artifact.expired !== false ||
      !Number.isSafeInteger(artifact.size_in_bytes) || artifact.size_in_bytes <= 0 ||
      artifact.size_in_bytes > limit ||
      provenance?.id !== run || provenance.repository_id !== repository ||
      provenance.head_repository_id !== headRepository)
    throw new Error("Unexpected Darwin artifact identity, repository or size");
  if (protectedRevision !== undefined &&
      (!commit.test(protectedRevision) || provenance.head_branch !== "main" || provenance.head_sha !== protectedRevision))
    throw new Error("Protected Darwin artifact revision or branch changed");
  const digest = artifact.digest?.slice(7);
  if (!artifact.digest?.startsWith("sha256:") || !sha.test(digest))
    throw new Error("Missing authenticated Darwin artifact digest");
  if (expectedDigest !== undefined && digest !== expectedDigest)
    throw new Error("Darwin artifact handoff digest changed");
  return digest;
}

export function auditName(key, attempt) {
  if (!/^darwin-dependencies-v1-[a-f0-9]{64}$/.test(key) || !/^[1-9][0-9]*$/.test(attempt))
    throw new Error("Invalid Darwin audit identity");
  return `${key}-attempt-${attempt}`;
}

function trustedAuditRun(run, { repository, isAncestor }) {
  return Number.isSafeInteger(run?.id) && run.id > 0 &&
    Number.isSafeInteger(run.run_attempt) && run.run_attempt > 0 &&
    run.head_branch === "main" && run.repository?.id === repository && run.head_repository?.id === repository &&
    run.path === ".github/workflows/website.yml" && run.event === "workflow_dispatch" &&
    run.status === "completed" && run.conclusion === "success" &&
    commit.test(run.head_sha) && isAncestor(run.head_sha);
}

export function protectedProducer(run, artifact, context) {
  const provenance = artifact.workflow_run;
  return trustedAuditRun(run, context) && run.id === provenance?.id &&
    provenance.repository_id === context.repository && provenance.head_repository_id === context.repository &&
    provenance.head_branch === "main" && run.head_sha === provenance.head_sha;
}

function apiUrl(repository, route) {
  if (!/^[A-Za-z0-9_.-]+\/[A-Za-z0-9_.-]+$/.test(repository))
    throw new Error("Invalid GitHub repository");
  return `https://api.github.com/repos/${repository}/actions/${route}`;
}

export async function request(repository, route, token, timeout) {
  const result = await fetch(apiUrl(repository, route), {
    headers: {
      Accept: "application/vnd.github+json",
      Authorization: `Bearer ${token}`,
      "X-GitHub-Api-Version": "2022-11-28",
    },
    redirect: "manual",
    signal: AbortSignal.timeout(timeout),
  });
  if (!result.ok && result.status !== 302 && result.status !== 404 && result.status !== 410)
    throw new Error(`GitHub artifact request failed with HTTP ${result.status}`);
  return result;
}

export async function findProtected(key, { repository }, get, isAncestor) {
  const response = await get("workflows/website.yml/runs?branch=main&event=workflow_dispatch&status=success&per_page=15");
  if (response.status !== 200) throw new Error("Protected Darwin audit catalog is unavailable");
  let reason = "no-exact-key-seed";
  const context = { repository, isAncestor };
  for (const run of (await response.json()).workflow_runs) {
    if (!trustedAuditRun(run, context)) continue;
    const name = auditName(key, run.run_attempt);
    const response = await get(`runs/${run.id}/artifacts?name=${name}&per_page=2`);
    if (response.status !== 200) continue;
    const { artifacts } = await response.json();
    if (!artifacts.length) continue;
    const [artifact] = artifacts;
    if (artifacts.length !== 1 || !protectedProducer(run, artifact, context) || artifact.name !== name) {
      reason = "exact-key-seed-ineligible";
      continue;
    }
    if (artifact.expired) {
      reason = "exact-key-seed-expired";
      continue;
    }
    const digest = artifactDigest(artifact, { id: artifact.id, name, run: run.id, repository });
    return { artifact: { id: artifact.id, digest, run: run.id, attempt: run.run_attempt, revision: run.head_sha } };
  }
  return { reason };
}

export async function saveVerifiedArchive(response, expected, file) {
  if (!response.ok || !response.body || !sha.test(expected))
    throw new Error("Darwin cache archive download failed");
  let bytes = 0;
  const hash = createHash("sha256");
  await pipeline(
    Readable.fromWeb(response.body),
    new Transform({
      transform(chunk, _encoding, callback) {
        bytes += chunk.length;
        if (bytes > limit) return callback(new Error("Oversized Darwin cache archive"));
        hash.update(chunk);
        callback(null, chunk);
      },
    }),
    fs.createWriteStream(file, { flags: "wx", mode: 0o600 }),
  );
  if (hash.digest("hex") !== expected)
    throw new Error("Darwin cache artifact SHA-256 mismatch");
}

export async function downloadArchive(get, id, digest, file, budget) {
  const response = await get(`artifacts/${id}/zip`);
  if (response.status !== 302) throw new Error("Darwin cache artifact is unavailable");
  const location = new URL(response.headers.get("location"));
  if (location.protocol !== "https:" || location.username || location.password)
    throw new Error("Unexpected GitHub artifact download origin");
  // The redirect is issued by github.com. The signed URL needs no token.
  const payload = await fetch(location, { redirect: "error", signal: AbortSignal.timeout(budget()) });
  await saveVerifiedArchive(payload, digest, file);
}
