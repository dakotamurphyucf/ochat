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
  id, name, run, repository, headRepository = repository, expectedDigest,
}) {
  const provenance = artifact?.workflow_run;
  if (![id, run, repository, headRepository].every((value) => Number.isSafeInteger(value) && value > 0) ||
      artifact?.id !== id || artifact.name !== name || artifact.expired !== false ||
      !Number.isSafeInteger(artifact.size_in_bytes) || artifact.size_in_bytes <= 0 ||
      artifact.size_in_bytes > limit ||
      provenance?.id !== run || provenance.repository_id !== repository ||
      provenance.head_repository_id !== headRepository)
    throw new Error("Unexpected Darwin artifact identity, repository or size");
  const digest = artifact.digest?.slice(7);
  if (!artifact.digest?.startsWith("sha256:") || !sha.test(digest))
    throw new Error("Missing authenticated Darwin artifact digest");
  if (expectedDigest !== undefined && digest !== expectedDigest)
    throw new Error("Darwin artifact handoff digest changed");
  return digest;
}

export function protectedProducer(run, artifact, { repository, isAncestor }) {
  const provenance = artifact.workflow_run;
  return Number.isSafeInteger(run?.id) && run.id === provenance?.id &&
    provenance.repository_id === repository && provenance.head_repository_id === repository &&
    provenance.head_branch === "main" && run.head_branch === "main" &&
    run.repository?.id === repository && run.head_repository?.id === repository &&
    run.path === ".github/workflows/website.yml" && run.event === "workflow_dispatch" &&
    run.status === "completed" && run.conclusion === "success" &&
    commit.test(run.head_sha) && run.head_sha === provenance.head_sha && isAncestor(run.head_sha);
}

function apiUrl(repository, route) {
  if (!/^[A-Za-z0-9_.-]+\/[A-Za-z0-9_.-]+$/.test(repository))
    throw new Error("Invalid GitHub repository");
  return `https://api.github.com/repos/${repository}/actions/${route}`;
}

export async function request(repository, route, token) {
  const result = await fetch(apiUrl(repository, route), {
    headers: {
      Accept: "application/vnd.github+json",
      Authorization: `Bearer ${token}`,
      "X-GitHub-Api-Version": "2022-11-28",
    },
    redirect: "manual",
    signal: AbortSignal.timeout(15_000),
  });
  if (!result.ok && result.status !== 302 && result.status !== 404 && result.status !== 410)
    throw new Error(`GitHub artifact request failed with HTTP ${result.status}`);
  return result;
}

export async function findProtected(name, context, get, isAncestor) {
  const response = await get(`artifacts?per_page=30&name=${encodeURIComponent(name)}`);
  if (response.status !== 200) throw new Error("Protected Darwin audit catalog is unavailable");
  const { artifacts } = await response.json();
  let reason = "no-exact-key-seed";
  for (const artifact of artifacts) {
    const producer = artifact.workflow_run;
    if (producer?.head_branch !== "main" || producer.repository_id !== context.repository ||
        producer.head_repository_id !== context.repository ||
        !Number.isSafeInteger(producer.id) || !Number.isSafeInteger(artifact.id)) continue;
    if (artifact.expired) {
      reason = "exact-key-seed-expired";
      continue;
    }
    const result = await get(`runs/${producer.id}`);
    if (result.status !== 200) continue;
    if (!protectedProducer(await result.json(), artifact, { ...context, isAncestor })) {
      reason = "exact-key-seed-ineligible";
      continue;
    }
    const digest = artifactDigest(artifact, {
      id: artifact.id, name, run: producer.id, repository: context.repository,
    });
    return { artifact: { id: artifact.id, digest, run: producer.id, revision: producer.head_sha } };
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

export async function downloadArchive(get, id, digest, file) {
  const response = await get(`artifacts/${id}/zip`);
  if (response.status !== 302) throw new Error("Darwin cache artifact is unavailable");
  const location = new URL(response.headers.get("location"));
  if (location.protocol !== "https:" || location.username || location.password)
    throw new Error("Unexpected GitHub artifact download origin");
  // The redirect is issued by github.com. The signed URL needs no token.
  const payload = await fetch(location, { redirect: "error", signal: AbortSignal.timeout(10 * 60_000) });
  await saveVerifiedArchive(payload, digest, file);
}
