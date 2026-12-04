const sharedBuildFiles = new Set([
  ".github/ci-toolchain.json",
  ".github/scripts/darwin-cache.mjs",
  ".github/scripts/darwin-qualification.mjs",
  ".github/scripts/toolchain.mjs",
  "dune",
  "dune-project",
  "lib/dune",
  "ochat.opam",
  "ochat.opam.darwin-arm64.locked",
  "scripts/bootstrap-darwin.mjs",
  "scripts/bootstrap-opam.mjs",
  "tooling/darwin-arm64/cache-archive.py",
  "tooling/darwin-arm64/evidence.mjs",
  "tooling/darwin-arm64/inputs.json",
  "tooling/darwin-arm64/native.mjs",
  "tooling/darwin-arm64/opam-sources.mjs",
  "tooling/darwin-arm64/owl_probe.ml",
  "website/.nvmrc",
]);
const sharedBuildTrees = [
  "tooling/darwin-arm64/opam-sources/",
  "tooling/opam-overlay/",
];
const desktopPolicyFiles = new Set([
  ".github/scripts/ci-policy.mjs",
  ".github/scripts/desktop-policy.mjs",
  ".github/scripts/docs-diff.mjs",
  ".github/scripts/release-gate.mjs",
  ".github/scripts/select-checks.mjs",
  ".github/tests/ci-policy.test.mjs",
  ".github/tests/desktop-ci.test.mjs",
  ".github/workflows/website.yml",
]);
const contractTrees = [
  "lib/agent_client/",
  "lib/agent_protocol/",
  "lib/agent_session/",
  "lib/agent_transport_client/",
  "lib/agent_transport_http/",
  "lib/agent_transport_ndjson/",
  "lib/agent_transport_socket/",
  "lib/agent_transport_stdio/",
  "lib/authoring_sources/",
  "lib/bundled_textmate/",
  "lib/chatml_local_roots/",
  "lib/chatml_local_source/",
  "lib/document_schema/",
  "lib/history_chatmd/",
  "lib/language_highlighting/",
  "lib/terminal_highlighting/grammars/",
];
const contractModules = new Set([
  "bin/ochat_agent_server",
  "lib/agent_server/command_handler",
  "lib/agent_server/daemon",
  "lib/agent_server/dispatcher",
  "lib/agent_server/embedded",
  "lib/agent_server/provider_operator_port",
  "lib/agent_server/recovery_history_host",
  "lib/agent_server/recurrence_operator_service",
  "lib/agent_store/durable_file",
  "lib/chatmd/chatmd_extraction_map",
  "lib/chatml_sources/chatml_editor_position",
]);
const serverContract =
  /^lib\/agent_server\/(activity|authoring|developer|project_source|session)_[^/]+\.mli?$/;
const existingTrees = new Set([
  ".github",
  "assets",
  "bench",
  "bin",
  "docs",
  "docs-src",
  "lib",
  "prompt-examples",
  "real-world-example-session",
  "scripts",
  "test",
  "tikitoken",
  "tooling",
  "website",
]);
const existingFiles = new Set([
  ".gitattributes",
  ".gitignore",
  ".ocamlformat",
  ".rgignore",
  "DEVELOPMENT.md",
  "LICENSE.txt",
  "Readme.md",
  "control-flow-chatmd.md",
  "history.md",
  "ochat-guide.md",
  "ochat.opam.locked",
  "ui_design_test.md",
]);

function pathImpact(file, prose) {
  if (typeof file !== "string" || /[\0\ufffd]/u.test(file)) return "unknown";
  const components = file.split("/");
  if (components.some((part) => part === "" || part === "." || part === ".."))
    return "unknown";
  if (file === "desktop/README.md" && prose.has(file)) return "unrelated";
  if (components[0] === "desktop") return "product";
  if (
    desktopPolicyFiles.has(file) ||
    sharedBuildFiles.has(file) ||
    sharedBuildTrees.some((tree) => file.startsWith(tree))
  )
    return "toolchain";
  if (
    file.startsWith("tooling/gpuio-preview/") ||
    (!prose.has(file) &&
      (serverContract.test(file) ||
        contractModules.has(file.replace(/\.mli?$/, "")) ||
        contractTrees.some((tree) => file.startsWith(tree))))
  )
    return "existing-checks";
  return existingFiles.has(file) || existingTrees.has(components[0])
    ? "unrelated"
    : "unknown";
}

// Paths under desktop/ are opt-in application source, pins, packaging, resources
// and acceptance inputs. The older GPUIO probe is independent of the shipped app.
const impacts = [
  "unrelated",
  "existing-checks",
  "toolchain",
  "unknown",
  "product",
];
export function desktopImpact(paths, documentationPaths = []) {
  if (!Array.isArray(paths)) return "unknown";
  const prose = new Set(documentationPaths);
  let impact = 0;
  for (const file of paths)
    impact = Math.max(impact, impacts.indexOf(pathImpact(file, prose)));
  return impacts[impact];
}

const integrationBranch = "m6/desktop-integration";

function isIntegrationPullRequest(event) {
  const pr = event.pull_request;
  const repository = event.repository?.id;
  return (
    Number.isSafeInteger(repository) &&
    repository > 0 &&
    pr?.head?.repo?.id === repository &&
    pr?.base?.repo?.id === repository &&
    pr.head.ref === integrationBranch &&
    pr.base.ref === "main"
  );
}

export function selectDesktop({ kind, event, impact, product }) {
  if (
    !impacts.includes(impact) ||
    !["present", "absent", "unverified"].includes(product)
  )
    throw new Error("Missing or invalid desktop inputs");
  if (kind === "pull_request" && event.pull_request?.draft === true)
    return "skip";
  if (kind === "pull_request" && isIntegrationPullRequest(event))
    return "integrated";
  if (
    kind === "workflow_dispatch" &&
    [true, "true"].includes(event.inputs?.desktop_qualification)
  )
    return "integrated";
  if (kind === "schedule" || kind === "workflow_dispatch") return "skip";
  if (impact === "product") return "smoke";
  if (impact === "unknown" || impact === "toolchain")
    return product === "absent" ? "existing-checks" : "smoke";
  return impact === "existing-checks" ? "existing-checks" : "skip";
}

const sha256 = /^[a-f0-9]{64}$/;
const sha1 = /^[a-f0-9]{40}$/;
const positiveInteger = /^[1-9][0-9]*$/;

// The native producer is added with the app. A selected profile without that
// producer (or with missing evidence) must block the existing release gate.
export function requireDesktop(needs, selection, { revision, run, attempt }) {
  if (needs.changes.outputs.desktop !== selection)
    throw new Error("Unexpected desktop check selection");
  const job = needs["desktop-qualify"];
  if (selection === "skip" || selection === "existing-checks") {
    if (job && job.result !== "skipped")
      throw new Error(`desktop-qualify: expected skipped, got ${job.result}`);
    return `Desktop qualification: ${selection}`;
  }
  if (selection !== "smoke" && selection !== "integrated")
    throw new Error("Unrecognized desktop selection");
  if (job?.result !== "success")
    throw new Error(`desktop-qualify: expected success, got ${job?.result}`);
  const result = job.outputs;
  if (
    !sha1.test(revision) ||
    !positiveInteger.test(run) ||
    !positiveInteger.test(attempt) ||
    result?.revision !== revision ||
    result.run !== run ||
    result.attempt !== attempt ||
    result.profile !== selection
  )
    throw new Error(
      "Desktop evidence does not cover the current revision, run, attempt and profile",
    );
  if (needs.changes.outputs.darwin === "pair") {
    const prepared = needs["darwin-prepare"];
    if (prepared?.result !== "success" ||
        !["same-run", "protected-main"].includes(result.setup) ||
        result.setup !== prepared.outputs?.cache ||
        !/^darwin-dependencies-v1-[a-f0-9]{64}$/.test(result.setupKey) ||
        result.setupKey !== prepared.outputs?.key ||
        !positiveInteger.test(result.setupArtifactId) ||
        result.setupArtifactId !== prepared.outputs?.artifactId ||
        !sha256.test(result.setupDigest) || result.setupDigest !== prepared.outputs?.digest)
      throw new Error("Desktop evidence does not use the selected sealed Darwin dependencies");
  } else if (result.setup !== "cold" || result.setupKey || result.setupArtifactId || result.setupDigest) {
    throw new Error("Desktop evidence lacks its standalone cold setup");
  }
  const artifact = result.artifactSha256;
  if (
    !sha256.test(artifact) ||
    !positiveInteger.test(result.evidenceId) ||
    !sha256.test(result.evidenceSha256)
  )
    throw new Error(
      "Missing desktop artifact fingerprint or uploaded evidence",
    );
  const scenarios =
    selection === "integrated" ? ["smoke", "session", "authoring"] : ["smoke"];
  for (const scenario of scenarios) {
    if (result[`${scenario}Sha256`] !== artifact)
      throw new Error(
        `Missing ${scenario} result for the exact desktop artifact`,
      );
  }
  return `Desktop qualification: ${selection} (${artifact})`;
}
