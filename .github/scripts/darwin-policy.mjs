const linuxOnly = new Set([
  ".github/actions/setup-ochat/action.yml",
  ".github/scripts/check-linux-sandbox.sh",
  ".github/scripts/provision-git-host.sh",
  "ochat.opam.locked",
]);

export function darwinInputs(report) {
  const paths = report?.paths;
  if (!Array.isArray(paths) || report.fallback) return "shared";
  if (paths.includes("website/.nvmrc")) return "toolchain";
  const prose = new Set(report.documentationPaths);
  if (paths.length && paths.every((file) => linuxOnly.has(file) || prose.has(file))) return "linux-or-prose";
  return "shared";
}

export function selectDarwin({ event, ref, framework, mode, audit, inputs }) {
  if (audit === "true") {
    if (event !== "workflow_dispatch" || ref !== "refs/heads/main" || mode !== "cold")
      throw new Error("Darwin audit requires main and manual cold validation");
    return "audit";
  }
  const selected = inputs === "toolchain" || (framework === "true" && inputs !== "linux-or-prose");
  return event === "pull_request" && selected ? "pair" : "skip";
}

export function requireDarwin(needs, selection, revision, attempt) {
  if (needs.changes.outputs.darwin !== selection)
    throw new Error("Unexpected Darwin job selection");
  for (const [id, selected] of [
    ["darwin-prepare", selection !== "skip"],
    ["darwin-qualify", selection === "pair"],
  ]) {
    const job = needs[id];
    const expected = selected ? "success" : "skipped";
    if (job?.result !== expected)
      throw new Error(`${id}: expected ${expected}, got ${job?.result}`);
    if (selected && (job.outputs?.revision !== revision || job.outputs?.attempt !== attempt))
      throw new Error(`${id}: qualification does not cover the current revision and attempt`);
  }
  if (selection === "audit" && needs["darwin-prepare"].outputs.coldAudit !== "pass")
    throw new Error("Missing no-cache Darwin audit result");
  if ((selection === "audit" || needs["darwin-prepare"].outputs?.cache === "same-run") &&
      needs["darwin-prepare"].outputs.coldSmoke !== "pass")
    throw new Error("Missing independent cold Darwin check and executable smoke");
  if (selection === "pair") {
    const prepared = needs["darwin-prepare"].outputs;
    const qualified = needs["darwin-qualify"].outputs;
    if (!["protected-main", "same-run"].includes(prepared.cache) ||
        qualified.cache !== prepared.cache || qualified.key !== prepared.key ||
        !/^darwin-dependencies-v1-[a-f0-9]{64}$/.test(qualified.key) ||
        qualified.tiers !== "pass" || qualified.rejections !== "pass")
      throw new Error("Missing verified Darwin restore or deterministic tier evidence");
  }
  return `Darwin qualification: ${selection}`;
}
