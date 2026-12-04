import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import {
  desktopImpact,
  requireDesktop,
  selectDesktop,
} from "../scripts/desktop-policy.mjs";

const combined = {
  repository: { id: 1 },
  pull_request: {
    draft: false,
    base: { ref: "main", repo: { id: 1 } },
    head: { ref: "m6/desktop-integration", repo: { id: 1 } },
  },
};

test("product, pinned native inputs and consumed contracts have scoped impact", () => {
  const cases = {
    unrelated: [
      "lib/chat_tui/controller_cmdline.ml",
      "lib/openai/responses.ml",
      "ochat.opam.locked",
      "website/src/index.astro",
      "docs-src/design/desktop-ui/assets/permission-gate.svg",
      "docs-src/examples/learning/example.chatmd",
      "assets/example.png",
    ],
    "existing-checks": [
      "lib/agent_client/authoring.mli",
      "lib/agent_protocol/authoring_analysis.ml",
      "lib/agent_server/command_handler.ml",
      "lib/agent_server/session_registry.ml",
      "lib/chatmd/chatmd_extraction_map.ml",
      "lib/chatml_sources/chatml_editor_position.ml",
      "lib/bundled_textmate/bundled_textmate.ml",
      "lib/language_highlighting/sexp_tokens.ml",
      "lib/terminal_highlighting/grammars/vscode/python.json",
      "tooling/gpuio-preview/dune",
    ],
    toolchain: [
      ".github/workflows/website.yml",
      ".github/scripts/desktop-policy.mjs",
      "ochat.opam.darwin-arm64.locked",
      "tooling/darwin-arm64/inputs.json",
      "dune-project",
    ],
    product: [
      "desktop/app.ml",
      "desktop/pins.json",
      "desktop/README.md",
      "desktop/resources/App Icon.icns",
      "desktop/qualification.mjs",
      "desktop",
    ],
    unknown: [
      "future/input.json",
      "../escape",
      "/absolute",
      "desktop//app.ml",
      "\ufffd",
      null,
    ],
  };
  for (const [impact, files] of Object.entries(cases))
    for (const file of files)
      assert.equal(desktopImpact([file]), impact, String(file));
  assert.equal(desktopImpact([]), "unrelated");
  assert.equal(desktopImpact(undefined), "unknown");
  const documented = "lib/agent_client/authoring.mli";
  assert.equal(desktopImpact([documented], [documented]), "unrelated");
  const desktopReadme = "desktop/README.md";
  assert.equal(desktopImpact([desktopReadme], [desktopReadme]), "unrelated");
  assert.equal(
    desktopImpact([desktopReadme, "desktop/pins.json"], [desktopReadme]),
    "product",
  );
  const mixed = [
    cases.unknown[0],
    cases.product[0],
    cases["existing-checks"][0],
  ];
  assert.equal(desktopImpact(mixed), "product");
  assert.equal(desktopImpact(mixed.reverse()), "product");
});

test("unrelated paths, drafts and ordinary scheduled and manual events select no desktop job", () => {
  const select = (overrides = {}) =>
    selectDesktop({
      kind: "pull_request",
      event: { pull_request: { draft: false } },
      impact: "unrelated",
      product: "present",
      ...overrides,
    });
  assert.equal(select(), "skip");
  assert.equal(select({ impact: "existing-checks" }), "existing-checks");
  assert.equal(select({ impact: "product", product: "absent" }), "smoke");
  for (const impact of ["toolchain", "unknown"]) {
    assert.equal(select({ impact, product: "absent" }), "existing-checks");
    for (const product of ["present", "unverified"])
      assert.equal(select({ impact, product }), "smoke");
  }
  assert.equal(select({ event: combined }), "integrated");
  const draft = structuredClone(combined);
  draft.pull_request.draft = true;
  assert.equal(select({ event: draft, impact: "product" }), "skip");
  const fork = structuredClone(combined);
  fork.pull_request.head.repo.id = 2;
  assert.equal(select({ event: fork, impact: "product" }), "smoke");
  const stacked = structuredClone(combined);
  stacked.pull_request.base.ref = "m6/predecessor";
  assert.equal(select({ event: stacked, impact: "product" }), "smoke");
  assert.equal(select({ kind: "schedule", impact: "unknown" }), "skip");
  assert.equal(
    select({ kind: "workflow_dispatch", impact: "unknown" }),
    "skip",
  );
  assert.equal(select({ kind: "push", impact: "product" }), "smoke");
  assert.equal(select({ kind: "push" }), "skip");
  assert.equal(
    select({
      kind: "workflow_dispatch",
      event: { inputs: { desktop_qualification: "true" } },
    }),
    "integrated",
  );
  assert.throws(() => select({ impact: "" }), /invalid desktop inputs/);
});

const identity = { revision: "a".repeat(40), run: "42", attempt: "2" };
const artifactSha256 = "b".repeat(64);
function nativeJob(profile) {
  return {
    result: "success",
    outputs: {
      ...identity,
      profile,
      artifactSha256,
      smokeSha256: artifactSha256,
      sessionSha256: artifactSha256,
      authoringSha256: artifactSha256,
      evidenceId: "12",
      evidenceSha256: "c".repeat(64),
      setup: "cold",
    },
  };
}

test("the gate blocks missing or stale selected results and requires exact-artifact workflow evidence", () => {
  const admit = (profile, job, selected = profile, darwin = "skip") =>
    requireDesktop(
      {
        changes: { outputs: { desktop: selected, darwin } },
        "desktop-qualify": job,
      },
      profile,
      identity,
    );
  assert.match(admit("skip"), /skip/);
  assert.match(
    admit("existing-checks", { result: "skipped" }),
    /existing-checks/,
  );
  assert.throws(() => admit("skip", nativeJob("smoke")), /expected skipped/);
  assert.throws(
    () => admit("integrated", nativeJob("integrated"), "smoke"),
    /Unexpected/,
  );
  for (const result of ["failure", "cancelled", "skipped", undefined])
    assert.throws(() => admit("integrated", { result }), /expected success/);
  assert.throws(() => admit("integrated"), /expected success/);
  assert.match(admit("integrated", nativeJob("integrated")), /integrated/);
  for (const name of Object.keys(nativeJob("integrated").outputs)) {
    const job = nativeJob("integrated");
    delete job.outputs[name];
    assert.throws(() => admit("integrated", job), Error, name);
  }
  for (const [key, wrong] of Object.entries({
    attempt: "1",
    run: "43",
    revision: "d".repeat(40),
    profile: "smoke",
    smokeSha256: "d".repeat(64),
    sessionSha256: "d".repeat(64),
    authoringSha256: "d".repeat(64),
  })) {
    const job = nativeJob("integrated");
    job.outputs[key] = wrong;
    assert.throws(() => admit("integrated", job), Error, key);
  }
  const smoke = nativeJob("smoke");
  delete smoke.outputs.sessionSha256;
  delete smoke.outputs.authoringSha256;
  assert.match(admit("smoke", smoke), /smoke/);
  assert.match(admit("integrated", nativeJob("integrated"), "integrated", "audit"), /integrated/);
  smoke.outputs.setup = "same-run";
  assert.throws(() => admit("smoke", smoke), /standalone cold setup/);
});

test("the protected gate entry point rejects an integration PR without native evidence", (context) => {
  const directory = fs.mkdtempSync(
    path.join(os.tmpdir(), "ochat-desktop-gate-"),
  );
  context.after(() => fs.rmSync(directory, { recursive: true, force: true }));
  const eventFile = path.join(directory, "event.json");
  const needs = {
    changes: {
      result: "success",
      outputs: {
        framework: "false",
        semantics: "false",
        website: "false",
        darwin: "skip",
        desktop: "skip",
        desktopImpact: "unrelated",
        desktopProduct: "unverified",
      },
    },
  };
  for (const job of [
    "semantics",
    "framework-plan",
    "framework",
    "website",
    "browser",
    "website-qualification",
    "darwin-prepare",
    "darwin-qualify",
  ])
    needs[job] = { result: "skipped" };
  const run = (event) => {
    fs.writeFileSync(eventFile, JSON.stringify(event));
    return spawnSync(
      process.execPath,
      [fileURLToPath(new URL("../scripts/release-gate.mjs", import.meta.url))],
      {
        encoding: "utf8",
        env: {
          ...process.env,
          CI_DARWIN_AUDIT: "",
          CI_HEAD_SHA: identity.revision,
          GITHUB_RUN_ID: identity.run,
          GITHUB_RUN_ATTEMPT: identity.attempt,
          GITHUB_EVENT_NAME: "pull_request",
          GITHUB_EVENT_PATH: eventFile,
          GITHUB_STEP_SUMMARY: "",
          NEEDS_JSON: JSON.stringify(needs),
        },
      },
    );
  };
  const unrelated = run({ pull_request: { draft: false } });
  assert.equal(unrelated.status, 0, unrelated.stderr);
  assert.match(unrelated.stdout, /Desktop qualification: skip/);
  assert.match(run(combined).stderr, /Unexpected desktop check selection/);
  needs.changes.outputs.desktop = "integrated";
  assert.match(run(combined).stderr, /desktop-qualify: expected success/);
  needs["desktop-qualify"] = nativeJob("integrated");
  const qualified = run(combined);
  assert.equal(qualified.status, 0, qualified.stderr);
  assert.match(qualified.stdout, /Desktop qualification: integrated/);

  const key = `darwin-dependencies-v1-${"d".repeat(64)}`;
  const prepared = { ...identity, key, cache: "same-run", artifactId: "17", digest: "e".repeat(64), coldSmoke: "pass" };
  Object.assign(needs.changes.outputs, { darwin: "pair", darwinInputs: "toolchain" });
  needs["darwin-prepare"] = { result: "success", outputs: prepared };
  needs["darwin-qualify"] = { result: "success", outputs: { ...prepared, tiers: "pass", rejections: "pass" } };
  assert.match(run(combined).stderr, /selected sealed Darwin dependencies/);
  const desktop = needs["desktop-qualify"].outputs;
  Object.assign(desktop, { setup: prepared.cache, setupKey: key,
    setupArtifactId: prepared.artifactId, setupDigest: prepared.digest });
  const paired = run(combined);
  assert.equal(paired.status, 0, paired.stderr);
  desktop.setupArtifactId = "18";
  assert.match(run(combined).stderr, /selected sealed Darwin dependencies/);
});
