import fs from "node:fs";
import { requireSelectedJobs } from "./ci-policy.mjs";
import { requireDarwin, selectDarwin } from "./darwin-policy.mjs";
import { requireDesktop, selectDesktop } from "./desktop-policy.mjs";
const needs = JSON.parse(process.env.NEEDS_JSON);
const decisions = requireSelectedJobs(needs);
const darwin = selectDarwin({ event: process.env.GITHUB_EVENT_NAME, ref: process.env.GITHUB_REF,
  framework: needs.changes.outputs.framework, mode: process.env.CI_MODE,
  audit: process.env.CI_DARWIN_AUDIT, inputs: needs.changes.outputs.darwinInputs });
decisions.push(requireDarwin(needs, darwin, process.env.CI_HEAD_SHA, process.env.GITHUB_RUN_ATTEMPT));
const desktop = selectDesktop({
  kind: process.env.GITHUB_EVENT_NAME,
  event: JSON.parse(fs.readFileSync(process.env.GITHUB_EVENT_PATH, "utf8")),
  impact: needs.changes.outputs.desktopImpact,
  product: needs.changes.outputs.desktopProduct,
});
decisions.push(requireDesktop(needs, desktop, {
  revision: process.env.CI_HEAD_SHA,
  run: process.env.GITHUB_RUN_ID,
  attempt: process.env.GITHUB_RUN_ATTEMPT,
}));
console.log(decisions.join("\n"));
if (process.env.GITHUB_STEP_SUMMARY)
  fs.appendFileSync(
    process.env.GITHUB_STEP_SUMMARY,
    "## Release gate\n\n" +
      decisions.map((row) => `- ${row}`).join("\n") +
      "\n",
  );
