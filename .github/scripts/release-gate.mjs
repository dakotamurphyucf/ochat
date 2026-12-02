import fs from "node:fs";
import { requireSelectedJobs } from "./ci-policy.mjs";
import { requireDarwin, selectDarwin } from "./darwin-policy.mjs";
const needs = JSON.parse(process.env.NEEDS_JSON);
const decisions = requireSelectedJobs(needs);
const darwin = selectDarwin({ event: process.env.GITHUB_EVENT_NAME, ref: process.env.GITHUB_REF,
  framework: needs.changes.outputs.framework, mode: process.env.CI_MODE,
  audit: process.env.CI_DARWIN_AUDIT, inputs: needs.changes.outputs.darwinInputs });
decisions.push(requireDarwin(needs, darwin, process.env.CI_HEAD_SHA, process.env.GITHUB_RUN_ATTEMPT));
console.log(decisions.join("\n"));
if (process.env.GITHUB_STEP_SUMMARY)
  fs.appendFileSync(
    process.env.GITHUB_STEP_SUMMARY,
    "## Release gate\n\n" +
      decisions.map((row) => `- ${row}`).join("\n") +
      "\n",
  );
