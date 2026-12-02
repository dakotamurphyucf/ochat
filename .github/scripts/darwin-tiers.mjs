import { execFileSync, spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { createInterface } from "node:readline";
import { discoverInventory, parseDune } from "./framework-inventory.mjs";
import { describeInstalled } from "../../tooling/darwin-arm64/evidence.mjs";
import { sha256 } from "../../tooling/darwin-arm64/native.mjs";

const [evidence, source, revision, key, base] = process.argv.slice(2);
const task = path.dirname(process.env.OPAMROOT ?? "");
const build = process.env.DUNE_BUILD_DIR;
const gitFixture = process.env.OCHAT_TEST_GIT_2_56_DIRECTORY;
const system = (command, args) => execFileSync(command, args, { encoding: "utf8" }).trim();
const summary = { revision, source, key, tiers: [] };
const save = () => fs.writeFileSync(path.join(evidence, "tiers.json"),
  JSON.stringify(summary, null, 2) + "\n");

function check(name, description, command, args, minutes, options = {}) {
  const log = path.join(process.env.TMPDIR, `darwin-${name}.log`);
  const fd = fs.openSync(log, "wx", 0o600);
  const start = Date.now();
  let result;
  try {
    result = spawnSync(command, args, {
      ...options, stdio: ["ignore", fd, fd], timeout: minutes * 60_000,
    });
  } finally {
    fs.closeSync(fd);
  }
  const outcome = { name, ...description, seconds: Math.round((Date.now() - start) / 1000),
    exit: result.status, signal: result.signal,
    ...(result.error ? { error: result.error.code } : {}) };
  summary.tiers.push(outcome);
  save();
  if (result.status !== 0 || result.error) throw new Error(`Darwin tier ${name} failed`);
  console.log(`Darwin tier ${name} passed in ${outcome.seconds}s`);
  return { outcome, log };
}

function dune(name, args, minutes) {
  const flags = ["--root=.", "--force", "--display=verbose", "-j", "2"];
  return check(name, { command: ["dune", "build", ...flags, ...args] },
    "dune", ["build", ...flags, ...args], minutes);
}

function verifySeatbelt() {
  const denied = path.join(process.env.TMPDIR, "seatbelt-sentry-denied");
  const profile = `(version 1) (allow default) (deny file-write* (literal "${denied}"))`;
  check("seatbelt-allow", {}, "/usr/bin/sandbox-exec", ["-p", profile, "/usr/bin/true"], 1);
  const result = spawnSync("/usr/bin/sandbox-exec", ["-p", profile, "/usr/bin/touch", denied]);
  if (result.status !== 1 || fs.existsSync(denied) ||
      !result.stderr?.toString().includes("Operation not permitted"))
    throw new Error("Seatbelt did not deny the controlled write");
  summary.tiers.push({ name: "seatbelt-deny", exit: result.status, denied: true });
  save();
}

function verifyBuild() {
  if (process.env.DUNE_CACHE !== "disabled" || fs.existsSync(build) || !path.isAbsolute(gitFixture))
    throw new Error("Expected a fresh Darwin build directory and a checked Git fixture");
  return dune("install", ["--profile=release", "@check", "@install"], 45);
}

async function checkedInstall() {
  const allowedImages = new Set(JSON.parse(fs.readFileSync(path.join(task, "native.json"), "utf8"))
    .native.images.map(({ path: file }) => path.join(task, "native", file)));
  const allowed = (file) => file.startsWith(path.join(task, "native") + "/") &&
    fs.existsSync(file) && allowedImages.has(fs.realpathSync(file));
  const bin = path.join(build, "install/default/bin");
  const staged = [];
  for (const name of fs.readdirSync(bin).sort())
    staged.push(await describeInstalled(path.join(bin, name), task, system, "14.0", allowed));
  const resources = {};
  for (const file of ["lib/authoring_sources/bundled_documents.ml", "lib/authoring_sources/bundled_grammar.ml",
    "lib/authoring_sources/bundled_implementation.ml", "lib/builtin_instructions/bundled_instructions.ml"])
    resources[file] = await sha256(path.join(build, "default", file));
  summary.install = { staged, resources, manifest: await sha256(path.join(build, "default/ochat.install")) };
  save();
  for (const name of ["ochat", "chat-tui", "chatml-repl", "ochat-agent-server", "ochat-agent-stdio"])
    check(`help-${name}`, {}, path.join(bin, name), ["--help"], 1, { cwd: process.env.TMPDIR });
}

export function prScenarios(stanzas) {
  const aliases = new Map();
  const rules = new Map();
  const field = (stanza, name) => stanza.find((value) => Array.isArray(value) && value[0] === name);
  function calls(value, output) {
    if (!Array.isArray(value)) return;
    if (value[0] === "run" && value[1] === "%{exe:agent_server_e2e.exe}") {
      const tag = value.indexOf("--scenario");
      const subcase = value.indexOf("--case");
      if (tag < 0 || !/^[a-z0-9_.-]+$/.test(value[tag + 1] ?? "") ||
          (subcase >= 0 && !/^[a-z0-9_.-]+$/.test(value[subcase + 1] ?? "")))
        throw new Error("Invalid deterministic agent E2E scenario");
      output.push([value[tag + 1], subcase < 0 ? null : value[subcase + 1]]);
    } else {
      for (const child of value) calls(child, output);
    }
  }
  for (const stanza of stanzas) {
    if (stanza[0] === "alias") aliases.set(field(stanza, "name")[1], field(stanza, "deps")?.slice(1) ?? []);
    if (stanza[0] === "rule") {
      const alias = field(stanza, "alias")?.[1];
      if (alias) {
        const output = rules.get(alias) ?? [];
        calls(field(stanza, "action"), output);
        rules.set(alias, output);
      }
    }
  }
  const scenarios = [];
  const visited = new Set();
  function select(alias) {
    if (visited.has(alias)) return;
    visited.add(alias);
    if (!aliases.has(alias) && !rules.has(alias)) throw new Error(`Unknown E2E alias ${alias}`);
    for (const dependency of aliases.get(alias) ?? []) {
      if (dependency[0] !== "alias") throw new Error(`Unidentified E2E dependency in ${alias}`);
      select(dependency[1]);
    }
    for (const [scenario, subcase] of rules.get(alias) ?? [])
      scenarios.push({ alias, scenario, subcase });
  }
  select("agent-e2e-pr");
  if (!scenarios.length) throw new Error("The deterministic E2E alias selects zero scenarios");
  return scenarios;
}

async function verifyE2e() {
  const scenarios = prScenarios(parseDune(fs.readFileSync("test/agent_server_e2e/dune", "utf8")));
  const { outcome, log } = dune("agent-e2e-pr", ["@agent-e2e-pr"], 40);
  const seen = new Map();
  for await (const line of createInterface({ input: fs.createReadStream(log) })) {
    const command = line.match(/^\s*Running\[\d+\]:.+agent_server_e2e\.exe\s+--scenario ([a-z0-9_.-]+)(?: --case ([a-z0-9_.-]+))?(?:[ )]|$)/);
    if (command) {
      const signature = JSON.stringify([command[1], command[2] ?? null]);
      seen.set(signature, (seen.get(signature) ?? 0) + 1);
    }
  }
  outcome.cases = scenarios.map(({ alias, scenario, subcase }) => {
    const signature = JSON.stringify([scenario, subcase]);
    const count = seen.get(signature) ?? 0;
    seen.set(signature, count - 1);
    return { alias, scenario, subcase, result: count > 0 ? "pass" : "missing" };
  });
  save();
  if ([...seen.values()].some((count) => count !== 0))
    throw new Error("Darwin E2E command outcomes differ from the selected scenario/case inventory");
}

function verifyFormatter() {
  const formatterRoot = path.join(path.dirname(task), "formatter-opam");
  const formatterSwitch = path.join(path.dirname(task), "formatter-switch");
  const repo = JSON.parse(fs.readFileSync(".github/ci-toolchain.json", "utf8"));
  const pinnedRepo = `git+file://${path.join(task, "root/repo/default")}${new URL(repo.repository).hash}`;
  const args = [`--root=${formatterRoot}`, `--switch=${formatterSwitch}`];
  const env = Object.fromEntries(Object.entries(process.env).filter(([key]) => !key.startsWith("OPAM")));
  env.OPAMJOBS = "2";
  const opam = path.join(task, "native/bin/opam");
  check("formatter-root", {}, opam, ["init", args[0], "--bare", "--no-setup", "--yes", "default", pinnedRepo], 5, { env });
  check("formatter-mirror", {}, opam, ["option", args[0], "--global",
    'archive-mirrors=["https://opam.ocaml.org/cache"]'], 1, { env });
  check("formatter-compiler", {}, opam, ["switch", "create", args[0], formatterSwitch,
    `ocaml-base-compiler.${repo.compiler}`, "--yes", "--require-checksums"], 30, { env });
  check("formatter-dependencies", {}, opam, ["install", ...args, "--deps-only", "--yes", "--no-depexts",
    "--require-checksums", "./tooling/formatter/"], 20, { env });
  const formatter = path.join(formatterSwitch, "_opam/bin/ocamlformat");
  const mergeBase = source === "audit"
    ? system("/usr/bin/git", ["rev-parse", `${revision}^1`])
    : system("/usr/bin/git", ["merge-base", revision, base]);
  const version = system(formatter, ["--version"]);
  if (version !== "0.28.1") throw new Error("Unexpected Darwin formatter version");
  const { outcome, log } = check("formatter", { baseline: mergeBase, version },
    "/usr/bin/python3", ["scripts/check-ocamlformat.py", "--formatter", formatter, "--base", mergeBase], 5);
  outcome.summary = fs.readFileSync(log, "utf8").split("\n").find((line) => /^ocamlformat 0\.28\.1 checked \d+ files, /.test(line));
  save();
}

async function main() {
  if (!/^[a-f0-9]{40}$/.test(revision ?? "") || !/^[a-f0-9]{40}$/.test(base ?? ""))
    throw new Error("Darwin tiers require immutable candidate and base revisions");
  verifySeatbelt();
  verifyBuild();
  await checkedInstall();
  dune("docs", ["@agent-docs-check"], 20);
  const normal = discoverInventory().map(({ alias }) => alias);
  if (!normal.length) throw new Error("Empty normal test inventory");
  dune("normal", normal, 90);
  await verifyE2e();
  dune("native", ["@test/chatml_git_host/runtest", "@test/project_source_host/runtest",
    "@test/bounded_process/runtest", "@test/private_storage/runtest", "@test/helper_qualification/runtest"], 35);
  verifyFormatter();
}

if (process.argv[1] && path.resolve(process.argv[1]) === new URL(import.meta.url).pathname)
  await main();
