import { execFileSync, spawnSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { createInterface } from "node:readline";
import { discoverInventory, parseDune } from "./framework-inventory.mjs";
import { describeInstalled, stagedHelpPrograms } from "../../tooling/darwin-arm64/evidence.mjs";
import { sha256 } from "../../tooling/darwin-arm64/native.mjs";

const [evidence, source, revision, key, base, deadlineValue] = process.argv.slice(2);
const deadline = Number(deadlineValue);
const task = path.dirname(process.env.OPAMROOT ?? "");
const build = process.env.DUNE_BUILD_DIR;
const gitFixture = process.env.OCHAT_TEST_GIT_2_56_DIRECTORY;
const system = (command, args) => execFileSync(command, args,
  { encoding: "utf8", timeout: remainingBudget(deadline, 60_000) }).trim();
const summary = { revision, source, key, tiers: [] };
const save = () => fs.writeFileSync(path.join(evidence, "tiers.json"),
  JSON.stringify(summary, null, 2) + "\n");

export function remainingBudget(deadline, cap, now = Date.now()) {
  const budget = Math.min(deadline - now, cap);
  if (!Number.isSafeInteger(budget) || budget <= 0) throw new Error("Darwin qualification budget exhausted");
  return budget;
}

// Recognize only fixed diagnostic forms. Never include arbitrary test output,
// compiler arguments, paths outside known roots, or environment values.
export function diagnosticExcerpt(text) {
  const diagnostic = new Set();
  for (const line of text.split("\n")) {
    if (line.length > 320) continue;
    const sourceLocation = /^File "((?:[a-zA-Z0-9_.-]+\/)*[a-zA-Z0-9_.-]+)", line (\d{1,6})(?:, characters (\d{1,6})-(\d{1,6}))?:$/.exec(line);
    if (sourceLocation && !sourceLocation[1].split("/").includes("..")) {
      diagnostic.add(line);
    } else {
      const module = /^Error: Unbound module ([A-Z][a-zA-Z0-9_]{0,48})$/.exec(line);
      const library = /^(?:Error: Library|ld: library) ["']([a-zA-Z0-9_+.-]{1,48})["'] not found\.?$/.exec(line);
      const packageFailure = /^\[ERROR\] The compilation of ([a-zA-Z0-9_.+-]{1,64}) failed/.exec(line);
      if (module) diagnostic.add(`Unbound module ${module[1]}`);
      else if (library) diagnostic.add(`Library ${library[1]} was not found`);
      else if (packageFailure) diagnostic.add(`Compilation of ${packageFailure[1]} failed`);
      else if (line.startsWith("Error: This expression has type ")) diagnostic.add("OCaml expression type mismatch");
      else if (line.startsWith("Error: Syntax error")) diagnostic.add("OCaml syntax error");
      else if (line.startsWith("Error:")) diagnostic.add("Dune or compiler reported an error");
      else if (line.startsWith("Undefined symbols for architecture arm64:")) diagnostic.add("Undefined symbols for architecture arm64");
      else if (line.startsWith("Needs formatting:")) diagnostic.add("Formatter reported source drift");
      else if (line.startsWith("Error (warning ")) diagnostic.add("OCaml warning treated as an error");
      else if (/^Cold installed [a-z-]+ --help failed with exit [0-9]{1,3}$/.test(line)) diagnostic.add(line);
    }
  }
  return [...diagnostic].slice(-8);
}

export function failureDiagnostics(file) {
  const fd = fs.openSync(file, "r");
  try {
    const size = fs.fstatSync(fd).size;
    const buffer = Buffer.alloc(Math.min(size, 48 * 1024));
    const count = fs.readSync(fd, buffer, 0, buffer.length, size - buffer.length);
    return diagnosticExcerpt(buffer.toString("utf8", 0, count));
  } finally {
    fs.closeSync(fd);
  }
}

function check(name, description, command, args, minutes, options = {}, stageDeadline = deadline) {
  const timeout = remainingBudget(stageDeadline, minutes * 60_000);
  const log = path.join(process.env.TMPDIR, `darwin-${name}.log`);
  const fd = fs.openSync(log, "wx", 0o600);
  const start = Date.now();
  let result;
  try {
    result = spawnSync(command, args, {
      ...options, stdio: ["ignore", fd, fd], timeout,
    });
  } finally {
    fs.closeSync(fd);
  }
  const outcome = { name, ...description, seconds: Math.round((Date.now() - start) / 1000),
    exit: result.status, signal: result.signal,
    ...(result.error ? { error: result.error.code } : {}) };
  const failed = result.status !== 0 || result.error;
  if (failed) outcome.diagnostics = failureDiagnostics(log);
  summary.tiers.push(outcome);
  save();
  if (failed) throw new Error(`Darwin tier ${name} failed`);
  console.log(`Darwin tier ${name} passed in ${outcome.seconds}s`);
  return { outcome, log };
}

function dune(name, args, minutes, stageDeadline = deadline) {
  const flags = ["--root=.", "--force", "--display=verbose", "-j", "2"];
  return check(name, { command: ["dune", "build", ...flags, ...args] },
    "dune", ["build", ...flags, ...args], minutes, {}, stageDeadline);
}

function verifySeatbelt() {
  const denied = path.join(process.env.TMPDIR, "seatbelt-sentry-denied");
  const profile = `(version 1) (allow default) (deny file-write* (literal "${denied}"))`;
  check("seatbelt-allow", {}, "/usr/bin/sandbox-exec", ["-p", profile, "/usr/bin/true"], 1);
  const result = spawnSync("/usr/bin/sandbox-exec", ["-p", profile, "/usr/bin/touch", denied],
    { timeout: remainingBudget(deadline, 60_000) });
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
  for (const name of stagedHelpPrograms)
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

export function formatterInputs(paths) {
  return paths.some((file) => /\.mli?$/.test(file) ||
    /(?:^|\/)\.ocamlformat(?:-ignore|-enable)?$/.test(file) ||
    file.startsWith("tooling/formatter/") ||
    [".github/ci-toolchain.json", ".github/scripts/darwin-tiers.mjs", "scripts/check-ocamlformat.py"].includes(file));
}

function verifyFormatter() {
  const mergeBase = source === "audit"
    ? system("/usr/bin/git", ["rev-parse", `${revision}^1`])
    : system("/usr/bin/git", ["merge-base", revision, base]);
  if (source !== "audit" && !formatterInputs(system("/usr/bin/git",
    ["diff", "--name-only", "--no-renames", "-z", mergeBase, revision, "--"]).split("\0"))) {
    summary.tiers.push({ name: "formatter", result: "not-selected", baseline: mergeBase, seconds: 0 });
    save();
    return;
  }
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
  const version = system(formatter, ["--version"]);
  if (version !== "0.28.1") throw new Error("Unexpected Darwin formatter version");
  const { outcome, log } = check("formatter", { baseline: mergeBase, version },
    "/usr/bin/python3", ["scripts/check-ocamlformat.py", "--formatter", formatter, "--base", mergeBase], 5);
  outcome.summary = fs.readFileSync(log, "utf8").split("\n").find((line) => /^ocamlformat 0\.28\.1 checked \d+ files, /.test(line));
  save();
}

const nativeTargets = new Set([
  "@@test/chatml_git_host/runtest", "@@test/project_source_host/runtest",
  "@@test/bounded_process/runtest", "@@test/private_storage/runtest", "@@test/helper_qualification/runtest",
]);

export function normalTargets(normal) {
  if (new Set(normal).size !== normal.length || [...nativeTargets].some((alias) => !normal.includes(alias)))
    throw new Error("Normal inventory has duplicates or misses a required native fixture target");
  return normal.map((alias) => ({
    alias, tier: nativeTargets.has(alias) ? "native" : "normal", result: "not-run",
  }));
}

function verifyNormalTargets() {
  for (const [tier, limit] of [["native", 35], ["normal", 90]]) {
    const stageDeadline = Math.min(deadline, Date.now() + limit * 60_000);
    for (const [index, entry] of summary.normalTargets.entries()) {
      if (entry.tier !== tier) continue;
      const name = `${tier}-${index}`;
      try {
        dune(name, [entry.alias], limit, stageDeadline);
        entry.result = "pass";
      } catch (error) {
        if (summary.tiers.at(-1)?.name === name) entry.result = "failed";
        throw error;
      } finally {
        save();
      }
    }
  }
}

async function main() {
  if (!/^[a-f0-9]{40}$/.test(revision ?? "") || !/^[a-f0-9]{40}$/.test(base ?? ""))
    throw new Error("Darwin tiers require immutable candidate and base revisions");
  summary.normalTargets = normalTargets(discoverInventory().map(({ alias }) => alias));
  save();
  verifySeatbelt();
  verifyBuild();
  await checkedInstall();
  dune("docs", ["@agent-docs-check"], 20);
  await verifyE2e();
  verifyNormalTargets();
  verifyFormatter();
}

if (process.argv[1] && path.resolve(process.argv[1]) === new URL(import.meta.url).pathname)
  await main();
