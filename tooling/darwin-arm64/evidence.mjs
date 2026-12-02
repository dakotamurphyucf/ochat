import { createHash } from "node:crypto";
import fs from "node:fs";
import { constants } from "node:os";
import path from "node:path";
import { describeImage, sha256 } from "./native.mjs";

function within(root, file) {
  const relative = path.relative(root, file);
  return relative !== ".." && !relative.startsWith(`..${path.sep}`) && !path.isAbsolute(relative);
}

export const stagedHelpPrograms = [
  "ochat", "chat-tui", "chatml-repl", "ochat-agent-server", "ochat-agent-stdio",
];

export function trustedApplePath(developer, file, kind, owners) {
  if (!path.isAbsolute(file) || path.normalize(file) !== file || !within(developer, file))
    throw new Error(`Apple tool path is outside the selected developer directory: ${file}`);
  const canonical = fs.realpathSync(file);
  if (!within(developer, canonical))
    throw new Error(`Apple tool path resolves outside the selected developer directory: ${file}`);

  const pending = new Set([file, canonical]);
  const checked = new Set();
  for (const leaf of pending) {
    for (let item = leaf; within(developer, item); item = path.dirname(item)) {
      if (checked.has(item)) break;
      checked.add(item);
      const info = fs.lstatSync(item);
      const isAlias = info.isSymbolicLink();
      if (!owners.has(info.uid) || (!isAlias && (info.mode & 0o022) !== 0))
        throw new Error(`Untrusted owner or permissions on Apple tool path: ${item}`);
      if (isAlias) {
        const next = path.resolve(path.dirname(item), fs.readlinkSync(item));
        if (!within(developer, next))
          throw new Error(`Apple tool alias escapes the selected developer directory: ${item}`);
        pending.add(next);
      }
      if (item === developer) break;
    }
  }
  const info = fs.statSync(canonical);
  if (kind === "executable" ? (!info.isFile() || (info.mode & 0o111) === 0) : !info.isDirectory())
    throw new Error(`Unexpected Apple tool path object: ${file}`);
  return canonical;
}

// Bind both the link spelling and its final destination. All targets must be
// inside the hashed set. Directory aliases and hard links need no special trust.
export async function fingerprintTree(directory, roots = ["."]) {
  const root = fs.realpathSync(directory);
  const selected = roots.map((name) => path.join(root, name));
  const hash = createHash("sha256");
  let files = 0;
  let links = 0;
  let bytes = 0;
  async function visit(file) {
    const stat = fs.lstatSync(file);
    const relative = path.relative(root, file);
    const mode = stat.mode & 0o777;
    let entry;
    if (stat.isSymbolicLink()) {
      const link = fs.readlinkSync(file);
      const next = path.resolve(path.dirname(file), link);
      const target = fs.realpathSync(file);
      if (![next, target].every((value) => selected.some((covered) => within(covered, value))))
        throw new Error(`Unsealed input alias: ${file} -> ${link}`);
      entry = [relative, "symlink", link, path.relative(root, target)];
      links++;
    } else if (stat.isDirectory()) {
      hash.update(JSON.stringify([relative, "directory", mode]) + "\n");
      for (const name of fs.readdirSync(file).sort()) await visit(path.join(file, name));
      return;
    } else if (stat.isFile()) {
      entry = [relative, "file", mode, stat.size, await sha256(file)];
      files++;
      bytes += stat.size;
    } else {
      throw new Error(`Unsupported input entry: ${file}`);
    }
    hash.update(JSON.stringify(entry) + "\n");
  }
  for (const file of selected.sort()) await visit(file);
  return { sha256: hash.digest("hex"), files, links, bytes };
}

const machOMagic = new Set([
  0xfeedface, 0xcefaedfe, 0xfeedfacf, 0xcffaedfe, 0xcafebabe, 0xbebafeca, 0xcafebabf, 0xbfbafeca,
]);

export async function describeInstalled(entry, root, run, target, allowed) {
  const reference = fs.realpathSync(root);
  const stat = fs.lstatSync(entry);
  const file = fs.realpathSync(entry);
  if (!within(reference, file) || !fs.statSync(file).isFile())
    throw new Error(`Installed entry leaves its qualified build tree: ${entry}`);
  const header = Buffer.alloc(512);
  const handle = fs.openSync(file, "r");
  let length;
  try { length = fs.readSync(handle, header); }
  finally { fs.closeSync(handle); }
  const content = {
    name: path.basename(entry), source: path.relative(reference, file),
    alias: stat.isSymbolicLink() ? fs.readlinkSync(entry) : null, sha256: await sha256(file),
    mode: fs.statSync(file).mode & 0o777,
  };
  if (length >= 4 && machOMagic.has(header.readUInt32BE())) {
    return { ...content, kind: "mach-o", ...describeImage(file, run, target, allowed) };
  }
  const line = header.subarray(0, length).toString("utf8").split("\n", 1)[0];
  if (/^#!\s*\/[^\r\n]+$/.test(line)) {
    return { ...content, kind: "script", interpreter: line.slice(2).trim() };
  }
  throw new Error(`Unrecognized installed bin entry: ${entry}`);
}

export function reportedOsDistribution(readGlobalVariables) {
  const rows = readGlobalVariables().split(/\r?\n/)
    .filter((line) => /^os-distribution(?:[ \t]|$)/.test(line));
  if (!rows.length) return null;
  const value = /^os-distribution[ \t]*([^#]*?)[ \t]*(?:#.*)?$/.exec(rows[0])?.[1];
  if (rows.length !== 1 || value === undefined || !/^[a-zA-Z0-9_.-]*$/.test(value))
    throw new Error("Unexpected os-distribution in opam global variable listing");
  return value || null;
}

export function commandStatus({ status, signal, error }) {
  if (error) throw error;
  if (status !== null) return status;
  const signalNumber = constants.signals[signal];
  if (signalNumber) return 128 + signalNumber;
  throw new Error("No status received from launched command");
}
