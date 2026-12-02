import { createHash } from "node:crypto";
import fs from "node:fs";
import path from "node:path";

export const sourceRepository = {
  name: "ochat-darwin-sources",
  path: "tooling/darwin-arm64/opam-sources",
};

export function checkSourceRepository(checkout, spec, upstreamPins, versions) {
  const root = path.join(checkout, sourceRepository.path);
  const names = Object.keys(upstreamPins).sort();
  if (Object.keys(spec.packages).sort().join("\n") !== names.join("\n"))
    throw new Error("Darwin archive repository must cover exactly the shared source pins");

  const files = { repo: spec.repoSha256 };
  const packages = [];
  for (const name of names) {
    const packageSpec = spec.packages[name];
    const id = `${name}.${versions[name]}`;
    if (!versions[name] || packageSpec.upstream !== upstreamPins[name])
      throw new Error(`Darwin archive source must match the shared source pin: ${id}`);
    const file = `packages/${name}/${id}/opam`;
    files[file] = packageSpec.opamSha256;
    packages.push({ id, file, ...packageSpec });
  }
  const owl = spec.owl;
  if (versions.owl !== owl.version)
    throw new Error("Darwin Owl patch must match the locked Owl version");
  const owlId = `owl.${owl.version}`;
  const owlFile = `packages/owl/${owlId}/opam`;
  files[owlFile] = owl.opamSha256;
  files[`packages/owl/${owlId}/files/darwin-private-openblas.patch`] = owl.patchSha256;
  packages.push({
    id: owlId, file: owlFile, upstream: owl.upstream, patchSha256: owl.patchSha256,
    opamSha256: owl.opamSha256, upstreamOpamSha256: owl.upstreamOpamSha256,
  });
  const directories = new Set();
  for (const file of Object.keys(files)) {
    for (let parent = path.dirname(file); parent !== "."; parent = path.dirname(parent))
      directories.add(parent);
  }
  if (!fs.lstatSync(root).isDirectory()) throw new Error("Darwin archive repository must be a directory");
  const seen = new Set();
  for (const entry of fs.readdirSync(root, { recursive: true, withFileTypes: true })) {
    const relative = path.relative(root, path.join(entry.parentPath, entry.name));
    if (entry.isDirectory() && directories.has(relative)) continue;
    if (!entry.isFile() || !Object.hasOwn(files, relative))
      throw new Error(`Unexpected Darwin archive repository entry: ${relative}`);
    const bytes = fs.readFileSync(path.join(root, relative));
    if (createHash("sha256").update(bytes).digest("hex") !== files[relative])
      throw new Error(`Darwin archive repository SHA-256 mismatch: ${relative}`);
    seen.add(relative);
  }
  if (seen.size !== Object.keys(files).length) throw new Error("Incomplete Darwin archive repository");
  return { packages, files: Object.keys(files).sort() };
}
