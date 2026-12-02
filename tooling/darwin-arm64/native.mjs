import { createHash } from "node:crypto";
import fs from "node:fs";
import { pipeline } from "node:stream/promises";
import path from "node:path";

export async function sha256(file) {
  const hash = createHash("sha256");
  for await (const chunk of fs.createReadStream(file)) hash.update(chunk);
  return hash.digest("hex");
}

export async function verifyArchive(file, input) {
  const stat = fs.lstatSync(file);
  if (!stat.isFile() || stat.size !== input.archiveBytes ||
      await sha256(file) !== input.archiveSha256)
    throw new Error(`Archive size or SHA-256 mismatch: ${file}`);
}

async function downloadUrl(input) {
  if (input.url) return { url: input.url, options: {} };
  const query = new URLSearchParams({
    service: "ghcr.io", scope: `repository:${input.repository}:pull`,
  });
  const response = await fetch(`https://ghcr.io/token?${query}`);
  if (!response.ok) throw new Error(`GHCR token request failed: HTTP ${response.status}`);
  const { token } = await response.json();
  if (!token) throw new Error("GHCR token response was empty");
  return {
    url: `https://ghcr.io/v2/${input.repository}/blobs/sha256:${input.archiveSha256}`,
    options: { headers: { Authorization: `Bearer ${token}` } },
  };
}

export async function acquireArchive(input, destination, cache) {
  if (cache) {
    const source = path.join(cache, path.basename(destination));
    // Consume the private copy that was checked, even if the cache is writable.
    if (!fs.lstatSync(source).isFile()) throw new Error(`Expected a regular archive: ${source}`);
    fs.copyFileSync(source, destination, fs.constants.COPYFILE_EXCL);
  } else {
    const { url, options } = await downloadUrl(input);
    const response = await fetch(url, options);
    if (!response.ok || !response.body)
      throw new Error(`Archive download failed: HTTP ${response.status} (${url})`);
    const limited = async function* (source) {
      let bytes = 0;
      for await (const chunk of source) {
        bytes += chunk.length;
        if (bytes > input.archiveBytes) throw new Error(`Oversize archive: ${url}`);
        yield chunk;
      }
    };
    await pipeline(response.body, limited, fs.createWriteStream(destination, { flags: "wx" }));
  }
  await verifyArchive(destination, input);
}

const gccRuntime = [
  "libgcc_s.1.1.dylib", "libgfortran.5.dylib", "libgomp.1.dylib", "libquadmath.0.dylib",
].map((file) => `lib/gcc/current/${file}`);
const packageConfigs = ["openblas", "gmp", "oniguruma", "libpcre", "openssl", "libffi", "zlib", "libzstd"];
const systemImage = (name) => name.startsWith("/usr/lib/") || name.startsWith("/System/Library/");
const compareVersion = (a, b) => {
  const left = a.split(".").map(Number);
  const right = b.split(".").map(Number);
  for (let i = 0; i < Math.max(left.length, right.length); i++) {
    const delta = (left[i] ?? 0) - (right[i] ?? 0);
    if (delta) return delta;
  }
  return 0;
};

export function libraries(file, run) {
  return run("/usr/bin/otool", ["-L", file]).split("\n")
    .map((line) => /^\s+(.+) \(compatibility version /.exec(line)?.[1]).filter(Boolean);
}

export function describeImage(file, run, target, allowed) {
  const arch = run("/usr/bin/lipo", ["-archs", file]);
  if (arch !== "arm64") throw new Error(`Expected native arm64 image: ${file} (${arch})`);
  const build = run("/usr/bin/vtool", ["-show-build", file]);
  const minimum = /^\s*(?:minos|version)\s+([\d.]+)\s*$/m.exec(build)?.[1];
  if (!minimum || compareVersion(minimum, target) > 0)
    throw new Error(`Image does not meet deployment target ${target}: ${file} (${minimum})`);
  const dependencies = libraries(file, run);
  for (const dependency of dependencies) {
    if (!systemImage(dependency) && !allowed(dependency))
      throw new Error(`Unexpected native dependency in ${file}: ${dependency}`);
  }
  return { arch, minimum, dependencies };
}

function images(kegs, native) {
  const selected = [];
  for (const [formula, keg] of kegs) {
    const directories = formula === "gcc" ? ["lib/gcc/current"] : ["lib"];
    if (formula === "openssl@3") directories.push("lib/engines-3", "lib/ossl-modules");
    for (const directory of directories) {
      for (const file of fs.readdirSync(path.join(keg, directory), { withFileTypes: true })) {
        if (file.isFile() && file.name.endsWith(".dylib")) {
          selected.push(path.join(keg, directory, file.name));
        }
      }
    }
  }
  selected.push(path.join(kegs.get("pkgconf"), "bin/pkgconf"));
  fs.symlinkSync(path.relative(path.join(native, "bin"), selected.at(-1)), path.join(native, "bin/pkg-config"));
  return selected.sort();
}

function rebaseNative(images, native, run, target) {
  const identifiers = new Map();
  for (const image of images) {
    const arch = run("/usr/bin/lipo", ["-archs", image]);
    if (arch !== "arm64") {
      const thin = `${image}.arm64`;
      run("/usr/bin/lipo", [image, "-thin", "arm64", "-output", thin]);
      fs.renameSync(thin, image);
    }
    if (!image.endsWith(".dylib")) continue;
    const identifier = run("/usr/bin/otool", ["-D", image]).split("\n")[1]?.trim();
    // OpenSSL loadable modules have no LC_ID_DYLIB.
    if (!identifier) continue;
    const basename = path.basename(identifier);
    if (identifiers.has(basename)) throw new Error(`Ambiguous native library name: ${basename}`);
    const local = path.join(path.dirname(image), basename);
    if (fs.realpathSync(local) !== image) throw new Error(`Unexpected library alias: ${local}`);
    identifiers.set(basename, local);
  }
  return images.map((image) => {
    const arguments_ = [];
    const identifier = run("/usr/bin/otool", ["-D", image]).split("\n")[1]?.trim();
    if (identifier) arguments_.push("-id", identifiers.get(path.basename(identifier)));
    for (const dependency of new Set(libraries(image, run))) {
      if (systemImage(dependency) || dependency === identifier) continue;
      const local = identifiers.get(path.basename(dependency));
      if (!local) throw new Error(`Unpinned native reference in ${image}: ${dependency}`);
      const relative = path.relative(path.dirname(image), local);
      arguments_.push("-change", dependency, `@loader_path/${relative}`);
    }
    const loads = run("/usr/bin/otool", ["-l", image]);
    for (const [, rpath] of loads.matchAll(/cmd LC_RPATH\n[^\n]+\n\s+path (.+) \(offset /g)) {
      if (rpath !== "@loader_path") arguments_.push("-delete_rpath", rpath);
    }
    fs.chmodSync(image, Number(fs.statSync(image).mode & 0o777) | 0o200);
    if (arguments_.length) run("/usr/bin/install_name_tool", [...arguments_, image]);
    run("/usr/bin/codesign", ["--force", "--sign", "-", image]);
    run("/usr/bin/codesign", ["--verify", image]);
    const approved = new Set(identifiers.values());
    const allowed = (name) => approved.has(name) ||
      (name.startsWith("@loader_path/") &&
        approved.has(path.resolve(path.dirname(image), name.slice("@loader_path/".length))));
    return { path: path.relative(native, image), ...describeImage(image, run, target, allowed) };
  });
}

export function relocatePackageConfig(original, kegs, native) {
  return original
    .replaceAll(/@@HOMEBREW_PREFIX@@\/opt\/([^/\s"']+)/g, (_, formula) => {
      const keg = kegs.get(formula);
      if (!keg) throw new Error(`Unselected opt keg in package-config metadata: ${formula}`);
      return keg;
    })
    .replaceAll("@@HOMEBREW_CELLAR@@", path.join(native, "Cellar"))
    .replaceAll("@@HOMEBREW_PREFIX@@", native)
    .replace(/^omp_opt=-fopenmp$/m, "omp_opt=");
}

export function checkPackageSearchDirectories(name, flags, roots) {
  const within = (root, directory) =>
    directory === root || directory.startsWith(root + path.sep);
  const allowed = (directory) => roots.some((root) => within(root, path.normalize(directory)));
  const realRoots = roots.map((root) => fs.realpathSync(root));

  // pkgconf backslash-escapes whitespace in a compiler argument.
  for (const flag of flags.match(/(?:\\.|[^\\\s])+/g) ?? []) {
    if (!/^-[ILF]/.test(flag)) continue;
    const directory = flag.slice(2).replace(/\\(.)/g, "$1");
    if (!path.isAbsolute(directory) || !allowed(directory) ||
        !fs.statSync(directory, { throwIfNoEntry: false })?.isDirectory() ||
        !realRoots.some((root) => within(root, fs.realpathSync(directory)))) {
      throw new Error(`Unapproved pkg-config search directory for ${name}: ${directory}`);
    }
  }
}

function writePackageConfigs(kegs, native, sdk) {
  const destination = path.join(native, "pkgconfig");
  for (const [formula, keg] of kegs) {
    if (formula === "gcc") continue;
    const source = path.join(keg, "lib/pkgconfig");
    for (const entry of fs.readdirSync(source).filter((name) => name.endsWith(".pc"))) {
      const original = fs.readFileSync(path.join(source, entry), "utf8");
      const relocated = relocatePackageConfig(original, kegs, native);
      if (/@@HOMEBREW_|\/opt\/homebrew/.test(relocated))
        throw new Error(`Ambient package-config setting in ${entry}`);
      fs.writeFileSync(path.join(destination, entry), relocated, { flag: "wx" });
    }
  }
  const zlibHeader = path.join(sdk, "usr/include/zlib.h");
  const version = /^#define ZLIB_VERSION "([\d.]+)"/m.exec(fs.readFileSync(zlibHeader, "utf8"))?.[1];
  if (!version || !fs.statSync(path.join(sdk, "usr/lib/libz.tbd")).isFile())
    throw new Error("Selected Apple SDK does not provide zlib");
  fs.writeFileSync(path.join(destination, "zlib.pc"),
    `Name: zlib\nDescription: Apple SDK zlib\nVersion: ${version}\nLibs: -lz\n`, { flag: "wx" });
  return version;
}

export async function provisionNative(entries, ctx, run) {
  const { native, downloads, sku, archives } = ctx;
  const cellar = path.join(native, "Cellar");
  const kegs = new Map();
  for (const entry of entries) {
    const { formula, packageVersion, archiveSha256 } = entry;
    const archive = path.join(downloads, `${archiveSha256}.tar.gz`);
    await acquireArchive(entry, archive, archives);
    const prefix = `${formula}/${packageVersion}`;
    const files = run("/usr/bin/tar", ["-tzf", archive], { maxBuffer: 8 * 1024 * 1024 }).split("\n");
    if (!files.length || files.some((file) =>
      (file !== prefix && file !== `${prefix}/` && !file.startsWith(`${prefix}/`)) ||
      file.split("/").includes("..")))
      throw new Error(`Unexpected bottle member in ${archive}`);
    const selected = formula === "gcc" ? gccRuntime.map((file) => `${prefix}/${file}`) : [];
    run("/usr/bin/tar", ["--no-same-owner", "-xzf", archive, "-C", cellar, ...selected]);
    kegs.set(formula, path.join(cellar, prefix));
  }
  const nativeImages = rebaseNative(images(kegs, native), native, run, sku.target);
  const zlib = writePackageConfigs(kegs, native, sku.path);
  const pkgConfig = path.join(native, "bin/pkg-config");
  const versions = {};
  for (const name of packageConfigs) versions[name] = run(pkgConfig, ["--modversion", name]);
  const env = { ...ctx.env, PKG_CONFIG_ALLOW_SYSTEM_CFLAGS: "1", PKG_CONFIG_ALLOW_SYSTEM_LIBS: "1" };
  const configs = {};
  for (const file of fs.readdirSync(path.join(native, "pkgconfig")).sort()) {
    const name = path.basename(file, ".pc");
    for (const mode of [[], ["--static"]]) {
      const flags = run(pkgConfig, [...mode, "--cflags", "--libs", name], { env });
      if (flags.includes("/opt/homebrew") || flags.includes("@@HOMEBREW_"))
        throw new Error(`Ambient pkg-config flags for ${name}: ${flags}`);
      checkPackageSearchDirectories(name, flags, [native, sku.path]);
    }
    configs[file] = await sha256(path.join(native, "pkgconfig", file));
  }
  for (const entry of nativeImages) entry.sha256 = await sha256(path.join(native, entry.path));
  return { versions, zlib, configs, images: nativeImages };
}
