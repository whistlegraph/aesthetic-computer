// tectonic.mjs — the TeX engine Aesel carries for papers.
//
// Tectonic is XeTeX, BibTeX and xdvipdfmx in one Rust binary that fetches TeX
// packages on first use, so a paper builds without a TeX Live install. A
// Tectonic or XeLaTeX already on PATH wins; otherwise Aesel downloads the
// pinned release below into ~/.local/share/aesel/toolchains, checks it against
// the SHA-256 GitHub publishes, and keeps it. Linux takes the static musl
// build, which needs no system libraries.
import { createHash } from "node:crypto";
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { access, chmod, mkdir, mkdtemp, rename, rm, writeFile } from "node:fs/promises";
import { constants } from "node:fs";
import { delimiter, join, resolve } from "node:path";
import { toolchainsDir } from "../paths.mjs";

const execute = promisify(execFile);
export const VERSION = "0.17.0";
const RELEASE = `https://github.com/tectonic-typesetting/tectonic/releases/download/tectonic%40${VERSION}/`;
// Archive name and SHA-256 per platform, from the release's published digests.
const BUILDS = {
  "darwin-arm64": ["aarch64-apple-darwin.tar.gz", "a3f1cac7c5678f01661a92212f58480ae3b0634115d880dbc59e2953ded45667"],
  "darwin-x64": ["x86_64-apple-darwin.tar.gz", "7c90ef5b6ddb1eb1937e4337add5237b79338e4b9676459fa91187d24d6cdf80"],
  "linux-x64": ["x86_64-unknown-linux-musl.tar.gz", "8533d07f9ccbd7a65824b9e0459041bca34af1eb33daba48f59215593753a3b7"],
  "linux-arm64": ["aarch64-unknown-linux-musl.tar.gz", "b10954a95404f3ab2328d2fa59a5ebab8e657f893fab096f98be8db7c0c979b8"],
  "win32-x64": ["x86_64-pc-windows-msvc.zip", "f61ce51f0b0ade1015b7de7ef368541c5424e9756ecbd0d7af97d6d48030845f"],
};

const exe = (name, platform = process.platform) => (platform === "win32" ? `${name}.exe` : name);
export const carriedPath = (options = {}) => join(toolchainsDir(options), `tectonic-${VERSION}`, exe("tectonic", options.platform));

async function executable(path) {
  try { await access(path, constants.X_OK); return true; } catch { return false; }
}

export async function onPath(name, env = process.env) {
  for (const directory of (env.PATH || "").split(delimiter)) {
    if (!directory) continue;
    const path = resolve(directory, exe(name));
    if (await executable(path)) return path;
  }
  return null;
}

// Download, verify and unpack the pinned Tectonic. Returns its path.
export async function fetchTectonic({ platform = process.platform, arch = process.arch, fetcher = fetch, ...options } = {}) {
  const build = BUILDS[`${platform}-${arch}`];
  if (!build) throw new Error(`No Tectonic ${VERSION} build for ${platform}-${arch}. Install Tectonic or XeLaTeX on PATH.`);
  const [suffix, sha256] = build;
  const target = carriedPath({ ...options, platform });
  const home = join(target, "..");
  await mkdir(join(home, ".."), { recursive: true });
  const work = await mkdtemp(join(home, "..", ".tectonic-"));
  try {
    const response = await fetcher(RELEASE + `tectonic-${VERSION}-${suffix}`);
    if (!response.ok) throw new Error(`Tectonic download failed: HTTP ${response.status}.`);
    const bytes = Buffer.from(await response.arrayBuffer());
    const got = createHash("sha256").update(bytes).digest("hex");
    if (got !== sha256) throw new Error(`Tectonic download failed its checksum (got ${got}).`);
    const archive = join(work, suffix.endsWith(".zip") ? "t.zip" : "t.tar.gz");
    await writeFile(archive, bytes);
    // bsdtar (macOS, Windows 10+) reads zip too; GNU tar reads the Linux tarball.
    await execute("tar", ["-xf", archive, "-C", work]);
    const binary = join(work, exe("tectonic", platform));
    await chmod(binary, 0o755);
    await rm(home, { recursive: true, force: true });
    await mkdir(home, { recursive: true });
    await rename(binary, target);
    return target;
  } finally {
    await rm(work, { recursive: true, force: true });
  }
}

// The engine for a build: { engine: "tectonic" | "xelatex", path }.
// Preference "auto" tries Tectonic on PATH, the carried Tectonic, XeLaTeX,
// then downloads Tectonic.
export async function texEngine(preference = "auto", { download = true, ...options } = {}) {
  if (!["auto", "tectonic", "xelatex"].includes(preference)) throw new Error("Unknown paper compiler.");
  if (preference !== "xelatex") {
    const path = (await onPath("tectonic", options.env)) || ((await executable(carriedPath(options))) ? carriedPath(options) : null);
    if (path) return { engine: "tectonic", path };
  }
  if (preference !== "tectonic") {
    const path = await onPath("xelatex", options.env);
    if (path) return { engine: "xelatex", path };
  }
  if (preference !== "xelatex" && download) return { engine: "tectonic", path: await fetchTectonic(options) };
  throw new Error("Paper build requires Tectonic or XeLaTeX. Install one on PATH; this PDF is not built.");
}

// `aesel tex` from a shell: print the engine, fetching Tectonic if needed.
if (process.argv[1] && import.meta.url === new URL(`file://${process.argv[1]}`).href) {
  texEngine(process.argv[2] || "auto").then(
    (found) => console.log(`${found.engine} ${found.path}`),
    (error) => { console.error(error.message); process.exit(1); },
  );
}
