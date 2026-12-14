// browser.mjs — the web browser Aesel carries for agents.
//
// Lightpanda is a headless browser built for machines: V8 and a DOM, no
// painting, about 40 MB of memory a page. It reads pages as Markdown or an
// accessibility tree, clicks and fills forms, and speaks MCP itself. A
// `lightpanda` already on PATH wins; otherwise Aesel downloads the pinned
// release below into ~/.local/share/aesel/toolchains, checks it against the
// SHA-256 GitHub publishes, and keeps it. It cannot draw WebGL or WebGPU, so
// pictures of Rax and other canvas pieces still need Chrome.
import { createHash } from "node:crypto";
import { access, chmod, mkdir, mkdtemp, rename, rm, writeFile } from "node:fs/promises";
import { constants } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { toolchainsDir } from "./paths.mjs";
import { onPath } from "./media/tectonic.mjs";

export const VERSION = "1.0.8";
const RELEASE = `https://github.com/lightpanda-io/browser/releases/download/${VERSION}/`;
// Asset name and SHA-256 per platform, from the release's published digests.
const BUILDS = {
  "darwin-arm64": ["lightpanda-aarch64-macos", "578eb55965017feace732b29dbdab4071cddaadb2b6c45e38a0b86421044f774"],
  "darwin-x64": ["lightpanda-x86_64-macos", "33569afbbd53eeea26f883abdc8e5de454620e2f84ed3fac43fcfd88dcf6ea00"],
  "linux-x64": ["lightpanda-x86_64-linux", "7352e539aa1e2f86355a1e29f07c93f39567302f183f0bc2ec36ffc6f1792eaa"],
  "linux-arm64": ["lightpanda-aarch64-linux", "9f43f78b8737c4ac37b031a48b2943a9d81680a2c54bdca91d3db21517a981c8"],
};

export const carriedPath = (options = {}) => join(toolchainsDir(options), `lightpanda-${VERSION}`, "lightpanda");

async function executable(path) {
  try { await access(path, constants.X_OK); return true; } catch { return false; }
}

// Download and verify the pinned Lightpanda. Returns its path.
export async function fetchLightpanda({ platform = process.platform, arch = process.arch, fetcher = fetch, ...options } = {}) {
  const build = BUILDS[`${platform}-${arch}`];
  if (!build) throw new Error(`No Lightpanda ${VERSION} build for ${platform}-${arch}. Install lightpanda on PATH.`);
  const [asset, sha256] = build;
  const target = carriedPath(options);
  const home = join(target, "..");
  await mkdir(join(home, ".."), { recursive: true });
  const work = await mkdtemp(join(home, "..", ".lightpanda-"));
  try {
    const response = await fetcher(RELEASE + asset);
    if (!response.ok) throw new Error(`Lightpanda download failed: HTTP ${response.status}.`);
    const bytes = Buffer.from(await response.arrayBuffer());
    const got = createHash("sha256").update(bytes).digest("hex");
    if (got !== sha256) throw new Error(`Lightpanda download failed its checksum (got ${got}).`);
    const binary = join(work, "lightpanda");
    await writeFile(binary, bytes);
    await chmod(binary, 0o755);
    await rm(home, { recursive: true, force: true });
    await mkdir(home, { recursive: true });
    await rename(binary, target);
    return target;
  } finally {
    await rm(work, { recursive: true, force: true });
  }
}

// PATH, then the carried copy, then a download.
export async function lightpandaPath({ download = true, ...options } = {}) {
  const found = (await onPath("lightpanda", options.env)) || ((await executable(carriedPath(options))) ? carriedPath(options) : null);
  if (found) return found;
  if (download) return fetchLightpanda(options);
  throw new Error("Lightpanda is not installed.");
}

// The MCP tools Aesel offers. Left out: getEnv and login read credentials
// from the environment, and download, save and run write files.
export const TOOLS = [
  "goto", "search", "markdown", "html", "screenshot", "links", "evaluate", "extract", "tree", "nodeDetails",
  "interactiveElements", "structuredData", "detectForms", "click", "fill", "scroll", "waitForSelector",
  "waitForScript", "waitForState", "hover", "press", "selectOption", "setChecked", "findElement",
  "consoleLogs", "getUrl", "getCookies", "popups", "pageTools", "callPageTool", "classify", "acceptCookies",
  "session_new", "session_list", "session_close",
];

// The browser runs with a bare environment: no keys or tokens reach pages,
// and Lightpanda's usage telemetry is off.
export function browserEnv(env = process.env) {
  const keep = ["HOME", "PATH", "LANG", "TZ", "TMPDIR", "XDG_CACHE_HOME", "SSL_CERT_FILE", "SSL_CERT_DIR"];
  return { ...Object.fromEntries(keep.filter((key) => env[key]).map((key) => [key, env[key]])), LIGHTPANDA_DISABLE_TELEMETRY: "true" };
}
// The stdio MCP server that starts it (browser-mcp.mjs), or null when
// AESEL_BROWSER=off.
export function browserServer(environment = {}) {
  if ((environment.AESEL_BROWSER ?? process.env.AESEL_BROWSER) === "off") return null;
  return { command: process.execPath, args: [fileURLToPath(new URL("./browser-mcp.mjs", import.meta.url))],
    ...(process.versions.electron ? { env: { ELECTRON_RUN_AS_NODE: "1" } } : {}) };
}
export const browserArgs = () => ["mcp", "--tools", TOOLS.join(","), "--log-level", "fatal"];
