// An installed Aesel releases its own edits, with no checkout on the machine.
//
// Aesel can patch the copy it runs from (a Windows sound path, a new key
// sound). Before this those edits were stranded: the install has no .git, so
// there was nothing to commit and `ac-deploy` had nothing to release. The
// install does know the commit it was packed from (install.json), which is
// enough: the server says what every file was at that commit, this finds the
// ones that differ, and sends only those to be committed on main and packed
// (system/netlify/functions/aesel-self-release.mjs).
//
// The request is signed by this machine's release key (device-key.mjs). A
// signed-in maintainer on a machine that was never enrolled releases nothing.
import { createHash } from "node:crypto";
import { existsSync, readFileSync, readdirSync, statSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { ACSession } from "./ac-session.mjs";
import { envelope, loadDevice } from "./device-key.mjs";

const ORIGIN = "https://aesthetic.computer";
const HERE = join(dirname(fileURLToPath(import.meta.url)), "..");
const ROOTS = ["src", "shell", "bin", "layouts", "workshop"];
const blobId = (bytes) => createHash("sha1").update("blob " + bytes.length + "\0").update(bytes).digest("hex");

// The same rule the server applies (selfPath there): text sources, no dotfiles.
export function selfPath(path) {
  const parts = path.split("/");
  if (path.length > 200 || parts[0] !== "aesel" || !ROOTS.includes(parts[1]) || parts.some((part) => !/^[\w][\w.-]*$/.test(part))) return false;
  return /\.(?:mjs|js|py|txt|md|json|sh|fish|ps1|css|html)$/.test(path) || (parts[1] === "bin" && parts.length === 3 && /^[\w-]+$/.test(parts[2]));
}

function walk(root, relative, found) {
  let names = [];
  try { names = readdirSync(join(root, relative)); } catch { return; }
  for (const name of names) {
    if (name.startsWith(".") || name === "node_modules" || name === "__pycache__") continue;
    const path = `${relative}/${name}`, stat = statSync(join(root, path), { throwIfNoEntry: false });
    if (stat?.isDirectory()) walk(root, path, found);
    else if (stat?.isFile() && stat.size <= 1024 * 1024 && selfPath("aesel/" + path)) found.push(path);
  }
}

// Files in the install that differ from the release it was unpacked from.
// A Windows editor may have rewritten line ends; the repository keeps LF, so
// a file that is the same once CRLF is folded is not an edit.
export function changedFiles(root, base) {
  const local = [];
  for (const folder of ROOTS) walk(root, folder, local);
  const files = [];
  for (const path of local.sort()) {
    const name = "aesel/" + path, before = base[name] || null;
    const raw = readFileSync(join(root, path));
    if (raw.includes(0) || blobId(raw) === before) continue;
    const source = raw.toString("utf8").replace(/\r\n/g, "\n");
    if (source.includes("\r") || blobId(Buffer.from(source)) === before) continue;
    files.push({ path: name, before, source });
  }
  return files;
}

export function installStamp(root = HERE) {
  try {
    const stamp = JSON.parse(readFileSync(join(root, "install.json"), "utf8"));
    if (/^[a-f0-9]{40}$/.test(stamp.commit || "")) return stamp;
  } catch {}
  return null;
}
export const isInstall = (root = HERE) => !!installStamp(root) && !existsSync(join(root, "..", ".git"));

export async function deploySelf(title, { session = new ACSession(), root = HERE, fetch = globalThis.fetch, device = loadDevice(), onProgress = () => {}, wait = (ms) => new Promise((done) => setTimeout(done, ms)) } = {}) {
  const stamp = installStamp(root);
  if (!stamp) throw new Error("This Aesel is a checkout, not an install. Release it with ac-deploy aesel.");
  if (typeof title !== "string" || !title.trim()) throw new Error('Say what changed: aesel deploy self "typing sounds on Windows"');
  if (!device) throw new Error("This machine has no release key yet. Run: aesel device");
  async function request(body) {
    const response = await fetch(ORIGIN + "/api/aesel-self-release", { method: "POST", redirect: "error", signal: AbortSignal.timeout(180000),
      headers: { Authorization: "Bearer " + (await session.token()), "Content-Type": "application/json" }, body: JSON.stringify(body) });
    const result = await response.json().catch(() => ({}));
    if (!response.ok) throw new Error(result.error || "Release service returned " + response.status);
    return result;
  }
  const signed = (payload) => request(envelope("aesel-self-release", payload, { device }));

  onProgress("check", `install ${stamp.version} · ${stamp.commit.slice(0, 10)}`);
  const base = await request({ action: "base", commit: stamp.commit });
  const files = changedFiles(root, base.files);
  if (!files.length) throw new Error("This install has no edits to release.");
  for (const file of files) onProgress(file.before ? "edit" : "new", file.path.slice(6));

  onProgress("push");
  const pushed = await signed({ action: "push", base: stamp.commit, title: title.trim(), files });
  if (!/^[a-f0-9]{40}$/.test(pushed.commit || "")) throw new Error("Invalid release receipt.");
  onProgress("pack", `${pushed.version} · ${pushed.commit.slice(0, 10)}`);
  const released = await signed({ action: "release", commit: pushed.commit });

  onProgress("verify");
  for (let attempt = 0; attempt < 8; attempt++) {
    const response = await fetch(`${ORIGIN}/aesel.json?release=${Date.now()}`, { cache: "no-store", signal: AbortSignal.timeout(10000) }).catch(() => null);
    const manifest = response?.ok ? await response.json().catch(() => null) : null;
    if (manifest?.commit === pushed.commit && manifest.version === pushed.version) {
      onProgress("live", `Aesel ${pushed.version}`);
      return { ...pushed, files: files.map((file) => file.path), purged: released.purged };
    }
    await wait(2500);
  }
  throw new Error(`Aesel ${pushed.version} is committed (${pushed.commit.slice(0, 10)}) and packed, but aesel.json does not show it yet. Check ${ORIGIN}/aesel.json before retrying.`);
}
