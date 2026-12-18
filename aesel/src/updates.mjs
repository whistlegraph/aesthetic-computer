// updates — notice that a newer aesel exists, and become it.
//
// A tool installed by a shell script has no package manager behind it, so if it
// does not look after its own version nobody else will: the copy someone
// installed in September keeps telling a model about a piece API that moved in
// October, and the first symptom is bad advice rather than an error.
//
// Two rules shape everything here.
//
// It never updates a checkout. `install.json` is written into the tarball by
// bin/pack.mjs and exists nowhere else, so its absence means this aesel is a
// working copy of the repository — where overwriting src/ with a release would
// destroy someone's afternoon. Development is the case that must never be
// guessed wrong, so it is detected by a file that only a release can have,
// rather than by sniffing for .git and hoping.
//
// And it never installs bytes it did not verify. The manifest carries the
// tarball's sha256; the download is hashed before anything is unpacked, and a
// mismatch is refused rather than reported. This is code that will execute as
// the user on their next launch.
//
// The check is a courtesy, not a gate. Every failure path here is silent: no
// network, a wrong shape, a server error, a missing manifest — all of them mean
// "no update today" and none of them mean an error in front of someone trying
// to draw something.

import { execFile } from "node:child_process";
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, realpathSync, renameSync, rmSync, statSync, writeFileSync } from "node:fs";
import { basename, dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";

const run = promisify(execFile);
const ROOT = join(dirname(fileURLToPath(import.meta.url)), "..");
const SITE = process.env.AESEL_SITE || "https://aesthetic.computer";

// Once a day. The version changes far less often than aesel opens, and a tool
// that phones home on every launch is a tool that is slow to start on a bad
// connection for no benefit.
const CHECK_INTERVAL_MS = 24 * 60 * 60 * 1000;
// Short enough that a hung endpoint never delays a session.
const TIMEOUT_MS = 4000;

const stampPath = join(ROOT, "install.json");
const statePath = join(ROOT, ".update-check.json");

// A release install, or a working checkout? Only the former may be replaced.
export function installed() {
  return existsSync(stampPath);
}

// The newest save under src/ later than the release, or 0. A minute of slack
// covers the unpack itself.
export function localEdit(root, since, slack = 60_000) {
  let newest = 0;
  try {
    for (const name of readdirSync(join(root, "src"))) {
      if (!/\.(mjs|js|py|txt)$/.test(name)) continue;
      const at = statSync(join(root, "src", name)).mtimeMs;
      if (at > since + slack && at > newest) newest = at;
    }
  } catch {}
  return newest;
}

// What the status bar's build ticker scrolls (build-ticker.mjs): the commit
// the build was made from, in the words the site's release badge reads.
function buildNote(hash, { date, author, subject, today } = {}) {
  if (!subject && !author) return null;
  // "Jeffrey Alan Scudder @jeffrey" is signed with its handle: the handle is the name here.
  author = String(author || "").match(/(@[\w.-]+)\s*$/)?.[1] || author;
  return { hash: hash.slice(0, 7), date: date || "", author: String(author || ""), message: String(subject || ""), today: Number(today) || 0 };
}

export async function currentBuild(root = ROOT) {
  try {
    const stamp = join(root, "install.json");
    let hash, updatedAt, note = null;
    if (existsSync(stamp)) {
      const release = JSON.parse(readFileSync(stamp, "utf8"));
      hash = release.commit;
      updatedAt = release.packedAt;
      if (/^[a-f0-9]{40}$/.test(hash || "")) note = buildNote(hash, release);
      // Source saved over the install after it was packed: the commit no
      // longer describes what is running, and "updated 14h ago" would hide a
      // change made a minute ago. Mark the hash and date it from the edit.
      const edited = localEdit(root, Math.max(Date.parse(updatedAt) || 0, statSync(stamp).mtimeMs));
      if (edited && /^[a-f0-9]{40}$/.test(hash || "")) {
        return { buildCommit: `${hash.slice(0, 7)}+`, buildUpdatedAt: new Date(edited).toISOString(), buildEdited: true };
      }
    } else {
      const result = await run("git", ["-C", root, "show", "-s", "--format=%H %cI", "HEAD"], { timeout: 2000 });
      [hash, updatedAt] = result.stdout.trim().split(" ");
      // A checkout reads its own history: the commit, and how many Aesel
      // releases the day before it holds, this one included.
      try {
        const [said, counted] = await Promise.all([
          run("git", ["-C", root, "show", "-s", "--format=%an%x00%s", "HEAD"], { timeout: 2000 }),
          run("git", ["-C", root, "rev-list", "--count", "--since=24.hours.ago", "HEAD", "--", "package.json"], { timeout: 2000 }),
        ]);
        const [author, subject] = said.stdout.trim().split("\0");
        note = buildNote(hash, { date: updatedAt, author, subject, today: counted.stdout.trim() });
      } catch {}
    }
    if (/^[a-f0-9]{40}$/.test(hash || "")) return { buildCommit: hash.slice(0, 7), buildUpdatedAt: updatedAt, ...(note ? { buildNote: note } : {}) };
  } catch {}
  return {};
}

export function currentVersion(root = ROOT) {
  try {
    return JSON.parse(readFileSync(join(root, "package.json"), "utf8")).version || "";
  } catch {
    return "";
  }
}

// Semantic-ish: compare dotted integers left to right, so 0.10.0 is newer than
// 0.9.9 rather than alphabetically older. Anything unparseable compares equal,
// which fails toward not updating.
export function isNewer(latest, current) {
  const parse = (v) => String(v || "").split(".").map((n) => parseInt(n, 10));
  const a = parse(latest);
  const b = parse(current);
  if (a.some(Number.isNaN) || b.some(Number.isNaN) || !a.length || !b.length) return false;
  for (let i = 0; i < Math.max(a.length, b.length); i += 1) {
    const x = a[i] ?? 0;
    const y = b[i] ?? 0;
    if (x !== y) return x > y;
  }
  return false;
}

function lastCheckedAt() {
  try {
    return Number(JSON.parse(readFileSync(statePath, "utf8")).at) || 0;
  } catch {
    return 0;
  }
}

// Written at most once a minute: an open terminal asks every ten seconds.
let notedAt = 0;
function noteCheck(now) {
  if (Math.abs(now - notedAt) < 60_000) return;
  notedAt = now;
  try {
    writeFileSync(statePath, JSON.stringify({ at: now }) + "\n");
  } catch {}
}

// The release manifest the site serves.
export async function fetchManifest({ fetch = globalThis.fetch, site = SITE } = {}) {
  let response;
  for (const name of ["aesel.json"]) {
    response = await fetch(`${site}/${name}`, {
      signal: AbortSignal.timeout(TIMEOUT_MS),
      headers: { "Cache-Control": "no-cache" },
    });
    if (response.status !== 404) break;
  }
  if (!response.ok) throw new Error(`manifest HTTP ${response.status}`);
  const manifest = await response.json();
  if (!manifest?.version || !manifest?.sha256) throw new Error("manifest is missing version or sha256");
  return manifest;
}

// Is there a newer aesel? Resolves null for every reason there might not be —
// including "not an install" and "asked recently" — so a caller can treat any
// non-null as news worth showing.
export async function checkForUpdate({
  fetch = globalThis.fetch,
  site = SITE,
  now = Date.now(),
  force = false,
} = {}) {
  if (!installed()) return null;
  if (!force && now - lastCheckedAt() < CHECK_INTERVAL_MS) return null;
  try {
    const manifest = await fetchManifest({ fetch, site });
    noteCheck(now);
    const current = currentVersion();
    if (!isNewer(manifest.version, current)) return null;
    return { current, ...manifest };
  } catch {
    // A failed check still counts, so a machine that is offline all week does
    // not retry on every single launch.
    noteCheck(now);
    return null;
  }
}

// Download, verify, and swap. Returns the version now installed.
//
// The swap is a rename of a fully unpacked directory, which is as close to
// atomic as this gets: at no point is there a half-written aesel at the path a
// terminal is about to launch.
//
// Anything in the install folder that the release does not ship is carried
// into the new one before the old one goes. Installs made by aesel.sh live in
// ~/.local/share/aesel, which is also where history and transcripts were kept,
// and a swap that dropped the whole folder dropped them with it.
// `onProgress(fraction)` hears the download as it lands (0 → 0.85), then the
// unpack (0.9) and the swap (1); a server that sends no length reports only
// the steps.
export async function applyUpdate({ fetch = globalThis.fetch, site = SITE, manifest, root = ROOT, onProgress = () => {} } = {}) {
  const progress = (fraction) => { try { onProgress(Math.max(0, Math.min(1, fraction))); } catch {} };
  if (!existsSync(join(root, "install.json"))) throw new Error("this aesel is a checkout, not an install — use git");
  const target = realpathSync(root);
  const release = manifest || (await fetchManifest({ fetch, site }));

  const response = await fetch(`${site}${release.tarball || "/aesel.tar.gz"}`, {
    signal: AbortSignal.timeout(60_000),
  });
  if (!response.ok) throw new Error(`download HTTP ${response.status}`);
  progress(0);
  const length = Number(response.headers?.get?.("content-length")) || 0;
  let bytes;
  if (length && response.body?.getReader) {
    const reader = response.body.getReader(), chunks = [];
    let got = 0;
    for (;;) {
      const { done, value } = await reader.read();
      if (done) break;
      chunks.push(value); got += value.length;
      progress(0.85 * (got / length));
    }
    bytes = Buffer.concat(chunks.map((chunk) => Buffer.from(chunk)));
  } else bytes = Buffer.from(await response.arrayBuffer());
  progress(0.85);

  const got = createHash("sha256").update(bytes).digest("hex");
  if (got !== release.sha256) {
    throw new Error(`checksum mismatch — refusing to install (expected ${release.sha256.slice(0, 12)}…, got ${got.slice(0, 12)}…)`);
  }

  const work = mkdtempSync(join(dirname(target), ".aesel-update-"));
  try {
    const archive = join(work, "aesel.tar.gz");
    writeFileSync(archive, bytes);
    const unpacked = join(work, "unpacked");
    mkdirSync(unpacked);
    await run("tar", ["-xzf", archive, "-C", unpacked]);
    progress(0.9);
    if (!existsSync(join(unpacked, "bin", "aesel"))) {
      throw new Error("that archive does not look like aesel");
    }

    if (currentVersion(unpacked) !== release.version) {
      throw new Error("The package version differs from the update manifest");
    }
    const previous = `${target}.previous`;
    // Two terminals can finish the same download together. Renaming onto a
    // nonempty directory fails atomically; only its owner may remove it.
    for (let attempt = 0; ; attempt++) {
      const version = currentVersion(target);
      if (version && !isNewer(release.version, version)) {
        progress(1);
        return version;
      }
      try { renameSync(target, previous); break; }
      catch (error) {
        if (attempt === 40 || !["ENOTEMPTY", "EEXIST", "ENOENT", "EACCES", "EPERM"].includes(error.code)) throw error;
        await new Promise(resolve => setTimeout(resolve, 50));
      }
    }
    try {
      // Compare under the same reservation so a slow download cannot undo a
      // newer release. Very old installs may have no readable package version.
      const version = currentVersion(previous);
      if (version && !isNewer(release.version, version)) {
        renameSync(previous, target);
        progress(1);
        return version;
      }
      renameSync(unpacked, target);
    } catch (error) {
      renameSync(previous, target); // put it back rather than leave nothing
      throw error;
    }
    for (const name of readdirSync(previous)) {
      if (!existsSync(join(target, name))) renameSync(join(previous, name), join(target, name));
    }
    const retired = `${previous}.${basename(work)}`;
    renameSync(previous, retired);
    rmSync(retired, { recursive: true, force: true });
    progress(1);
    return release.version;
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
}
