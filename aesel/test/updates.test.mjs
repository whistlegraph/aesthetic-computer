import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { chmodSync, existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import { applyUpdate, checkForUpdate, currentVersion, fetchManifest, installed, isNewer } from "../src/updates.mjs";
import { build } from "../bin/site-installer.mjs";
import { tileCells } from "../src/mascot.mjs";

const REPO = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const put = (file, text = "x") => { mkdirSync(dirname(file), { recursive: true }); writeFileSync(file, text); };

// A release as pack.mjs lays one out: the names an older updater and
// installer check for, and a version.
function release(t, version = "9.9.9") {
  const dir = mkdtempSync(join(tmpdir(), "aesel-release-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const src = join(dir, "src");
  for (const name of ["aesel", "aesel-desktop", "a", "aes"]) put(join(src, "bin", name), "#!/bin/sh\n");
  put(join(src, "package.json"), JSON.stringify({ version }));
  put(join(src, "install.json"), JSON.stringify({ version }));
  put(join(src, "src/tui.mjs"), "// new");
  const bytes = execFileSync("tar", ["-czf", "-", "-C", src, "bin", "package.json", "install.json", "src"]);
  return { dir, bytes, sha256: createHash("sha256").update(bytes).digest("hex"), version };
}

test("versions compare numerically, not alphabetically", () => {
  assert.equal(isNewer("0.10.0", "0.9.9"), true, "0.10 is newer than 0.9");
  assert.equal(isNewer("1.0.0", "0.99.99"), true);
  assert.equal(isNewer("0.4.0", "0.4.0"), false);
  assert.equal(isNewer("0.3.9", "0.4.0"), false);
});

// Every unparseable comparison must fail toward not updating. A tool that
// overwrites itself because it could not read a version number is worse than
// one that never updates at all.
test("anything unreadable means no update", () => {
  for (const [l, c] of [["", "0.4.0"], ["x.y.z", "0.4.0"], ["0.4.0", ""], [null, "0.4.0"], [undefined, undefined]]) {
    assert.equal(isNewer(l, c), false, `${JSON.stringify(l)} vs ${JSON.stringify(c)}`);
  }
});

// The rule that protects development: this repository is a checkout, so it must
// never see itself as updatable, whatever the server says.
test("a checkout is never an install, and never updates", async () => {
  assert.equal(installed(), false, "the repo copy must not carry an install stamp");
  const served = async () => ({
    ok: true,
    json: async () => ({ version: "99.0.0", sha256: "f".repeat(64), tarball: "/aesel.tar.gz" }),
  });
  const update = await checkForUpdate({ fetch: served, force: true });
  assert.equal(update, null, "a checkout must refuse an update even when one exists");
});

test("a failed check is silent rather than an error", async () => {
  const broken = async () => { throw new Error("offline"); };
  assert.equal(await checkForUpdate({ fetch: broken, force: true }), null);
  const wrong = async () => ({ ok: true, json: async () => ({ nope: true }) });
  assert.equal(await checkForUpdate({ fetch: wrong, force: true }), null);
});

test("the current version is readable", () => {
  assert.match(currentVersion(), /^\d+\.\d+\.\d+$/);
});

test("the manifest is asked for as aesel.json", async () => {
  const asked = [];
  const site = async (url) => {
    asked.push(url.split("/").pop());
    return { ok: true, status: 200, json: async () => ({ version: "1.0.0", sha256: "f".repeat(64), tarball: "/aesel.tar.gz" }) };
  };
  assert.equal((await fetchManifest({ fetch: site, site: "https://example.test" })).tarball, "/aesel.tar.gz");
  assert.deepEqual(asked, ["aesel.json"]);
});

// An aesel.sh install shares its folder with history; the swap used to drop it.
test("an update carries what the release does not ship into the new install", async (t) => {
  const r = release(t);
  const home = mkdtempSync(join(tmpdir(), "aesel-update-home-"));
  t.after(() => rmSync(home, { recursive: true, force: true }));
  const root = join(home, "aesel");
  put(join(root, "install.json"), "{}");
  put(join(root, "bin/aesel"), "old");
  put(join(root, "src/tui.mjs"), "// old");
  put(join(root, "history/abc/v1.json"), "kept");
  put(join(root, ".update-check.json"), "{}");
  const fetch = async () => ({ ok: true, arrayBuffer: async () => r.bytes });
  const version = await applyUpdate({ fetch, site: "https://example.test", root,
    manifest: { version: r.version, sha256: r.sha256, tarball: "/aesel.tar.gz" } });
  assert.equal(version, "9.9.9");
  assert.equal(readFileSync(join(root, "src/tui.mjs"), "utf8"), "// new");
  assert.equal(readFileSync(join(root, "history/abc/v1.json"), "utf8"), "kept");
  assert.ok(existsSync(join(root, ".update-check.json")));
  assert.ok(!existsSync(`${root}.previous`));
});

test("an install reached through a symlink is swapped at its real path", async (t) => {
  const r = release(t);
  const home = mkdtempSync(join(tmpdir(), "aesel-update-link-"));
  t.after(() => rmSync(home, { recursive: true, force: true }));
  const real = join(home, "aesel"), link = join(home, "aesel-link");
  put(join(real, "install.json"), "{}");
  put(join(real, "bin/aesel"), "old");
  symlinkSync(real, link);
  const fetch = async () => ({ ok: true, arrayBuffer: async () => r.bytes });
  await applyUpdate({ fetch, site: "https://example.test", root: link,
    manifest: { version: r.version, sha256: r.sha256 } });
  assert.equal(readFileSync(join(link, "src/tui.mjs"), "utf8"), "// new");
  assert.equal(readFileSync(join(real, "src/tui.mjs"), "utf8"), "// new");
});

test("a slower window finishing an older release preserves the installed version and history", async t => {
  const older = release(t, "1.0.1"), newer = release(t, "1.0.2");
  const root = join(older.dir, "app");
  put(join(root, "install.json"), "{}");
  put(join(root, "history/session.json"), "saved");
  let finishDownload;
  const slow = applyUpdate({ root, manifest: older,
    fetch: () => new Promise(resolve => { finishDownload = () => resolve(new Response(older.bytes)); }) });
  assert.equal(await applyUpdate({ root, manifest: newer, fetch: async () => new Response(newer.bytes) }), newer.version);
  finishDownload();
  assert.equal(await slow, newer.version);
  assert.equal(JSON.parse(readFileSync(join(root, "package.json"))).version, newer.version);
  assert.equal(readFileSync(join(root, "history/session.json"), "utf8"), "saved");
});

// aesel.sh installs beside history rather than over it, and carries anything
// an older install folder held.
test("the installer keeps what it finds", (t) => {
  const r = release(t, "1.2.3");
  const home = join(r.dir, "home");
  writeFileSync(join(r.dir, "aesel.tar.gz"), r.bytes);
  const prefix = join(home, ".local/share/aesel/app");
  put(join(prefix, "bin/aesel"), "old");
  put(join(prefix, "history/abc/v1.json"), "kept");
  // A PATH with nothing of this machine's own on it, so no `a` already here decides the test.
  const clean = `${dirname(process.execPath)}:/usr/bin:/bin`;
  const env = { PATH: clean, HOME: home, AESEL_SITE: `file://${r.dir}` };
  execFileSync("sh", [join(REPO, "system/public/aesel.sh")], { env, stdio: "pipe" });
  assert.equal(readFileSync(join(prefix, "src/tui.mjs"), "utf8"), "// new");
  assert.equal(readFileSync(join(prefix, "history/abc/v1.json"), "utf8"), "kept");
  for (const name of ["ac", "a", "aes", "aesel"]) assert.ok(existsSync(join(home, ".local/bin", name)), name);
  // It names `aesel` — macOS's own /usr/sbin/ac shadows `ac` — and gives the
  // full path when something else answers to `aesel` first.
  const bin = join(home, ".local/bin"), shadow = join(r.dir, "shadow");
  for (const name of ["a", "ac", "aesel"]) { put(join(shadow, name), "#!/bin/sh\n"); chmodSync(join(shadow, name), 0o755); }
  const told = (PATH, HOME = home) => execFileSync("sh", [join(REPO, "system/public/aesel.sh")], { env: { ...env, PATH, HOME }, encoding: "utf8" });
  assert.match(told(`${bin}:${shadow}:${clean}`), /Type aesel to start/);
  assert.ok(told(`${shadow}:${bin}:${clean}`).includes(`Type ~/.local/bin/aesel to start`));
  // `a` is a shortcut. Aesel's own link stays (above, where the shadow came
  // later); where something else answers to `a`, it is left alone and `aes`
  // is offered instead.
  const other = join(r.dir, "other-home"), said = told(`${shadow}:${clean}`, other);
  assert.ok(existsSync(join(other, ".local/bin/a")) === false, "a left alone");
  assert.ok(existsSync(join(other, ".local/bin/aesel")), "aesel installed");
  assert.match(said, /`a` is taken here \(.*shadow\/a\), so Aesel left it alone/);
  assert.match(said, /commands +aesel aes {2,}/);
});

test("the installer draws the letterhead donkey, cell for cell", () => {
  const script = readFileSync(join(REPO, "system/public/aesel.sh"), "utf8");
  const drawn = [...script.matchAll(/^ {2}T(\d)="(.*)"$/gm)].map(([, , row]) => row.replace(/\$\{[A-Z]+\}/g, ""));
  assert.deepEqual(drawn, tileCells().map((row) => row.map((cell) => cell.glyph).join("")));
});

test("aesel.app's page is the installer too, under sh, bash and zsh", (t) => {
  const page = readFileSync(join(REPO, "system/public/aesel/index.html"), "utf8");
  const script = readFileSync(join(REPO, "system/public/aesel.sh"), "utf8");
  assert.equal(page, build(script, page), "the page's installer is stale: node aesel/bin/site-installer.mjs");
  assert.match(page, /^<!--\n/);
  const r = release(t, "1.2.3");
  writeFileSync(join(r.dir, "aesel.tar.gz"), r.bytes);
  const clean = `${dirname(process.execPath)}:/usr/bin:/bin`;
  for (const shell of ["sh", "bash", "zsh"]) {
    if (!["/bin", "/usr/bin"].some((dir) => existsSync(join(dir, shell)))) continue;
    const home = join(r.dir, `home-${shell}`);
    // file:// keeps the run from reporting anywhere.
    const said = execFileSync(shell, [], { input: page, env: { PATH: clean, HOME: home, SHELL: `/bin/${shell}`, AESEL_SITE: `file://${r.dir}` }, encoding: "utf8" });
    assert.ok(existsSync(join(home, ".local/bin/aesel")), `${shell} linked aesel`);
    assert.equal(readFileSync(join(home, ".local/share/aesel/app/src/tui.mjs"), "utf8"), "// new", `${shell} unpacked`);
    assert.match(said, /Type .*aesel to start/, shell);
  }
});

test("an update reports its progress as the download lands, then unpacks and swaps", async (t) => {
  const r = release(t);
  const home = mkdtempSync(join(tmpdir(), "aesel-update-progress-"));
  t.after(() => rmSync(home, { recursive: true, force: true }));
  const root = join(home, "aesel");
  put(join(root, "install.json"), "{}");
  put(join(root, "bin/aesel"), "old");
  const half = Math.floor(r.bytes.length / 2);
  const parts = [r.bytes.subarray(0, half), r.bytes.subarray(half)];
  const fetch = async () => ({ ok: true, headers: { get: (name) => name === "content-length" ? String(r.bytes.length) : null },
    body: { getReader: () => ({ read: async () => parts.length ? { done: false, value: new Uint8Array(parts.shift()) } : { done: true } }) } });
  const seen = [];
  await applyUpdate({ fetch, site: "https://example.test", root, onProgress: (f) => seen.push(f),
    manifest: { version: r.version, sha256: r.sha256, tarball: "/aesel.tar.gz" } });
  assert.deepEqual(seen.map((f) => Math.round(f * 100)), [0, Math.round(85 * half / r.bytes.length), 85, 85, 90, 100]);
  assert.equal(readFileSync(join(root, "src/tui.mjs"), "utf8"), "// new");
});

test("an update reports its progress as the download lands, then unpacks and swaps", async (t) => {
  const r = release(t);
  const home = mkdtempSync(join(tmpdir(), "aesel-update-progress-"));
  t.after(() => rmSync(home, { recursive: true, force: true }));
  const root = join(home, "aesel");
  put(join(root, "install.json"), "{}");
  put(join(root, "bin/aesel"), "old");
  const half = Math.floor(r.bytes.length / 2);
  const parts = [r.bytes.subarray(0, half), r.bytes.subarray(half)];
  const fetch = async () => ({ ok: true, headers: { get: (name) => name === "content-length" ? String(r.bytes.length) : null },
    body: { getReader: () => ({ read: async () => parts.length ? { done: false, value: new Uint8Array(parts.shift()) } : { done: true } }) } });
  const seen = [];
  await applyUpdate({ fetch, site: "https://example.test", root, onProgress: (f) => seen.push(f),
    manifest: { version: r.version, sha256: r.sha256, tarball: "/aesel.tar.gz" } });
  assert.deepEqual(seen.map((f) => Math.round(f * 100)), [0, Math.round(85 * half / r.bytes.length), 85, 85, 90, 100]);
  assert.equal(readFileSync(join(root, "src/tui.mjs"), "utf8"), "// new");
});

test("an install with source saved after the release marks its build as edited", async () => {
  const { currentBuild } = await import("../src/updates.mjs");
  const { mkdtempSync, mkdirSync, writeFileSync, utimesSync } = await import("node:fs");
  const { tmpdir } = await import("node:os");
  const { join } = await import("node:path");
  const root = mkdtempSync(join(tmpdir(), "aesel-build-"));
  mkdirSync(join(root, "src"));
  const packed = new Date(Date.now() - 3_600_000);
  writeFileSync(join(root, "install.json"), JSON.stringify({ commit: "a".repeat(40), packedAt: packed.toISOString() }));
  utimesSync(join(root, "install.json"), packed, packed);
  writeFileSync(join(root, "src/tui.mjs"), "");
  utimesSync(join(root, "src/tui.mjs"), packed, packed);
  assert.deepEqual(await currentBuild(root), { buildCommit: "aaaaaaa", buildUpdatedAt: packed.toISOString() });
  // A release packed with its commit's words hands them to the status bar's ticker.
  writeFileSync(join(root, "install.json"), JSON.stringify({ commit: "a".repeat(40), packedAt: packed.toISOString(), subject: "aesel 9.9.9: words", author: "Jeffrey Alan Scudder", date: "2026-12-12T20:00:00Z", today: 4 }));
  utimesSync(join(root, "install.json"), packed, packed);
  assert.deepEqual((await currentBuild(root)).buildNote, { hash: "aaaaaaa", date: "2026-12-12T20:00:00Z", author: "Jeffrey Alan Scudder", message: "aesel 9.9.9: words", today: 4 });
  const saved = new Date(Date.now() - 60_000);
  utimesSync(join(root, "src/tui.mjs"), saved, saved);
  assert.deepEqual(await currentBuild(root), { buildCommit: "aaaaaaa+", buildUpdatedAt: saved.toISOString(), buildEdited: true });
});
