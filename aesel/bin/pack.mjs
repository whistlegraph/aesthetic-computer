#!/usr/bin/env node
// pack — build the tarball aesel.sh (and aesel.sh) downloads.
//
// What travels: the source, the bin, the shell integration, the context bundle,
// the licence, the README, and package.json. What does not: tests, the git
// directory, and anything generated. An install is a thing you run, not a
// checkout you develop in — and every file here is a file someone has to be
// allowed to have, so the list is explicit rather than an exclusion glob that
// quietly grows.
//
//   node aesel/bin/pack.mjs    → system/public/aesel.tar.gz
//
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, statSync, writeFileSync, rmSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { tmpdir } from 'node:os';
import {buildNativePieces, buildTui} from './build-tui.mjs';

const HERE = dirname(fileURLToPath(import.meta.url));
const aesel = join(HERE, "..");
const REPO = join(aesel, "..");
const PUBLIC = join(REPO, "system", "public");
const OUT = join(PUBLIC, "aesel.tar.gz");
const NAMES = ["aesel"];
// Written into the tarball so an install can tell what it is. Its absence is
// how a git checkout knows never to overwrite itself with a release.
const STAMP = join(aesel, "install.json");

const INCLUDE = ["bin", "src", "cores", "shell", "context", "media", "layouts", "workshop", "package.json", "README.md", "FLEET.md", "LICENSE", "install.json"];

const version = JSON.parse(readFileSync(join(aesel, "package.json"), "utf8")).version;
const commit = process.env.AESEL_PACK_COMMIT || execFileSync("git", ["-C", REPO, "rev-parse", "HEAD"], { encoding: "utf8" }).trim();
if (!/^[a-f0-9]{40}$/.test(commit)) throw new Error("Invalid Aesel build revision");
await buildTui();

// The stamp is part of the archive, so it is written before tarring and removed
// after: a working checkout must not acquire one by having run this script.
// The commit's own words ride along for the status bar's build ticker
// (src/build-ticker.mjs): who, what, when, and how many Aesel releases went
// out in the day before it. ac-deploy packs from an archive with no history,
// so it hands them in; a pack from a checkout asks git. Missing, the ticker
// shows the hash alone.
const said = (name, ...git) => {
  if (process.env[name] !== undefined) return process.env[name];
  if (process.env.AESEL_PACK_COMMIT) return "";
  try { return execFileSync("git", ["-C", REPO, ...git], { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim(); } catch { return ""; }
};
const words = {
  subject: said("AESEL_PACK_SUBJECT", "show", "-s", "--format=%s", commit).slice(0, 200),
  author: said("AESEL_PACK_AUTHOR", "show", "-s", "--format=%an", commit).slice(0, 80),
  date: said("AESEL_PACK_DATE", "show", "-s", "--format=%cI", commit),
  today: Number(said("AESEL_PACK_TODAY", "rev-list", "--count", "--since=24.hours.ago", commit, "--", "aesel/package.json")) || 0,
};
const stamped = Object.fromEntries(Object.entries(words).filter(([, value]) => value));
writeFileSync(STAMP, JSON.stringify({ version, commit, packedAt: new Date().toISOString(), ...stamped }, null, 2) + "\n");

for (const entry of INCLUDE) {
  try {
    statSync(join(aesel, entry));
  } catch {
    console.error(`missing: ${entry}`);
    process.exit(1);
  }
}

mkdirSync(dirname(OUT), { recursive: true });
// BSD tar (macOS) understands --no-mac-metadata; GNU tar (the box this actually
// packs on) does not and refuses the whole command. Probe once rather than
// branching on platform, since the tar in PATH is the thing that matters and it
// is not always the one the platform implies.
let extraFlags = [];
try {
  execFileSync("tar", ["--no-mac-metadata", "--version"], { stdio: "ignore" });
  extraFlags = ["--no-mac-metadata", "--no-xattrs"];
} catch {}

const stage = mkdtempSync(join(tmpdir(), "aesel-pack-"));
try {
  const native = join(stage, "ac-os");
  mkdirSync(native);
  await buildNativePieces(native);
  execFileSync("tar", [
  ...extraFlags,
  "-czf", OUT,
  "-C", aesel,
  ...INCLUDE,
  "-C", stage, "ac-os",
  ], { stdio: "inherit" });
} finally {
  rmSync(stage, { recursive: true, force: true });
  rmSync(STAMP, { force: true });
}

const bytes = readFileSync(OUT);
const sha256 = createHash("sha256").update(bytes).digest("hex");

// What a running aesel fetches to decide whether it is behind. Kept to the four
// facts an updater needs, so it stays cheap enough to poll once a day.
for (const name of NAMES) {
  if (name !== "aesel") copyFileSync(OUT, join(PUBLIC, `${name}.tar.gz`));
  writeFileSync(
    join(PUBLIC, `${name}.json`),
    // The address carries the hash, so each release is its own entry at the
    // edge. The bare address is kept four hours there, and a release that
    // nobody purges for (one an install started, aesel-self-release.mjs: lith
    // holds no purge credentials) would otherwise hand updaters the old
    // tarball under the new manifest, which they refuse.
    JSON.stringify({ version, commit, sha256, bytes: bytes.length, tarball: `/${name}.tar.gz?v=${sha256.slice(0, 12)}` }, null, 2) + "\n",
  );
}

console.log(`aesel.tar.gz — v${version}, ${(bytes.length / 1024).toFixed(0)} KB`);
console.log(`  sha256 ${sha256.slice(0, 16)}…`);
for (const name of NAMES) console.log(`  ${join(PUBLIC, name)}.{tar.gz,json}`);
