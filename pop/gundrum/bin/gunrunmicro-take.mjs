#!/usr/bin/env node
// node pop/gundrum/bin/gunrunmicro-take.mjs v11
// Leave every numbered print alone. The score and the master have separate reports.
import { spawnSync } from "node:child_process";
import { existsSync, mkdirSync, readFileSync, rmdirSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const lane = resolve(dirname(fileURLToPath(import.meta.url)), ".."), out = join(lane, "out");
const version = process.argv[2];
if (!/^v[1-9]\d*$/.test(version) || version === "v1") throw new Error("supply a new take number from v2 up");
const title = "gunrunmicro-edit-rax-" + version, base = join(out, title);
const score = base + "-score", stems = join(out, "stems-" + title + "-score");
const early = version === "v2" || version === "v3";
const mix = {
  v4: ["cd", .8, 6.53, -2.42, -10.9],
  v5: ["tape", .54, 2.9, -2.42, -10.9],
  v6: ["cd", .8, 6.51, -2.56, -11],
  v7: ["cd", .8, 6.51, -2.36, -10.9],
  v8: ["cd", .8, 6.51, -2.43, -10.9],
  v9: ["cd", .8, 6.4, -2.26, -10.8],
  v10: ["cd", .8, 6.39, -2.46, -10.8],
  v11: ["cd", .8, 6.39, -2.46, -10.8],
};
const [material, amount, gain, ceiling, lufs] = mix[version] ?? mix.v11;
function run(script, args) {
  const result = spawnSync(process.execPath, [join(lane, script), ...args], {
    stdio: "inherit",
    env: { ...process.env, GUNDRUM_RELEASE: "1", GUNDRUM_EDIT: "1", GUNDRUM_RAX: early || mix[version] ? version : "1", GUNDRUM_STEMS: "1" },
  });
  if (result.error) throw result.error;
  if (result.status !== 0) throw Object.assign(new Error(script + " failed"), { status: result.status });
}

mkdirSync(out, { recursive: true });
const lock = base + ".rendering";
mkdirSync(lock);
try {
  for (const path of [stems, score + ".json", base + ".flac", base + ".mp3", base + ".json", base + ".spatial.wav", base + ".polished.wav"])
    if (existsSync(path)) throw new Error("choose a new number, already present " + path);
  const start = performance.now();
  run("bin/gunrunmicro.mjs", ["--out=" + score, "--stems-only", ...(process.argv.includes("--no-plot") ? ["--no-plot"] : [])]);
  const cut = performance.now();
  // Static gain measured on the 48 kHz print with the local can. Check the
  // meter on a new arrangement. The limiter need only catch the tips.
  const settings = early ? [
    "--place=" + join(lane, "gunrunmicro-rax-spatial.json"), "--lufs=-11", "--ceiling=-2.55", "--gain=6.25",
    "--polish=lowshelf=f=120:g=-3.8,equalizer=f=330:t=q:w=1.1:g=-0.6,equalizer=f=2700:t=q:w=0.9:g=2.8,highshelf=f=7500:g=1.8",
  ] : [
    "--place=" + join(lane, "gunrunmicro-can-spatial.json"),
    "--lufs=" + lufs, "--ceiling=" + ceiling,
    "--polish=lowshelf=f=120:g=-5.25,equalizer=f=320:t=q:w=1.05:g=-1.45,equalizer=f=1350:t=q:w=1.2:g=0.55,equalizer=f=2700:t=q:w=0.9:g=3.15,highshelf=f=7500:g=1.5",
    "--material=" + material, "--amount=" + amount, "--gain=" + gain,
  ];
  run("../bin/spatial-master.mjs", [
    "--engine=c", "--rate=48000", "--stems=" + stems, "--out=" + base, "--bar=" + (4 * 60 / 124), ...settings,
  ]);
  const end = performance.now(), sec = (ms) => (ms / 1000).toFixed(2);
  console.log(sec(cut - start) + " s stems · " + sec(end - cut) + " s master · " + sec(end - start) + " s total");
  const { master } = JSON.parse(readFileSync(base + ".json"));
  if (master.truePeak > -2 || Math.abs(master.lufs + 10) > 1 || master.lra < 4 || master.lra > 8)
    console.warn("Check the master against pop/MASTERING.md before using it.");
} catch (error) {
  if (error.status !== 75) throw error;
  process.exitCode = 75;
} finally { rmdirSync(lock); }
