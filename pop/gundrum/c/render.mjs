import { execFileSync, spawnSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, renameSync, rmSync, statSync } from "node:fs";
import { basename, dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { bake } from "./bake.mjs";

const here = dirname(fileURLToPath(import.meta.url));
export function compile(file, headers, binDir, options = {}) {
  const src = resolve(here, file), bin = resolve(binDir, basename(src, ".c"));
  const sources = [src, ...(options.sources ?? []).map((s) => resolve(here, s))];
  if (existsSync(bin) && [...sources, ...headers.map((s) => resolve(here, s))].every((f) => statSync(f).mtimeMs <= statSync(bin).mtimeMs)) return bin;
  mkdirSync(binDir, { recursive: true });
  // Fusing multiply-adds or folding pow(2, x) into exp2 changes the reverb tail.
  const flags = options.flags ?? ["-ffp-contract=off", "-fno-builtin-pow"];
  const tmp = bin + "." + process.pid;
  try {
    execFileSync("cc", ["-O3", "-std=c11", ...flags, "-Wall", "-Wextra", "-Wno-unused-function", ...sources, "-lm", "-o", tmp], { stdio: "inherit" });
    renameSync(tmp, bin);
  } finally { rmSync(tmp, { force: true }); }
  return bin;
}
export function measure(file, ...outputs) {
  const r = spawnSync("ffmpeg", ["-hide_banner", "-nostdin", "-nostats", "-y", "-i", file,
    "-af", "ebur128=peak=true:framelog=quiet", "-f", "null", "-", ...outputs], { encoding: "utf8" });
  if (r.status !== 0) throw r.error ?? Object.assign(new Error(r.stderr), { status: r.status });
  const end = r.stderr.slice(r.stderr.lastIndexOf("Summary"));
  const lufs = Number(end.match(/I:\s+(-?[\d.]+)/)?.[1]), lra = Number(end.match(/LRA:\s+(-?[\d.]+)/)?.[1]);
  const truePeak = Number(end.match(/Peak:\s+(-?[\d.]+)/)?.[1]);
  if (![lufs, lra, truePeak].every(Number.isFinite)) throw new Error("bad loudness reading " + end);
  return { lufs, lra, truePeak };
}

export function render(song) {
  const { base, only, stemDir, OUT, events, name, dB, KIT, DRIVE } = song;
  const engine = compile("gunrunmicro.c", ["voices.h", "effects.h", "room.h", "mix.h", "print.h", "wave.h", "../../lib/c/ac_bake.h"], resolve(OUT, ".bin"));
  const tmp = mkdtempSync(resolve(OUT, ".render-")), file = resolve(song.bake ?? resolve(tmp, "score.txt"));
  if (stemDir) mkdirSync(stemDir, { recursive: true });
  const wav = base + ".wav", mp3 = base + ".mp3";
  const report = { levels: {} };
  try {
    mkdirSync(dirname(file), { recursive: true });
    report.placed = bake(file, song);
    const log = execFileSync(engine, [file, file + ".f32", stemDir || "-", only ? "-" : wav], { encoding: "utf8", stdio: ["ignore", "pipe", "inherit"] });
    if (stemDir) console.log("  stems → " + stemDir);
    const passes = [];
    let softKneeShare;
    for (const line of log.trim().split("\n")) {
      const [kind, key, ...cols] = line.split(" "), nums = cols.map(Number);
      if (kind === "bus") {
        const [g, loudRms] = nums;
        report.levels[key] = { gainDb: g ? dB(g) : null, loudRms };
      } else if (kind === "drum") {
        const [rms, peak, timed, worstMs] = nums, mine = events.filter((e) => e.voice === key);
        const ms = mine.map((e) => e.midi), semis = mine.map((e) => e.semis), vels = mine.map((e) => e.vel);
        Object.assign(report.levels[key], {
          hits: mine.length, loudRms: dB(rms), peak: dB(peak),
          range: `${name(Math.min(...ms))}–${name(Math.max(...ms))}`, semitones: Math.max(...ms) - Math.min(...ms),
          transposed: key === "sub" ? "synth" : `${Math.min(...semis)}…+${Math.max(...semis)}`,
          timed, worstMs, velocity: `${Math.min(...vels).toFixed(2)}–${Math.max(...vels).toFixed(2)}`,
          dynamicsDb: dB(Math.max(...vels) / Math.min(...vels)),
        });
      } else if (kind === "timing") {
        const [medianMs, within3ms, worstMs] = nums;
        report.timing = { attacks: +key, medianMs, within3ms, worstMs };
      } else if (kind === "knee") softKneeShare = +key;
      else if (kind === "measure") passes.push({ makeupDb: +key, lufs: nums[0] });
      else if (kind === "limiter") {
        const [mean, median, p95, max, shareOver1dB, shareOver3dB] = nums;
        report.limiter = { drive: DRIVE, softKneeShare, makeupDb: +key, passes, reductionDb: { mean, median, p95, max }, shareOver1dB, shareOver3dB };
      } else throw new Error("unknown meter " + kind);
    }
    if (!only) {
      const level = measure(wav, "-af", "volume=-1dB", "-c:a", "libmp3lame", "-b:a", "320k", mp3);
      report.loudness = { wav: level, mp3: measure(mp3) };
      report.limiter.passes.push({ makeupDb: report.limiter.makeupDb, ...level });
    }
    return report;
  } finally { rmSync(tmp, { recursive: true, force: true }); }
}
