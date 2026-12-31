// One decode per source, shared by the takes, the bells and the two engines.
import { createHash } from "node:crypto";
import { copyFileSync, existsSync, mkdirSync, mkdtempSync, readFileSync, renameSync, rmSync } from "node:fs";
import { join } from "node:path";
import { execFile, execFileSync } from "node:child_process";
import { promisify } from "node:util";
import { compile } from "../c/render.mjs";

// A four-second chime and its neighbour have the same shell. So do
// the long and short bowls. Solve the two shells once, then strike
// each missing note. Leave only complete files for another score.
export async function prepareBells(out, notes) {
  const missing = [...notes.values()].filter(({ file }) => !existsSync(file));
  if (!missing.length) return;
  const cache = join(out, ".bell-cache");
  mkdirSync(cache, { recursive: true });
  // Use bell/c/build.sh's arithmetic for the eigensolver.
  const bin = compile("bells.c", ["wave.h", "../../bell/c/bell.h", "../../lib/c/ac_bake.h"], join(out, ".bin"),
    { sources: ["../../bell/c/bell.c"], flags: ["-DBELL_NO_MAIN"] });
  const version = createHash("sha256").update(readFileSync(bin)).digest("hex").slice(0, 16);
  const families = Object.groupBy(missing, (n) => n.material + "-" + n.geometry);
  await Promise.all(Object.entries(families).map(async ([name, batch]) => {
    const tmp = mkdtempSync(join(cache, "ring-"));
    try {
      const table = join(cache, name + "-" + version + ".modes"), modes = join(tmp, "modes");
      if (existsSync(table)) copyFileSync(table, modes);
      const args = batch.flatMap(({ midi, dur }, i) => [String(midi), String(dur), join(tmp, i + ".wav")]);
      await promisify(execFile)(bin, [batch[0].material, batch[0].geometry, modes, ...args]);
      renameSync(modes, table);
      batch.forEach(({ file }, i) => renameSync(join(tmp, i + ".wav"), file));
    } finally { rmSync(tmp, { recursive: true, force: true }); }
  }));
}

export function samples(dir, rate) {
  const cache = join(dir, ".mono-" + rate), files = new Map();
  function prepare(paths) {
    const missing = new Map();
    for (const file of new Set(paths)) {
      if (files.has(file)) continue;
      const hash = createHash("sha256").update(readFileSync(file)).digest("hex");
      const dest = join(cache, hash + ".f32");
      files.set(file, dest);
      if (!existsSync(dest)) missing.set(dest, file);
    }
    if (!missing.size) return;
    mkdirSync(cache, { recursive: true });
    // Keep an interrupted bake out of the cache. The seat can have two scores open.
    const tmp = mkdtempSync(join(cache, "decode-"));
    try {
      const jobs = [...missing];
      while (jobs.length) {
        const batch = jobs.splice(0, 32);
        execFileSync("ffmpeg", ["-v", "error", "-nostdin", "-filter_threads", "1",
          ...batch.flatMap(([, file]) => ["-threads", "1", "-i", file]),
          ...batch.flatMap((_, i) => ["-map", i + ":a:0", "-ac", "1", "-ar", String(rate), "-f", "f32le", join(tmp, String(i))]),
        ]);
        batch.forEach(([dest], i) => renameSync(join(tmp, String(i)), dest));
      }
    } finally { rmSync(tmp, { recursive: true, force: true }); }
  }
  const mono = (file) => {
    if (!files.has(file)) prepare([file]);
    const raw = readFileSync(files.get(file));
    if (!raw.length || raw.length % 4) throw new Error("bad mono sample " + file);
    return new Float32Array(raw.buffer, raw.byteOffset, raw.length / 4);
  };
  return { prepare, mono };
}
