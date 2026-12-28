// node toons/subtitle.mjs movie.mp4 captions.vtt out.mp4
// Burn a caption file into a finished print. Each cue is lettered once on a
// clear strip and laid over the picture for its time, so the movie is not
// redrawn. Square and vertical prints keep the words at the foot of the stage.
import { createCanvas } from "canvas";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdtempSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";

const ink = "#191835", paper = "#fff6df", aside = "#9be9ff";
const face = '"Chalkboard SE", "Comic Sans MS", sans-serif';

const seconds = stamp => stamp.split(":").reduce((sum, part) => sum * 60 + Number(part), 0);

export function cues(vtt) {
  const out = [];
  for (const block of vtt.replace(/\r/g, "").split(/\n\n+/)) {
    const rows = block.trim().split("\n");
    const at = rows.findIndex(row => row.includes("-->"));
    if (at < 0) continue;
    const [start, end] = rows[at].split("-->").map(s => seconds(s.trim().split(" ")[0]));
    const text = rows.slice(at + 1).join(" ").trim();
    if (text) out.push({ start, end, text });
  }
  return out;
}

// Break a long line where the two halves come out nearest in width.
function wrap(g, text, room) {
  if (g.measureText(text).width <= room) return [text];
  const words = text.split(" ");
  let best = [text], gap = Infinity;
  for (let i = 1; i < words.length; i++) {
    const a = words.slice(0, i).join(" "), b = words.slice(i).join(" ");
    const wa = g.measureText(a).width, wb = g.measureText(b).width;
    if (Math.max(wa, wb) <= room && Math.abs(wa - wb) < gap) {
      best = [a, b];
      gap = Math.abs(wa - wb);
    }
  }
  return best;
}

// One strip per cue. Sounds sit in brackets and are lettered smaller and blue.
export function strip(text, width) {
  const sound = /^\[.*\]$/.test(text);
  const size = Math.round(width * (sound ? 0.046 : 0.056));
  const lead = Math.round(size * 1.18), pad = Math.round(size * 0.5);
  const probe = createCanvas(8, 8).getContext("2d");
  probe.font = `bold ${size}px ${face}`;
  const rows = wrap(probe, text, width * 0.86);
  const page = createCanvas(width, rows.length * lead + pad * 2);
  const g = page.getContext("2d");
  g.font = probe.font;
  g.textAlign = "center";
  g.textBaseline = "middle";
  g.lineJoin = g.lineCap = "round";
  rows.forEach((row, i) => {
    const y = pad + lead * (i + 0.5);
    g.strokeStyle = ink;
    g.lineWidth = size * 0.3;
    g.strokeText(row, width / 2, y + size * 0.05);
    g.strokeText(row, width / 2, y);
    g.fillStyle = sound ? aside : paper;
    g.fillText(row, width / 2, y);
  });
  return page;
}

async function probe(movie) {
  const ff = spawn("ffprobe", ["-v", "error", "-select_streams", "v:0", "-show_entries",
    "stream=width,height", "-of", "csv=p=0", movie], { stdio: ["ignore", "pipe", "inherit"] });
  let out = "";
  ff.stdout.on("data", d => out += d);
  await once(ff, "close");
  const [width, height] = out.trim().split(",").map(Number);
  if (!width || !height) throw Error("Could not read the size of " + movie);
  return { width, height };
}

export async function burn(movie, vtt, out) {
  const list = cues(readFileSync(vtt, "utf8"));
  if (!list.length) throw Error("No cues in " + vtt);
  const { width, height } = await probe(movie);
  // The stage is the centered square. Words rest on its lower edge.
  const foot = (height + Math.min(width, height)) / 2 - Math.round(width * 0.045);
  const temp = mkdtempSync(join(tmpdir(), "toons-words-"));
  const scratch = join(dirname(out), ".words-" + process.pid + ".mp4");
  try {
    const inputs = ["-i", movie], chain = [];
    list.forEach((cue, i) => {
      const page = strip(cue.text, width);
      const file = join(temp, i + ".png");
      writeFileSync(file, page.toBuffer("image/png"));
      inputs.push("-i", file);
      const from = i ? `[v${i}]` : "[0:v]";
      chain.push(`${from}[${i + 1}:v]overlay=0:${Math.round(foot - page.height)}:` +
        `enable='between(t,${cue.start},${cue.end})'[v${i + 1}]`);
    });
    const ff = spawn("ffmpeg", ["-nostdin", "-v", "error", "-y", ...inputs,
      "-filter_complex", chain.join(";"), "-map", `[v${list.length}]`, "-map", "0:a?", "-map", "0:s?",
      "-colorspace", "bt709", "-color_trc", "bt709", "-color_primaries", "bt709", "-pix_fmt", "yuv420p",
      "-c:v", "libx264", "-crf", "16", "-preset", "veryfast", "-threads:v", "2",
      "-c:a", "copy", "-c:s", "copy", "-map_metadata", "0", "-movflags", "+faststart", scratch,
    ], { stdio: ["ignore", "ignore", "inherit"] });
    const [code] = await once(ff, "close");
    if (code !== 0) throw Error("ffmpeg stopped with " + code);
    renameSync(scratch, out);
  } finally {
    rmSync(temp, { recursive: true, force: true });
    rmSync(scratch, { force: true });
  }
  return { cues: list.length, width, height };
}

if (import.meta.url === new URL(process.argv[1], "file:").href) {
  const [movie, vtt, out] = process.argv.slice(2);
  if (!movie || !vtt || !out) throw Error("node toons/subtitle.mjs movie.mp4 captions.vtt out.mp4");
  console.log(out, await burn(movie, vtt, out));
}
