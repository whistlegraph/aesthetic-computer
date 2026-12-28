// node toons/render.mjs [folder] [square|vertical|both]
import { createCanvas } from "canvas";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdirSync, mkdtempSync, rmSync, renameSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { pipeline } from "node:stream/promises";
import { draw, fps, frames } from "../system/public/aesthetic.computer/disks/toons.mjs";
import { rate, soundtrack } from "./sound.mjs";

const folder = process.argv[2] || "toons/out", cut = process.argv[3] || "both";
if (!["square", "vertical", "both"].includes(cut)) throw Error("Choose square, vertical or both");
mkdirSync(folder, { recursive: true });
const temp = mkdtempSync(join(folder, ".fetch-"));
const audio = join(temp, "tape.f32");

function printAudio() {
  const [left, right] = soundtrack();
  const pcm = Buffer.alloc(left.length * 8);
  for (let i = 0; i < left.length; i++) {
    pcm.writeFloatLE(left[i], i * 8);
    pcm.writeFloatLE(right[i], i * 8 + 4);
  }
  writeFileSync(audio, pcm);
}

async function film(name, w, h) {
  const page = createCanvas(w, h);
  const ctx = page.getContext("2d");
  function* pictures() {
    for (let f = 0; f < frames; f++) {
      draw(ctx, f);
      yield page.toBuffer("raw");
    }
  }
  const file = join(temp, name);
  const ff = spawn("ffmpeg", [
    "-nostdin", "-v", "error", "-f", "rawvideo", "-pix_fmt", "bgra",
    "-s:v", w + "x" + h, "-framerate", String(fps), "-i", "pipe:0",
    "-f", "f32le", "-ar", String(rate), "-ac", "2", "-i", audio,
    "-vf", "scale=out_color_matrix=bt709:out_range=tv", "-colorspace", "bt709",
    "-color_trc", "bt709", "-color_primaries", "bt709", "-pix_fmt", "yuv420p",
    "-c:v", "libx264", "-crf", "15", "-preset", "veryfast", "-threads:v", "2",
    "-c:a", "aac", "-b:a", "192k", "-movflags", "+faststart",
    "-metadata", "title=Fetch! · AC Toons", file,
  ], { stdio: ["pipe", "ignore", "inherit"] });
  const [status, input] = await Promise.allSettled([
    once(ff, "close"), pipeline(pictures(), ff.stdin),
  ]);
  if (status.status === "rejected") throw status.reason;
  const [code, signal] = status.value;
  if (code === 75) process.exitCode = 75;
  if (code !== 0) throw Error("ffmpeg stopped with " + (signal || code));
  if (input.status === "rejected") throw input.reason;
  renameSync(file, join(folder, name));
  console.log(join(folder, name), w, h, frames, "frames");
}

try {
  printAudio();
  if (cut !== "vertical") await film("Fetch.mp4", 1080, 1080);
  if (cut !== "square") await film("Fetch - vertical.mp4", 1080, 1920);
} finally {
  rmSync(temp, { recursive: true, force: true });
}
