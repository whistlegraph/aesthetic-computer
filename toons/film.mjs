// node toons/film.mjs episode [folder] [square|vertical|both|sheet|still:FRAME]
// Print any toon: the picture from the one player, the sound from its cues.
// `episode` is a name under toons/episodes/ or a path to a .toon.json file.
// `sheet` writes a contact sheet instead of a movie, for a quick look.
import { createCanvas } from "canvas";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { pipeline } from "node:stream/promises";
import { pathToFileURL } from "node:url";
import { stage, captions } from "../system/public/aesthetic.computer/lib/toon.mjs";
import { rate, soundtrack } from "./sound.mjs";
import { dub } from "./voices.mjs";

const [episode, folder = "toons/out", cut = "both"] = process.argv.slice(2);
if (!episode) throw Error("node toons/film.mjs episode [folder] [square|vertical|both|sheet|still:FRAME]");

async function load(name) {
  if (name.endsWith(".json")) return JSON.parse(readFileSync(name, "utf8"));
  const file = existsSync(name) ? resolve(name) : resolve("toons/episodes", name + ".mjs");
  return (await import(pathToFileURL(file))).default;
}

const toon = await load(episode), show = stage(toon, { canvas: createCanvas }), code = toon.manifest?.code || "toon";
mkdirSync(folder, { recursive: true });

if (cut === "sheet") {
  const every = Number(process.argv[5]) || 12, cell = 300, cols = 8;
  const list = [];
  for (let f = 0; f < show.frames; f += every) list.push(f);
  const sheet = createCanvas(cols * cell, Math.ceil(list.length / cols) * cell), sg = sheet.getContext("2d");
  const page = createCanvas(600, 600), g = page.getContext("2d");
  list.forEach((f, i) => {
    show.draw(g, f);
    const x = (i % cols) * cell, y = Math.floor(i / cols) * cell;
    sg.drawImage(page, x, y, cell, cell);
    sg.fillStyle = "#000";
    sg.fillRect(x, y, 54, 22);
    sg.fillStyle = "#fff";
    sg.font = "16px Helvetica";
    sg.fillText(String(f), x + 5, y + 16);
  });
  writeFileSync(join(folder, code + "-sheet.jpg"), sheet.toBuffer("image/jpeg", { quality: 0.82 }));
  console.log(join(folder, code + "-sheet.jpg"), list.length, "frames of", show.frames);
} else if (cut.startsWith("still:")) {
  const page = createCanvas(1080, 1080);
  show.draw(page.getContext("2d"), Number(cut.slice(6)));
  writeFileSync(join(folder, code + "-" + cut.slice(6) + ".png"), page.toBuffer("image/png"));
  console.log(join(folder, code + "-" + cut.slice(6) + ".png"));
} else {
  if (!["square", "vertical", "both"].includes(cut)) throw Error("Choose square, vertical, both, sheet or still:FRAME");
  const temp = mkdtempSync(join(folder, ".film-")), audio = join(temp, "tape.f32");
  try {
    const [left, right] = dub(soundtrack(show.cues, show.frames, show.fps), toon, rate);
    const pcm = Buffer.alloc(left.length * 8);
    for (let i = 0; i < left.length; i++) {
      pcm.writeFloatLE(left[i], i * 8);
      pcm.writeFloatLE(right[i], i * 8 + 4);
    }
    writeFileSync(audio, pcm);
    writeFileSync(join(folder, code + ".vtt"), captions(toon));
    async function film(name, w, h) {
      const page = createCanvas(w, h), g = page.getContext("2d"), file = join(temp, name);
      const ff = spawn("ffmpeg", [
        "-nostdin", "-v", "error", "-f", "rawvideo", "-pix_fmt", "bgra", "-s:v", w + "x" + h, "-framerate", String(show.fps), "-i", "pipe:0",
        "-f", "f32le", "-ar", String(rate), "-ac", "2", "-i", audio,
        "-vf", "scale=out_color_matrix=bt709:out_range=tv", "-colorspace", "bt709", "-color_trc", "bt709", "-color_primaries", "bt709",
        "-pix_fmt", "yuv420p", "-c:v", "libx264", "-crf", "15", "-preset", "veryfast", "-threads:v", "2",
        "-c:a", "aac", "-b:a", "192k", "-movflags", "+faststart", "-metadata", "title=" + show.title, file,
      ], { stdio: ["pipe", "ignore", "inherit"] });
      function* pictures() {
        for (let f = 0; f < show.frames; f++) {
          show.draw(g, f);
          yield page.toBuffer("raw");
        }
      }
      const [status, input] = await Promise.allSettled([once(ff, "close"), pipeline(pictures(), ff.stdin)]);
      if (status.status === "rejected") throw status.reason;
      if (status.value[0] !== 0) throw Error("ffmpeg stopped with " + (status.value[1] || status.value[0]));
      if (input.status === "rejected") throw input.reason;
      renameSync(file, join(folder, name));
      console.log(join(folder, name), w, h, show.frames, "frames");
    }
    if (cut !== "vertical") await film(code + ".mp4", 1080, 1080);
    if (cut !== "square") await film(code + " - vertical.mp4", 1080, 1920);
  } finally {
    rmSync(temp, { recursive: true, force: true });
  }
}
