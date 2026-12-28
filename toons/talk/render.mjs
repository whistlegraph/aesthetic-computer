// Render in Chrome's WebGL context at the exact frame numbers. No recording,
// real-time timing assumptions or folder full of uncompressed pictures.
import puppeteer from "puppeteer";
import { mkdirSync, mkdtempSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { fileURLToPath } from "node:url";
import { pipeline } from "node:stream/promises";
import { join } from "node:path";
import { fps, frames } from "./score.mjs";

const source = fileURLToPath(new URL("../out/talk/", import.meta.url));
const folder = process.argv[2] || source;
const cut = process.argv[3] || "both";
if (!["square", "vertical", "both", "stills"].includes(cut)) throw Error("Unknown cut " + cut);
mkdirSync(folder, { recursive: true });

const browser = await puppeteer.launch({
  executablePath: process.env.CHROME_PATH || (process.platform === "darwin"
    ? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" : undefined),
  headless: true, args: ["--mute-audio", "--disable-background-networking", "--disable-extensions"],
});
try {
  const page = await browser.newPage();
  await page.setOfflineMode(true);
  page.on("pageerror", e => console.error(e.message));
  await page.addScriptTag({ path: join(source, "print.js") });

  async function take(w, h, f) {
    const png = await page.evaluate((w,h,f) => Press.frame(w,h,f), w, h, f);
    return Buffer.from(png, "base64");
  }
  async function film(name, w, h) {
    const dir = mkdtempSync(join(folder, ".ink-"));
    const file = join(dir, name);
    try {
      const ff = spawn("ffmpeg", [
        "-nostdin", "-v", "error", "-f", "image2pipe", "-framerate", String(fps), "-c:v", "png", "-i", "pipe:0",
        "-f", "f32le", "-ar", "48000", "-ac", "2", "-i", join(source, "sound.f32"), "-i", join(source, "Fetch.vtt"),
        "-map", "0:v:0", "-map", "1:a:0", "-map", "2:s:0",
        "-vf", "scale=out_color_matrix=bt709:out_range=tv", "-colorspace", "bt709",
        "-color_trc", "bt709", "-color_primaries", "bt709", "-pix_fmt", "yuv420p",
        "-c:v", "libx264", "-crf", "15", "-preset", "veryfast", "-threads:v", "2",
        "-c:a", "aac", "-b:a", "192k", "-movflags", "+faststart",
        "-c:s", "mov_text", "-metadata:s:s:0", "language=eng", "-disposition:s:0", "0",
        "-metadata", "title=Fetch! · AC Toons 01 · Talking cut", file,
      ], { stdio: ["pipe", "ignore", "inherit"] });
      async function* pictures() {
        for (let f = 0; f < frames; f++) {
          if (f % 120 === 0) console.log(name, f, "of", frames);
          yield await take(w, h, f);
        }
      }
      const [status, input] = await Promise.allSettled([once(ff, "close"), pipeline(pictures(), ff.stdin)]);
      if (status.status === "rejected") throw status.reason;
      const [code, signal] = status.value;
      if (code === 75) process.exitCode = 75;
      if (code !== 0) throw Error("ffmpeg stopped with " + (signal || code));
      if (input.status === "rejected") throw input.reason;
      renameSync(file, join(folder, name));
      console.log(name, w, h, frames, "frames");
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  }
  writeFileSync(join(folder, "Flight.png"), await take(1080,1080,310));
  writeFileSync(join(folder, "On paper.png"), await take(1080,1080,921));
  if (cut === "both" || cut === "square") await film("Fetch.mp4", 1080, 1080);
  if (cut === "both" || cut === "vertical") await film("Fetch - vertical.mp4", 1080, 1920);
} finally {
  await browser.close();
}
