// film.mjs — a whistlegraph performance as an .mp4 with its voice under it,
// and the finished drawing as a .png. Node only: ffmpeg binds the frames.
import { spawn, spawnSync } from "node:child_process";
import { existsSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { perform } from "./format.mjs";
import { stage, paint, rendererFor } from "./render.mjs";
import { encode } from "../picture/png.mjs";

// The Homebrew build first: a shim earlier on PATH has broken captures before.
const FFMPEG = ["/opt/homebrew/bin/ffmpeg", "/usr/local/bin/ffmpeg"].find((file) => existsSync(file)) || "ffmpeg";
export const SIZES = { tall: [1080, 1920], square: [1080, 1080] };

/** The drawing once every mark has been sung, as PNG bytes. */
export function renderPage(wg, { renderer = "paper", voice = 0, take = 0, width = 1024, height = 1024 } = {}) {
  rendererFor(renderer);
  const played = perform(wg, { voice, take });
  return encode({ width, height, data: paint(stage(wg, played, { width, height }), played.seconds + 30, renderer) });
}

// Where the voice's sound comes from, for ffmpeg: an embedded file written to
// a scratch folder, or the https address itself.
function audioInput(wg, voice, scratch) {
  if (!voice.audio) return null;
  if (/^https:\/\//.test(voice.audio)) return voice.audio;
  const file = path.join(scratch, path.basename(voice.audio));
  writeFileSync(file, Buffer.from(wg.files[voice.audio].base64, "base64"));
  return file;
}

/**
 * Render the performance to `out`. Soft renderers (sky) draw at half size and
 * are scaled up by ffmpeg, which their smoke does not show and which keeps a
 * two-minute reel to minutes. Returns the frame count and seconds.
 */
export async function renderFilm(wg, out, { renderer = "sky", voice = 0, take = 0, size, fps = 30, tail = 1.5, half } = {}) {
  const look = rendererFor(renderer);
  if (spawnSync(FFMPEG, ["-version"]).status !== 0) throw new Error("A whistlegraph film needs ffmpeg: brew install ffmpeg");
  const [width, height] = size || (look.caption ? SIZES.tall : SIZES.square);
  const shrink = (half ?? look.swell > 0) ? 2 : 1;
  const played = perform(wg, { voice, take });
  const staged = stage(wg, played, { width: Math.round(width / shrink / 2) * 2, height: Math.round(height / shrink / 2) * 2 });
  const seconds = played.seconds + tail, frames = Math.ceil(seconds * fps);
  const scratch = mkdtempSync(path.join(tmpdir(), "whistlegraph-"));
  try {
    const sung = wg.voices[played.voice];
    const audio = audioInput(wg, sung, scratch);
    const args = ["-hide_banner", "-loglevel", "error", "-y", "-f", "rawvideo", "-pix_fmt", "rgba", "-s", `${staged.width}x${staged.height}`, "-r", String(fps), "-i", "-"];
    if (audio) args.push("-ss", String(sung.start || 0), "-i", audio, "-map", "0:v", "-map", "1:a", "-c:a", "aac", "-b:a", "192k");
    if (shrink > 1) args.push("-vf", `scale=${width}:${height}:flags=lanczos`);
    args.push("-t", seconds.toFixed(3), "-c:v", "libx264", "-preset", "veryfast", "-crf", "18", "-pix_fmt", "yuv420p", "-movflags", "+faststart", out);
    const ff = spawn(FFMPEG, args, { stdio: ["pipe", "ignore", "pipe"] });
    let errors = "";
    ff.stderr.on("data", (chunk) => { errors += chunk; });
    const done = new Promise((resolve, reject) => {
      ff.on("error", reject);
      ff.on("close", (code) => (code ? reject(new Error(`ffmpeg exited ${code}: ${errors.trim().split("\n").pop()}`)) : resolve()));
    });
    ff.stdin.on("error", () => {}); // a failed ffmpeg closes its input; the close above reports why
    for (let k = 0; k < frames; k++) {
      if (ff.exitCode !== null) break;
      if (!ff.stdin.write(paint(staged, k / fps, renderer))) await new Promise((resolve) => ff.stdin.once("drain", resolve));
    }
    ff.stdin.end();
    await done;
    return { frames, seconds: +seconds.toFixed(3), width, height, renderer, voice: sung.id, lang: sung.lang, take: played.take, audio: Boolean(audio) };
  } finally {
    rmSync(scratch, { recursive: true, force: true });
  }
}
