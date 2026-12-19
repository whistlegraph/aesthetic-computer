import { soundtrack } from "./soundtrack.mjs";
import { existsSync, lstatSync, readFileSync, writeFileSync } from "node:fs";
import { sign } from "node:crypto";
import { homedir } from "node:os";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { setTimeout as sleep } from "node:timers/promises";
import {
  originSocket,
  originState,
  hearOrigin,
  originActors,
} from "../../../rax/spectator-state.mjs";
import { camera, width, height, landscape } from "./camera.mjs";

const mode = process.argv[2];
if (!["preview", "test", "live", "watch", "feed", "render", "studio"].includes(mode))
  throw Error("Unknown camera mode");
// Both VPS modes use one Matroska pipe with two video tracks and one
// soundtrack. Only a confirmed show reports a broadcast eye to Rax.
const studio = mode === "studio", renderOnly = mode === "render";
const vps = studio || renderOnly;
if (vps && (process.stdout.isTTY || process.argv.length !== 3 ||
    (studio && (process.env.RAX_TV_ON_RELAY !== "1" || !existsSync("saved-inputs")))))
  throw Error("Use the private VPS camera pipe");
// A bounded Mac encoder. The trusted relay receives FLV over SSH, and
// the worker never needs the platform credentials or a listening port.
const feed = mode === "feed";
if (
  feed &&
  (process.stdout.isTTY || !/^(?:[1-9]|[12]\d|30)$/.test(process.argv[3]))
)
  throw Error("Pipe feed into a receiver and provide 1 to 30 seconds");
const frames = feed ? Number(process.argv[3]) * 30 : renderOnly ? 180 : 300;
const live = mode === "live",
  watch = mode === "watch",
  preview = mode === "preview";
const relayArgs = ["relay.py", mode];
if (live) {
  const [code] = await once(
    spawn("./.venv/bin/python", ["relay.py", "check"], { stdio: "inherit" }),
    "exit",
  );
  if (code !== 0) process.exit(1);
}

const res = await fetch("https://rax.ac/map", {
  signal: AbortSignal.timeout(12000),
});
if (!res.ok) throw Error("Stage unavailable");
const { stage } = await res.json();
const markEye = studio || live || (feed && process.argv[4] === "tiktok");
function eyeKey() {
  const path = homedir() + "/.config/rax-live/eye.pem";
  const info = lstatSync(path);
  if (!info.isFile() || info.mode & 0o077) throw Error("Camera key not private");
  return readFileSync(path);
}
const key = markEye && eyeKey();
let proof,
  sentAt = -Infinity;
let platforms = [], checkedAt = -Infinity;
function publicOutputs(now) {
  if (now - checkedAt < 500) return platforms;
  checkedAt = now;
  platforms = [];
  try {
    const health = JSON.parse(readFileSync("health", "utf8"));
    if (Math.abs(Date.now() - health.at) < 4000)
      platforms = ["youtube", "twitch", "tiktok"].filter(name =>
        health[name]?.video > 0 && health[name]?.audio > 0 &&
        Number.isFinite(health[name].age) && health[name].age >= 0 && health[name].age < 3 &&
        existsSync(name + ".public"));
  } catch { /* The relay has not confirmed a current output. */ }
  return platforms;
}
const render = await camera(
  stage,
  markEye
    ? ({ x, y, z, yaw, pitch }) => {
        const now = performance.now();
        if (proof === undefined && sentAt === -Infinity) return;
        if (studio && !publicOutputs(now).length) return;
        if (
          now - sentAt < 95 ||
          ws.readyState !== 1 ||
          ws.bufferedAmount > 8192
        )
          return;
        ws.send(
          JSON.stringify({
            type: "tv-eye",
            proof,
            platforms: studio ? platforms : undefined,
            pose: [x, y, z, yaw, pitch],
          }),
        );
        proof = undefined;
        sentAt = now;
      }
    : null,
  vps ? "portrait" : "orbit",
);
const renderWide = vps ? await camera(stage, null, "wide") : null;
const ws = new WebSocket(originSocket + (markEye ? "&camera=tiktok" : "")),
  state = originState();
ws.onmessage = (e) => {
  if (markEye && e.data.startsWith('{"type":"welcome"')) {
    const { cameraChallenge } = JSON.parse(e.data);
    if (/^[a-f0-9]{48}$/.test(cameraChallenge)) {
      proof = sign(
        null,
        Buffer.from("rax:tiktok:" + cameraChallenge),
        key,
      ).toString("base64");
    }
  }
  hearOrigin(state, e.data, performance.now());
};
const host = (actors) =>
  actors.find((p) => p.kind === "player" && p.name === "@jeffrey");
let encoder, relay;
function writeFrame(pipe, frame) {
  return new Promise((resolve, reject) =>
    pipe.write(frame, (err) => err ? reject(err) : resolve()));
}
try {
  const deadline = performance.now() + 15000;
  while (
    performance.now() < deadline &&
    (!state.frames || (!watch && !vps && !host(originActors(state, performance.now()))))
  )
    await sleep(100);
  if (!state.frames || performance.now() - state.lastSnapshot > 2000)
    throw Error("No stage feed");
  if ((live || feed) && !host(originActors(state, performance.now())))
    throw Error("Join the main stage first");
  if (!watch) writeFileSync("bells.pcm", soundtrack());
  const args = [
    "-nostdin",
    "-hide_banner",
    "-loglevel",
    "error",
    "-y",
    ...(vps ? ["-filter_threads","1","-thread_queue_size","8"] : []),
    "-f",
    "rawvideo",
    "-pixel_format",
    "rgba",
    "-video_size",
    width + "x" + height,
    "-framerate",
    "30",
    "-i",
    "pipe:0",
  ];
  if (vps) {
    args.push("-thread_queue_size", "8", "-f", "rawvideo", "-pixel_format", "rgba",
      "-video_size", landscape.width + "x" + landscape.height, "-framerate", "30", "-i", "pipe:3");
  }
  if (watch) {
    // The private confidence monitor travels over SSH only. No TikTok relay.
    args.push(
      "-vf",
      "fps=20,drawtext=fontfile=/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf:text='rax.ac':fontsize=24:fontcolor=white:shadowx=1:shadowy=2:shadowcolor=black@0.7:x=(w-tw)/2:y=82",
      "-an",
      "-c:v",
      "libvpx",
      "-deadline",
      "realtime",
      "-cpu-used",
      "6",
      "-threads",
      "2",
      "-lag-in-frames",
      "0",
      "-pix_fmt",
      "yuv420p",
      "-b:v",
      "480k",
      "-g",
      "20",
      "-f",
      "webm",
      "-live",
      "1",
      "-cluster_time_limit",
      "200",
      "pipe:1",
    );
  } else {
    const label = "drawtext=fontfile=/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf:text='rax.ac':fontcolor=white:shadowx=2:shadowy=3:shadowcolor=black@0.7";
    args.push(
      "-stream_loop",
      "-1",
      "-f",
      "s16le",
      "-ar",
      "48000",
      "-ac",
      "1",
      "-i",
      "bells.pcm",
      ...(vps ? ["-map", "0:v", "-map", "1:v", "-map", "2:a",
        "-filter:v:1", "scale=1280:720:flags=neighbor,"+label+":fontsize=34:x=44:y=36"] : []),
      "-filter:v:0",
      "scale=720:1280:flags=neighbor" + (feed ? "" : ","+label+":fontsize=47:x=(w-tw)/2:y=165"),
      ...(feed
        ? ["-c:v", "h264_videotoolbox", "-realtime", "1", "-bf", "0"]
        : [
            "-c:v",
            "libx264",
            "-preset",
            "veryfast",
            "-tune",
            "zerolatency",
            "-threads:v",
            vps ? "2" : "3",
          ]),
      "-pix_fmt",
      "yuv420p",
      "-g",
      "60",
      "-keyint_min",
      "60",
      "-sc_threshold",
      "0",
      "-b:v",
      "3200k",
      "-maxrate:v",
      vps ? "3200k" : "3400k",
      ...(vps ? ["-bf:v","0","-minrate:v","3200k","-x264-params:v","nal-hrd=cbr:force-cfr=1"] : []),
      "-bufsize",
      "6400k",
      "-c:a",
      "aac",
      "-b:a",
      "128k",
      "-ar",
      "48000",
      "-ac",
      "2",
      "-shortest",
    );
    if (preview) args.push("-movflags", "+faststart", "preview.mp4");
    else if (vps) args.push("-f","matroska","-live","1","-cluster_time_limit","120","pipe:1");
    else args.push("-f", "flv", "-flvflags", "no_duration_filesize", "pipe:1");
  }
  encoder = spawn("ffmpeg", args, {
    stdio: [
      "pipe",
      watch || feed || vps ? "inherit" : preview ? "ignore" : "pipe",
      "inherit",
      ...(vps ? ["pipe"] : []),
    ],
  });
  const encoded = once(encoder, "exit");
  encoder.stdin.on("error", () => {});
  if (vps) encoder.stdio[3].on("error", () => {});
  let delivered;
  if (!preview && !watch && !feed && !vps) {
    relay = spawn("./.venv/bin/python", relayArgs, {
      stdio: ["pipe", "ignore", "inherit"],
    });
    delivered = once(relay, "exit");
    relay.stdin.on("error", () => {});
    relay.on("exit", () => {
      if (!encoder.stdin.writableEnded) encoder.kill();
    });
    encoder.stdout.pipe(relay.stdin);
  }
  const start = performance.now();
  let lastHost = start,
    count = 0,
    followed = 0;
  while (live || watch || studio || count < frames) {
    const now = performance.now(),
      actors = originActors(state, now),
      player = host(actors);
    if (player) lastHost = now;
    if (
      (!watch && !vps && now - lastHost > 12000) ||
      now - state.lastSnapshot > 3000 ||
      ws.readyState !== 1
    ) {
      console.error("Camera stopped", {
        socket: ws.readyState,
        snapshotAgeMs: Math.round(now - state.lastSnapshot),
        hostAgeMs: Math.round(now - lastHost),
      });
      break;
    }
    if (now - start - (count * 1000) / 30 > 3000) throw Error("Camera stalled");
    const objects = [...state.standing, ...state.objects];
    const seconds = (now - start) / 1000;
    const pixels = render(player, actors, objects, seconds);
    if (feed) address(pixels);
    if (vps) {
      const widePixels = renderWide(player, actors, objects, seconds);
      // Hold both buffers until FFmpeg has consumed this exact snapshot.
      await Promise.all([writeFrame(encoder.stdin, pixels), writeFrame(encoder.stdio[3], widePixels)]);
    } else await writeFrame(encoder.stdin, pixels);
    if (player) followed++;
    count++;
    await sleep(Math.max(0, start + (count * 1000) / 30 - performance.now()));
  }
  encoder.stdin.end();
  if (vps) encoder.stdio[3].end();
  if ((await encoded)[0] !== 0 || (delivered && (await delivered)[0] !== 0))
    throw Error("Output failed");
  console.error({
    count,
    followed,
    fps: ((count * 1000) / (performance.now() - start)).toFixed(1),
  });
  if (!live && !watch && !studio && count !== frames) throw Error("Incomplete test");
} finally {
  ws.close();
  for (const p of [encoder, relay]) if (p?.exitCode === null) p.kill();
}

// Homebrew FFmpeg can lack drawtext. Stamp rax.ac onto the small frame.
function address(pixels) {
  const rgba = new Uint32Array(
    pixels.buffer,
    pixels.byteOffset,
    width * height,
  );
  const rows = [
    "1011 0110 1001 0000 0110 0111",
    "1100 0001 1001 0000 0001 1000",
    "1000 0111 0110 0000 0111 1000",
    "1000 1001 1001 0110 1001 1000",
    "1000 0111 1001 0110 0111 0111",
  ];
  for (const shift of [2, 0]) {
    for (let y = 0; y < rows.length; y++) {
      for (let x = 0; x < rows[y].length; x++) {
        if (rows[y][x] !== "1") continue;
        for (let i = 0; i < 4; i++) {
          const start =
            (83 + y * 4 + i + shift) * width + width / 2 - 58 + x * 4 + shift;
          rgba.fill(shift ? 0xff202036 : 0xffffffff, start, start + 4);
        }
      }
    }
  }
}
