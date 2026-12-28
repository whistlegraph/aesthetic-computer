// Toon, 2026.12.27
// Plays a cartoon that is a file. `toon` plays the newest, `toon~woofbark`
// plays one by name. Tap to start, then tap to join in.
//
// A toon is data: symbols, shots, keys, cues and lines (lib/toon.mjs). This
// piece only keeps time, fires the sounds and hands each frame to the player.

import { stage } from "../lib/toon.mjs";
import woofbark from "../lib/toons/woofbark.mjs";

const shows = { woofbark };
// Recorded lines are large, so each show's are fetched apart from its drawing.
const recordings = { woofbark: () => import("../lib/toons/woofbark.voices.mjs") };
const newest = "woofbark";

let toon, show, play, nextCue, nextLine, fallback, takes, taped;
const voices = new Map();
const tape = name => "toon-" + toon.manifest.code + "-" + name;

export function boot({ cursor, params }) {
  cursor("native");
  toon = shows[params[0]] || shows[newest];
  show = stage(toon);
  play = fallback = takes = null;
  taped = false;
  const asked = toon;
  recordings[toon.manifest.code]?.().then(({ default: found }) => { if (toon === asked) takes = found; }).catch(() => {});
}

// Hand the recorded lines to the speaker once, when both have arrived.
function loadTape(sound) {
  if (taped || !takes || !sound?.registerSample) return;
  for (const [name, { rate, pcm }] of Object.entries(takes)) {
    const bytes = Uint8Array.from(atob(pcm), c => c.charCodeAt(0));
    sound.registerSample(tape(name), Array.from(new Int16Array(bytes.buffer), v => v / 32768), rate);
  }
  taped = true;
}

export function meta() {
  const { title, description: desc } = shows[newest].manifest;
  return { title, desc };
}

export function act({ event: e, screen, sound, needsPaint }) {
  if (e.is("reframed")) return needsPaint();
  if (!e.is("touch") && !e.is("keyboard:down:space") && !e.is("keyboard:down:enter")) return;
  needsPaint();
  if (!play) {
    stopVoices();
    play = { start: performance.now(), frame: 0, taps: [] };
    nextCue = nextLine = 0;
    return;
  }
  if (!toon.tap) return;
  const touched = e.is("touch");
  play.taps.push({ x: touched ? e.x / screen.width : 0.5, y: touched ? e.y / screen.height : 0.6, frame: play.frame });
  if (play.taps.length > 24) play.taps.shift();
  const voice = sound?.chirp?.({ pitch: 2900 + 500 * Math.random(), slide: 3700, count: 2, rate: 14, volume: 0.16 });
  if (voice) voices.set(voice, performance.now() + 200);
}

export function sim({ sound, needsPaint }) {
  loadTape(sound);
  if (!play) return;
  const now = performance.now(), frame = Math.floor((now - play.start) * show.fps / 1000);
  if (play.frame !== frame) needsPaint();
  play.frame = frame;
  for (const [voice, until] of voices) if (until < now) voices.delete(voice);
  if (frame >= show.frames) {
    play = null;
    stopVoices();
    return;
  }
  while (nextCue < show.cues.length && show.cues[nextCue].f <= frame) {
    const { f, kind, params } = show.cues[nextCue++];
    if (frame - f > 2) continue; // Skip old sounds after a background tab wakes.
    const voice = sound?.[kind]?.(params);
    if (voice) voices.set(voice, now + 1000 * (params.duration || 1));
  }
  while (nextLine < show.lines.length && show.lines[nextLine].f <= frame) {
    const line = show.lines[nextLine++];
    if (!line.take || !taped || frame - line.f > 2) continue;
    const voice = sound?.play?.(tape(line.take), { volume: line.gain ?? 1, pan: line.pan || 0 });
    if (voice?.kill) voices.set(voice, now + 1000 * line.len / show.fps + 400);
  }
}

function paintFrame(ctx) {
  if (!show) show = stage(toon = shows[newest]); // A preview can be asked for before boot.
  if (play) show.draw(ctx, play.frame, { taps: play.taps });
  else show.draw(ctx, toon.manifest?.poster ?? 0);
}

function pixels({ width: w, height: h, pixels }) {
  if (!fallback || fallback.canvas.width !== w || fallback.canvas.height !== h) {
    fallback = new OffscreenCanvas(w, h).getContext("2d", { willReadFrequently: true });
  }
  paintFrame(fallback);
  pixels.set(fallback.getImageData(0, 0, w, h).data);
}

export function paint({ hd, screen, wipe }) {
  const layer = hd?.();
  if (layer) {
    wipe(25, 24, 53);
    paintFrame(layer.ctx);
  } else pixels(screen);
  return false; // Keep the picture until sim asks for the next frame.
}

export function preview({ screen }) { pixels(screen); }
export function icon({ screen }) { pixels(screen); }

function stopVoices() {
  for (const voice of voices.keys()) voice.kill(0.02);
  voices.clear();
}

export function leave() {
  stopVoices();
  fallback = play = null;
}
