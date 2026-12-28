// Fetch! as a self-contained AC piece. BIOS decodes one stereo print.
import { paint as picture, stage, start, url, call } from "./cut.mjs";
import { fps, frames } from "./score.mjs";
export { icon, preview } from "../../system/public/aesthetic.computer/disks/toons.mjs";

export function meta() {
  return { title: "AC Toons · Fetch! · Talking cut",
    desc: "Pip chases a stick through the page. Tap again to call up to three friends." };
}

let view, track, show, sample, origin, recording, flat;
let calibrating = false;

export async function boot({ cursor, net }) {
  cursor("native");
  view = stage();
  const raw = Uint8Array.from(atob(url.slice(url.indexOf(",") + 1)), c => c.charCodeAt(0));
  recording = URL.createObjectURL(new Blob([raw], { type: "audio/mpeg" }));
  sample = await net.preload({ path: recording, extension: "mp3" });
}

export function act({ event, screen, needsPaint, sound }) {
  if (event.is("reframed")) return needsPaint();
  const tap = event.is("touch");
  if (!tap && !event.is("keyboard:down:space") && !event.is("keyboard:down:enter")) return;
  if (!show || show.frame >= 933) {
    track?.kill(0.02);
    show = start();
    origin = performance.now();
    track = sound.play(sample);
  } else {
    call(show, tap ? event.x / screen.width : 0.5, tap ? event.y / screen.height : 0.5);
    sound.chirp({ pitch: 815, slide: 1722, count: 1, volume: 0.16 });
  }
  needsPaint();
}

export function sim({ needsPaint }) {
  if (!show) return;
  const now = performance.now();
  const frame = Math.max(0, Math.floor((now - origin) * fps / 1000));
  if (show.frame === frame) return;
  needsPaint();
  if (frame >= frames) {
    show = track = null;
    return;
  }
  show.frame = frame;
  // Reconcile a late AudioContext start with the actual sample playhead.
  if (frame % 24 === 7 && track?.progress && !calibrating) {
    calibrating = true;
    const take = track;
    take.progress().then(({ progress, duration }) => {
      if (take === track && progress > 0 && duration > 0) {
        const drift = performance.now() - origin - progress * duration * 1000;
        if (Math.abs(drift) > 60) origin += drift;
      }
    }).finally(() => { calibrating = false; });
  }
}

export function paint({ hd, screen, wipe }) {
  const layer = hd?.();
  if (!view) return false;
  if (layer) {
    wipe(25,24,53);
    picture(view, layer.ctx, show);
  } else {
    const { width, height, pixels } = screen;
    if (flat?.canvas.width !== width || flat.canvas.height !== height) {
      flat = new OffscreenCanvas(width, height).getContext("2d");
    }
    picture(view, flat, show);
    pixels.set(flat.getImageData(0,0,width,height).data);
  }
  return false;
}

export function leave() {
  track?.kill(0.02);
  view?.dispose();
  if (recording) URL.revokeObjectURL(recording);
  view = track = sample = show = recording = flat = null;
  calibrating = false;
}
