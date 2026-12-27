// One walk for the AC piece, .oskie cartridge and offline player.
// The host owns audio, files and the clipboard. Only the meadow takes time.
import {
  advance,
  bite,
  dateOf,
  duration,
  finished,
  fresh,
  hz,
  moodWord,
  record,
  watch,
} from "./meadow.mjs";
import { scene, viewScale } from "./scene.mjs";
import { ink, paper, lemon, rose, pen } from "./pen.mjs";
import { title } from "./lettering.mjs";
import { rhythm } from "./print.mjs";

const { min, max, round } = Math;
export const pixels = (canvas) =>
  canvas.getContext("2d").getImageData(0, 0, canvas.width, canvas.height).data;

function text(ctx, words, x, y, size, color, align = "center") {
  ctx.font = "bold " + size + "px monospace";
  ctx.textAlign = align;
  ctx.textBaseline = "middle";
  ctx.fillStyle = color;
  ctx.fillText(words, round(x), round(y));
}

function button(p, words, x, y, w, h, color) {
  const { ctx, fill, stroke } = p;
  const r = h * 0.48;
  ctx.beginPath();
  ctx.moveTo(x - w / 2 + r, y - r);
  ctx.lineTo(x + w / 2 - r, y - r);
  ctx.arc(x + w / 2 - r, y, r, -Math.PI / 2, Math.PI / 2);
  ctx.lineTo(x - w / 2 + r, y + r);
  ctx.arc(x - w / 2 + r, y, r, Math.PI / 2, Math.PI * 1.5);
  ctx.closePath();
  fill(color);
  stroke(ink, max(1, h * 0.056));
  text(ctx, words, x, y + h * 0.036, min(h * 0.52, w / (words.length * 0.65 + 1)), ink);
}

function ground(p, g, w, h, time, pad, prompt) {
  const { ctx, cross, line } = p;
  const scale = viewScale(g, w, h);
  const strip = min(0.205 * h, 126 * scale);
  const y = h - strip * 0.42;
  if (!g.started) {
    title(p, w, h, time, pad);
    const r = strip * 0.51;
    const width = min(w - r * 1.47, r * (prompt.length * 0.34 + 1.53));
    button(p, prompt, w / 2, y, width, r, paper);
    for (const sign of [-1, 1]) {
      const x = w / 2 + sign * (width / 2 + r * (0.41 + 0.07 * Math.sin(time * 0.07)));
      cross(x, y, r * 0.14, lemon, 1, r * 0.068);
    }
    return;
  }
  const size = min(strip * 0.355, w / 15);
  const margin = size * 0.85;
  text(ctx, g.replay ? "replay" : moodWord(g), margin, y, size, paper, "left");
  const remaining = Math.ceil((duration - g.tick) / hz);
  text(ctx, remaining + "s", w - margin, y, size, remaining <= 5 ? lemon : paper, "right");
  const baseline = h - strip * 0.09;
  const r = min(w / 148, strip * 0.045);
  const span = w - r * 5;
  line(r * 2.5, baseline, w - r * 2.5, baseline, size * 0.14, ink, 0.44);
  line(r * 2.5, baseline, r * 2.5 + (span * g.tick) / duration, baseline, size * 0.14, lemon);
  rhythm(p, g, r * 2.5, baseline, span, r);
}

// The picture always has the same aspect and resolution. Put the controls
// beside it in landscape, below it in portrait. Coordinates are normalized
// so that the same targets work on an AC screen and a Rax panel.
function gallery(p, print, day, w, h, pad, actions, notice) {
  const { ctx } = p;
  ctx.fillStyle = ink;
  ctx.fillRect(0, 0, w, h);
  const wide = w > h * 1.27;
  const room = h - pad;
  const s = min(w / 420, room / 370);
  const a = round(min(wide ? w - 150 * s : w, wide ? room : room - 101 * s));
  const x = round((w - a - (wide ? 150 * s : 0)) * 0.5);
  const y = round(pad + (room - a - (wide ? 0 : 101 * s)) * 0.5);
  ctx.drawImage(print, x, y, a, a);
  const cx = wide ? x + a + 75 * s : w * 0.5;
  const top = wide ? h / 2 + pad / 2 - (actions.length * 31 + 12) * s : y + a;
  text(ctx, day, cx, top + 20 * s, 18 * s, paper);
  const cell = wide ? 136 * s : min(w / actions.length, 160 * s);
  return actions.map((action, i) => {
    const X = wide ? cx : cx + (i - (actions.length - 1) / 2) * cell;
    const Y = top + (wide ? 66 + i * 62 : 63) * s;
    const label = action === "Link" && notice ? notice : action;
    button(p, label, X, Y, cell - 5 * s, 53 * s, i === 0 ? lemon : i === 1 ? rose : paper);
    return { action, x: X / w, y: Y / h, w: cell / w, h: (62 * s) / h };
  });
}

export function game({
  day = dateOf(),
  demo,
  makeCanvas = (w, h) => new OffscreenCanvas(w, h),
  labelPad = 0,
  onSound,
  onEnd,
  onSave,
  onLink,
  onQuiet,
} = {}) {
  const draw = scene(makeCanvas);
  const actions = ["Again", "Replay"];
  if (onSave) actions.push("Save");
  if (onLink) actions.push("Link");
  let g = fresh(demo?.day ?? day);
  let idle = 0,
    frame,
    print,
    targets = [],
    message = "",
    timer = 0,
    paintedMessage;

  function show(messageText) {
    message = messageText;
    timer = 100;
  }
  function sound(event) {
    if (event) onSound?.(event, g.marks.length - 1);
  }
  function step() {
    if (timer && --timer === 0) message = "";
    if (!g.started) {
      idle++;
      return;
    }
    if (finished(g)) return;
    sound(advance(g));
    if (finished(g) && !g.replay) onEnd?.(record(g));
  }
  function painting() {
    if (!finished(g)) return;
    if (!print) {
      print = makeCanvas(1024, 1024);
      draw(print.getContext("2d"), g, 1024, 1024, 0);
    }
    return print;
  }
  function start(replay) {
    print = null;
    targets = [];
    timer = 0;
    message = "";
    onQuiet?.();
    g = replay ? watch(replay) : fresh(g.day);
    sound(replay ? g.marks[0] : bite(g));
  }
  function press(action = "Eat", x, y) {
    if (finished(g)) {
      if (action === "Eat") {
        action =
          x === undefined
            ? "Again"
            : targets.find((b) => Math.abs(x - b.x) < b.w / 2 && Math.abs(y - b.y) < b.h / 2)
                ?.action;
      }
      if (action === "Save") onSave?.(painting(), g.day);
      if (action === "Link") onLink?.(record(g));
      if (action === "Replay") start(record(g));
      if (action === "Again") start();
      return;
    }
    if (action !== "Eat") return;
    if (!g.started && demo) {
      start(demo);
      return;
    }
    if (g.replay) {
      // One press skips the rest of a replay, without playing a minute
      // of sound at once or clobbering the player's own last walk.
      onQuiet?.();
      while (!finished(g)) advance(g);
      return;
    }
    sound(bite(g));
  }
  function render(w, h) {
    if (frame?.width !== w || frame?.height !== h) {
      frame = makeCanvas(w, h);
      targets = [];
    }
    if (finished(g) && targets.length && paintedMessage === message) return frame;
    const ctx = frame.getContext("2d", { willReadFrequently: true });
    const p = pen(ctx);
    const pad = min(labelPad, h * 0.14);
    if (finished(g)) {
      targets = gallery(p, painting(), g.day, w, h, pad, actions, message);
      paintedMessage = message;
    } else {
      const time = g.started ? g.tick : idle;
      draw(ctx, g, w, h, time);
      ground(p, g, w, h, time, pad, message || (demo ? "Tap to replay" : "Tap to eat"));
    }
    return frame;
  }
  return {
    step,
    press,
    render,
    painting,
    show,
    get state() {
      return g;
    },
  };
}
