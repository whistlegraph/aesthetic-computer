// Toon: a cartoon as data, and the one player that shows it.
//
// The Flash idea, kept small: a library of symbols, each a drawing with a
// pivot; shots that place them on a timeline with keys; sound cues and spoken
// lines at frame addresses. The piece, the offline page and the movie
// renderer all call `stage(toon).draw(ctx, frame)`, so they cannot disagree.
//
//   { format: "ac.toon", version: 1, manifest: { code, title, … },
//     stage:   { fps, paper, ink },
//     palette: { name: "#hex", … },
//     symbols: { name: { pivot: [x, y], talk: [x, y], parts: [part, …] } },
//     shots:   [{ name, len, back: [layer, …], cast: [actor, …], camera, iris }],
//     cues:    [{ f, kind, params }],
//     lines:   [{ f, len, who, text, poses, at, take }],
//     takes:   { name: { rate, pcm } } }
//
// part    One of: a path { d, fill, line, width } in M L Q C Z; an oval
//         { oval: [x, y, rx, ry, turn] }; a drawn stroke { marks } from
//         toon-marks; words { text, at, size, colors }; or another symbol
//         { use, as, at, turn, scale, set }. Any part may carry
//         `if: { key: value }` and is drawn only while the actor's `set`
//         matches, which is how a face keeps several mouths.
// actor   { id, use, keys: [{ f, x, y, turn, scale, sx, sy, alpha, set,
//         parts: { as: { … } }, ease }], sway, blink, draw, on }. A key
//         carries forward what it does not mention. `ease` names how the
//         actor arrives at that key. `sway` adds a sine to one property;
//         `on: 2` holds each pose for two frames.
// lines   What is said. `who` is an actor id; the words go up in a bubble
//         whose tail finds the speaker, and `poses` (two characters a frame:
//         mouth shape, then how open 0–9) moves the speaker's mouth. `take`
//         names a recording in `takes`: 16-bit mono, base64.
//
// camera  A shot's `camera` is keys too: { f, x, y, zoom, turn, ease }, where
//         (x, y) is the point of the world in the middle of the frame. `ease:
//         "hold"` cuts. `follow: { id, pull }` keeps an actor in frame, `drift`
//         floats the camera as if hand-held, `shake: [from, to, amount]` rattles.
//         `focus` is the depth that is sharp and `blur` how fast things soften
//         away from it, so a key can rack focus from the cast to the hills.
// light   `ambient` is the colour everything is multiplied by, as one colour
//         or keys of them, and `lights: [{ at | on, radius, color, power,
//         glow, flicker, keys }]` are pools the ambient does not reach. An
//         actor with `shadow` stands on one, which leans away from the light.
// motion  Besides keys an actor can `look` at another actor or a point,
//         swing the legs named in `stride` as it covers ground, let the parts
//         in `drag` trail behind a move, `stretch` with speed and leave a
//         `smear`. A key with `hop` is arrived at through the air.
// depth   Every backdrop layer and actor has a `depth`: 0 is painted on the
//         lens and never moves, 1 is the world the cast stands in, more than
//         1 passes in front and moves faster. Layers in `back` go behind the
//         cast and layers in `front` before it. The kinds are listed by `backdrops`.
//
// The stage is a 640 square in the middle of any screen; backdrops run out
// to the edges. Nothing in a toon file runs code.
import { drawMarks, schedule, INK } from "./toon-marks.mjs";
import { strokes, measure, wrap } from "./toon-letters.mjs";

export const FORMAT = "ac.toon", VERSION = 1, SIZE = 640;
const { sin, cos, PI, min, max, floor, ceil, hypot } = Math;
const wrapped = (v, period) => ((v % period) + period) % period;
const clamp = u => min(1, max(0, u));

export const eases = {
  linear: u => u,
  in: u => u * u,
  out: u => 1 - (1 - u) * (1 - u),
  inout: u => u * u * (3 - 2 * u),
  back: u => { const v = u - 1; return v * v * (2.70158 * v + 1.70158) + 1; },
  bounce: u => {
    if (u < 1 / 2.75) return 7.5625 * u * u;
    if (u < 2 / 2.75) return 7.5625 * (u -= 1.5 / 2.75) * u + 0.75;
    if (u < 2.5 / 2.75) return 7.5625 * (u -= 2.25 / 2.75) * u + 0.9375;
    return 7.5625 * (u -= 2.625 / 2.75) * u + 0.984375;
  },
  // Past the mark and back a few times, each swing smaller.
  spring: u => 1 - cos(u * PI * 4.5) * Math.exp(-u * 6) * (1 - u),
  hold: () => 0,
};

const rest = { x: 0, y: 0, turn: 0, scale: 1, sx: 1, sy: 1, alpha: 1, draw: 1 };
const numbers = Object.keys(rest);
const optics = ["x", "y", "turn", "scale", "focus", "blur"];

function rgb(hex) {
  const m = /^#?([0-9a-f]{3}|[0-9a-f]{6})$/i.exec(hex || "");
  if (!m) return /^rgb/.test(hex || "") ? hex.match(/[\d.]+/g).slice(0, 3).map(Number) : [255, 255, 255];
  const h = m[1].length === 3 ? [...m[1]].map(c => c + c).join("") : m[1];
  return [0, 2, 4].map(i => parseInt(h.slice(i, i + 2), 16));
}

function rng(seed) {
  let a = (seed * 2654435761) >>> 0 || 1;
  return () => {
    a = (a + 0x6d2b79f5) >>> 0;
    let t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

// Fill every key forward so any two neighbours can be blended directly.
function settle(keys) {
  let last = { ...rest, set: {}, parts: {} };
  return [...keys].sort((a, b) => a.f - b.f).map(key => {
    const parts = { ...last.parts };
    for (const [name, pose] of Object.entries(key.parts || {})) {
      parts[name] = { ...rest, x: 0, y: 0, ...last.parts[name], ...pose, set: { ...last.parts[name]?.set, ...pose.set } };
    }
    last = { ...last, ...key, set: { ...last.set, ...key.set }, parts, ease: key.ease, hop: key.hop || 0 };
    return last;
  });
}

function blend(a, b, u, list = numbers) {
  const out = { ...a };
  for (const k of list) out[k] = a[k] + (b[k] - a[k]) * u;
  return out;
}

function poseAt(keys, f, list = numbers) {
  let i = 0;
  while (i < keys.length - 1 && keys[i + 1].f <= f) i++;
  const a = keys[i], b = keys[i + 1];
  if (!b || f <= a.f) return { ...a };
  const along = clamp((f - a.f) / (b.f - a.f)), u = (eases[b.ease] || eases.inout)(along);
  const pose = blend(a, b, u, list);
  if (b.hop) pose.y -= b.hop * 4 * along * (1 - along); // A key with `hop` is arrived at through the air.
  pose.parts = {};
  for (const name of new Set([...Object.keys(a.parts), ...Object.keys(b.parts)])) {
    const pa = a.parts[name] || rest, pb = b.parts[name] || pa;
    pose.parts[name] = { ...blend({ ...rest, ...pa }, { ...rest, ...pb }, u), set: pa.set };
  }
  return pose;
}

const matches = (rule, set) => !rule || Object.entries(rule).every(([k, v]) =>
  Array.isArray(v) ? v.includes(set[k] ?? "rest") : (set[k] ?? "rest") === v);

/** Everything wrong with a toon, as sentences. Empty when it is sound. */
export function toonProblems(raw) {
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) return ["A toon is a JSON object."];
  const problems = [];
  if (raw.format !== FORMAT) problems.push(`format must be "${FORMAT}".`);
  if (raw.version !== VERSION) problems.push(`version must be ${VERSION}.`);
  const symbols = raw.symbols && typeof raw.symbols === "object" ? raw.symbols : {};
  if (!Object.keys(symbols).length) problems.push("symbols is empty: a toon draws at least one symbol.");
  for (const [name, symbol] of Object.entries(symbols)) {
    if (!Array.isArray(symbol?.parts)) { problems.push(`symbols.${name} has no parts.`); continue; }
    symbol.parts.forEach((part, i) => {
      if (part.use && !symbols[part.use]) problems.push(`symbols.${name}.parts[${i}] uses "${part.use}", which is not a symbol.`);
      if (!part.use && !part.d && !part.oval && !part.marks && !part.text) problems.push(`symbols.${name}.parts[${i}] draws nothing: give it d, oval, marks, text or use.`);
    });
  }
  if (!Array.isArray(raw.shots) || !raw.shots.length) return [...problems, "shots is empty: a toon has at least one shot."];
  const ids = new Set();
  raw.shots.forEach((shot, s) => {
    if (!(shot.len > 0)) problems.push(`shots[${s}] needs a len in frames.`);
    (shot.cast || []).forEach((actor, i) => {
      const where = `shots[${s}].cast[${i}]`;
      if (!symbols[actor.use]) problems.push(`${where} uses "${actor.use}", which is not a symbol.`);
      if (!Array.isArray(actor.keys) || !actor.keys.length) problems.push(`${where} has no keys.`);
      if (actor.id) ids.add(actor.id);
    });
  });
  (raw.lines || []).forEach((line, i) => {
    if (line.who && !ids.has(line.who)) problems.push(`lines[${i}] is said by "${line.who}", who is in no shot.`);
    if (!(line.len > 0)) problems.push(`lines[${i}] needs a len in frames.`);
  });
  return problems;
}

/** Ready a toon for showing. Throws with what is wrong if the file is not sound. */
export function stage(toon, { canvas } = {}) {
  const make = canvas || (typeof OffscreenCanvas !== "undefined" ? (w, h) => new OffscreenCanvas(w, h) : null);
  const problems = toonProblems(toon);
  if (problems.length) throw Error(problems.join(" "));
  const fps = toon.stage?.fps || 24, ink = toon.stage?.ink || INK, paper = toon.stage?.paper || "#fff6df";
  const palette = { ink, paper, ...toon.palette };
  const color = c => c == null ? c : palette[c] || c;
  const symbols = toon.symbols;
  const paths = new Map(), plans = new Map();

  let at = 0;
  const shots = toon.shots.map(shot => {
    const from = at;
    at += shot.len;
    return { ...shot, from, to: at, cast: (shot.cast || []).map(actor => ({ ...actor, keys: settle(actor.keys) })),
      lights: (shot.lights || []).map(light => ({ ...light, keys: light.keys && settle(light.keys) })),
      camera: shot.camera && settle(shot.camera.map((k, i) => ({ ...(i ? {} : { x: 320, y: 320, scale: 1, focus: 1, blur: shot.aperture || 0 }), ...k, ...(k.zoom != null ? { scale: k.zoom } : {}) }))) };
  });
  const frames = at;
  const lines = (toon.lines || []).map(line => ({ ...line })).sort((a, b) => a.f - b.f);
  const cues = [...(toon.cues || [])].sort((a, b) => a.f - b.f);

  let g, bounds;

  function finish(fill, line, width) {
    if (fill) { g.fillStyle = color(fill); g.fill(); }
    if (line) { g.strokeStyle = color(line); g.lineWidth = width; g.stroke(); }
  }

  function path(d) {
    let p = paths.get(d);
    if (!p) paths.set(d, p = d.match(/[MLQCZ]|-?\d+(?:\.\d+)?/g).map(s => isNaN(s) ? s : +s));
    g.beginPath();
    for (let i = 0; i < p.length;) switch (p[i++]) {
      case "M": g.moveTo(p[i++], p[i++]); break;
      case "L": g.lineTo(p[i++], p[i++]); break;
      case "Q": g.quadraticCurveTo(p[i++], p[i++], p[i++], p[i++]); break;
      case "C": g.bezierCurveTo(p[i++], p[i++], p[i++], p[i++], p[i++], p[i++]); break;
      case "Z": g.closePath(); break;
      default: throw Error("Bad path " + d);
    }
  }

  // Words in the bold line. With colours they are fat letters inside ink.
  function words(text, x, y, size, { colors, align = "center", weight = 0.15, bounce = 0, seed = 1, f = 0 } = {}) {
    const r = rng(seed), knocks = [...text].map(() => [0, (r() - 0.5) * bounce * size, (r() - 0.5) * bounce * 0.5]);
    const list = strokes(text, x, y, size, { align, track: colors ? 1.14 : 1,
      jolt: bounce ? n => { const k = knocks[n]; return [0, k[1] + bounce * size * 0.12 * sin(f * 0.35 + n), k[2]]; } : undefined });
    g.save();
    g.lineCap = g.lineJoin = "round";
    for (const layer of colors ? [0, 1] : [1]) for (const { n, pts, round } of list) {
      g.beginPath();
      g.moveTo(pts[0][0], pts[0][1]);
      if (round) {
        for (let i = 1; i < pts.length - 1; i++) g.quadraticCurveTo(pts[i][0], pts[i][1], (pts[i][0] + pts[i + 1][0]) / 2, (pts[i][1] + pts[i + 1][1]) / 2);
        g.lineTo(pts[pts.length - 1][0], pts[pts.length - 1][1]);
      } else for (let i = 1; i < pts.length; i++) g.lineTo(pts[i][0], pts[i][1]);
      g.strokeStyle = colors && layer ? color(colors[n % colors.length]) : ink;
      g.lineWidth = colors ? size * (layer ? 0.2 : 0.34) : size * weight;
      g.stroke();
    }
    g.restore();
  }

  function part(p, pose, f) {
    if (p.alpha != null) g.globalAlpha *= p.alpha;
    if (p.d) { path(p.d); finish(p.fill, p.line === undefined ? "ink" : p.line, p.width ?? 5); }
    else if (p.oval) {
      const [x, y, rx, ry, turn = 0] = p.oval;
      g.beginPath();
      g.ellipse(x, y, rx, ry, turn, 0, 2 * PI);
      finish(p.fill, p.line === undefined ? "ink" : p.line, p.width ?? 5);
    } else if (p.marks) drawMarks(g, { ...p, color: color(p.color) || ink, fill: color(p.fill) }, { upto: pose.draw, wet: pose.wet || 0 });
    else if (p.text) words(p.text, p.at?.[0] ?? 0, p.at?.[1] ?? 0, p.size ?? 40, { ...p, f });
  }

  // A symbol whose strokes are performed gets each one in turn, like a pen.
  function plan(name) {
    let times = plans.get(name);
    if (!times) {
      const marks = symbols[name].parts.filter(p => p.marks);
      const list = schedule(marks), total = list.length ? list[list.length - 1].to : 1;
      plans.set(name, times = new Map(marks.map((p, i) => [p, [list[i].from / total, list[i].to / total]])));
    }
    return times;
  }

  function symbol(name, pose, f, depth = 0) {
    const sym = symbols[name];
    // A scale of nothing is skipped: a singular transform poisons some canvases for good.
    if (!sym || depth > 8 || pose.alpha <= 0 || Math.abs(pose.scale * pose.sx) < 1e-3 || Math.abs(pose.scale * pose.sy) < 1e-3) return;
    const [px, py] = sym.pivot || [0, 0];
    g.save();
    g.translate(pose.x, pose.y);
    g.rotate(pose.turn);
    g.scale(pose.scale * pose.sx, pose.scale * pose.sy);
    g.translate(-px, -py);
    g.globalAlpha *= pose.alpha;
    const times = pose.draw < 1 ? plan(name) : null;
    for (const p of sym.parts) {
      if (!matches(p.if, pose.set)) continue;
      g.save();
      if (p.use) {
        const over = pose.parts?.[p.as] || rest, scale = Array.isArray(p.scale) ? p.scale : [p.scale ?? 1, p.scale ?? 1];
        const child = symbols[p.use].pivot || [0, 0];
        symbol(p.use, {
          x: (p.at?.[0] ?? child[0]) + over.x, y: (p.at?.[1] ?? child[1]) + over.y, turn: (p.turn || 0) + over.turn,
          scale: over.scale, sx: scale[0] * over.sx, sy: scale[1] * over.sy, alpha: over.alpha, draw: pose.draw,
          wet: pose.wet, set: { ...pose.set, ...p.set, ...over.set }, parts: pose.parts,
        }, f, depth + 1);
      } else if (times && p.marks) {
        const [from, to] = times.get(p), upto = clamp((pose.draw - from) / (to - from || 1));
        part(p, { ...pose, draw: upto, wet: upto > 0 && upto < 1 ? 1 : pose.wet }, f);
      } else if (!times || !p.marks) part(p, pose, f);
      g.restore();
    }
    g.restore();
  }

  // Where an actor is at a frame: its keys, then everything it does by
  // itself. It sways, blinks, speaks, looks at things, swings its legs as it
  // travels, and lets its loose parts trail behind a move.
  function act(actor, local, frame, shot) {
    const held = actor.on ? actor.on * floor(local / actor.on) : local;
    const pose = poseAt(actor.keys, held), base = [pose.x, pose.y];
    pose.set = { ...pose.set };
    pose.parts = { ...pose.parts };
    const nudge = (name, prop, add) => {
      pose.parts[name] = { ...rest, ...pose.parts[name], [prop]: (pose.parts[name]?.[prop] ?? rest[prop]) + add };
    };
    const speed = (span = 2) => {
      const was = poseAt(actor.keys, max(0, held - span));
      return [(base[0] - was.x) / span, (base[1] - was.y) / span];
    };
    for (const s of actor.sway || []) {
      if (s.from != null && local < s.from || s.to != null && local > s.to) continue;
      const t = s.on ? s.on * floor(local / s.on) : local;
      const add = s.amp * sin(2 * PI * (t / s.per + (s.phase || 0)));
      if (s.part) nudge(s.part, s.prop, add);
      else pose[s.prop] += add;
    }
    // Legs swing with the ground covered, so feet do not slide, and stop when it does.
    if (actor.stride) {
      const { parts = [], length = 80, amp = 0.4, bob = 0 } = actor.stride, go = clamp(Math.abs(speed()[0]) / 1.2);
      const phase = 2 * PI * base[0] / length;
      parts.forEach((name, i) => nudge(name, "turn", amp * go * sin(phase + i * PI + (i > 1 ? PI / 2 : 0))));
      pose.y -= bob * go * Math.abs(sin(phase));
    }
    // A loose part is left behind by a move and swings back past true when it ends.
    for (const d of actor.drag || []) {
      let swing = 0;
      for (let j = 1; j <= 12; j++) {
        const a = poseAt(actor.keys, max(0, held - j + 1)), b = poseAt(actor.keys, max(0, held - j));
        swing += (a.x - b.x + (a.y - b.y) * (d.lift || 0)) * Math.exp(-j / 4.5) * cos(j * 0.8);
      }
      nudge(d.part, d.prop || "turn", max(-1, min(1, -swing * (d.amount ?? 1) / 30)));
    }
    if (actor.stretch) {
      const [vx, vy] = speed(1), by = 1 + min(1, hypot(vx, vy) / 30) * actor.stretch;
      if (Math.abs(vy) > Math.abs(vx)) { pose.sy *= by; pose.sx /= by; }
      else { pose.sx *= by; pose.sy /= by; }
    }
    // Eyes find what they are told to look at: another actor, or a point.
    const gaze = pose.look ?? actor.look;
    if (gaze) {
      const sym = symbols[actor.use], from = sym.eye || sym.talk || [0, 0], other = !Array.isArray(gaze) && shot?.cast.find(a => a.id === gaze);
      let target = Array.isArray(gaze) ? gaze : null;
      if (other) {
        const there = poseAt(other.keys, local), head = symbols[other.use].eye || symbols[other.use].talk || [0, 0];
        target = [there.x + head[0] * there.scale, there.y + head[1] * there.scale];
      }
      if (target) {
        const dx = target[0] - (pose.x + from[0] * pose.scale), dy = target[1] - (pose.y + from[1] * pose.scale), far = hypot(dx, dy) || 1;
        const reach = sym.gaze ?? 6, flip = pose.scale * pose.sx < 0 ? -1 : 1;
        nudge("pupil", "x", flip * dx / far * reach);
        nudge("pupil", "y", dy / far * reach * 0.8);
      }
    }
    if (actor.blink && pose.set.eyes === undefined) {
      const [every, offset = 0] = actor.blink;
      if ((frame + offset) % every < 3) pose.set.eyes = "blink";
    }
    const line = actor.id && lines.find(l => l.who === actor.id && frame >= l.f && frame < l.f + l.len);
    if (line?.poses) {
      const i = 2 * (frame - line.f), shape = line.poses[i], open = +line.poses[i + 1] / 9;
      if (shape && shape !== "M") {
        pose.set.mouth = shape;
        pose.parts.mouth = { ...rest, ...pose.parts.mouth, sy: (pose.parts.mouth?.sy ?? 1) * (0.5 + 0.8 * open) };
      }
    }
    return pose;
  }

  // Backdrop layers. Each fills `bounds`, the part of its own plane that is
  // in view, so a layer keeps going however far the camera pulls back.
  const edge = () => [bounds.left, bounds.top, bounds.left + bounds.width, bounds.top + bounds.height];
  // Call `fn(ox, oy)` for every copy of a `w` by `h` tile that touches the view.
  function tiled(w, h, pad, fn) {
    const [l, t, r, b] = edge();
    for (let ky = floor((t - pad) / h); ky * h < b + pad; ky++) {
      for (let kx = floor((l - pad) / w); kx * w < r + pad; kx++) fn(kx * w, ky * h, kx, ky);
    }
  }
  const horizon = (y, width = 5) => {
    g.strokeStyle = ink;
    g.lineWidth = width;
    g.beginPath();
    g.moveTo(bounds.left - 4, y);
    g.lineTo(bounds.left + bounds.width + 4, y);
    g.stroke();
  };

  const backs = {
    fill: b => { g.fillStyle = color(b.color); g.fillRect(bounds.left - 2, bounds.top - 2, bounds.width + 4, bounds.height + 4); },
    // Bands of colour from `from` down to `y`, hard-edged, or blended with `soft`.
    sky(b) {
      const tints = (b.colors || ["sky", "milk"]).map(color), top = b.from ?? 0, bottom = b.y ?? 640;
      if (b.soft) {
        const wash = g.createLinearGradient(0, top, 0, bottom);
        tints.forEach((tint, i) => wash.addColorStop(tints.length > 1 ? i / (tints.length - 1) : 0, tint));
        g.fillStyle = wash;
        g.fillRect(bounds.left - 2, bounds.top - 2, bounds.width + 4, bounds.height + 4);
        return;
      }
      const step = (bottom - top) / tints.length, [, t, , low] = edge();
      tints.forEach((tint, i) => {
        const y0 = i ? top + i * step : t - 2, y1 = i === tints.length - 1 ? low + 2 : top + (i + 1) * step + 1;
        g.fillStyle = tint;
        g.fillRect(bounds.left - 2, y0, bounds.width + 4, y1 - y0);
      });
    },
    // Ruled paper with a margin, as in a school notebook.
    paper(b) {
      backs.fill({ color: b.color || "paper" });
      const [l, t, r, low] = edge();
      g.strokeStyle = color(b.rule || "#a9c9ee");
      g.lineWidth = 1.6;
      g.globalAlpha = 0.75;
      g.beginPath();
      for (let y = 40 + 32 * floor((t - 40) / 32); y < low; y += 32) {
        g.moveTo(l, y);
        g.lineTo(r, y);
      }
      g.stroke();
      g.strokeStyle = color(b.margin || "#ff9aa8");
      g.beginPath();
      g.moveTo(52, t);
      g.lineTo(52, low);
      g.stroke();
      g.globalAlpha = 1;
    },
    // A band of ground from `y` down, with an ink horizon.
    ground(b) {
      g.fillStyle = color(b.color);
      g.fillRect(bounds.left - 2, b.y, bounds.width + 4, max(0, bounds.top + bounds.height - b.y) + 2);
      horizon(b.y, b.width ?? 5);
    },
    // A wall above `y`, a floor below it and a skirting board between them.
    room(b) {
      const y = b.y ?? 440, board = b.skirt ?? 22;
      backs.fill({ color: b.wall || "peach" });
      if (b.stripe) {
        g.fillStyle = color(b.stripe);
        tiled(b.step || 80, 1e6, 0, ox => g.fillRect(ox, bounds.top - 2, (b.step || 80) / 2, y - bounds.top + 2));
      }
      g.fillStyle = color(b.floor || "orange");
      g.fillRect(bounds.left - 2, y, bounds.width + 4, max(0, bounds.top + bounds.height - y) + 2);
      g.fillStyle = color(b.board || "milk");
      g.fillRect(bounds.left - 2, y - board, bounds.width + 4, board);
      horizon(y - board, 4);
      horizon(y, 5);
    },
    // Rolling hills along `y`, filled to the bottom of the frame.
    hills(b, f) {
      const y = b.y ?? 430, amp = b.amp ?? 44, wave = b.wave ?? 300, seed = b.seed || 1, slide = (b.speed || 0) * f;
      const [l, , r, low] = edge();
      const top = x => y - amp * (0.62 * sin((x + slide) / wave * 2 * PI + seed) + 0.38 * sin((x + slide) / wave * 4.6 * PI + seed * 1.7));
      const ridge = () => {
        g.beginPath();
        for (let x = l - 12; x <= r + 12; x += 8) g.lineTo(x, top(x));
      };
      ridge();
      g.lineTo(r + 12, max(low, y + amp) + 4);
      g.lineTo(l - 12, max(low, y + amp) + 4);
      g.closePath();
      g.fillStyle = color(b.color || "mint");
      g.fill();
      ridge();
      g.strokeStyle = ink;
      g.lineWidth = b.width ?? 5;
      g.stroke();
    },
    // Fat clouds that drift, one ink line around each.
    clouds(b, f) {
      const r = rng(b.seed || 2), period = b.period || 1100, list = [];
      for (let i = 0; i < (b.count || 4); i++) {
        list.push([r() * period + f * (b.speed ?? 0.5) * (0.6 + r() * 0.8), (b.y ?? 120) + (r() - 0.5) * (b.spread ?? 120), (b.size || 1) * (0.7 + r() * 0.7)]);
      }
      const puffs = [[-40, 8, 24], [-10, -12, 32], [26, -4, 28], [52, 10, 20], [6, 12, 28]];
      for (const pass of [0, 1]) {
        for (const [x0, y, size] of list) {
          const x = wrapped(x0, period);
          tiled(period, 1e6, 140 * size, ox => {
            g.beginPath();
            for (const [px, py, pr] of puffs) {
              g.moveTo(ox + x + (px + pr) * size, y + py * size);
              g.arc(ox + x + px * size, y + py * size, pr * size, 0, 2 * PI);
            }
            if (pass) { g.fillStyle = color(b.color || "milk"); g.fill(); }
            else { g.strokeStyle = ink; g.lineWidth = (b.width ?? 5) * 2; g.stroke(); }
          });
        }
      }
    },
    // Dots and four-point sparkles that twinkle: a night sky.
    stars(b, f) {
      const cell = 520, tints = (b.tints || [b.color || "milk"]).map(color);
      tiled(cell, cell, 30, (ox, oy, kx, ky) => {
        const r = rng((b.seed || 3) + kx * 73 + ky * 191);
        for (let i = 0; i < (b.count || 26); i++) {
          const x = ox + r() * cell, y = oy + r() * cell, big = r() < (b.sparkle ?? 0.35);
          const size = (b.size || 1) * (big ? 10 + r() * 12 : 3 + r() * 3.5) * (1 + (b.twinkle ?? 0.35) * sin(f * 0.21 + i * 2.4 + kx));
          g.fillStyle = tints[i % tints.length];
          g.beginPath();
          if (big) {
            g.moveTo(x, y - size);
            g.quadraticCurveTo(x, y, x + size, y);
            g.quadraticCurveTo(x, y, x, y + size);
            g.quadraticCurveTo(x, y, x - size, y);
            g.quadraticCurveTo(x, y, x, y - size);
          } else g.arc(x, y, size, 0, 2 * PI);
          g.fill();
        }
      });
    },
    // Polka dots, every other row shifted, sliding by `drift` a frame.
    dots(b, f) {
      if (b.under) backs.fill({ color: b.under });
      const step = b.step || 56, [dx, dy] = b.drift || [0, 0], sx = wrapped(dx * f, step), sy = wrapped(dy * f, step);
      g.fillStyle = color(b.color || "pink");
      g.beginPath();
      tiled(step, step, step, (ox, oy, kx, ky) => {
        const x = ox + sx + (wrapped(ky, 2) ? step / 2 : 0), y = oy + sy;
        g.moveTo(x + (b.size || 9), y);
        g.arc(x, y, b.size || 9, 0, 2 * PI);
      });
      g.fill();
    },
    // Slanted bands of two colours that crawl.
    stripes(b, f) {
      backs.fill({ color: b.other || "milk" });
      const step = b.step || 46, reach = hypot(bounds.width, bounds.height), slide = wrapped((b.speed || 0) * f, step * 2);
      g.translate(bounds.left + bounds.width / 2, bounds.top + bounds.height / 2);
      g.rotate(b.angle ?? -0.5);
      g.fillStyle = color(b.color || "pink");
      for (let y = -reach - step * 2 + slide; y < reach; y += step * 2) g.fillRect(-reach, y, reach * 2, step);
    },
    // Streaks flying past: speed lines, or rain with a steep `angle`.
    speed(b, f) {
      const r = rng(b.seed || 4), reach = hypot(bounds.width, bounds.height), tints = (b.tints || [b.color || "milk"]).map(color);
      g.translate(bounds.left + bounds.width / 2, bounds.top + bounds.height / 2);
      g.rotate(b.angle || 0);
      g.lineCap = "round";
      for (let i = 0; i < (b.count || 34); i++) {
        const long = (b.len || 170) * (0.4 + r() * 1.2), run = reach * 2 + long * 2;
        const x = wrapped(r() * run + f * (b.speed ?? 46) * (0.6 + r() * 0.8), run) - run / 2, y = (r() - 0.5) * reach * 1.1;
        g.strokeStyle = tints[i % tints.length];
        g.globalAlpha = (b.alpha ?? 0.85) * (0.5 + 0.5 * r());
        g.lineWidth = (b.width || 5) * (0.5 + r());
        g.beginPath();
        g.moveTo(x, y);
        g.lineTo(x + long, y);
        g.stroke();
      }
      g.globalAlpha = 1;
    },
    rain: (b, f) => backs.speed({ angle: 1.25, len: 46, width: 4, count: 110, speed: 38, color: "sky", ...b }, f),
    // Bits of paper tumbling down.
    confetti(b, f) {
      const cell = 600, tints = (b.tints || ["red", "gold", "sky", "mint", "pink"]).map(color);
      tiled(cell, cell, 40, (ox, oy, kx) => {
        const r = rng((b.seed || 5) + wrapped(kx, 7) * 31);
        for (let i = 0; i < (b.count || 22); i++) {
          const x = ox + r() * cell + 18 * sin(f * 0.11 + i), y = oy + wrapped(r() * cell + f * (b.speed ?? 5) * (0.6 + r() * 0.8), cell);
          g.save();
          g.translate(x, y);
          g.rotate(f * 0.13 * (r() - 0.5) * 4 + i);
          g.scale(1, cos(f * 0.2 + i * 1.7));
          g.fillStyle = tints[i % tints.length];
          g.strokeStyle = ink;
          g.lineWidth = 3;
          g.beginPath();
          g.rect(-13 * (b.size || 1), -8 * (b.size || 1), 26 * (b.size || 1), 16 * (b.size || 1));
          g.fill();
          g.stroke();
          g.restore();
        }
      });
    },
    // Rays out of a point: the comic-book shout.
    burst(b, f) {
      backs.fill({ color: b.color });
      const [x, y] = b.at || [320, 320], n = b.rays || 19, reach = (bounds.width + bounds.height) * 1.5 + hypot(x - 320, y - 320);
      g.translate(x, y);
      g.rotate((b.spin || 0) * f);
      g.beginPath();
      for (let i = 0; i < n * 2; i++) {
        const r = i % 2 ? 80 + 60 * sin(i * 13) : reach, a = i * PI / n;
        g.lineTo(r * cos(a), r * sin(a));
      }
      g.closePath();
      g.fillStyle = color(b.flash);
      g.fill();
    },
    // One fat line wound out from a point, turning: the hypnotist's wheel.
    spiral(b, f) {
      backs.fill({ color: b.other || "milk" });
      const [x, y] = b.at || [320, 320], gap = b.step || 52, reach = hypot(bounds.width, bounds.height) + hypot(x - 320, y - 320);
      g.translate(x, y);
      g.rotate((b.spin ?? 0.03) * f);
      g.beginPath();
      for (let a = 0; a * gap / PI < reach; a += 0.16) g.lineTo(a * gap / PI * cos(a), a * gap / PI * sin(a));
      g.strokeStyle = color(b.color || "hot");
      g.lineWidth = gap;
      g.lineCap = g.lineJoin = "round";
      g.stroke();
    },
    // Soft fields of colour that breathe: an airbrushed ground.
    air(b, f) {
      backs.fill({ color: b.color });
      const cell = b.cell || 900, tints = b.tints || ["#ff90b0", "#9be9ff", "#ffdc31"];
      tiled(cell, cell, (b.size || 190) * 1.5, (ox, oy, kx, ky) => {
        const r = rng((b.seed || 1) + wrapped(kx, 5) * 17 + wrapped(ky, 5) * 71);
        for (let i = 0; i < (b.count || 9); i++) {
          const x = ox + r() * cell + 30 * sin(f * 0.02 + i * 2), y = oy + r() * cell + 24 * cos(f * 0.017 + i);
          const size = (b.size || 190) * (0.55 + r() * 0.9), tint = color(tints[i % tints.length]);
          const wash = g.createRadialGradient(x, y, 0, x, y, size);
          wash.addColorStop(0, tint);
          wash.addColorStop(0.55, tint + "88");
          wash.addColorStop(1, tint + "00");
          g.fillStyle = wash;
          g.fillRect(x - size, y - size, size * 2, size * 2);
        }
      });
    },
    // Crayon hatching: one fat zigzag from the top of the frame to the bottom.
    scribble(b) {
      if (b.under) backs.fill({ color: b.under });
      const gap = b.gap || 34, [l, t, r, low] = edge(), wobble = b.wobble ?? 26;
      g.beginPath();
      for (let k = floor(t / gap) - 1; k * gap < low + gap; k++) {
        const jit = rng((b.seed || 6) + k * 97);
        g.lineTo((wrapped(k, 2) ? r + 30 : l - 30) + (jit() - 0.5) * wobble, k * gap + (jit() - 0.5) * wobble);
      }
      g.strokeStyle = color(b.color || "sky");
      g.lineWidth = b.width || 20;
      g.lineCap = g.lineJoin = "round";
      g.stroke();
    },
    // A tiled floor from `y` down.
    checker(b) {
      const step = b.step || 64, [one, two] = [color(b.color), color(b.other)], [l, , r, low] = edge();
      for (let y = b.y, row = 0; y < low; y += step / 2, row++) {
        for (let k = floor(l / step) - 1; k * step < r + step; k++) {
          g.fillStyle = wrapped(row + k, 2) ? one : two;
          g.fillRect(k * step, y, step + 1, step / 2 + 1);
        }
      }
      horizon(b.y);
    },
    // A floor of lines running off to a point on the horizon, rolling toward us.
    grid(b, f) {
      const y = b.y ?? 400, vx = b.x ?? 320, [l, , r, low] = edge(), deep = max(40, low - y), rows = b.rows || 9;
      g.fillStyle = color(b.color || "grape");
      g.fillRect(l - 2, y, r - l + 4, deep + 2);
      g.strokeStyle = color(b.line || "hot");
      g.lineCap = "butt";
      const fan = b.step || 90, most = ceil(max(vx - l, r - vx) / fan * 5) + 2;
      g.lineWidth = b.width || 3;
      g.beginPath();
      for (let i = -most; i <= most; i++) {
        g.moveTo(vx + i * fan * 0.02, y);
        g.lineTo(vx + i * fan * 5 * deep / 240, y + deep);
      }
      g.stroke();
      const phase = wrapped((b.speed ?? 0.03) * f, 1);
      for (let n = 0; n < rows; n++) {
        const u = ((n + phase) / rows) ** 2.4;
        g.lineWidth = (b.width || 3) * (0.5 + 2 * u);
        g.beginPath();
        g.moveTo(l - 2, y + deep * u);
        g.lineTo(r + 2, y + deep * u);
        g.stroke();
      }
      horizon(y);
    },
    // Rows of scalloped water, each sliding against the next.
    waves(b, f) {
      const y = b.y ?? 420, step = b.step || 74, gap = b.gap || 38, [l, , r, low] = edge();
      const tints = (b.tints || [b.color || "blue", b.other || "sky"]).map(color);
      for (let row = 0; y + row * gap < low + gap; row++) {
        const yy = y + row * gap, slide = wrapped(14 * sin(f * (b.speed ?? 0.07) + row * 1.3) + (row % 2) * step / 2, step);
        g.beginPath();
        let x = floor(l / step) * step - step + slide;
        g.moveTo(x, yy);
        for (; x < r + step; x += step) g.quadraticCurveTo(x + step / 2, yy - (b.amp ?? 26), x + step, yy);
        g.lineTo(x, low + 4);
        g.lineTo(l - step * 2, low + 4);
        g.closePath();
        g.fillStyle = tints[row % tints.length];
        g.fill();
        g.strokeStyle = ink;
        g.lineWidth = b.width ?? 5;
        g.stroke();
      }
    },
    // Any symbol as wallpaper, every other row shifted.
    tile(b, f) {
      if (b.under) backs.fill({ color: b.under });
      const [w, h] = b.step || [150, 150], [dx, dy] = b.drift || [0, 0], sx = wrapped(dx * f, w), sy = wrapped(dy * f, h * 2);
      tiled(w, h, max(w, h), (ox, oy, kx, ky) => {
        const odd = wrapped(ky, 2);
        symbol(b.use, { ...rest, x: ox + sx + (odd ? w / 2 : 0), y: oy + sy, scale: b.scale ?? 1, alpha: b.alpha ?? 1,
          turn: (b.turn || 0) + (b.sway || 0) * sin(f * 0.1 + kx + ky), set: b.set || {}, parts: {} }, f);
      });
    },
    // Peaks with snow on them, standing along `y`.
    mountains(b) {
      const y = b.y ?? 430, step = b.step || 240, amp = b.amp ?? 190, [l, , r, low] = edge();
      for (let k = floor((l - step) / step); k * step < r + step; k++) {
        const j = rng((b.seed || 7) + k * 131), x = k * step + j() * step * 0.6, tall = amp * (0.55 + j() * 0.6), wide = tall * (0.7 + j() * 0.5), lean = (j() - 0.5) * wide * 0.3;
        g.beginPath();
        g.moveTo(x - wide, y + 4);
        g.quadraticCurveTo(x - wide * 0.4 + lean, y - tall * 0.55, x + lean, y - tall);
        g.quadraticCurveTo(x + wide * 0.45 + lean, y - tall * 0.5, x + wide, y + 4);
        g.closePath();
        finish(b.color || "lilac", "ink", b.width ?? 5);
        if (b.snow !== false) {
          const cap = tall * 0.3;
          g.beginPath();
          g.moveTo(x + lean, y - tall);
          g.quadraticCurveTo(x + lean - cap * 0.3, y - tall + cap * 0.5, x + lean - cap * 0.62, y - tall + cap);
          g.lineTo(x + lean - cap * 0.2, y - tall + cap * 0.72);
          g.lineTo(x + lean + cap * 0.1, y - tall + cap * 1.05);
          g.lineTo(x + lean + cap * 0.36, y - tall + cap * 0.7);
          g.lineTo(x + lean + cap * 0.66, y - tall + cap * 0.98);
          g.quadraticCurveTo(x + lean + cap * 0.3, y - tall + cap * 0.45, x + lean, y - tall);
          finish(b.snow || "milk", "ink", (b.width ?? 5) * 0.8);
        }
      }
      g.fillStyle = color(b.color || "lilac");
      g.fillRect(l - 2, y + 2, r - l + 4, max(0, low - y) + 2);
    },
    // A row of round trees along `y`, their heads nodding.
    trees(b, f) {
      const y = b.y ?? 470, step = b.step || 170, [l, , r] = edge();
      for (let k = floor((l - step) / step); k * step < r + step; k++) {
        const j = rng((b.seed || 9) + k * 57), x = k * step + j() * step * 0.5, s = (b.size || 1) * (0.7 + j() * 0.6);
        if (j() < (b.gaps ?? 0.2)) continue;
        const nod = 4 * s * sin(f * 0.05 + k * 1.9);
        g.beginPath();
        g.rect(x - 8 * s, y - 78 * s, 16 * s, 80 * s);
        finish(b.trunk || "orange", "ink", 4.5);
        const puffs = [[-30, -92, 30], [28, -96, 32], [0, -132, 36], [-4, -100, 30]];
        for (const pass of [0, 1]) {
          g.beginPath();
          for (const [px, py, pr] of puffs) {
            g.moveTo(x + nod + (px + pr) * s, y + py * s);
            g.arc(x + nod + px * s, y + py * s, pr * s, 0, 2 * PI);
          }
          if (pass) { g.fillStyle = color(b.color || "leaf"); g.fill(); }
          else { g.strokeStyle = ink; g.lineWidth = 10; g.stroke(); }
        }
      }
    },
    // Blades along `y` that lean in the wind.
    grass(b, f) {
      const y = b.y ?? 470, step = b.step || 15, [l, , r, low] = edge(), tall = b.height || 30;
      if (b.under) { g.fillStyle = color(b.under); g.fillRect(l - 2, y - 2, r - l + 4, max(0, low - y) + 4); }
      g.fillStyle = color(b.color || "leaf");
      g.strokeStyle = ink;
      g.lineWidth = b.width ?? 3;
      for (let k = floor(l / step) - 1; k * step < r + step; k++) {
        const j = rng((b.seed || 11) + k * 29), x = k * step + j() * step * 0.6, h = tall * (0.5 + j());
        const lean = (b.wind ?? 7) * sin(f * 0.08 + x * 0.021) + (j() - 0.5) * 8;
        g.beginPath();
        g.moveTo(x - 5, y + 3);
        g.quadraticCurveTo(x - 2 + lean * 0.3, y - h * 0.6, x + lean, y - h);
        g.quadraticCurveTo(x + 4 + lean * 0.3, y - h * 0.5, x + 6, y + 3);
        g.fill();
        g.stroke();
      }
    },
    // Shafts of light fanning out of a point and turning slowly.
    rays(b, f) {
      const [x, y] = b.at || [320, 100], n = b.count || 9, reach = (bounds.width + bounds.height) * 1.5;
      g.translate(x, y);
      g.rotate((b.spin ?? 0.004) * f + (b.turn || 0));
      g.fillStyle = color(b.color || "milk");
      g.globalAlpha *= b.strength ?? 0.2;
      g.beginPath();
      for (let i = 0; i < n; i++) {
        const a = i * 2 * PI / n, wide = (b.spread ?? 0.4) * PI / n;
        g.moveTo(0, 0);
        g.lineTo(reach * cos(a - wide), reach * sin(a - wide));
        g.lineTo(reach * cos(a + wide), reach * sin(a + wide));
      }
      g.fill();
    },
    // Bands of colour in an arc.
    rainbow(b) {
      const [x, y] = b.at || [320, 470], tints = (b.tints || ["red", "orange", "gold", "leaf", "blue", "grape"]).map(color), wide = b.width || 16;
      const arc = (radius, tint, width) => {
        g.beginPath();
        g.arc(x, y, radius, PI, 2 * PI);
        g.strokeStyle = tint;
        g.lineWidth = width;
        g.lineCap = "butt";
        g.stroke();
      };
      arc((b.radius || 260) - wide * (tints.length - 1) / 2, ink, wide * tints.length + 9);
      tints.forEach((tint, i) => arc((b.radius || 260) - i * wide, tint, wide + 0.6));
    },
    // Pickets along `y`.
    fence(b) {
      const y = b.y ?? 470, step = b.step || 38, tall = b.height || 74, [l, , r] = edge();
      g.beginPath();
      g.rect(l - 4, y - tall * 0.62, r - l + 8, 12);
      finish(b.color || "milk", "ink", 4);
      for (let k = floor(l / step) - 1; k * step < r + step; k++) {
        const x = k * step;
        g.beginPath();
        g.moveTo(x - 11, y);
        g.lineTo(x - 11, y - tall + 12);
        g.lineTo(x, y - tall);
        g.lineTo(x + 11, y - tall + 12);
        g.lineTo(x + 11, y);
        g.closePath();
        finish(b.color || "milk", "ink", 4);
      }
    },
    // A road from the bottom of the frame to a point on the horizon.
    path(b, f) {
      const y = b.y ?? 470, vx = b.x ?? 320, [, , , low] = edge(), deep = max(40, low - y), spread = (b.wide || 150) * deep / 170;
      const aim = b.to ?? vx;
      g.beginPath();
      g.moveTo(vx - 5, y);
      g.quadraticCurveTo(vx - spread * 0.2, y + deep * 0.4, aim - spread, y + deep + 4);
      g.lineTo(aim + spread, y + deep + 4);
      g.quadraticCurveTo(vx + spread * 0.2, y + deep * 0.4, vx + 5, y);
      g.closePath();
      finish(b.color || "peach", "ink", b.width ?? 5);
      if (b.dash !== false) {
        g.fillStyle = color(b.dash || "milk");
        const phase = wrapped((b.speed ?? 0) * f, 1);
        for (let n = 0; n < 7; n++) {
          const u0 = ((n + phase) / 7) ** 2.2, u1 = ((n + phase + 0.45) / 7) ** 2.2;
          const mid = u => vx + (aim - vx) * u * u, half = u => 1 + 7 * u * deep / 170;
          g.beginPath();
          g.moveTo(mid(u0) - half(u0), y + deep * u0);
          g.lineTo(mid(u1) - half(u1), y + deep * u1);
          g.lineTo(mid(u1) + half(u1), y + deep * u1);
          g.lineTo(mid(u0) + half(u0), y + deep * u0);
          g.fill();
        }
      }
    },
    // Blocks with windows, some of them lit, along `y`.
    city(b, f) {
      const y = b.y ?? 470, step = b.step || 92, [l, , r, low] = edge();
      for (let k = floor(l / step) - 1; k * step < r + step; k++) {
        const j = rng((b.seed || 13) + k * 43), wide = step * (0.62 + j() * 0.34), tall = (b.height || 200) * (0.4 + j() * 0.9), x = k * step + j() * 10;
        g.beginPath();
        g.rect(x, y - tall, wide, tall + 4);
        finish(b.color || "grape", "ink", b.width ?? 5);
        const cols = max(2, floor(wide / 22)), rows = floor(tall / 30);
        for (let row = 0; row < rows; row++) for (let col = 0; col < cols; col++) {
          const lit = rng(k * 977 + row * 31 + col * 7 + floor(f / (b.blink || 30)) * (j() < 0.15 ? 1 : 0))() < (b.lit ?? 0.45);
          g.fillStyle = color(lit ? b.window || "gold" : b.dark || "ink");
          g.fillRect(x + 9 + col * (wide - 14) / cols, y - tall + 12 + row * 30, (wide - 14) / cols - 7, 15);
        }
      }
      g.fillStyle = color(b.color || "grape");
      g.fillRect(l - 2, y + 2, r - l + 4, max(0, low - y) + 2);
    },
    // A symbol standing in the scenery, so it can sit behind a nearer layer.
    prop(b, f) {
      const [x, y] = b.at || [320, 320];
      symbol(b.use, { ...rest, x, y, scale: b.scale ?? 1, turn: (b.turn || 0) + (b.spin || 0) * f, set: b.set || {}, parts: {} }, f);
    },
    // Everything dark but a circle of light.
    spot(b) {
      const [x, y] = b.at || [320, 320];
      g.beginPath();
      g.rect(bounds.left - 2, bounds.top - 2, bounds.width + 4, bounds.height + 4);
      g.arc(x, y, b.radius || 190, 0, 2 * PI, true);
      g.fillStyle = color(b.color || "ink");
      g.globalAlpha = b.alpha ?? 0.72;
      g.fill("evenodd");
      g.globalAlpha = 1;
      if (b.ring !== false) {
        g.beginPath();
        g.arc(x, y, b.radius || 190, 0, 2 * PI);
        g.strokeStyle = ink;
        g.lineWidth = 5;
        g.stroke();
      }
    },
  };
  // Which layers live in the world unless told otherwise; the rest ride on the lens.
  const grounded = new Set(["ground", "room", "hills", "checker", "grid", "waves", "mountains", "trees", "grass", "fence", "path", "city"]);

  // The words of a line in a bubble, with a tail that finds whoever said it.
  function bubble(line, speaker, frame) {
    const size = line.size || 30, rows = wrap(line.text, size, line.room || 500);
    const wide = max(...rows.map(row => measure(row, size))) + size * 1.5, tall = rows.length * size * 1.42 + size * 0.75;
    const low = line.at === "bottom", cx = clamp((line.x ?? speaker?.[0] ?? 320) / 640) * (640 - wide - 24) + 12 + wide / 2;
    const cy = line.y ?? (low ? 640 - 26 - tall / 2 : 26 + tall / 2);
    const pop = max(0.05, eases.back(clamp((frame - line.f + 1) / 5))), r = 20;
    g.save();
    g.translate(cx, cy);
    g.scale(pop, pop);
    g.translate(-cx, -cy);
    g.lineJoin = "round";
    const x0 = cx - wide / 2, y0 = cy - tall / 2;
    g.beginPath();
    g.moveTo(x0 + r, y0);
    g.arcTo(x0 + wide, y0, x0 + wide, y0 + tall, r);
    g.arcTo(x0 + wide, y0 + tall, x0, y0 + tall, r);
    g.arcTo(x0, y0 + tall, x0, y0, r);
    g.arcTo(x0, y0, x0 + wide, y0, r);
    g.closePath();
    if (speaker && line.tail !== false) {
      const edge = low ? y0 : y0 + tall, tx = clamp((speaker[0] - x0 - 40) / (wide - 80)) * (wide - 80) + x0 + 40;
      const reach = min(150, max(18, Math.abs(speaker[1] - edge) * 0.62)) * (low ? -1 : 1);
      g.moveTo(tx - 16, edge);
      g.lineTo(tx + (speaker[0] - tx) * 0.5, edge + reach);
      g.lineTo(tx + 16, edge);
      g.closePath();
    }
    g.fillStyle = color(line.fill || "#fffef4");
    g.strokeStyle = ink;
    g.lineWidth = 11;
    g.stroke();
    g.fill();
    rows.forEach((row, i) => words(row, cx, y0 + size * 0.62 + (i + 1) * size * 1.42 - size * 0.42, size, { weight: 0.16 }));
    g.restore();
  }

  function iris({ from, to, open }, [x, y], local) {
    if (local < from) return;
    const u = clamp((local - from) / (to - from)), k = open ? eases.inout(u) : 1 - eases.inout(u);
    const reach = hypot(bounds.width, bounds.height);
    g.beginPath();
    g.rect(bounds.left - 2, bounds.top - 2, bounds.width + 4, bounds.height + 4);
    g.arc(x, y, max(0.01, k * reach * 0.75), 0, 2 * PI, true);
    g.fillStyle = ink;
    g.fill("evenodd");
  }

  // Scratch canvases, kept between frames. Without a way to make one there is
  // no blur and no lighting: the toon still plays, sharp and evenly lit.
  const spares = new Map();
  function scratch(name, w, h) {
    let c = spares.get(name);
    if (!c || c.width !== w || c.height !== h) spares.set(name, c = make(w, h));
    return c;
  }

  // Paint a layer out of focus: draw it apart, halve it until it is as soft
  // as asked, and lay it back. `pad` is how far past the frame it was painted,
  // so the blur has something to pull in at the edges.
  function soft(px, pad, paint) {
    const main = g, { width: w, height: h } = main.canvas, k = min(w, h) / SIZE, r = px * k;
    if (!make || !(r > 0.7)) return paint();
    const edge = ceil(pad * k), bw = w + 2 * edge, bh = h + 2 * edge, buf = scratch("soft", bw, bh), bg = buf.getContext("2d");
    bg.setTransform(1, 0, 0, 1, 0, 0);
    bg.globalAlpha = 1;
    bg.globalCompositeOperation = "source-over";
    bg.clearRect(0, 0, bw, bh);
    bg.save();
    bg.translate(edge + (w - SIZE * k) / 2, edge + (h - SIZE * k) / 2);
    bg.scale(k, k);
    bg.lineCap = bg.lineJoin = "round";
    g = bg;
    try { paint(); } finally { bg.restore(); g = main; }
    const levels = Math.log2(max(1, r)), n = floor(levels), mix = levels - n, steps = [buf];
    for (let i = 1; i <= n + 1; i++) {
      const c = scratch("soft" + i, ceil(bw / 2 ** i), ceil(bh / 2 ** i)), cg = c.getContext("2d");
      cg.setTransform(1, 0, 0, 1, 0, 0);
      cg.globalCompositeOperation = "copy";
      cg.imageSmoothingEnabled = true;
      cg.drawImage(steps[i - 1], 0, 0, c.width, c.height);
      steps.push(c);
    }
    // Coming back up one halving at a time keeps the blur round instead of blocky.
    const rise = from => {
      let src = steps[from];
      for (let i = from - 1; i >= 1; i--) {
        const c = scratch("rise" + i, steps[i].width, steps[i].height), cg = c.getContext("2d");
        cg.setTransform(1, 0, 0, 1, 0, 0);
        cg.globalCompositeOperation = "copy";
        cg.imageSmoothingEnabled = true;
        cg.drawImage(src, 0, 0, c.width, c.height);
        src = c;
      }
      return src;
    };
    main.save();
    main.setTransform(1, 0, 0, 1, 0, 0);
    main.imageSmoothingEnabled = true;
    main.drawImage(rise(n), -edge, -edge, bw, bh);
    if (mix > 0.03) {
      main.globalAlpha *= mix;
      main.drawImage(rise(n + 1), -edge, -edge, bw, bh);
    }
    main.restore();
  }

  // Where the camera is at a frame of a shot: keys, then follow, drift and shake.
  function cameraAt(shot, local, f) {
    const cam = shot.camera ? poseAt(shot.camera, local, optics) : { x: 320, y: 320, scale: 1, turn: 0, focus: 1, blur: 0 };
    const cut = shot.follow;
    if (cut && !(cut.from != null && local < cut.from) && !(cut.to != null && local >= cut.to)) {
      const actor = shot.cast.find(a => a.id === cut.id);
      if (actor) {
        const pose = act(actor, local, f, shot), pull = cut.pull ?? 1, [ox, oy] = cut.offset || [0, 0];
        if (cut.x !== false) cam.x += (pose.x + ox - cam.x) * pull;
        if (cut.y) cam.y += (pose.y + oy - cam.y) * pull;
      }
    }
    if (shot.drift) {
      const d = shot.drift;
      cam.x += d * (sin(local * 0.031) + 0.6 * sin(local * 0.071 + 1));
      cam.y += d * (cos(local * 0.027 + 2) + 0.5 * sin(local * 0.063));
      cam.turn += d * 0.0011 * sin(local * 0.023 + 2);
      cam.scale *= 1 + d * 0.0013 * sin(local * 0.041);
    }
    cam.shake = [0, 0];
    for (const [from, to, amount = 6] of Array.isArray(shot.shake?.[0]) ? shot.shake : shot.shake ? [shot.shake] : []) {
      if (local < from || local >= to) continue;
      const fade = 1 - (local - from) / (to - from) * 0.6;
      cam.shake = [amount * fade * sin(local * 2.9), amount * fade * cos(local * 3.7)];
    }
    return cam;
  }

  // The lens for one depth of the scene: how to draw there, where a point of
  // it lands on the screen, and how much of that plane is in view.
  function lens(cam, depth, screen) {
    const zoom = cam.scale ** depth, turn = cam.turn * depth, co = cos(turn), si = sin(turn);
    const cx = 320 + (cam.x - 320) * depth, cy = 320 + (cam.y - 320) * depth;
    const ox = 320 + cam.shake[0] * min(1, depth), oy = 320 + cam.shake[1] * min(1, depth);
    const apply = () => {
      g.translate(ox, oy);
      g.scale(zoom, zoom);
      g.rotate(turn);
      g.translate(-cx, -cy);
    };
    const point = (x, y) => {
      const dx = (x - cx) * zoom, dy = (y - cy) * zoom;
      return [ox + dx * co - dy * si, oy + dx * si + dy * co];
    };
    let left = Infinity, top = Infinity, right = -Infinity, low = -Infinity;
    for (const [sx, sy] of [[0, 0], [1, 0], [0, 1], [1, 1]]) {
      const dx = (screen.left + sx * screen.width - ox) / zoom, dy = (screen.top + sy * screen.height - oy) / zoom;
      const x = cx + dx * co + dy * si, y = cy - dx * si + dy * co;
      left = min(left, x); right = max(right, x); top = min(top, y); low = max(low, y);
    }
    return { apply, point, zoom, view: { left, top, width: right - left, height: low - top } };
  }

  // The colour of the unlit parts of a shot: one colour, or keys of them.
  function ambientAt(ambient, local) {
    if (!Array.isArray(ambient)) return color(ambient);
    let i = 0;
    while (i < ambient.length - 1 && ambient[i + 1].f <= local) i++;
    const a = ambient[i], b = ambient[i + 1];
    if (!b || local <= a.f) return color(a.color);
    const u = eases.inout(clamp((local - a.f) / (b.f - a.f))), from = rgb(color(a.color)), to = rgb(color(b.color));
    return `rgb(${from.map((v, c) => Math.round(v + (to[c] - v) * u)).join(",")})`;
  }

  /** Draw one frame. `taps` are where the audience has touched: [{ x, y, frame }]. */
  function draw(ctx, frame, { captions = true, taps = [] } = {}) {
    g = ctx;
    const { width: w, height: h } = g.canvas, k = min(w, h) / SIZE;
    const f = min(frames - 1, max(0, floor(frame)));
    const shot = shots.find(s => f < s.to) || shots[shots.length - 1], local = f - shot.from;
    const screen = { left: -(w / k - SIZE) / 2, top: -(h / k - SIZE) / 2, width: w / k, height: h / k };
    bounds = screen;
    g.save();
    g.setTransform(1, 0, 0, 1, 0, 0);
    g.globalAlpha = 1;
    g.globalCompositeOperation = "source-over";
    g.fillStyle = ink;
    g.fillRect(0, 0, w, h);
    g.translate((w - SIZE * k) / 2, (h - SIZE * k) / 2);
    g.scale(k, k);
    g.lineCap = g.lineJoin = "round";
    const cam = cameraAt(shot, local, f), lenses = new Map();
    const through = depth => {
      if (!lenses.has(depth)) lenses.set(depth, lens(cam, depth, screen));
      return lenses.get(depth);
    };
    // How far out of focus something at a depth is, in stage units.
    const haze = (depth, own = 0) => make ? min(48, own + cam.blur * Math.abs(depth - cam.focus)) : 0;
    const wider = pad => ({ left: screen.left - pad, top: screen.top - pad, width: screen.width + 2 * pad, height: screen.height + 2 * pad });

    // The lights of this frame, in the world.
    const lit = shot.lights.filter(L => !(L.from != null && local < L.from) && !(L.to != null && local >= L.to)).map(L => {
      const key = L.keys && poseAt(L.keys, local), who = L.on && shot.cast.find(a => a.id === L.on);
      let x = key ? key.x : L.at?.[0] ?? 320, y = key ? key.y : L.at?.[1] ?? 320;
      if (who) {
        const pose = act(who, local, f, shot), [ox, oy] = L.offset || [0, 0];
        x = pose.x + ox * pose.scale;
        y = pose.y + oy * pose.scale;
      }
      const flick = L.flicker ? 1 + L.flicker * sin(local * 1.7 + x) * sin(local * 0.37 + 1) : 1;
      return { x, y, depth: L.depth ?? who?.depth ?? 1, radius: (L.radius ?? 220) * (key ? key.scale : 1) * flick,
        power: (L.power ?? 1) * (key ? key.alpha : 1), color: color(L.color || "#ffffff"), glow: L.glow || 0 };
    });

    const layer = b => {
      if (!backs[b.kind] || b.from != null && local < b.from || b.to != null && local >= b.to) return;
      const depth = b.depth ?? (grounded.has(b.kind) ? 1 : 0);
      const px = b.sharp || b.kind === "fill" ? 0 : haze(depth, b.blur), pad = px * k > 0.7 ? ceil(px * 2.5) : 0;
      const glass = pad ? lens(cam, depth, wider(pad)) : through(depth);
      soft(px, pad, () => {
        g.save();
        glass.apply();
        bounds = glass.view;
        // A layer can come up over `ramp` frames after `from` and go down over `fade` frames before `to`.
        const up = b.ramp ? clamp((local - (b.from || 0) + 1) / b.ramp) : 1, down = b.fade && b.to != null ? clamp((b.to - local) / b.fade) : 1;
        if (b.alpha != null || up * down < 1) g.globalAlpha = (b.alpha ?? 1) * up * down;
        backs[b.kind](b, local);
        g.restore();
        bounds = screen;
      });
    };
    for (const b of shot.back || []) layer(b);

    const seen = new Map();
    const present = [...shot.cast].sort((a, b) => (a.z || 0) - (b.z || 0))
      .filter(actor => !(actor.from != null && local < actor.from) && !(actor.to != null && local >= actor.to));
    const one = actor => {
      const pose = act(actor, local, f, shot), glass = through(actor.depth ?? 1);
      g.save();
      glass.apply();
      if (actor.shadow) {
        const sh = actor.shadow === true ? {} : actor.shadow, floorY = sh.y ?? pose.y, up = max(0, floorY - pose.y);
        const rx = (sh.size ?? 60) * Math.abs(pose.scale) / (1 + up / 160);
        const lean = lit[0] ? max(-1, min(1, (pose.x - lit[0].x) / 420)) * rx * 0.55 : 0;
        g.save();
        g.globalAlpha = (sh.alpha ?? 0.2) * pose.alpha / (1 + up / 220);
        g.fillStyle = ink;
        g.beginPath();
        g.ellipse(pose.x + (sh.x || 0) + lean, floorY + (sh.dy ?? 2), rx * (1 + Math.abs(lean) / rx * 0.4), rx * 0.2, 0, 0, 2 * PI);
        g.fill();
        g.restore();
      }
      // A fast move leaves a few faint copies of itself behind it.
      if (actor.smear && local >= 1) {
        const here = poseAt(actor.keys, local), was = poseAt(actor.keys, local - 1);
        if (hypot(here.x - was.x, here.y - was.y) > (actor.smearAt ?? 14)) {
          for (let j = actor.smear; j >= 1; j--) {
            const ghost = act(actor, local - j * 0.4, f, shot);
            ghost.alpha *= 0.24;
            symbol(actor.use, ghost, f);
          }
        }
      }
      symbol(actor.use, pose, f);
      g.restore();
      if (actor.id) {
        const talk = symbols[actor.use].talk || symbols[actor.use].pivot || [0, 0], [px, py] = symbols[actor.use].pivot || [0, 0];
        const lx = (talk[0] - px) * pose.scale * pose.sx, ly = (talk[1] - py) * pose.scale * pose.sy;
        seen.set(actor.id, glass.point(pose.x + lx * cos(pose.turn) - ly * sin(pose.turn), pose.y + lx * sin(pose.turn) + ly * cos(pose.turn)));
      }
    };
    // Neighbours in the drawing order that are equally out of focus are blurred together.
    for (let i = 0; i < present.length;) {
      const px = Math.round(haze(present[i].depth ?? 1, present[i].blur) * 2) / 2;
      let j = i + 1;
      while (j < present.length && Math.round(haze(present[j].depth ?? 1, present[j].blur) * 2) / 2 === px) j++;
      const run = present.slice(i, j);
      soft(px, px * k > 0.7 ? ceil(px * 2.5) : 0, () => run.forEach(one));
      i = j;
    }
    for (const b of shot.front || []) layer(b);

    // Light: everything is multiplied by the ambient colour, except where a
    // light reaches, and a light that glows is laid over what it lights.
    if (make && (shot.ambient || lit.length)) {
      const q = 4, lw = ceil(w / q), lh = ceil(h / q), map = scratch("light", lw, lh), m = map.getContext("2d");
      const place = L => {
        const glass = through(L.depth), [sx, sy] = glass.point(L.x, L.y);
        return [(w - SIZE * k) / 2 + sx * k, (h - SIZE * k) / 2 + sy * k, L.radius * glass.zoom * k];
      };
      const pool = (to, L, scale, strength) => {
        const [x, y, r] = place(L), [R, G, B] = rgb(L.color);
        const wash = to.createRadialGradient(x / scale, y / scale, 0, x / scale, y / scale, max(1, r / scale));
        wash.addColorStop(0, `rgba(${R},${G},${B},${min(1, strength)})`);
        wash.addColorStop(0.5, `rgba(${R},${G},${B},${min(1, strength) * 0.5})`);
        wash.addColorStop(1, `rgba(${R},${G},${B},0)`);
        to.fillStyle = wash;
        to.fillRect(0, 0, w / scale + 1, h / scale + 1);
      };
      m.setTransform(1, 0, 0, 1, 0, 0);
      m.globalAlpha = 1;
      m.globalCompositeOperation = "source-over";
      m.fillStyle = shot.ambient ? ambientAt(shot.ambient, local) : "#ffffff";
      m.fillRect(0, 0, lw, lh);
      m.globalCompositeOperation = "lighter";
      for (const L of lit) pool(m, L, q, L.power);
      g.save();
      g.setTransform(1, 0, 0, 1, 0, 0);
      g.globalAlpha = 1;
      g.imageSmoothingEnabled = true;
      g.globalCompositeOperation = "multiply";
      g.drawImage(map, 0, 0, w, h);
      g.globalCompositeOperation = "screen";
      for (const L of lit) if (L.glow) pool(g, L, 1, L.glow * L.power);
      g.restore();
    }

    if (captions) for (const line of lines) {
      if (line.bubble === false || f < line.f || f >= line.f + line.len + (line.linger ?? 6)) continue;
      bubble(line, line.who && seen.get(line.who), f);
    }
    // What the audience adds goes on top of everything said.
    if (toon.tap) for (const tap of taps) {
      const age = f - tap.frame;
      if (age < 0 || age >= toon.tap.len) continue;
      const u = age / toon.tap.len;
      symbol(toon.tap.use, { ...rest, x: screen.left + tap.x * screen.width, y: screen.top + tap.y * screen.height - 60 * u,
        scale: max(0.05, eases.back(clamp(u * 4 + 0.1))) * (toon.tap.scale || 1), alpha: 1 - clamp((u - 0.7) / 0.3), set: {}, parts: {} }, f);
    }
    if (shot.flash && local >= shot.flash.from && local < shot.flash.to) {
      g.globalAlpha = 1 - (local - shot.flash.from) / (shot.flash.to - shot.flash.from);
      g.fillStyle = color(shot.flash.color || "milk");
      g.fillRect(screen.left - 2, screen.top - 2, screen.width + 4, screen.height + 4);
      g.globalAlpha = 1;
    }
    if (shot.iris) iris(shot.iris, through(1).point(...(shot.iris.at || [320, 320])), local);
    g.restore();
  }

  /** What is being said at a frame, for a caption file or a screen reader. */
  const saying = frame => lines.filter(l => frame >= l.f && frame < l.f + l.len);

  return { draw, saying, frames, fps, cues, lines, shots, title: toon.manifest?.title || "Toon", backdrops: Object.keys(backs) };
}

/** The spoken lines as a WebVTT caption file. */
export function captions(toon) {
  const fps = toon.stage?.fps || 24;
  const stamp = f => {
    const s = f / fps, m = floor(s / 60);
    return `${String(floor(m / 60)).padStart(2, "0")}:${String(m % 60).padStart(2, "0")}:${(s % 60).toFixed(3).padStart(6, "0")}`;
  };
  return "WEBVTT\n\n" + [...(toon.lines || [])].sort((a, b) => a.f - b.f)
    .map(l => `${stamp(l.f)} --> ${stamp(l.f + l.len)}\n${l.text}\n`).join("\n");
}
