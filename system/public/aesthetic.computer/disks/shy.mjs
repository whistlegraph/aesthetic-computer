// Shy, 26.12.28
// One button. Hold to sneak Ink over to the treasure while the big fish
// dozes. It stirs on the third beat and looks on the fourth: let go before
// it does, and hold again when it nods off.

import { after, again, crossed, cue, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=b6f5cb604416";
import { amber, bark, cream, frame, glint, gold, oval, pink, plum, shower, stage, white } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";
import { backdrop, bubble, coral, dome, kelp, lilac, mascot, rock, shell, teal, wreck } from "../lib/onebut-sea.mjs?v=ef36a72925cb";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const looks = [3, 7, 11]; // The beats the fish turns round on; it looks for one.
const blink = 0.25; // Beats it takes to turn: Ink may still be stopping.
const scale = ["f4", "g4", "a4", "c5", "d5", "f5", "g5", "a5", "c6"];
let r, way, far, sneaking;

function start($) {
  r = round($, 12, { set: "sea", call: "shy", hud: ["orchid", "turquoise"] });
  way = min(50, max(22, (r.beats - 3) * 9)); // Units to the treasure: fewer in a short play.
  far = 0;
  sneaking = false;
}

// Units Ink sneaks in a beat.
const pace = () => max(9, 11 - r.level * 0.4);

// What the fish is doing at beat `b`: "doze", "stir" a beat ahead, or "look".
function fishy(b) {
  for (const at of looks) {
    if (b >= at - 1 && b < at) return "stir";
    if (b >= at && b < at + 1) return "look";
  }
  return "doze";
}

function boot($) {
  start($);
}

// The big fish, its middle at `x, y`, facing `dir`.
function grouper(p, x, y, dir, mood, b) {
  const box = (c, dx, dy, w, h) => p(c, dir > 0 ? x + dx : x - dx - w, y + dy, w, h);
  const blob = (c, dx, dy, a, bb) => oval(p, c, x + dir * dx, y + dy, a, bb);
  const body = [124, 160, 240], belly = [190, 214, 255], fin = [92, 118, 214], flap = floor(b * 2) % 2;
  for (const [c, g] of [[plum, 1], [fin, 0]]) {
    // A forked tail that swishes, and a fin down its back.
    for (let i = 0; i < 7; i++) for (const d of [-1, 1]) {
      const h = 2 + i, gap = i > 4 ? i - 3 : 0, top = d < 0 ? -h : gap;
      box(c, -15 - i - g, top - g + (i > 3 ? flap : 0), 1 + 2 * g, h - gap + 2 * g);
    }
    for (let i = 0; i < 6; i++) box(c, -9 + i * 2 - g, -17 + i - g, 2 + 2 * g, 7 - i + 2 * g);
  }
  blob(plum, 0, 0, 16, 12);
  blob(body, 0, 0, 15, 11);
  blob(belly, 0, 4, 12, 7);
  box(white, -8, -8, 3, 1);
  blob(plum, -5, 4, 3, 3);
  blob(fin, -5, 4 + flap, 2, 2);
  box(pink, 4, 3, 3, 1);
  if (mood === "look") box(plum, 10, 5, 2, 2);
  else {
    box(plum, 9, 6, 4, 1);
    box(plum, 9, 7, 1, 1);
  }
  if (mood === "look") {
    blob(plum, 7, -2, 5, 5);
    blob(white, 7, -2, 4, 4);
    box(plum, 7, -2, 3, 3);
    box(white, 7, -2, 1, 1);
  } else if (mood === "stir") {
    box(plum, 3, -3, 8, 4); // Half open.
    box(white, 4, -2, 6, 2);
    box(plum, 7 + flap, -2, 3, 2);
  } else {
    box(plum, 4, -1, 6, 1);
    box(plum, 3, -2, 1, 1);
    box(plum, 10, -2, 1, 1);
  }
}

function chest(p, x, y, open) {
  const wood = [196, 128, 100];
  p(plum, x - 9, y - 7, 18, 9);
  p(bark, x - 8, y - 6, 16, 7);
  if (open) {
    p(plum, x - 9, y - 19, 18, 7);
    p(wood, x - 8, y - 18, 16, 5);
    p(gold, x - 8, y - 16, 16, 1);
    p(plum, x - 8, y - 12, 16, 6);
    dome(p, gold, x, y - 6, 7, 5);
    p(cream, x - 3, y - 9, 2);
    p(amber, x + 2, y - 8, 2);
  } else {
    p(plum, x - 9, y - 12, 18, 6);
    p(wood, x - 8, y - 11, 16, 5);
    p(cream, x - 7, y - 11, 14, 1);
  }
  p(gold, x - 8, y - 6, 16, 1);
  for (const dx of [-6, 4]) p(gold, x + dx, y - (open ? 5 : 11), 2, open ? 6 : 12);
  p(plum, x - 2, y - 7, 4, 4);
  p(gold, x - 1, y - 6, 2, 2);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  const mood = lost ? "look" : won ? "doze" : fishy(b), seen = mood === "look";
  backdrop(st, b, { top: [84, 190, 204], bottom: [42, 92, 168], far: [58, 126, 186], light: 22 });
  wreck(p, cx - 14, f, [56, 118, 182], [96, 160, 212]);
  kelp(p, 3, f, 18, b, { stem: teal });
  kelp(p, W - 4, f, 30, b + 1);
  coral(p, W - 12, f + 1, lilac);
  rock(p, cx - 2, f + 1, 5, 3);
  shell(p, cx - 22, f + 6);
  const fx = cx + 20, fy = f - 43 + whole(sin(b * PI / 2) * 1.5) + (mood === "stir" ? floor(b * 8) % 2 : 0);
  // Its look: a cone of light from the eye down over the sand.
  if (seen) for (let y = fy; y < f; y++) p([255, 244, 170, 44], fx - 8 - (y - fy) * 2.4, y, 4 + (y - fy) * 2.6, 1);
  grouper(p, fx, fy, seen ? -1 : 1, mood, b);
  if (mood === "doze" && !r.result) for (let i = 0; i < 3; i++) {
    const k = (b * 0.5 + i / 3) % 1;
    bubble(p, fx + 18 + k * 8, fy - 2 - k * 16, 1 + (k > 0.5));
  }
  if (mood === "stir") {
    p(plum, fx - 1, fy - 26, 4, 10);
    p(gold, fx, fy - 25, 2, 5);
    p(gold, fx, fy - 19, 2, 2);
  }
  chest(p, cx + 34, f + 1, won);
  if (won) glint(p, cx + 34, f - 14 - whole(t * 2), 1 + (floor(b * 2) % 2), gold);
  const x = cx - 36 + min(far, way), hid = seen && !sneaking && !r.result;
  const y = f - (sneaking && !r.result ? floor(b * 4) % 2 : 0) - (won ? whole(abs(sin(t * PI)) * 4) : 0);
  mascot(p, x, y, { look: won ? "joy" : lost ? "wow" : hid ? "sleep" : "open", squash: hid ? 2 : lost ? -1 : 0, wave: b * (sneaking ? 4 : 0.5) });
  shower(st, lost ? x : cx + 34, f - 16, t, won);
  frame(st, r, mood === "stir" ? "let go!" : seen ? "shh... stay still" : "hold to sneak");
}

function act($) {
  const { event: e } = $;
  if (press(r, e)) sneaking = true;
  else if (up(e)) sneaking = false;
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  for (const at of looks) {
    // Two knocks as it stirs, a low note as it looks, a high one as it nods off.
    cue(r, sound, at - 1, { type: "triangle", tone: "d5", duration: 0.1, volume: 0.34 });
    cue(r, sound, at - 0.5, { type: "triangle", tone: "d5", duration: 0.1, volume: 0.34 });
    cue(r, sound, at, { type: "triangle", tone: "a3", duration: 0.5, vibrato: 0.3, volume: 0.36 });
    if (at + 1 < r.beats) cue(r, sound, at + 1, { type: "sine", tone: "f5", slide: "c6", duration: 0.14, volume: 0.24 });
    if (sneaking && r.beat >= at + blink && r.beat < at + 1) {
      sound.synth({ type: "triangle", tone: "d5", slide: "a5", duration: 0.22, vibrato: 0.5, volume: 0.34 });
      return end(r, false, sound);
    }
  }
  if (sneaking) {
    far += r.dt * 2 * pace();
    if (crossed(r, floor(r.beat * 2) / 2)) sound.synth({ type: "harp", tone: scale[min(8, floor(far / way * 9))], duration: 0.16, volume: 0.26 });
    if (far >= way) {
      sound.synth({ type: "harp", tone: "f6", duration: 0.4, volume: 0.5 });
      return end(r, true, sound);
    }
  }
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Shy", desc: "One button. Sneak to the treasure while the big fish dozes.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
