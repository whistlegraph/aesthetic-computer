// Brim, 26.12.28
// One button. Hold to pour the juice and let go between the two marks.
// Short of them, pour once more; past them, or short again, it is lost:
// two pours, so the glass cannot be crept up a drip at a time.

import { after, again, crossed, end, leave as quiet, press, round, tick, up } from "../lib/onebut.mjs?v=3771d85a933b";
import { amber, bun, clouds, frame, glass, gold, hills, ice, land, leaf, moss, oval, pink, plum, rose, shower, sky, stage, sun, white } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";

const { floor, min, max, round: whole } = Math;
const low = 0.5, high = 0.9; // The marks, as shares of the glass.
const scale = ["c5", "d5", "e5", "g5", "a5", "c6", "d6", "e6", "g6"];
let r, fill, pours, pouring, pour;

function start($) {
  r = round($, 11, { call: "brim", hud: ["tan", "white"] });
  fill = pours = 0;
  hush();
}

function hush() {
  pouring = false;
  pour?.kill(0.08);
  pour = null;
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", spilt = r.result === "lose" && fill >= 1;
  sky(st, [112, 200, 246], [214, 250, 226]);
  sun(p, W - 14, 14, b);
  clouds(st, b);
  hills(st, leaf, 8);
  land(st, [196, 240, 160], moss);
  // The picnic cloth.
  const table = f - 12;
  p(plum, cx - 36, table - 1, 72, 14);
  for (let i = 0; i < 14; i++) for (let j = 0; j < 2; j++)
    p((i + j) % 2 ? white : rose, cx - 35 + i * 5, table + j * 6, 5, 6);
  bun(p, cx - 19, table, { look: won ? "joy" : spilt ? "wow" : r.result ? "dizzy" : "open", squash: pouring ? 1 : 0 });
  // The glass: 14 wide and 26 tall inside.
  const gx = cx + 6, tall = 26, level = whole(min(1, fill) * tall);
  p(plum, gx - 1, table - tall - 2, 16, tall + 3);
  p(glass, gx, table - tall - 1, 14, tall + 1);
  p([255, 236, 150, 120], gx, table - whole(high * tall), 14, whole((high - low) * tall));
  p(amber, gx, table - level, 14, level);
  if (level > 1) p(gold, gx, table - level, 14, 1);
  p(white, gx + 1, table - tall, 2, tall - 2);
  for (const mark of [low, high]) p(plum, gx - 3, table - whole(mark * tall), 4);
  if (spilt) {
    p(amber, gx - 3, table - tall - 3, 20, 2);
    p(amber, gx - 3, table - tall - 1, 2, 9);
    p(amber, gx + 15, table - tall - 1, 2, 14);
  }
  if (won) {
    p(plum, gx + 8, table - tall - 9, 3, 12);
    p(pink, gx + 9, table - tall - 8, 1, 11);
  }
  // The jug, tipped while it pours.
  const jx = cx - 4, jy = table - tall - 10 + (pouring ? 2 : 0);
  oval(p, plum, jx, jy, 7, 6);
  oval(p, ice, jx, jy, 6, 5);
  p(amber, jx - 5, jy, 10, 3);
  p(plum, jx - 9, jy - 3, 3, 6);
  p(plum, jx + 5, jy - 4 + (pouring ? 2 : 0), 5, 2);
  p(white, jx - 3, jy - 3, 2, 2);
  if (pouring) for (let y = jy - 1; y < table - level; y++)
    p((y + floor(b * 8)) % 3 ? amber : gold, gx + 4 + ((y + floor(b * 8)) % 5 === 0 ? 1 : 0), y, 2);
  shower(st, gx + 7, table - tall, after(r), won);
  frame(st, r, pouring ? "let go at the marks" : fill ? "a little more" : "hold to pour");
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e) && fill < 1) {
    pouring = true;
    pour = sound.synth({ type: "noise-white", tone: 900, duration: "🔁", attack: 0.03, volume: 0.1 });
  } else if (up(e) && pouring) {
    hush();
    pours++;
    if (fill >= low && fill <= high) end(r, true, sound);
    else if (fill > high || pours >= 2) end(r, false, sound); // Too full, or short twice.
    else sound.synth({ type: "sine", tone: 330, slide: 262, duration: 0.12, volume: 0.2 });
  }
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  if (pouring) {
    // Full in five beats, sooner each lap. Every half beat a step up the scale.
    fill += r.dt * 2 / max(3, 5 - r.level * 0.4);
    if (crossed(r, floor(r.beat * 2) / 2)) sound.synth({ type: "harp", tone: scale[min(8, floor(fill * 9))], duration: 0.2, volume: 0.3 });
    if (fill >= 1) {
      hush();
      return end(r, false, sound);
    }
  }
  if (r.beat >= r.beats) {
    hush();
    end(r, false, sound);
  }
}

function leave() {
  hush();
  quiet();
}

function meta() {
  return { title: "Brim", desc: "One button. Hold to pour and let go between the marks.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
