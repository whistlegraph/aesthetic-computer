// Hoop, 26.12.28
// One button. Hold and the bun winds up: a dotted arc shows how the ball
// would start out, and it grows and shrinks with the hold. Let go to shoot.
// The ball falls as a ball does, and comes off the rim, the board and the
// grass. One basket wins; a miss is another try while the beats last.

import { after, again, end, leave as quit, press, round, since, tick, up } from "../lib/onebut.mjs?v=91e0b3a3a976";
import { amber, bun, clouds, frame, gold, hills, land, leaf, moss, oval, plum, rose, shower, sky, stage, sun, white } from "../lib/onebut-art.mjs?v=8b628457a053";

const { abs, cos, floor, hypot, min, random, round: whole, sin, PI } = Math;
// The court is measured from the bun's paws: x to the right and y up, in
// stage units, and time in beats.
const pull = 35; // How fast a falling ball gains speed.
const aim = (62 * PI) / 180; // The angle a shot leaves the paws at.
const slow = 36, fast = 72; // A shot's speed with no wind-up, and with all of it.
const size = 2.5, lip = 6; // The ball's radius, and half the rim's width.
const rise = 24, grass = -17; // The rim's height over the paws, and the ground's under them.
let r, reach, wind, seen; // The round; how far off the rim's middle is; the beats of a full wind-up; the beats of flight the arc shows.
let held, shot, hum, sway; // The beat a hold began; the ball in the air; the wind-up's rising note; the beat the net last moved.

function start($) {
  hum?.kill(0.03);
  r = round($, 12, { call: "hoop", hud: ["orange", "white"] });
  // Near, middle or far, as far as the screen has room for; later laps wind faster and show less arc.
  reach = min(44 + 7 * floor(random() * 3), floor(stage($).W / 2) + 14);
  wind = r.level < 2 ? 4 : r.level < 4 ? 3 : 2.5;
  seen = r.level < 2 ? 0.9 : 0.6;
  held = shot = hum = null;
  sway = -9;
}

// The wind-up at beat `b` of a hold, 0 to 1: up, and back down if held on.
const power = (b) => 1 - abs((((b - held) / wind) % 2) - 1);
const speed = (b) => slow + (fast - slow) * power(b);

// Move the ball on `beats`, a little at a time, telling `on` of what it meets.
function fly(beats, on) {
  const board = reach + lip + 2;
  for (let left = min(0.25, beats); left > 0; left -= 0.02) {
    const h = min(0.02, left), was = shot.y;
    shot.vy -= pull * h;
    shot.x += shot.vx * h;
    shot.y += shot.vy * h;
    for (const px of [reach - lip, reach + lip]) { // The two lips of the rim.
      const dx = shot.x - px, dy = shot.y - rise, d = hypot(dx, dy) || 1, into = (shot.vx * dx + shot.vy * dy) / d;
      if (d >= size || into >= 0) continue;
      shot.vx -= 1.5 * into * dx / d;
      shot.vy -= 1.5 * into * dy / d;
      shot.x = px + dx / d * size;
      shot.y = rise + dy / d * size;
      on("rim");
    }
    if (shot.vx > 0 && shot.x + size > board && shot.x < board + 2 && shot.y > rise && shot.y < rise + 11) {
      shot.x = board - size;
      shot.vx *= -0.6;
      on("board");
    }
    if (was >= rise && shot.y < rise && abs(shot.x - reach) < lip) on("in");
    if (shot.y < grass + size) {
      shot.y = grass + size;
      shot.vy = abs(shot.vy) * 0.55;
      shot.vx *= 0.8;
      shot.bounces++;
      if (shot.vy > 4) on("grass");
    }
  }
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose";
  const ox = cx - 25, oy = f + grass, hx = ox + reach, hy = oy - rise; // The paws and the rim, on the stage.
  sky(st, [132, 196, 255], [226, 250, 222]);
  sun(p, 14, 32, b); // Under the corner label, not behind it.
  clouds(st, b);
  hills(st, leaf);
  land(st, [196, 240, 160], moss);
  // The pole and the board, seen from the side.
  p(plum, hx + lip + 4, hy - 6, 3, f - hy + 6);
  p(plum, hx + lip + 1, hy - 12, 4, 13);
  p(white, hx + lip + 2, hy - 11, 2, 11);
  p(rose, hx + lip + 2, hy - 6, 2, 4);
  // The arc of the shot that would leave now: only its start, the rest is yours to see.
  if (held !== null && !r.result) {
    const v = speed(b), vx = v * cos(aim), vy = v * sin(aim);
    for (let t = 0.1 + (b % 0.1); t < seen; t += 0.1) {
      const x = whole(ox + vx * t), y = whole(oy - vy * t + (pull * t * t) / 2);
      p(plum, x - 1, y - 1, 3, 3);
      p(white, x, y);
    }
  }
  // The bun winds down as the shot winds up, and watches the ball go.
  const low = held !== null ? whole(power(b) * 3) : 0;
  bun(p, cx - 32, f - (won ? whole(abs(sin(after(r) * PI)) * 4) : 0), {
    look: won ? "joy" : lost ? "dizzy" : shot ? "wow" : "open", squash: lost ? 2 : low ? min(2, low) : 0, ears: shot ? 1 : 0,
  });
  // The ball: in the paws, or where it has flown to, over its shadow.
  const bx = whole(ox + (shot ? shot.x : 0)), by = whole(oy - (shot ? shot.y : -low));
  p([62, 150, 110], bx - 2, f + 1, 5, 1);
  oval(p, plum, bx, by, 4, 4);
  oval(p, amber, bx, by, 3, 3);
  if (floor((shot ? b - shot.at : 0) * 4) % 2) p(plum, bx - 3, by, 6, 1);
  else p(plum, bx, by - 3, 1, 6);
  p(gold, bx - 2, by - 2);
  // The rim and its net, in front of the ball: the net swings as a ball goes through.
  const swing = b - sway < 1 ? whole(sin((b - sway) * PI * 4) * (1 - (b - sway)) * 2) : 0;
  for (let j = 1; j < 7; j++) {
    const half = lip - 1 - floor(j / 3), lean = whole((swing * j) / 6);
    for (let i = -half; i <= half; i += 2) p(white, hx + i + lean + (j % 2), hy + j);
  }
  p(plum, hx - lip - 1, hy - 1, 2 * lip + 4, 3);
  p(rose, hx - lip, hy, 2 * lip + 2, 1);
  shower(st, hx, hy - 4, after(r), won);
  frame(st, r, shot ? "" : held !== null ? "let go!" : r.beat < 1 ? "hold to wind up" : "hold, then let go");
}

function act({ event: e, sound }) {
  if (press(r, e) && !shot && held === null) {
    held = since(r);
    hum = sound.synth({ type: "sine", tone: 220, duration: "🔁", attack: 0.02, volume: 0.2 });
  } else if (up(e) && held !== null && !r.result) {
    const b = since(r), v = speed(b);
    shot = { x: 0, y: 0, vx: v * cos(aim), vy: v * sin(aim), at: b, bounces: 0 };
    held = null;
    hum?.kill(0.04);
    hum = null;
    sound.synth({ type: "sine", tone: 330, slide: 660, duration: 0.14, volume: 0.3 });
  }
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  const b = r.beat;
  // 🎶 The wind-up is a rising note, an octave from none of it to all: the right shot has a pitch.
  if (held !== null) hum?.update({ tone: 220 * 2 ** power(b), duration: 0.04 });
  if (shot) fly(b - r.was, (met) => {
    if (met === "rim") sound.synth({ type: "square", tone: 620, duration: 0.06, volume: 0.2 });
    else if (met === "board") sound.synth({ type: "triangle", tone: 150, duration: 0.09, volume: 0.36 });
    else if (met === "grass") sound.synth({ type: "sine", tone: 120, slide: 70, duration: 0.09, volume: 0.3 });
    else if (!r.result) { // In.
      sway = b;
      sound.synth({ type: "noise-white", tone: 3200, duration: 0.2, attack: 0.005, decay: 0.9, volume: 0.26 });
      end(r, true, sound);
    }
  });
  if (r.result) return;
  // A miss comes back to the paws for another try.
  if (shot && (shot.bounces > 1 || shot.x < -45 || shot.x > reach + 40 || b - shot.at > 4)) shot = null;
  if (b < r.beats + (shot ? 1 : 0)) return; // A ball in the air has one beat more: a run's slot ends two beats on.
  hum?.kill(0.04);
  held = hum = null;
  end(r, false, sound);
}

function leave() {
  hum?.kill(0.03);
  hum = null;
  quit();
}

function meta() {
  return { title: "Hoop", desc: "One button. Hold to wind up, let go to shoot a basket.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
