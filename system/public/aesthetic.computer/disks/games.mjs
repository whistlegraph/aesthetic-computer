// Games, 26.12.30
// Every AC game on the roll (lib/games.mjs, GAMES.md), as shelves of
// pictures: a shelf a set, a strip of its games. Drag a strip sideways and
// the page up and down; either keeps moving after the finger lets go. Tap a
// picture to play it. The arrow keys walk the pictures and Enter plays one.

import { at, door, games, play, record, title } from "../lib/games.mjs?v=711d54671fed";
import { bun, cream, gold, ice, pink, plum } from "../lib/onebut-art.mjs?v=16c7405c05a4";
import { mascot as ink } from "../lib/onebut-sea.mjs?v=ab172a3a10d7";
import { mascot as bolt } from "../lib/onebut-space.mjs?v=4e78c7c57519";
import { mascot as wisp } from "../lib/onebut-spooky.mjs?v=65a82977179d";

const { abs, cos, exp, floor, max, min, PI, round } = Math;
const SMALL = "MatrixChunky8", HEAD = 20; // The corner label's zone stays clear (SCREEN.md).
const PAD = 4, GAP = 4, FOOT = 24;
const ORIGIN = typeof location !== "undefined" && /^https?:$/.test(location.protocol)
  ? location.origin : "https://aesthetic.computer";
const wide = (text) => text.replace(/ /g, "  "); // The small face's space is one pixel: give words room.
const night = [38, 24, 52], band = [58, 38, 78], lilac = [170, 150, 200], mint = [150, 230, 190];
const faces = { meadow: bun, sea: ink, space: bolt, spooky: wisp }; // A set's mascot stands by its name.

let shelves, foot = FOOT, tall, laid, S, top, vy, drag, sel, point, last, net, pics, loading, plays, shared, mine, tops;

// A shelf is a game that holds games, with the games it holds as its strip.
// A game held by nothing shares a shelf with its neighbours on the roll.
function shelve() {
  const made = [];
  let loose;
  for (const game of games) {
    if (game.in && game.ends) continue; // Held: it is on its holder's strip.
    if (game.ends) {
      const label = game.ends === "match" ? "versus" : "solo";
      if (loose?.label !== label) made.push(loose = { label, tiles: [], x: 0, vx: 0 });
      loose.tiles.push(game);
    } else {
      loose = null;
      const tiles = games.filter((g) => g.in === game.name && g.ends);
      // A set with a mascot is a strip of its own. A holder of sets is a heading over them.
      made.push({ game, label: title(game), face: faces[game.name], tiles, x: 0, vx: 0, goes: true });
    }
  }
  return made;
}

function boot({ gpuFrame, store, net: n }) {
  if (gpuFrame) { gpuFrame.paints = true; gpuFrame.probe(); } // Boxes, words and small pictures: the GPU draws them.
  net = n;
  shelves = shelve();
  top = vy = loading = 0; laid = drag = sel = point = last = null;
  pics = {}; plays = {}; shared = {}; mine = {}; tops = {};
  const read = (url) => fetch(url).then((r) => (r.ok ? r.json() : {})).catch(() => ({}));
  read("/api/piece-hit?top=500&recent=365").then((d) => (d.pieces || []).forEach((p) => (plays[p.piece] = p.hits)));
  read("/api/game-results").then((d) => (shared = d.games || {}));
  record(store).then((r) => (mine = r));
  for (const { name, ladder } of games)
    if (ladder === "nom-scores") read(`/api/nom-scores?game=${name}`).then((d) => (tops[name] = d.scores?.[0]));
}

// Where each shelf sits, for a screen this wide. A picture is the oven's 128
// pixels, whole or halved, so it is never drawn between its own pixels.
function lay(W) {
  S = W >= 900 ? 128 : 64;
  let y = 16; // The back hint under the corner label covers the first rows for a moment.
  for (const shelf of shelves) {
    shelf.head = shelf.face ? 28 : 14;
    shelf.y = y;
    shelf.h = shelf.head + (shelf.tiles.length ? S + 22 : 0);
    shelf.wide = shelf.tiles.length * (S + GAP) - GAP;
    y += shelf.h + 6;
  }
  tall = y;
}

const count = (n) => (n >= 10000 ? floor(n / 1000) + "k" : n >= 1000 ? (n / 1000).toFixed(1) + "k" : String(n));
const tally = (r) => `${r.won || 0}-${r.lost || 0}`;

// Under a picture: the one thing most worth knowing of how the game has gone.
function stat({ name, at: line, out, judge }) {
  if (mine[name]) return `you ${tally(mine[name])}`;
  if (shared[name]) return `all ${tally(shared[name])}`;
  if (tops[name]) return `top ${tops[name].score}`;
  if (out) return `on ${judge}`;
  if (judge === "rax") return "in rax";
  return !line && plays[name] ? `${count(plays[name])} plays` : "";
}

// In the foot, for the chosen game: all of it.
function story({ name, at: line, out, judge, says }) {
  const all = shared[name], best = all?.top?.[0], lead = tops[name];
  return [says, mine[name] && `you ${tally(mine[name])}`, all && `all ${tally(all)}`, best && `${best.handle} ${best.won}`,
    lead && `top ${lead.handle} ${lead.score}`, judge === "rax" && "judged in rax: /standings", out && `opens ${judge}`,
    !line && plays[name] && `${count(plays[name])} plays`].filter(Boolean).join("  ");
}

// A game's picture: the oven's icon of its piece, or for a game played
// elsewhere the one kept here. Asked for when its tile first shows, four at a
// time. Null until it has come, and for good when there is none: a piece
// whose icon is one flat colour has no picture worth showing.
const flat = ({ pixels: p }) => { for (let i = 388; i < p.length; i += 388) if (p[i] !== p[0] || p[i + 1] !== p[1] || p[i + 2] !== p[2]) return false; return true; };
function picture({ name, at: line, out }) {
  if (name in pics) return pics[name]?.pixels ? pics[name] : null;
  if (line && !out) return (pics[name] = null); // A scheme inside another piece has no icon of its own.
  if (!net || loading >= 4) return null;
  const path = out ? new URL(`/aesthetic.computer/assets/games/${name}.png`, ORIGIN).href
    : `https://oven.aesthetic.computer/icon/128x128/${encodeURIComponent(name)}.png`;
  pics[name] = "loading";
  loading += 1;
  net.preload({ path, extension: "png" })
    .then((got) => { const img = got?.img || got; pics[name] = img?.pixels && !flat(img) ? img : null; })
    .catch(() => { pics[name] = null; })
    .finally(() => { loading -= 1; });
  return null;
}

// A game with no picture gets a card: its name on a colour of its own.
function card(pen, game, x, y) {
  let hue = 0;
  for (const ch of game.name) hue = (hue * 31 + ch.charCodeAt(0)) % 360;
  pen([0, 120, 240].map((turn) => floor(52 + 62 * (0.5 + 0.5 * cos(((hue + turn) * PI) / 180))))).box(x, y, S, S);
  const lines = title(game).split(" ").map((word) => word.slice(0, floor(S / 6)));
  lines.forEach((word, i) => pen(cream).write(word, { x: x + (S - word.length * 6 >> 1), y: y + (S - lines.length * 11 >> 1) + i * 11 }));
}

// A thing let go keeps moving and slows: its speed falls to a third in a third of a second.
const coast = (v, dt) => (abs(v) < 0.01 ? 0 : v * exp(-dt / 325));

function paint({ wipe, ink: pen, paste, screen, safezone: safe }) {
  const { width: W, height: H } = screen, now = performance.now(), dt = min(50, now - (last ?? now));
  last = now;
  if (W !== laid) lay(laid = W);
  foot = FOOT + H - safe.y - safe.height; // The foot stands clear of a rounded corner or a home bar.
  const low = min(0, H - HEAD - (sel ? foot : 0) - tall);
  if (!drag) { top += vy * dt; vy = coast(vy, dt); }
  if (top > 0 || top < low) { top = max(low, min(0, top)); vy = 0; }
  wipe(night);
  const brush = (c, x, y, w = 1, h = 1) => pen(c).box(floor(x), floor(y), w, h);
  const small = (c, text, x, y) => pen(c).write(text, { x, y }, undefined, undefined, false, SMALL);
  for (const shelf of shelves) {
    const least = min(0, W - 2 * PAD - shelf.wide), y = floor(HEAD + top + shelf.y);
    if (drag?.shelf !== shelf || drag.axis !== "x") { shelf.x += shelf.vx * dt; shelf.vx = coast(shelf.vx, dt); }
    if (shelf.x > 0 || shelf.x < least) { shelf.x = max(least, min(0, shelf.x)); shelf.vx = 0; }
    if (y + shelf.h < HEAD || y > H) continue;
    const lx = PAD + (shelf.face ? 24 : 0), ly = y + shelf.head - 12, said = shelf.game?.says;
    if (shelf.face) shelf.face(brush, PAD + 10, y + shelf.head - 2, { look: "joy", halo: false, cast: false });
    pen(gold).write(shelf.label, { x: lx, y: ly });
    const sx = lx + shelf.label.length * 6 + 6, room = floor((W - sx - PAD - (shelf.goes ? 24 : 0)) / 4);
    if (said && room > 8) small(lilac, wide(said).slice(0, room), sx, ly + 2);
    if (shelf.goes) small(drag?.label && drag.shelf === shelf ? cream : mint, "play", W - PAD - 16, ly + 2);
    shelf.tiles.forEach((game, i) => {
      const x = floor(PAD + shelf.x + i * (S + GAP)), ty = y + shelf.head;
      if (x + S < 0 || x > W) return;
      const pic = picture(game), on = sel?.game === game;
      if (pic) paste(pic, x, ty, { scale: S / pic.width });
      else card(pen, game, x, ty);
      if (on) pen(gold).box(x - 1, ty - 1, S + 2, S + 2, "outline");
      small(on ? gold : cream, wide(title(game)).slice(0, S / 4), x, ty + S + 3);
      small(lilac, wide(stat(game)).slice(0, S / 4), x, ty + S + 12);
    });
  }
  // The head: the shelves pass under it, and the corner label stays readable.
  pen(night).box(0, 0, W, HEAD);
  const sum = wide(`${games.filter((g) => g.ends).length} games`);
  small(pink, sum, W - PAD - sum.length * 4, 8);
  pen(plum).box(0, HEAD - 1, W, 1);
  if (sel) {
    const y = H - foot, x = max(PAD, safe.x);
    pen(band).box(0, y, W, foot);
    pen(plum).box(0, y, W, 1);
    pen(gold).write(title(sel.game), { x, y: y + 3 });
    small(ice, wide(story(sel.game)).slice(0, floor((W - 2 * x) / 4)), x, y + 15);
  }
}

// What is at a point of the screen: a shelf, and its label or one of its games.
function under(x, y, H) {
  const py = y - HEAD - top, shelf = y >= HEAD && !(sel && y >= H - foot) && shelves.find((s) => py >= s.y && py < s.y + s.h);
  if (!shelf) return null;
  if (py < shelf.y + shelf.head) return { shelf, label: true };
  const along = x - PAD - shelf.x, i = floor(along / (S + GAP));
  return { shelf, game: along - i * (S + GAP) < S ? shelf.tiles[i] : undefined };
}

function go({ jump, authorize, handle }, game) {
  if (game.out) {
    door(game.name, "games"); // 📡 No piece loads to count this play: count it here, on the way out.
    play({ authorize, handle }, game.name);
    return jump("out:" + game.out);
  }
  door(at(game).split(" ")[0], "games"); // 📡 The play that follows came from this screen.
  jump(at(game).replace(/ /g, "~"));
}

// The arrow keys: along a strip, or to the strip above or below, keeping to
// the picture nearest on the screen. The chosen one is brought into view.
function walk(dx, dy, { width: W, height: H }) {
  const strips = shelves.filter((s) => s.tiles.length);
  let r = 0, i = 0;
  if (sel) {
    r = strips.indexOf(sel.shelf);
    i = sel.shelf.tiles.indexOf(sel.game) + dx;
    if (dy) {
      const seen = sel.shelf.x + i * (S + GAP);
      r = max(0, min(strips.length - 1, r + dy));
      i = round((seen - strips[r].x) / (S + GAP));
    }
  }
  const shelf = strips[r];
  i = max(0, min(shelf.tiles.length - 1, i));
  sel = { shelf, game: shelf.tiles[i] };
  vy = shelf.vx = 0;
  const x = PAD + shelf.x + i * (S + GAP), y = HEAD + top + shelf.y;
  shelf.x += x < PAD ? PAD - x : min(0, W - PAD - S - x);
  top += y < HEAD ? HEAD - y : min(0, H - foot - shelf.h - y);
}

function act($) {
  const { event: e, screen } = $, H = screen.height, now = performance.now();
  if (e.is("move")) {
    point = { x: e.x, y: e.y };
    const hit = under(e.x, e.y, H);
    if (hit?.game) sel = hit;
    return;
  }
  if (e.is("scroll")) { // A wheel or a trackpad brings its own glide: follow it and add none.
    const shelf = point && under(point.x, point.y, H)?.shelf;
    vy = 0;
    if (shelf?.tiles.length && abs(e.x) > abs(e.y)) { shelf.vx = 0; shelf.x -= e.x; }
    else top -= e.y;
    return;
  }
  if (e.is("touch")) {
    const hit = under(e.x, e.y, H);
    vy = 0;
    if (hit) hit.shelf.vx = 0;
    if (hit?.game) sel = hit;
    drag = { ...hit, ax: 0, ay: 0, axis: null, at: now };
  }
  if (e.is("draw") && drag) {
    const span = max(8, now - drag.at), speed = (was, d) => max(-4, min(4, 0.5 * was + (0.5 * d) / span));
    let { x: dx, y: dy } = e.delta;
    drag.at = now; drag.ax += dx; drag.ay += dy;
    if (!drag.axis) {
      if (abs(drag.ax) + abs(drag.ay) <= 4) return; // A press that has not travelled is still a tap.
      drag.axis = drag.shelf?.tiles.length && abs(drag.ax) > abs(drag.ay) ? "x" : "y"; // One way a drag: a strip or the page.
      dx = drag.ax; dy = drag.ay;
    }
    if (drag.axis === "x") { drag.shelf.x += dx; drag.shelf.vx = speed(drag.shelf.vx, dx); }
    else { top += dy; vy = speed(vy, dy); }
  }
  if (e.is("lift") && drag) {
    const was = drag;
    drag = null;
    if (was.axis) { // A finger that stopped before it lifted throws nothing.
      if (now - was.at > 80) { vy = 0; if (was.shelf) was.shelf.vx = 0; }
    } else if (was.game) go($, was.game);
    else if (was.label && was.shelf.goes) go($, was.shelf.game);
  }
  const keys = { arrowleft: [-1, 0], arrowright: [1, 0], arrowup: [0, -1], arrowdown: [0, 1] };
  for (const key in keys) if (e.is(`keyboard:down:${key}`)) return walk(...keys[key], screen);
  if (e.is("keyboard:down:enter") && sel) go($, sel.game);
}

function leave() { net = undefined; }

function meta() {
  return { title: "Games", desc: "Every AC game, in shelves of pictures. Tap one to play." };
}

export { boot, paint, act, leave, meta };
