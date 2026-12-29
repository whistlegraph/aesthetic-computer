// Games, 26.12.28
// Every AC game on the roll (lib/games.mjs, GAMES.md): how often each was
// played, its wins and losses (yours on this device, and everyone's), and
// who leads its ladder. Tap a game to play it.

import { at, depth, door, games, record, title } from "../lib/games.mjs?v=24c1b947b2d9";
import { bun, cream, gold, ice, pink, plum } from "../lib/onebut-art.mjs?v=3d5486f1d20f";
import { mascot as ink } from "../lib/onebut-sea.mjs?v=432d9908907e";
import { mascot as bolt } from "../lib/onebut-space.mjs?v=6d8520faa613";
import { mascot as wisp } from "../lib/onebut-spooky.mjs?v=524b8b7d7f83";

const { abs, floor, max, min } = Math;
const SMALL = "MatrixChunky8", HEAD = 20; // The corner label's zone stays clear (SCREEN.md).
const wide = (text) => text.replace(/ /g, "  "); // The small face's space is one pixel: give words room.
const night = [38, 24, 52], band = [58, 38, 78], lilac = [170, 150, 200], mint = [150, 230, 190];
const faces = { meadow: bun, sea: ink, space: bolt, spooky: wisp }; // A set's mascot stands by its name.

let rows, tall, top, held, moved, plays, shared, mine, tops;

function boot({ gpuFrame, store }) {
  if (gpuFrame) { gpuFrame.paints = true; gpuFrame.probe(); } // Boxes and words: the GPU draws them.
  let y = 0, deep = 0;
  rows = games.map((game) => {
    const holds = !game.ends, h = faces[game.name] ? 30 : holds ? 24 : 22, d = depth(game);
    const row = { game, holds, y: y + (y && (holds || d < deep) ? 6 : 0), h, x: 4 + d * 8 }; // A gap before a set, and after one.
    y = row.y + h;
    deep = d;
    return row;
  });
  tall = y + 8;
  top = 0; held = null; plays = {}; shared = {}; mine = {}; tops = {};
  const read = (url) => fetch(url).then((r) => (r.ok ? r.json() : {})).catch(() => ({}));
  read("/api/piece-hit?top=500&recent=365").then((d) => (d.pieces || []).forEach((p) => (plays[p.piece] = p.hits)));
  read("/api/game-results").then((d) => (shared = d.games || {}));
  record(store).then((r) => (mine = r));
  for (const { name, ladder } of games)
    if (ladder === "nom-scores") read(`/api/nom-scores?game=${name}`).then((d) => (tops[name] = d.scores?.[0]));
}

const count = (n) => (n >= 10000 ? floor(n / 1000) + "k" : n >= 1000 ? (n / 1000).toFixed(1) + "k" : String(n));
const tally = (r) => `${r.won || 0}-${r.lost || 0}`;

// The small line under a game's name: what is known of how it has gone.
function story({ name, ends, judge, says }) {
  if (ends === "win") {
    const all = shared[name], best = all?.top?.[0];
    return [mine[name] && `you ${tally(mine[name])}`, all && `all ${tally(all)}`, best && `${best.handle} ${best.won}`]
      .filter(Boolean).join("  ") || "not played yet";
  }
  if (tops[name]) return `top ${tops[name].handle} ${tops[name].score}`;
  if (judge === "rax") return "judged in rax: /standings";
  return says || "";
}

function paint({ wipe, ink: pen, screen }) {
  const { width: W, height: H } = screen;
  wipe(night);
  top = max(min(0, H - HEAD - tall), min(0, top));
  const brush = (c, x, y, w = 1, h = 1) => pen(c).box(floor(x), floor(y), w, h);
  for (const row of rows) {
    const { game, holds, h } = row, y = HEAD + top + row.y;
    if (y + h < HEAD || y > H) continue;
    const face = faces[game.name], x = row.x + (face ? 24 : 0);
    if (holds) pen(band).box(row.x - 2, y, W - row.x - 2, h - 2);
    if (row === held) pen(255, 255, 255, 40).box(0, y, W, h - 2);
    if (face) face(brush, row.x + 10, y + h - 4, { look: "joy", halo: false, cast: false });
    const say = story(game), hits = game.at ? 0 : plays[game.name], ty = y + (h - (say ? 19 : 10) >> 1);
    pen(holds ? gold : cream).write(title(game), { x, y: ty });
    if (hits) {
      const text = wide(count(hits) + " plays");
      pen(ice).write(text, { x: W - 4 - text.length * 4, y: ty + 2 }, undefined, undefined, false, SMALL);
    }
    if (say) pen(game.ends === "win" && (mine[game.name] || shared[game.name]) ? mint : lilac)
      .write(wide(say).slice(0, floor((W - x - 4) / 4)), { x, y: ty + 11 }, undefined, undefined, false, SMALL);
  }
  // The head: the list passes under it, and the corner label stays readable.
  pen(night).box(0, 0, W, HEAD);
  const sum = wide(`${games.filter((g) => g.ends).length} games`);
  pen(pink).write(sum, { x: W - 4 - sum.length * 4, y: 8 }, undefined, undefined, false, SMALL);
  pen(plum).box(0, HEAD - 1, W, 1);
}

function act({ event: e, jump, screen }) {
  if (e.is("scroll")) return void (top -= e.y);
  if (e.is("touch")) {
    moved = 0;
    held = e.y < HEAD ? null : rows.find((row) => e.y - HEAD - top >= row.y && e.y - HEAD - top < row.y + row.h) || null;
  }
  if (e.is("draw")) {
    top += e.delta.y;
    if ((moved += abs(e.delta.y)) > 4) held = null; // A press that travels is a scroll.
  }
  if (e.is("lift")) {
    if (held) {
      door(at(held.game).split(" ")[0], "games"); // 📡 The play that follows came from this list.
      jump(at(held.game).replace(/ /g, "~"));
    }
    held = null;
  }
}

function meta() {
  return { title: "Games", desc: "Every AC game: plays, wins and losses, and who leads." };
}

export { boot, paint, act, meta };
