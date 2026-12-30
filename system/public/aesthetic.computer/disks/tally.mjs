// Tally, 26.12.28
// The report card of a judged merry run. "How'd you do?" is asked in the
// announcer's big letters, a note to a word. Then a heart rings in for each
// game of the lap: a step up the tune's chord for one won, a low note for
// one lost, and the count climbs under them. Once the count has landed the
// stage turns to who plays here: the set's players, the handles that have
// won the most in it, and a QR code to `games` for whoever is watching to
// join. It moves on by itself, or at a press. `tally:sea` hands on to that
// set of `1buts` once it has been read.

import { cue, down, leave, round, since, tick } from "../lib/onebut.mjs?v=945d0065b90a";
import { bun, candy, cream, dusk, frost, gold, heart, hills, hollow, land, pink, plum, rose, sky, stage, stars, white } from "../lib/onebut-art.mjs?v=1a32be989e43";
import { set, type } from "../lib/onebut-type.mjs?v=27888a5863ed";
import { board } from "../lib/games.mjs?v=711d54671fed";
import { ErrorCorrectLevel, qrcode as qr } from "../dep/@akamfoad/qr/qr.mjs";
import { beatMs, tunes } from "../lib/merry-tune.mjs?v=c6490bb1a206";
import * as sea from "../lib/onebut-sea.mjs?v=aee447b723c8";
import * as space from "../lib/onebut-space.mjs?v=6ba2e384224a";
import * as spooky from "../lib/onebut-spooky.mjs?v=ead945a5b7a6";
import * as spell from "../lib/spell-ink.mjs?v=8b2186532c45";
import * as tale from "../lib/onebut-tale.mjs?v=27899e3fa12c";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const places = { sea, space, spooky, spell, tale }; // The meadow's own is drawn here.
const asked = [["how'd", 0], [" you", 0.25], [" do?", 0.5]]; // The question: a word every half beat from beat 0.
const first = 1.5; // The beat the first heart rings in on.
let r, next, voice, gone, place;
let row, step, landing, good; // This lap's games, the beats between two hearts, the beat the count lands on, and whether it went well.
let turn; // The beat the stage turns from the hearts to the players.
let key, ladder; // The tune of the set, and the notes the hearts climb.
let who, me, code; // The set's board, the player's own handle, and the QR code's cells.
const SMALL = "MatrixChunky8", list = "https://aesthetic.computer/games";
const spaced = (text) => text.replace(/ /g, "  "); // The small face's space is one pixel wide.

function boot($) {
  const tune = $.system.merry?.tune, run = $.system.merry?.judged ? $.system.merry : null;
  r = round($, 18, { set: typeof tune === "string" ? tune : "meadow", call: "tally", hud: ["gold", "hotpink", "white"] });
  who = null;
  me = $.handle?.();
  code ||= qr(list, { errorCorrectLevel: ErrorCorrectLevel.L }).modules; // A clean screen needs little correction: fewer, larger cells.
  board(r.set).then((found) => (who = found)); // 🏆 Read while the hearts ring in.
  place = places[r.set];
  place?.enter?.($); // 👆 Its own hand, if it has one.
  voice = $.colon.find((word) => word === "jeffrey" || word === "prutti"); // The ad-lib voice the run asked for.
  next = $.colon.find((word) => word !== voice);
  gone = false;
  // This lap's games, or as many as one row holds.
  row = run ? run.outcomes.slice(-min(run.pipeline.length - 1, floor((stage($).W - 8) / 7))) : [];
  step = max(0.125, min(0.5, (r.beats - first - 2) / max(1, row.length))); // All of them in, with two beats left to read the count.
  landing = first + row.length * step + 0.5;
  good = 2 * row.filter((game) => game.won).length >= row.length;
  turn = min(landing + 1.5, r.beats - 6); // The players have six beats at the least.
  key = tunes[r.set] || tunes.meadow;
  const lower = (tone) => tone.replace(/\d/, (octave) => octave - 1);
  ladder = [...key.win.map(lower), ...key.win.slice(1)]; // The win chord from an octave under, and on up.
}

// On to the next set: this run is over, and the launcher starts another.
function hand({ system, jump }) {
  if (gone) return;
  gone = true;
  system.stopMerryPipeline?.({ reason: "next set", jumpAfter: false });
  jump(`1buts~${next}~on${voice ? "~" + voice : ""}`);
}

function paint($) {
  const run = $.system.merry?.judged ? $.system.merry : null;
  if (place?.tally) return place.tally($, { r, row, first, step, landing, good, turn, asked, who, me, code, next, run, sides }); // 🖋️ A set drawn in ink draws its own report card (lib/spell-ink.mjs).
  const st = stage($), { r: p, cx, floor: f, W, H, s, ink, screen } = st, b = r.beat;
  if (place) place.backdrop(st, b);
  else {
    sky(st, [96, 78, 196], [255, 168, 184]);
    stars(st, b, 10);
    hills(st, [150, 120, 214], 12);
    land(st, [214, 170, 236], [150, 112, 200], 0, false);
  }
  // Bunting, under the corner label and over the words.
  const line = max(6, whole(20 / s) + 1);
  for (let i = 0; i * 8 < W; i++) {
    const y = line + whole(sin((i * 8 / W) * PI) * 4);
    p([rose, gold, white, dusk][i % 4], i * 8 + 1, y, 5, 2);
    p([rose, gold, white, dusk][i % 4], i * 8 + 2, y + 2, 3, 2);
    p(plum, i * 8, y - 1, 8);
  }
  const shown = row.filter((game, i) => b >= first + i * step), wins = shown.filter((game) => game.won).length;
  const landed = !run || b >= landing, glad = landed && good; // The bunny waits for the count, as you do.
  const hop = f - whole(abs(sin(b * PI)) * (glad ? 4 : 0)), look = glad ? "joy" : "open";
  if (place) place.mascot(p, cx, hop, { look, arms: glad ? 1 : 0, wave: b });
  else bun(p, cx, hop, { look });
  const box = (c, bx, by, w, h) => ink(c).box(bx, by, w, h), mid = whole(screen.width / 2), wide = screen.width - 6 * s;
  // A heart for each game, in over the mascot's head, twice the size where the row has the room: each hops as it rings.
  const dot = row.length * 12 * s <= wide ? 2 * s : s, x = mid - whole((row.length * 6 - 1) * dot / 2), hy = (f - 26) * s - 5 * dot;
  const social = b >= turn; // 🏆 The hearts and the question make way for who plays here.
  if (!social) shown.forEach(({ won }, i) => {
    const fresh = b - first - i * step < 0.25, bob = landed && won && floor(b * 2) % row.length === i;
    const colors = won ? candy : hollow, y = hy - (fresh ? dot : bob ? s : 0);
    heart.forEach((bits, j) => [...bits].forEach((bit, k) => colors[bit] && box(colors[bit], x + (i * 6 + k) * dot, y + j * dot, dot, dot)));
  });
  // The question fills the sky between the bunting and the hearts.
  const top = (line + 10) * s, room = hy - 3 * s - top, q = set(asked, wide, room, 3 * s, s);
  if (!social) type(box, q, mid, top + max(0, (room - q.h) >> 1), { t: (b * beatMs) / 1000, edge: plum, plain: cream, lit: gold, sung: pink, rim: s });
  else sides($, st, mid, top);
  // The answer, under the floor: the count hops at each game won, and dances once it has landed well.
  const y = (f + 3) * s, under = (H - f - 8) * s, beat = b - floor(b) < 0.25;
  if (!run) {
    const fit = set("press for 1buts", wide, under, 2 * s, s);
    type(box, fit, mid, y, { edge: plum, plain: white, rim: s, lift: (w) => (beat && floor(b) % fit.words === w ? s : 0) });
  } else if (shown.length) {
    const fit = set([[String(wins)], [" w"], ["o"], ["n"]], wide, under, 3 * s, s);
    const rang = first + row.findLastIndex((game, i) => game.won && i < shown.length) * step; // The beat of the last heart won.
    const lift = (w, part) => (landed ? (good ? whole((fit.k * (1 + sin((b - landing) * 2 * PI - (w * 2 + part) * 0.9))) / 2) : 0)
      : wins && b - rang < 0.25 ? 2 * s : 0);
    type(box, fit, mid, y, { edge: plum, plain: !landed ? white : good ? gold : frost, rim: s, lift });
  }
  if (next) ink(255, 255, 255, 170).write(`next: ${next}`, { center: "x", y: screen.height - 12 });
}

// 🏆 Who plays this set, and the way in for a friend: the players' board and
// a QR code to the list of games. They stand in a column each side of the
// mascot, or side by side over its head, whichever gives the code larger cells.
function sides({ ink, screen }, { s, floor: f }, mid, top) {
  const edge = 2 * s, gap = 15 * s, cell = (w, h) => floor(min(w - 4, h - 15) / (code.length + 2));
  const beside = { w: mid - gap - edge, h: f * s - s - top, xs: [edge, mid + gap] };
  const over = { w: mid - edge - s, h: (f - 25) * s - top, xs: [edge, mid + s] };
  const { w, h, xs } = cell(over.w, over.h) > cell(beside.w, beside.h) ? over : beside, k = cell(w, h);
  if (k < 1) return; // No room: the tally is as it was.
  const say = (text, x, y, color, size = 1) => ink(color).write(spaced(text), { x, y, size }, undefined, undefined, false, SMALL);
  // The players: how many there are, then the handles with the most wins.
  if (who) {
    const lines = [[who.players ? `${who.players} player${who.players === 1 ? "" : "s"}` : "no players yet", gold]];
    who.top.forEach(({ handle, won }) => lines.push([handle, handle === me ? gold : cream, String(won)]));
    if (!me) lines.push(["log in to join", frost]);
    const size = max(1, min(3, floor((w - 8) / 72), floor((h - 6) / (9 * lines.length)))), fit = floor((w - 8) / (4 * size));
    ink(...plum, 200).box(xs[0], top, w, lines.length * 9 * size + 6);
    lines.slice(0, floor((h - 6) / (9 * size))).forEach(([text, color, wins], i) => {
      const y = top + 4 + i * 9 * size;
      say(text.slice(0, wins ? fit - wins.length - 1 : fit), xs[0] + 4, y, color, size);
      if (wins) say(wins, xs[0] + w - 4 - wins.length * 4 * size, y, gold, size); // The wins, down the right edge.
    });
  }
  // The QR code, dark on cream with a quiet rim, and where it leads.
  const side = (code.length + 2) * k, x = xs[1] + ((w - side) >> 1);
  ink(...plum, 200).box(x - 2, top, side + 4, side + 15);
  ink(cream).box(x, top + 2, side, side);
  code.forEach((cells, j) => cells.forEach((dark, i) => dark && ink(plum).box(x + (i + 1) * k, top + 2 + (j + 1) * k, k, k)));
  say("all games", x + max(0, (side - 40) >> 1), top + side + 5, cream);
}

function act($) {
  const { event: e, system, jump } = $;
  place?.point?.($);
  if (!down(e) || since(r) < 1) return;
  if (next) hand($);
  else if (system.merry?.judged) system.merry.report();
  else jump("1buts");
}

function sim($) {
  const { sound } = $, ring = { type: "harp", duration: 0.3, volume: 0.3 };
  const sigh = { type: "triangle", duration: 0.24, attack: 0.02, decay: 0.5, vibrato: 0.3, volume: 0.32 };
  tick(r);
  // 🎶 The question, sung by the harp: down a step, then up, as a question goes.
  [2, 1, 3].forEach((rung, i) => cue(r, sound, i * 0.5, { ...ring, tone: ladder[rung] }));
  // A heart at a time: one won is the next rung up, one lost a low note.
  let rung = 0;
  row.forEach((game, i) => cue(r, sound, first + i * step, game.won
    ? { ...ring, tone: ladder[min(rung++, ladder.length - 1)] }
    : { ...sigh, tone: key.lose[1][1], duration: 0.14, volume: 0.24 }));
  // The count lands as a result does in the tune: a run up, or a soft fall.
  // 🎙️ And the ad-lib voice calls it out.
  if (row.length && r.was < landing && r.beat >= landing) r.adlib(`${row.filter((game) => game.won).length} won`);
  if (row.length && good) key.win.forEach((tone, i) => cue(r, sound, landing + i * 0.125, { ...ring, tone, volume: 0.32 }));
  else if (row.length) key.lose.forEach(([tone, slide], i) => cue(r, sound, landing + i * 0.5, { ...sigh, tone, slide }));
  [ladder[2], ladder[4]].forEach((tone, i) => cue(r, sound, turn + i * 0.25, { ...ring, tone, volume: 0.22 })); // The stage turns.
  if (next && r.beat >= r.beats) hand($);
}

function meta() {
  return { title: "Report Card", desc: "How'd you do? A heart for each game of a judged merry run." };
}

export { boot, paint, act, sim, leave, meta };
