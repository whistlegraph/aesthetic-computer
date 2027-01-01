// 🤝 The trampoline's longest runs, shared with the Roblox raX room
// (roblox/titles/rax), so each board shows the other's, under where they were
// set (2027-01-01, @jeffrey: the bounce and flip boards "cross-platform").
//
// Only counts cross, either way. Roblox's rules keep a player's name and id
// inside Roblox, and a handle from here is an outside name there, so a row
// from the other side is a number and nothing else: "roblox 38 25 19".
//
// Both ways go through the universe's memory-store sorted map "rax", the one
// say.mjs already speaks through (roblox/titles/say.mjs), with the same Open
// Cloud key. Nothing here listens to the web: this process asks Roblox, and
// only a Roblox server (or that key) can write what it reads.
//   tricks-roblox   written by the Roblox servers (src/server/Cross.luau), read here
//   tricks-web      written here, read by the Roblox servers
// A line is "bounce 41 30 22; flip 5 4": a game, then its longest runs.
// A memory-store item lives 45 days at most, so each side writes its line
// again while it runs. With no key this does nothing and shows no rows.
import { TRICK_GAMES, COUNT_MAX } from './trick-calls.mjs';

export const CROSS_ROWS = 3;
export const CROSS_KEYS = Object.freeze({ web: 'tricks-web', roblox: 'tricks-roblox' });
// The raX experience and its map (roblox/titles/rax/title.json, export.mjs).
const UNIVERSE = '10798286987', MAP = 'rax';
export const ITEMS = `https://apis.roblox.com/cloud/v2/universes/${UNIVERSE}/memory-store/sorted-maps/${MAP}/items/`; // (cross-weather.mjs writes through it too)
const TTL = '3888000s'; // (45 days: the longest Roblox keeps an item)
const AGAIN_MS = 12 * 60 * 60 * 1000; // (an unchanged line is written again this often, well inside the 45 days)

const fits = (game, n) => Number.isInteger(n) && n >= TRICK_GAMES[game].least && n <= COUNT_MAX;

// { bounce: [41, 30], flip: [5] } → "bounce 41 30; flip 5". Longest first, three a game.
export function crossLine(rows) {
  return Object.keys(TRICK_GAMES).map(game => {
    const counts = (Array.isArray(rows?.[game]) ? rows[game] : []).filter(n => fits(game, n))
      .sort((a, b) => b - a).slice(0, CROSS_ROWS);
    return counts.length ? game + ' ' + counts.join(' ') : '';
  }).filter(Boolean).join('; ');
}

// A line, read back. Anything that is not one of the games with whole counts in range is left out.
export function readCross(text) {
  const rows = Object.fromEntries(Object.keys(TRICK_GAMES).map(game => [game, []]));
  if (typeof text !== 'string' || text.length > 200) return rows;
  for (const part of text.split(';')) {
    const [game, ...counts] = part.trim().split(' ');
    if (!Object.hasOwn(TRICK_GAMES, game) || rows[game].length) continue;
    rows[game] = counts.map(n => (/^[1-9]\d{0,2}$/.test(n) ? +n : NaN)).filter(n => fits(game, n))
      .sort((a, b) => b - a).slice(0, CROSS_ROWS);
  }
  return rows;
}

// `leaders(game)` is this side's board: [[name, count], …] (scores.mjs trickLeaders).
// → { theirs(game), turn() }. `turn` reads Roblox's line and writes ours if it changed.
export function createCross({ key = process.env.ROBLOX_API_KEY, leaders = () => [], fetch = globalThis.fetch, now = Date.now } = {}) {
  let theirs = readCross(''), sent = null, sentAt = 0;
  const call = (id, options = {}) => fetch(ITEMS + id, { ...options,
    headers: { 'x-api-key': key, 'Content-Type': 'application/json' }, signal: AbortSignal.timeout(10000) });
  return {
    theirs: game => theirs[game] || [],
    async turn() {
      if (!key) return false;
      try {
        const r = await call(CROSS_KEYS.roblox);
        // Gone (404) is an empty board. Any other failure keeps the rows already read.
        if (r.ok) theirs = readCross((await r.json())?.value);
        else if (r.status === 404) theirs = readCross('');
      } catch {}
      const line = crossLine(Object.fromEntries(Object.keys(TRICK_GAMES).map(game => [game, leaders(game).map(row => row[1])])));
      if (!line || (line === sent && now() - sentAt < AGAIN_MS)) return true;
      try {
        const r = await call(CROSS_KEYS.web + '?allowMissing=true', { method: 'PATCH', body: JSON.stringify({ value: line, ttl: TTL }) });
        if (r.ok) { sent = line; sentAt = now(); }
      } catch {}
      return true;
    },
  };
}
