// 📋 Scores
// Everyone who has been in rax, with their kills and deaths, kept across rooms
// and restarts (2026-12-06, @jeffrey: "why doesnt scores show all users who
// have been in rax"). The wrist's scores were the bodies seated in one room,
// counted on their seats (match.mjs), so a person was gone from the list when
// they stood up and every count was gone when the process ended. Nothing else
// kept kills at all: deaths.mjs keeps a handle's deaths in the database, one
// at a time, and walks.mjs keeps who came for `keepDays` only.
//
// One file, <state>/scores.json, written whole and swapped in:
//   { v: 1, backfilled, aged, people: { <key>: { name, k, d, b, at, first, pad?, rails?, tricks? } }, pops: [<rejoinKey>], sunglasses: { <rejoinKey>: lens }, medallions: [<rejoinKey>], flowers: { <rejoinKey>: { fought, beaten } } }
// A key is a handle in lower case, or `~` and a guest's drone name (no handle
// holds a `~`). `name` is as shown: `@handle` or the drone's name. `at` is
// when they were last here. Someone who has only walked about has k 0 and d 0.
// `b` is their bops (heads landed on, and pool noodles landed: match.mjs) and
// `first` is when they were first here, as far back as anything kept says
// (2026-12-19, @jeffrey: "when zooming in on a user show how long they have
// been a raxer for / their total bop count").
import { mkdir, readFile, readdir, rename, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { rides, rideFor } from './pieces/rail-rules.mjs';
import { TRICK_GAMES, COUNT_MAX } from './trick-calls.mjs';
import { FLOWER_COUNT } from './flower-cast.mjs';
import { games, RULES } from './fair-play.mjs';
import { lensFor } from './sunglasses.mjs';

const savedRounds = 256;
const roundId = id => typeof id === 'string' && /^[a-f0-9]{8}-(?:[a-f0-9]{4}-){3}[a-f0-9]{12}$/.test(id);

const flowerNumber = n => Number.isInteger(n) && n >= 1 && n <= FLOWER_COUNT;
function flowerList(list, include = []) {
  const numbers = Array.isArray(list) ? list.filter(flowerNumber) : [];
  return [...new Set(numbers.concat(include))].sort((a,b)=>a-b);
}

const HANDLE = /^[a-z0-9._-]{1,64}$/i, GUEST = /^[a-z0-9-]{1,48}$/i;
// Who a room's member is here: `{ handle }`, or a guest by its drone's `name`.
const keyOf = (who) => (who?.handle && HANDLE.test(who.handle) ? who.handle.toLowerCase()
  : !who?.handle && who?.name && GUEST.test(who.name) ? '~' + who.name.toLowerCase() : null);

const teeName = tee => typeof tee === 'string' && /^[a-z]{1,12}$/.test(tee);
export class ScoreStore {
  constructor(directory, { now = Date.now, saveMs = 10000 } = {}) {
    this.directory = directory;
    this.now = now;
    this.people = Object.create(null);
    this.pops = new Set();
    this.sunglasses = new Map();
    this.tees = new Map(); // { own: [sku], on: sku or null }
    this.medallions = new Set();
    this.flowers = new Map();
    this.court = new Map();
    this.rounds = new Set();
    this.backfilled = 0;
    this.aged = 0; // when the history was last read for who came first
    this.revision = 0;
    this.saved = 0;
    this.queue = Promise.resolve();
    this.seats = new WeakMap(); // a match's seat → [kills, deaths] already counted from it
    this.looked = new WeakMap(); // a room → when its screens were last seen
    this.timer = directory ? setInterval(() => void this.save(), saveMs) : null;
    this.timer?.unref();
  }
  async load() {
    if (!this.directory) return;
    await mkdir(this.directory, { recursive: true, mode: 0o700 });
    try {
      const data = JSON.parse(await readFile(join(this.directory, 'scores.json'), 'utf8'));
      if (data.court?.rules === RULES) {
        if (Array.isArray(data.court.rounds))
          this.rounds = new Set(data.court.rounds.slice(-savedRounds).filter(roundId));
        for (const [id, row] of Object.entries(data.court.players || {})) {
          if (!/^[a-f0-9]{64}$/.test(id) || !HANDLE.test(row?.handle || '')) continue;
          const wins = {};
          for (const game of Object.keys(games)) {
            const n = row.wins?.[game];
            if (Number.isSafeInteger(n) && n > 0) wins[game] = n;
          }
          const lap=Number.isSafeInteger(row.lap) && row.lap>0 ? row.lap : null;
          this.court.set(id, {handle:row.handle, wins,...(lap && {lap})});
        }
      }
      if (Array.isArray(data?.pops)) for (const id of data.pops)
        if (typeof id === 'string' && /^[a-f0-9]{64}$/.test(id)) this.pops.add(id);
      for (const [id, lens] of Object.entries(data?.sunglasses || {}))
        if (/^[a-f0-9]{64}$/.test(id) && lensFor(lens)) this.sunglasses.set(id,lens);
      // Keep a tee that has since left the shop: it was paid for.
      for (const [id, row] of Object.entries(data?.tees || {})) {
        const own = Array.isArray(row?.own) ? [...new Set(row.own)].filter(teeName) : [];
        if (/^[a-f0-9]{64}$/.test(id) && own.length) this.tees.set(id, {own, on:own.includes(row.on) ? row.on : null});
      }
      if (Array.isArray(data?.medallions)) for (const id of data.medallions)
        if (typeof id === 'string' && /^[a-f0-9]{64}$/.test(id)) this.medallions.add(id);
      for (const [id, entry] of Object.entries(data?.flowers || {})) {
        if (!/^[a-f0-9]{64}$/.test(id)) continue;
        const beaten = flowerList(entry?.beaten);
        const fought = flowerList(entry?.fought, beaten);
        if (fought.length) this.flowers.set(id, {fought, beaten});
      }
      for (const [key, p] of Object.entries(data?.people || {})) {
        if (typeof p?.name !== 'string') continue;
        const saved=this.people[key] = { name: p.name, k: Math.max(0, p.k | 0), d: Math.max(0, p.d | 0), b: Math.max(0, p.b | 0), at: Number(p.at) || 0, first: Number(p.first) || 0, ...(Number.isInteger(p.pad) ? { pad: p.pad & 0xffffff } : {}) };
        if (p.rails && HANDLE.test(key)) for (const {slug} of rides) {
          const n=p.rails[slug];
          if (Number.isInteger(n) && n>0 && n<100000) (saved.rails ??= {})[slug]=n;
        }
        if (p.tricks && HANDLE.test(key)) for (const game of Object.keys(TRICK_GAMES)) {
          const n=p.tricks[game];
          if (Number.isInteger(n) && n>0 && n<=COUNT_MAX) (saved.tricks ??= {})[game]=n;
        }
      }
      this.backfilled = Number(data?.backfilled) || 0;
      this.aged = Number(data?.aged) || 0;
    } catch (e) {
      if (e.code !== 'ENOENT' && !(e instanceof SyntaxError)) throw e; // (a torn file starts again from the history)
    }
  }
  // Only the live server can settle a round. Keep a small retry window
  // with the totals in the same atomic write, including shared clears.
  recordWins({id, game, rules, start, end}, players) {
    if (!roundId(id) || this.rounds.has(id) || rules !== RULES || !Object.hasOwn(games, game) ||
        !Number.isSafeInteger(start) || !Number.isSafeInteger(end) || end < start ||
        !players.length || players.length > 2 || new Set(players.map(p => p.id)).size !== players.length ||
        players.some(p => !/^[a-f0-9]{64}$/.test(p.id) || !HANDLE.test(p.handle || ''))) return false;
    this.rounds.add(id);
    if (this.rounds.size > savedRounds) this.rounds.delete(this.rounds.values().next().value);
    for (const {id, handle} of players) {
      const wins = this.court.get(id)?.wins || {};
      wins[game] = (wins[game] || 0) + 1;
      this.court.set(id, {...this.court.get(id),handle, wins});
    }
    this.revision++;
    void this.save();
    return true;
  }
  recordLap(id,handle,ticks) {
    if (!/^[a-f0-9]{64}$/.test(id) || !HANDLE.test(handle || '') || !Number.isSafeInteger(ticks) || ticks<=0) return false;
    const player=this.court.get(id) || {wins:{}};
    if (player.lap && player.lap<=ticks) return false;
    this.court.set(id,{...player,handle,lap:ticks});
    this.revision++;
    void this.save();
    return true;
  }
  fastest(limit=3) {
    return [...this.court.values()].filter(p=>p.lap)
      .map(p=>['@'+p.handle,p.lap]).sort((a,b)=>a[1]-b[1] || a[0].localeCompare(b[0])).slice(0,limit);
  }
  standings(game, limit = 5) {
    if (!Object.hasOwn(games, game)) return [];
    return [...this.court.values()].filter(p => p.wins[game])
      .map(p => ['@' + p.handle, p.wins[game]])
      .sort((a,b) => b[1] - a[1] || a[0].localeCompare(b[0])).slice(0, limit);
  }
  // Ownership follows the verified identity, separate from public score names.
  keepPop(id) {
    if (!id || this.pops.has(id)) return;
    this.pops.add(id);
    this.revision++;
    void this.save();
  }
  keepSunglasses(id, lens) {
    if (typeof id !== 'string' || !/^[a-f0-9]{64}$/.test(id) || !lensFor(lens) ||
        this.sunglasses.get(id) === lens) return false;
    const purchase = !this.sunglasses.has(id);
    if (purchase && lens === 'off') return false;
    this.sunglasses.set(id,lens);
    this.revision++;
    // Write the purchase immediately. Subsequent lens changes can share
    // the usual periodic save and shutdown flush.
    if (purchase) void this.save();
    return true;
  }
  keepTee(id, tee) {
    if (typeof id !== 'string' || !/^[a-f0-9]{64}$/.test(id) || !teeName(tee)) return false;
    const own = this.tees.get(id)?.own || [];
    if (own.includes(tee)) return false;
    this.tees.set(id, {own:[...own, tee], on:tee});
    this.revision++;
    void this.save();
    return true;
  }
  wearTee(id, tee) {
    const row = this.tees.get(id), on = tee === 'off' ? null : tee;
    if (!row || row.on === on || (on && !row.own.includes(on))) return false;
    row.on = on;
    this.revision++;
    return true;
  }
  keepMedallion(id) {
    if (typeof id !== 'string' || !/^[a-f0-9]{64}$/.test(id) || this.medallions.has(id)) return false;
    this.medallions.add(id);
    this.revision++;
    void this.save();
    return true;
  }
  recordFlower(id, number, won = false) {
    if (!/^[a-f0-9]{64}$/.test(id) || !flowerNumber(number)) return false;
    const {fought, beaten} = this.flowers.get(id) || {fought:[], beaten:[]};
    if ((won ? beaten : fought).includes(number)) return false;
    this.flowers.set(id, {
      fought: fought.includes(number) ? fought : flowerList([...fought, number]),
      beaten: won ? flowerList([...beaten, number]) : beaten,
    });
    this.revision++;
    void this.save();
    return true;
  }
  person(who) {
    const key = keyOf(who);
    if (!key) return null;
    const name = who.handle ? '@' + who.handle : who.name;
    return (this.people[key] ||= (this.revision++, { name, k: 0, d: 0, b: 0, at: 0, first: 0 }));
  }
  // They are here, or were at `at`. A minute is fine enough for "most recent".
  seen(who, at = this.now()) {
    const p = this.person(who);
    if (p && at > 1 && (!p.first || at < p.first)) { p.first = at; this.revision++; } // (1: a place kept with no date)
    if (p && (!p.at || at - p.at >= 60000)) { p.at = at; this.revision++; }
    return p;
  }
  count(who, kills = 0, deaths = 0, at = this.now(), bops = 0) {
    const p = this.person(who);
    if (!p || !(kills > 0 || deaths > 0 || bops > 0)) return p;
    p.k += Math.max(0, kills); p.d += Math.max(0, deaths); p.b += Math.max(0, bops); p.at = Math.max(p.at, at);
    this.revision++;
    return p;
  }
  // 🎨 A handle's pad colour (pad-colour.mjs; 2026-12-06, @jeffrey: "pad colors cant be a web thing?"): the colour is the player's, kept with them, so whichever pad they pick up on whichever machine is theirs. A browser cannot tell two pads of one model apart; it can tell who signed in.
  padOf(handle) { const p = HANDLE.test(handle || '') ? this.people[handle.toLowerCase()] : null; return Number.isInteger(p?.pad) ? p.pad : null; }
  setPad(handle, colour) {
    const p = this.person({ handle });
    if (!p) return null;
    if (Number.isInteger(colour) && colour >= 0 && colour <= 0xffffff) p.pad = colour; else delete p.pad;
    this.revision++;
    return p.pad ?? null;
  }
  // The database's own count of a handle's deaths (deaths.mjs): never fewer than that here.
  deathsKnown(handle, total) {
    const p = this.person({ handle });
    if (p && total > p.d) { p.d = total; this.revision++; }
  }
  // A single best per case-insensitive handle per cartridge. Keep it apart
  // from the wrist's kills and deaths, but use the same atomic save.
  recordRide(handle,slug,points) {
    if (!handle || !HANDLE.test(handle) || !rideFor(slug) ||
        !Number.isInteger(points) || points<=0 || points>=100000) return false;
    const rails=this.person({handle}).rails ??= {};
    if (points <= (rails[slug] || 0)) return false;
    rails[slug]=points;
    this.revision++;
    void this.save();
    return true;
  }
  rideLeaders(slug) {
    if (!rideFor(slug)) return [];
    return Object.values(this.people).filter(p=>p.rails?.[slug])
      .map(p=>[p.name,p.rails[slug]])
      .sort(([a,x],[b,y])=>y-x || a.localeCompare(b)).slice(0,3);
  }
  // 🤸 A finished run of bounces or flips (trick-calls.mjs): a handle's longest
  // of each, ranked against everyone's. → { rank, best, record }: where their
  // longest now stands, whether this run beat their own, and whether it beat
  // everyone's. null for a guest or a run too short.
  recordTrick(handle,game,count) {
    const rules=TRICK_GAMES[game];
    if (!handle || !HANDLE.test(handle) || !rules ||
        !Number.isInteger(count) || count<rules.least || count>COUNT_MAX) return null;
    const person=this.person({handle}), tricks=person.tricks ??= {};
    const best=count > (tricks[game] || 0);
    if (best) {
      tricks[game]=count;
      this.revision++;
      void this.save();
    }
    // A tie shares a place, and matching the longest run is not a record.
    let rank=1, alone=true;
    for (const p of Object.values(this.people)) {
      if (p===person) continue;
      const theirs=p.tricks?.[game] || 0;
      if (theirs > tricks[game]) rank++;
      if (theirs >= count) alone=false;
    }
    return {rank,best,record:best && alone};
  }
  trickLeaders(game,limit=3) {
    if (!TRICK_GAMES[game]) return [];
    return Object.values(this.people).filter(p=>p.tricks?.[game])
      .map(p=>[p.name,p.tricks[game]])
      .sort(([a,x],[b,y])=>y-x || a.localeCompare(b)).slice(0,limit);
  }
  // Once a tick for a room: what each seat has gained since it was last read is its member's.
  // A seat is a new object each time someone sits (match.mjs join), so a count is never taken twice.
  // Once a second, everyone with a screen on the room is seen, seated or looking on from a drone.
  baseline(room) {
    for (const s of room.match.seats) if (s)
      this.seats.set(s, [s.kills || 0, s.deaths || 0, s.earnedBops || 0]);
  }
  tally(room, at = this.now()) {
    if (room.match.competitive) return;
    for (const [seat, s] of room.match.seats.entries()) {
      const who = s && room.members?.[seat];
      if (!who) continue;
      const was = this.seats.get(s) || s.restoredCounts, k = s.kills || 0, d = s.deaths || 0, b = s.earnedBops || 0;
      if (was && was[0] === k && was[1] === d && was[2] === b) continue;
      this.seats.set(s, [k, d, b]);
      this.count(who, k - (was?.[0] || 0), d - (was?.[1] || 0), at, b - (was?.[2] || 0));
      this.seen(who, at);
    }
    if (at - (this.looked.get(room) || 0) < 1000) return;
    this.looked.set(room, at);
    for (const m of room.sessions?.values() || []) if (m.ready) this.seen({ handle: m.handle, name: m.droneName }, at);
  }
  // 🔎 One body, for the lens closed on it: [seat, first here, bops, kills, deaths]. (First here is no later than last here: someone kept before firsts were has only that.)
  statsOf(who, seat) {
    const p = this.person(who);
    return p ? [seat, p.first || p.at || 0, p.b, p.k, p.d] : null;
  }
  // Everyone, for the wire: [name, kills, deaths, last here], most kills first, then whoever was here last.
  rows(limit = 2000) {
    return Object.values(this.people).sort((a, b) => b.k - a.k || b.at - a.at || (a.name < b.name ? -1 : 1))
      .slice(0, limit).map((p) => [p.name, p.k, p.d, p.at]);
  }
  // 🕰️ Who came before this was kept, once: every handle the geography holds
  // (a home, or where its avatar rests) and everyone the walks still index.
  async backfill({ geography = null, walks = null } = {}) {
    if (this.backfilled && this.aged) return 0; // (read once more after firsts were kept, for the earliest day each was here)
    const before = Object.keys(this.people).length;
    for (const [handle, h] of Object.entries(geography?.homes || {})) this.seen({ handle }, Number(h?.at) || 1);
    for (const [handle, r] of Object.entries(geography?.rests || {})) this.seen({ handle }, Number(r?.at) || 1);
    const days = walks ? (await readdir(walks).catch(() => [])).filter((n) => /^\d{4}-\d\d-\d\d\.jsonl$/.test(n)).sort() : [];
    for (const name of days) {
      const text = await readFile(join(walks, name), 'utf8').catch(() => '');
      for (const line of text.split('\n')) {
        if (!line.includes('"who"')) continue;
        let row;
        try { row = JSON.parse(line); } catch { continue; }
        if (row?.e === 'who' && (row.handle || row.drone)) this.seen(row.handle ? { handle: row.handle } : { name: row.drone }, Number(row.t) || 1);
      }
    }
    this.backfilled ||= this.now();
    this.aged = this.now();
    this.revision++;
    await this.save();
    return Object.keys(this.people).length - before;
  }
  save() {
    if (!this.directory || this.saved === this.revision) return this.queue;
    this.queue = this.queue.then(async () => {
      if (this.saved === this.revision) return;
      const revision = this.revision, path = join(this.directory, 'scores.json');
      await writeFile(path + '.tmp', JSON.stringify({
        v: 1, backfilled: this.backfilled, aged: this.aged, people: this.people,
        pops: [...this.pops], sunglasses: Object.fromEntries(this.sunglasses),
        tees: Object.fromEntries(this.tees),
        medallions: [...this.medallions], flowers: Object.fromEntries(this.flowers),
        court: { rules:RULES, players:Object.fromEntries(this.court), rounds:[...this.rounds] },
      }), { mode: 0o600 });
      await rename(path + '.tmp', path);
      this.saved = revision;
    }).catch(() => {}); // A full disk loses a count, never the room.
    return this.queue;
  }
  async close() {
    clearInterval(this.timer);
    await this.save();
  }
}
