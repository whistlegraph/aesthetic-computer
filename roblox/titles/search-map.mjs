#!/usr/bin/env node
// Maps Roblox's search around what the rax bowl can already do: what people type (Roblox
// suggests it), how many are playing what comes up, and who holds the words in their title.
//
//   node search-map.mjs [feature …] [--json file]
//
// Signed out, so games for 16+ are missing: check a winner by hand, signed in.
import { existsSync, readFileSync, writeFileSync } from 'node:fs';

// A feature of the bowl → the words somebody might type for it.
const features = {
  trampoline: ['trampoline', 'bounce', 'math trampoline', 'trampoline obby'],
  'trampoline flips': ['flip', 'backflip', 'trampoline flips'],
  'math sums': ['math', 'times table', 'multiplication', 'counting', 'number', 'addition', 'math quiz'],
  'song obby': ['song obby', 'music obby', 'sing', 'piano', 'melody'],
  'cliff dive': ['cliff dive', 'diving', 'cliff jump', 'high dive', 'belly flop'],
  skate: ['skate', 'skateboard', 'skate park', 'half pipe'],
  'bike and monowheel': ['bike', 'bmx', 'bike obby', 'unicycle'],
  'high bar': ['gymnastics', 'swing', 'monkey bars'],
  'cat to pet': ['pet a cat', 'cat', 'cat simulator', 'feed the cat'],
  'chalk and paint': ['chalk', 'draw', 'paint', 'spray paint', 'graffiti', 'finger paint'],
  'flower garden': ['flower', 'garden', 'grow a flower', 'maypole'],
  marbles: ['marble', 'marble run', 'marble race', 'roll a ball'],
  raxball: ['soccer', 'ball game', 'dodgeball', 'bowling'],
  snow: ['snowball', 'snowball fight', 'snowman', 'sled'],
  slides: ['slide', 'water slide', 'slip and slide', 'rope swing'],
  'wings and orbits': ['fly', 'wings', 'glide', 'jetpack', 'planet'],
  'rc cars': ['rc car', 'toy car', 'remote control car'],
  geyser: ['geyser', 'launch', 'rocket jump', 'spring obby'],
  'bells and notes': ['bell', 'rhythm', 'music maker', 'piano tiles', 'xylophone'],
  'head bop': ['stomp', 'jump on heads', 'bop'],
  'zombie waves': ['zombie waves', 'zombie wave survival'],
  balloons: ['balloon', 'balloon pop', 'balloon ride'],
  'poses and mimes': ['mime', 'emote', 'dance', 'copy the pose', 'pose'],
};
const wait = ms => new Promise(ok => setTimeout(ok, ms));
// Answers are kept as they come, so a run cut short goes on from where it was. Roblox
// answers 100 suggestions a minute and 4 searches a second: ask a little slower than that.
const kept = new URL('build/search-kept.json', import.meta.url), old = existsSync(kept) ? JSON.parse(readFileSync(kept)) : {};
const pace = { suggest: 650, search: 300 }, next = { suggest: 0, search: 0 };
async function get(url) {
  if (old[url]) return old[url];
  const lane = url.includes('autocomplete') ? 'suggest' : 'search';
  for (let n = 0; n < 6; n++) {
    const now = Date.now(), turn = Math.max(now, next[lane]);
    next[lane] = turn + pace[lane];
    await wait(turn - now);
    const r = await fetch(url).catch(() => null);
    if (r?.ok) return (old[url] = pick(await r.json()));
    next[lane] = Math.max(next[lane], Date.now() + 1000 * (Number(r?.headers.get('x-ratelimit-reset')) || 5));
  }
  save();
  throw Error(`No answer: ${url}`);
}
const pick = d => d.entries ? { entries: d.entries.map(e => ({ searchQuery: e.searchQuery })) }
  : { searchResults: d.searchResults.map(r => ({ contents: r.contents.map(({ universeId, isSponsored, name, playerCount }) => ({ universeId, isSponsored, name, playerCount })) })) };
const save = () => writeFileSync(kept, JSON.stringify(old));
const saving = setInterval(save, 5000);
async function each(list, many, work) {
  const left = [...list.entries()], out = [];
  await Promise.all(Array.from({ length: many }, async () => { for (let x; (x = left.shift());) out[x[0]] = await work(x[1]); }));
  return out;
}
const plain = s => ` ${s.toLowerCase().replace(/['’]/g, '').replace(/[^a-z0-9+]+/g, ' ').trim()} `;
// Words match by their start: "flip" is in "flips", and not in "eclipse".
const holds = (title, words) => words.every(w => plain(title).includes(` ${w.replace(/s$/, '')}`));
const suggest = async q => (await get(`https://apis.roblox.com/games-autocomplete/v1/get-suggestion/${encodeURIComponent(q)}`)).entries.map(e => e.searchQuery).filter(Boolean);
async function look(q) {
  const d = await get(`https://apis.roblox.com/search-api/omni-search?searchQuery=${encodeURIComponent(q)}&sessionId=map&pageType=all`);
  const games = d.searchResults.flatMap(r => r.contents).filter(c => c.universeId && !c.isSponsored);
  const words = plain(q).trim().split(' '), named = games.filter(g => holds(g.name, words)).sort((a, b) => b.playerCount - a.playerCount);
  return { q, results: games.reduce((n, g) => n + g.playerCount, 0), named: named.length, playing: named.reduce((n, g) => n + g.playerCount, 0), top: named[0] && { name: named[0].name, playing: named[0].playerCount } };
}

const args = process.argv.slice(2), at = args.indexOf('--json'), file = at < 0 ? null : args.splice(at, 2)[1];
const wanted = Object.entries(features).filter(([f]) => !args.length || args.some(a => f.includes(a)));
const seeds = wanted.flatMap(([feature, list]) => list.map(seed => ({ feature, seed })));
// What is really typed: suggestions that keep the seed's words, from the seed and a step on.
const typed = new Map();
await each(seeds.flatMap(s => ['', ' o', ' s'].map(more => ({ ...s, ask: s.seed + more }))), 5, async ({ feature, seed, ask }) => {
  for (const q of await suggest(ask)) if (holds(q, plain(seed).trim().split(' ')) && !typed.has(q)) typed.set(q, feature);
});
const rows = (await each([...typed], 3, async ([q, feature]) => ({ feature, ...await look(q) })));
clearInterval(saving); save();
if (file) writeFileSync(file, JSON.stringify({ at: new Date().toISOString(), rows }, null, 1));
console.log(`${seeds.length} seeds, ${rows.length} typed searches`);
for (const [feature] of wanted) {
  const mine = rows.filter(r => r.feature === feature);
  console.log(`\n${feature}: ${mine.length} typed`);
  for (const r of mine.sort((a, b) => a.playing - b.playing).slice(0, 7)) console.log(`  ${r.q} | named ${r.named}, playing ${r.playing} | results ${r.results} | ${r.top ? `${r.top.name} (${r.top.playing})` : '-'}`);
}
