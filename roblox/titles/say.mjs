#!/usr/bin/env node
// Says a line in a title's running servers from here, and times the wire.
//
//   node say.mjs <slug> words…     say it, then wait for each server's answer
//   node say.mjs <slug>            who is there, by what they play on
//   node say.mjs rax "+block red 8 2 8; ramp ahead 24"   orders for the raX room (rax/src/shared/Build.luau)
//
// A line reaches only servers that are running: with nobody in the game, nobody hears it.
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { config, endpoints, request } from '../../toolchain/robloxplorer/robloxplorer.mjs';

const here = import.meta.dirname;
const wait = ms => new Promise(ok => setTimeout(ok, ms));

// The line as the room reads it: "<sent, in ms> <id> <words>". Wire.luau is the other end.
export const line = (words, sent = Date.now(), name = Math.random().toString(36).slice(2, 8)) => `${sent} ${name} ${words}`;
// A server's answer "<id> <late, in ms> <players> <built> <shown>" → { id, late, players, built, shown }.
export const heard = value => { const [name, late, players, built = 0, shown = 1] = String(value).split(' '); return { id: name, late: +late, players: +players, built: +built, shown: +shown === 1 }; };

async function wire(slug) {
  const { target } = JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8'));
  const { baked } = await import(pathToFileURL(resolve(here, slug, 'export.mjs')));
  const { key } = config(), { topic, map } = baked();
  if (!target.universeId) throw new Error(`${slug} has no Roblox experience yet.`);
  if (!topic || !map) throw new Error(`${slug} has no wire: its export.mjs names no topic and map.`);
  if (!key) throw new Error('Missing ROBLOX_API_KEY.');
  const call = (url, options = {}) => request(url, { ...options, headers: { 'x-api-key': key, 'Content-Type': 'application/json' } });
  // Every server keeps its own keys in the map: "heard-<server>" and "here-<server>".
  const answers = async kind => ((await call(`https://apis.roblox.com/cloud/v2/universes/${target.universeId}/memory-store/sorted-maps/${map}/items?maxPageSize=100`)).items || [])
    .filter(item => item.id.startsWith(`${kind}-`)).map(item => item.value);
  return { topic, universe: target.universeId, map, call, answers };
}

// What a version changed, left in the map for the servers that start after it:
// "<version> <when, in ms> <words>". It is kept 45 days.
export async function note(slug, version, words) {
  const { universe, map, call } = await wire(slug);
  const items = `https://apis.roblox.com/cloud/v2/universes/${universe}/memory-store/sorted-maps/${map}/items`;
  const body = JSON.stringify({ value: `${version} ${Date.now()} ${words}`, ttl: '3888000s' });
  return call(`${items}/update?allowMissing=true`, { method: 'PATCH', body }).catch(() => call(`${items}?id=update`, { method: 'POST', body }));
}

export async function say(slug, words, patience = 5000) {
  const { topic, universe, call, answers } = await wire(slug);
  const sent = Date.now(), message = line(words, sent), name = message.split(' ')[1];
  await call(endpoints.message.replace('{universeId}', universe), { method: 'POST', body: JSON.stringify({ topic, message }) });
  const taken = Date.now() - sent;
  // shownMs is by the server's clock against ours; seenHereMs is all ours, and includes the asking.
  while (Date.now() - sent < patience) {
    const servers = (await answers('heard')).map(heard).filter(answer => answer.id === name);
    if (servers.length) return { said: words, takenByRobloxMs: taken, servers: servers.map(({ late, players, built, shown }) => ({ shownMs: late, players, built, ...(shown ? {} : { note: 'Roblox could not check the words, so they were not shown.' }) })), seenHereMs: Date.now() - sent };
    await wait(150);
  }
  return { said: words, takenByRobloxMs: taken, servers: [], note: `No server answered in ${patience / 1000} s. Is anybody in the game?` };
}

export async function who(slug) {
  const { answers } = await wire(slug);
  return { slug, servers: (await answers('here')).map(value => value || 'nobody who has said what they play on') };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [slug, ...words] = process.argv.slice(2);
  try {
    if (!slug) throw new Error('node say.mjs <slug> [words…]');
    console.log(JSON.stringify(await (words.length ? say(slug, words.join(' ')) : who(slug)), null, 2));
  } catch (error) { console.error(error.message); process.exitCode = 1; }
}
