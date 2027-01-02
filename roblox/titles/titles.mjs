#!/usr/bin/env node
// 🏭 rax activity → standalone Roblox title, published by @whistlegraph.
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readdirSync, readFileSync, writeFileSync, copyFileSync } from 'node:fs';
import { relative, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { config, id, main as explorer, request } from '../../toolchain/robloxplorer/robloxplorer.mjs';
import { note, say } from './say.mjs';

const here = import.meta.dirname;
const BASEPLATE = 95206881, DEVICES = ['desktop', 'mobile', 'tablet', 'console', 'vr'];
export const slugs = () => readdirSync(here).filter(name => existsSync(resolve(here, name, 'title.json')));
const at = (slug, ...rest) => {
  if (!slugs().includes(slug)) throw new Error(`No title "${slug}". Titles: ${slugs().join(', ')}`);
  return resolve(here, slug, ...rest);
};
const read = slug => JSON.parse(readFileSync(at(slug, 'title.json'), 'utf8'));

// A JSON value as a Luau literal. Luau's escapes cover JSON's but for \uXXXX,
// which JSON.stringify writes only for control characters.
export function luau(value) {
  if (value === null || value === undefined) return 'nil';
  if (typeof value === 'string') return JSON.stringify(value).replace(/\\u([0-9a-f]{4})/gi, '\\u{$1}');
  if (typeof value !== 'object') return String(value);
  if (Array.isArray(value)) return `{${value.map(luau).join(',')}}`;
  return `{${Object.entries(value).map(([k, v]) => `[${JSON.stringify(k)}]=${luau(v)}`).join(',')}}`;
}

async function bake(slug) {
  const title = read(slug);
  const { baked } = await import(pathToFileURL(at(slug, 'export.mjs')));
  const data = baked();
  const write = (name, value) => writeFileSync(at(slug, `src/shared/${name}.luau`), `-- Written by titles.mjs bake. Do not edit.\nreturn ${luau(value)}\n`);
  write('Baked', data);
  write('Title', { slug, passes: title.passes, products: title.products });
  return { slug, questions: data.questions?.length };
}

const sources = dir => readdirSync(dir, { recursive: true }).filter(f => f.endsWith('.luau')).map(f => resolve(dir, f));

// The one file of one game that may ask something of the web, and the one address it may name, written
// whole and once (approved 2027-01-01, @jeffrey, for ghosts: rax/ghosts.mjs). Every other file of every
// game is held to the rule as it was. That file may say HttpService; any other address in it, or this
// one a second time, in code or in a comment, fails.
export const GHOSTS = Object.freeze({ file: 'rax/src/server/Ghosts.luau', address: '"https://rax.ac/ghosts"' });

// What Roblox search and moderation would trip on. → a list of problems.
// `code` is the game's source: one text, or { file: text } with each file named from this folder.
export function review(title, code = '') {
  const said = `${title.name}\n${title.description}`, low = said.toLowerCase(), wrong = [];
  const rule = (bad, why) => { if (bad) wrong.push(why); };
  rule([...title.name].length > 50, 'name is over 50 characters');
  rule([...title.description].length > 1000, 'description is over 1000 characters');
  for (const word of title.keywords) rule(!low.includes(word), `keyword "${word}" is in neither the name nor the description`);
  rule(!title.keywords.some(word => title.name.toLowerCase().includes(word)), 'the name carries no keyword');
  // Directing players off Roblox is against its Community Standards.
  rule(/https?:|www\.|\.(com|ac|org|computer)\b|qr code|discord/i.test(said), 'the listing points off Roblox');
  const { [GHOSTS.file]: ghosts = '', ...rest } = typeof code === 'string' ? { code } : code;
  rule(/https?:|www\.|rax\.ac|aesthetic\.computer|HttpService/i.test(Object.values(rest).join('\n')) ||
    /https?:|www\.|rax\.ac|aesthetic\.computer/i.test(ghosts.replace(GHOSTS.address, '')), 'the game points off Roblox');
  rule(/free robux/i.test(said), 'the listing promises Robux');
  return wrong;
}

async function check(slug) {
  await bake(slug);
  const files = [...sources(at(slug, 'src')), ...sources(resolve(here, 'kit')).filter(f => !/\/(tests|play)\//.test(f))];
  const problems = review(read(slug), Object.fromEntries(files.map(f => [relative(here, f), readFileSync(f, 'utf8')])));
  if (problems.length) throw new Error(problems.join('\n'));
  execFileSync('luau-compile', ['--null', ...files], { stdio: ['ignore', 'ignore', 'inherit'] });
  // A title with a parity.mjs is held to rax's own places by it: it throws on what has moved.
  const parity = existsSync(at(slug, 'parity.mjs')) ? (await import(pathToFileURL(at(slug, 'parity.mjs')))).parity() : undefined;
  const tests = execFileSync('luau', [at(slug, 'tests/logic.luau')], { encoding: 'utf8' }).trim();
  const ink = execFileSync('luau', [resolve(here, 'kit/tests/ink.luau')], { encoding: 'utf8' }).trim();
  execFileSync('luau', [resolve(here, 'kit/tests/keys.luau')]);
  // The real Store.luau, run between a stand-in data store and its checks.
  const [before, after] = readFileSync(resolve(here, 'kit/tests/store.luau'), 'utf8').split('--STORE--');
  mkdirSync(resolve(here, 'build'), { recursive: true });
  const joined = resolve(here, 'build/store-test.luau');
  writeFileSync(joined, before + readFileSync(resolve(here, 'kit/Store.luau'), 'utf8') + after);
  const saving = execFileSync('luau', [joined], { encoding: 'utf8' }).trim();
  return { slug, listing: 'ok', compiled: files.length, ...(parity && { parity }), tests, ink, saving };
}

async function build(slug) {
  const checked = await check(slug);
  mkdirSync(at(slug, 'build'), { recursive: true });
  const file = at(slug, 'build', `${slug}.rbxlx`);
  execFileSync('rojo', ['build', at(slug, 'default.project.json'), '-o', file], { stdio: ['ignore', 'ignore', 'inherit'] });
  return { ...checked, file };
}

function target(slug) {
  const { universeId, placeId } = read(slug).target;
  if (!universeId || !placeId) throw new Error(`${slug} has no Roblox experience yet. Create one in Creator Hub and put its ids in title.json.`);
  return { universe: id(universeId), place: id(placeId) };
}

// `words` say what this version changed, for the room's ticker. With none, the last commit of the title says it.
async function publish(slug, live, words) {
  const { universe, place } = target(slug), { file } = await build(slug);
  const result = await explorer(['publish', file, universe, place, ...(live ? ['--live'] : [])]);
  if (live) {
    const version = result.result.versionNumber;
    copyFileSync(file, at(slug, 'build', `v${version}.rbxlx`));
    writeFileSync(at(slug, 'build', `v${version}.json`), JSON.stringify({ at: new Date().toISOString(), ...result }, null, 2) + '\n');
    words ||= execFileSync('git', ['log', '-1', '--format=%s', '--', at(slug)], { encoding: 'utf8' }).trim();
    result.noted = await note(slug, version, words).then(() => words, () => null);
    // Running servers keep the old version. A title with a wire is told, and moves its players.
    result.told = await say(slug, `!version ${version}`).catch(() => null);
  }
  return result;
}

// The name, description and server size, sent from title.json.
async function list(slug) {
  const { universe, place } = target(slug), title = read(slug), { key } = config();
  const problems = review(title);
  if (problems.length) throw new Error(problems.join('\n'));
  if (!key) throw new Error('Missing ROBLOX_API_KEY.');
  const patch = (url, body) => request(url, { method: 'PATCH', headers: { 'x-api-key': key, 'Content-Type': 'application/json' }, body: JSON.stringify(body) });
  const listed = await patch(`https://apis.roblox.com/cloud/v2/universes/${universe}/places/${place}?updateMask=displayName,description,serverSize`,
    { displayName: title.name, description: title.description, serverSize: title.serverSize });
  // A title that names its devices is opened on those and closed on the rest. Consoles start closed.
  if (!title.devices) return listed;
  const on = Object.fromEntries(DEVICES.map(device => [`${device}Enabled`, title.devices.includes(device)]));
  await patch(`https://apis.roblox.com/cloud/v2/universes/${universe}?updateMask=${Object.keys(on).join(',')}`, on);
  return { ...listed, devices: title.devices };
}

// A new private experience from Roblox's bare baseplate. Its ids go into title.json.
async function create(slug, live) {
  const file = at(slug, 'title.json'), text = readFileSync(file, 'utf8'), blank = '"universeId": 0, "placeId": 0';
  if (!text.includes(blank)) throw new Error(`${slug} already has an experience, or its target is not written as ${blank}.`);
  if (!live) return { slug, live: false, plan: 'a new private experience, owned by the user the key belongs to' };
  const { key } = config();
  if (!key) throw new Error('Missing ROBLOX_API_KEY.');
  const made = await request('https://apis.roblox.com/universes/v1/universes/create', {
    method: 'POST', headers: { 'x-api-key': key, 'Content-Type': 'application/json' }, body: JSON.stringify({ templatePlaceId: BASEPLATE, isPublish: false }),
  });
  writeFileSync(file, text.replace(blank, `"universeId": ${id(made.universeId)}, "placeId": ${id(made.rootPlaceId)}`));
  return { slug, live: true, ...read(slug).target };
}

// Runs a title's tests/headless.luau on Roblox's own servers, in the place as it
// is published, and waits for what it returns. No player is there.
async function headless(slug) {
  const { universe, place } = target(slug), { key } = config();
  if (!key) throw new Error('Missing ROBLOX_API_KEY.');
  const headers = { 'x-api-key': key, 'Content-Type': 'application/json' }, home = `universes/${universe}/places/${place}`;
  let task = await request(`https://apis.roblox.com/cloud/v2/${home}/luau-execution-session-tasks`, {
    method: 'POST', headers, body: JSON.stringify({ script: readFileSync(at(slug, 'tests/headless.luau'), 'utf8') }),
  });
  // The key goes to this place's own tasks and nowhere a reply might point.
  if (!new RegExp(`^${home}/(versions/\\d+/)?luau-execution-sessions/[\\w-]+/tasks/[\\w-]+$`).test(task.path)) throw new Error('Unexpected task path.');
  for (let n = 0; n < 90 && !['COMPLETE', 'FAILED', 'CANCELLED'].includes(task.state); n++) {
    await new Promise(ok => setTimeout(ok, 2000));
    task = await request(`https://apis.roblox.com/cloud/v2/${task.path}`, { headers });
  }
  if (task.state !== 'COMPLETE') process.exitCode = 1;
  return { slug, state: task.state, returned: task.output?.results, error: task.error };
}

// Public numbers only: nothing here names a player.
async function pulse(slug) {
  const { universe } = target(slug);
  const { data: [game] } = await explorer(['game', universe]);
  return { slug, name: game.name, playing: game.playing, visits: game.visits, favorites: game.favoritedCount };
}

// Who already stands where we want to: the top of Roblox search for a phrase.
async function lane(...words) {
  const phrase = words.join(' ');
  if (!phrase) throw new Error('Usage: titles.mjs lane <search phrase>');
  const found = await request(`https://apis.roblox.com/search-api/omni-search?searchQuery=${encodeURIComponent(phrase)}&pageToken=&sessionId=${crypto.randomUUID()}&pageType=all`);
  return (found.searchResults || []).filter(g => g.contentGroupType === 'Game').flatMap(g => g.contents).slice(0, 10)
    .map(g => ({ name: g.name, playing: g.playerCount, up: g.totalUpVotes, down: g.totalDownVotes }));
}

const commands = { bake, check, build, list, pulse, lane, headless, create: (slug, flag) => create(slug, flag === '--live'), publish: (slug, flag, ...words) => publish(slug, flag === '--live', words.join(' ')) };
if (process.argv[1] && import.meta.url === pathToFileURL(resolve(process.argv[1])).href) {
  const [name, ...args] = process.argv.slice(2);
  try {
    if (!commands[name]) throw new Error(`Usage: titles.mjs ${Object.keys(commands).join('|')} <slug>\nTitles: ${slugs().join(', ')}`);
    console.log(JSON.stringify(await commands[name](...args), null, 2));
  } catch (error) { console.error(error.message); process.exitCode = 1; }
}
