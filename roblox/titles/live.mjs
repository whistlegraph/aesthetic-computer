#!/usr/bin/env node
// Writes a title's sources into its live Roblox place, open in Studio here or on
// another Mac, and leaves it open to be played and then published by hand. Players see
// nothing until then.
//
//   node live.mjs <slug> [--on poorslice]
import { readFileSync, readdirSync, statSync } from 'node:fs';
import { basename, dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { studio } from './play.mjs';

const here = dirname(fileURLToPath(import.meta.url));
const kinds = { client: 'LocalScript', server: 'Script' };

// Every script the project file names, outermost first. → [{ at: [names], kind, file }]
export function scripts(slug) {
  const root = resolve(here, slug), out = [];
  const add = (path, at) => {
    if (statSync(path).isFile()) return out.push({ at, kind: 'ModuleScript', file: path });
    const files = readdirSync(path).filter(f => f.endsWith('.luau'));
    const own = files.find(f => f.startsWith('init.'));
    out.push({ at, kind: own ? kinds[own.split('.')[1]] || 'ModuleScript' : 'Folder', file: own && join(path, own) });
    for (const f of files) if (f !== own) out.push({ at: [...at, basename(f, '.luau')], kind: 'ModuleScript', file: join(path, f) });
  };
  const walk = (node, at) => {
    if (node.$path) add(resolve(root, node.$path), at);
    for (const [name, child] of Object.entries(node)) if (!name.startsWith('$')) walk(child, [...at, name]);
  };
  walk(JSON.parse(readFileSync(join(root, 'default.project.json'), 'utf8')).tree, []);
  return out;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const slug = process.argv[2], i = process.argv.indexOf('--on'), host = i < 0 ? null : process.argv[i + 1];
  const { target } = JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8'));
  const place = Number(target.placeId), universe = Number(target.universeId);
  if (!place) throw Error(`${slug} has no place yet.`);
  const s = await studio(host), wait = ms => new Promise(ok => setTimeout(ok, ms));
  const list = async () => JSON.parse((await s.call('list_roblox_studios')).text).studios;
  let one;
  for (let n = 0; n < 25 && !(one = (await list())[0]); n++) await wait(1000);
  if (!one) throw Error('No Studio is open.');
  if (one.placeId !== place) {
    if (one.mode && one.mode !== 'Unavailable') throw Error(`Studio is busy with ${one.name}.`);
    await s.call('open_place', { studio_id: one.id, place_id: place, universe_id: universe }, 120);
    for (let n = 0; n < 25 && !(one = (await list()).find(x => x.placeId === place)); n++) await wait(1000);
  }
  let written = 0;
  for (const { at, kind, file } of scripts(slug)) {
    const source = file ? readFileSync(file, 'utf8') : null;
    if (source?.includes(']====]')) throw Error(file);
    const { text } = await s.call('execute_luau', { studio_id: one.id, datamodel_type: 'Edit', timeout: 20, code: `
assert(game.PlaceId == ${place})
local at = ${JSON.stringify(at).replace('[', '{').replace(/\]$/, '}')}
local p = game:GetService(at[1])
for i = 2, #at - 1 do p = p:FindFirstChild(at[i]) end
local o = p:FindFirstChild(at[#at])
if not o then o = Instance.new("${kind}") o.Name = at[#at] o.Parent = p end
assert(o.ClassName == "${kind}", o:GetFullName() .. " is a " .. o.ClassName)
${source === null ? 'return "same"' : `local want = [====[\n${source}]====]
if o.Source == want then return "same" end
o.Source = want
assert(o.Source == want)
return "written"`}` });
    if (text.includes('written')) { written++; console.log(at.join('.')); }
  }
  console.log(`${written} written. ${slug} is open${host ? ` on ${host}` : ''}, not published.`);
  s.close();
  process.exit(0);
}
