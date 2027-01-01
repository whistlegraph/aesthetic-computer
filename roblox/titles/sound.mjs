#!/usr/bin/env node
// Uploads a title's rendered sounds to Roblox as audio, once each.
//   node sound.mjs <slug>     render <slug>/sounds.mjs and upload what has changed
// The ids are kept in <slug>/sounds.json, with a hash of each sound's samples, and
// the title bakes them in (its export.mjs). Roblox reviews each upload before it plays.
import { createHash } from 'node:crypto';
import { existsSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { config } from '../../toolchain/robloxplorer/robloxplorer.mjs';

const here = dirname(fileURLToPath(import.meta.url));
const slug = process.argv[2];
if (!slug) throw new Error('Usage: node sound.mjs <slug>');
const { key } = config();
if (!key) throw new Error('Missing ROBLOX_API_KEY.');
const { target } = JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8'));
const { sounds, wav } = await import(pathToFileURL(resolve(here, slug, 'sounds.mjs')));
const kept = resolve(here, slug, 'sounds.json');
const ids = existsSync(kept) ? JSON.parse(readFileSync(kept, 'utf8')) : {};
const call = async (url, options = {}) => {
  const response = await fetch(url, { ...options, headers: { 'x-api-key': key, ...options.headers }, signal: AbortSignal.timeout(60000) });
  if (!response.ok) throw new Error(`Roblox HTTP ${response.status}`);
  return response.json();
};
const owner = (await call(`https://apis.roblox.com/cloud/v2/universes/${target.universeId}`)).user?.split('/')[1];
if (!owner) throw new Error('The experience is not owned by a user.');

for (const [name, samples] of Object.entries(sounds())) {
  const file = wav(samples), hash = createHash('sha256').update(file).digest('hex').slice(0, 16);
  if (ids[name]?.hash === hash) { console.log(name, 'kept', ids[name].id); continue; }
  const form = new FormData();
  form.set('request', JSON.stringify({ assetType: 'Audio', displayName: `${slug} ${name}`, description: `${slug}: ${name}`, creationContext: { creator: { userId: owner } } }));
  form.set('fileContent', new Blob([file], { type: 'audio/wav' }), `${name}.wav`);
  let operation = await call('https://apis.roblox.com/assets/v1/assets', { method: 'POST', body: form });
  for (let tries = 0; !operation.done && tries < 30; tries++) {
    await new Promise(done => setTimeout(done, 2000));
    operation = await call(`https://apis.roblox.com/assets/v1/operations/${operation.operationId || operation.path.split('/').pop()}`);
  }
  const id = operation.response?.assetId;
  if (!id) throw new Error(`${name}: the upload did not finish.`);
  ids[name] = { id: String(id), hash };
  writeFileSync(kept, JSON.stringify(ids, null, 2) + '\n');
  console.log(name, 'uploaded', id);
}
