#!/usr/bin/env node
// Puts a title's listing art on Roblox: its icon and its one thumbnail.
//   node art.mjs <slug>     upload <slug>/art/icon.png and thumbnail.png if they changed, and set them
// The image ids are kept in <slug>/art/art.json with a hash of each file. Roblox reviews an image
// before players see it. (Open Cloud: "Manage experience icons and thumbnails".)
import { createHash } from 'node:crypto';
import { existsSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { config } from '../../toolchain/robloxplorer/robloxplorer.mjs';

const here = dirname(fileURLToPath(import.meta.url));
const slug = process.argv[2];
if (!slug) throw new Error('Usage: node art.mjs <slug>');
const { key } = config();
if (!key) throw new Error('Missing ROBLOX_API_KEY.');
const title = JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8')), { universeId, placeId } = title.target;
const kept = resolve(here, slug, 'art', 'art.json');
const ids = existsSync(kept) ? JSON.parse(readFileSync(kept, 'utf8')) : {};
const call = async (url, options = {}) => {
  const response = await fetch(url, { ...options, headers: { 'x-api-key': key, ...options.headers }, signal: AbortSignal.timeout(60000) });
  if (!response.ok) throw new Error(`Roblox HTTP ${response.status}: ${(await response.text()).slice(0, 300)}`);
  return response.json();
};
const owner = (await call(`https://apis.roblox.com/cloud/v2/universes/${universeId}`)).user?.split('/')[1];
if (!owner) throw new Error('The experience is not owned by a user.');

// → the image's asset id, uploaded only when the file is new
async function image(name) {
  const file = readFileSync(resolve(here, slug, 'art', `${name}.png`)), hash = createHash('sha256').update(file).digest('hex').slice(0, 16);
  if (ids[name]?.hash === hash) return ids[name].id;
  const form = new FormData();
  form.set('request', JSON.stringify({ assetType: 'Image', displayName: `${title.name} ${name}`, description: `${title.name}: its ${name}`,
    creationContext: { creator: { userId: owner }, assetPrivacy: 'OpenUse' } }));
  form.set('fileContent', new Blob([file], { type: 'image/png' }), `${name}.png`);
  let operation = await call('https://apis.roblox.com/assets/v1/assets', { method: 'POST', body: form });
  for (let tries = 0; !operation.done && tries < 30; tries++) {
    await new Promise(done => setTimeout(done, 2000));
    operation = await call(`https://apis.roblox.com/assets/v1/operations/${operation.operationId || operation.path.split('/').pop()}`);
  }
  const id = operation.response?.assetId;
  if (!id) throw new Error(`${name}: the upload did not finish.`);
  ids[name] = { id: String(id), hash, moderation: operation.response?.moderationResult?.moderationState };
  writeFileSync(kept, JSON.stringify(ids, null, 2) + '\n');
  return ids[name].id;
}

// The place takes each as a path to the image.
async function set(mask, body) {
  const form = new FormData();
  form.set('request', JSON.stringify({ assetId: String(placeId), ...body }));
  return call(`https://apis.roblox.com/assets/v1/assets/${placeId}?updateMask=${mask}`, { method: 'PATCH', body: form });
}

const icon = await image('icon'), thumbnail = await image('thumbnail');
await set('icon', { icon: `assets/${icon}` });
await set('previews', { previews: [{ asset: `assets/${thumbnail}`, altText: title.name }] });
console.log(JSON.stringify({ slug, icon, thumbnail, moderation: { icon: ids.icon.moderation, thumbnail: ids.thumbnail.moderation } }, null, 2));
