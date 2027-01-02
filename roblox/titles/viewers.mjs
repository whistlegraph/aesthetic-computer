#!/usr/bin/env node
// Tells a title's servers where the stream is live and how many are watching, for the room's camera to
// draw under its sign (rax/src/shared/Live.luau is the other end).
//
//   node viewers.mjs rax "tiktok 12"
//   node viewers.mjs rax "tiktok 12 youtube 3 twitch ?"     ("?": live, its count not known)
//
// The line is kept 90 seconds, and the room takes one older than that for no line: say it again at least
// once a minute for as long as the stream is up, and stop when it ends. Nothing of a person is in it.
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { config, request } from '../../toolchain/robloxplorer/robloxplorer.mjs';

const here = import.meta.dirname;
export const KEY = 'live-web', FRESH = 90;
const SERVICES = ['tiktok', 'twitch', 'youtube', 'instagram'];

// "tiktok 12 youtube ?" → "tiktok 12 youtube ? at 1798850000", or null for words the room would refuse.
export function liveLine(words, now = Date.now()) {
  const tokens = String(words).trim().split(/\s+/), seen = new Set();
  if (!tokens[0] || tokens.length % 2) return null;
  for (let i = 0; i < tokens.length; i += 2) {
    const [name, count] = [tokens[i], tokens[i + 1]];
    if (!SERVICES.includes(name) || seen.has(name) || !/^(\?|\d{1,9})$/.test(count)) return null;
    seen.add(name);
  }
  return `${tokens.join(' ')} at ${Math.floor(now / 1000)}`;
}

export async function tell(slug, words) {
  const value = liveLine(words);
  if (!value) throw new Error('A line is a service and its count, or "?": tiktok 12 youtube 3 twitch ?');
  const { target } = JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8'));
  const { baked } = await import(pathToFileURL(resolve(here, slug, 'export.mjs')));
  const { key } = config(), { map } = baked();
  if (!target.universeId) throw new Error(`${slug} has no Roblox experience yet.`);
  if (!map) throw new Error(`${slug} has no wire: its export.mjs names no map.`);
  if (!key) throw new Error('Missing ROBLOX_API_KEY.');
  const call = (url, options = {}) => request(url, { ...options, headers: { 'x-api-key': key, 'Content-Type': 'application/json' } });
  const items = `https://apis.roblox.com/cloud/v2/universes/${target.universeId}/memory-store/sorted-maps/${map}/items`;
  const body = JSON.stringify({ value, ttl: `${FRESH}s` });
  await call(`${items}/${KEY}?allowMissing=true`, { method: 'PATCH', body }).catch(() => call(`${items}?id=${KEY}`, { method: 'POST', body }));
  return { slug, line: value, keptSeconds: FRESH };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [slug, ...words] = process.argv.slice(2);
  try {
    if (!slug || !words.length) throw new Error('node viewers.mjs <slug> "tiktok 12 youtube 3"');
    console.log(JSON.stringify(await tell(slug, words.join(' '))));
  } catch (error) { console.error(error.message); process.exitCode = 1; }
}
