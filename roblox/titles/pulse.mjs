#!/usr/bin/env node
// Reads a title's frame rates from here: what players get, by what they play on.
//
//   node pulse.mjs <slug>          two tables: every device kind, then the owner's own last summaries
//   node pulse.mjs <slug> --json   the same, as read
//
// The room writes two kinds of line to its memory map (rax/src/server/Pulse.luau has the format):
//   pulse-roblox-<server>   a server's sums for each device kind, written once a minute, kept two days
//   pulse-owner             the owner's own last twenty summaries, written as each comes
// This only reads. A line is numbers and the room's own words: no player's name or id is in either.
// (`titles.mjs pulse` is another thing: the public count of players and visits.)
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { config, request } from '../../toolchain/robloxplorer/robloxplorer.mjs';

const here = import.meta.dirname;
export const KEYS = Object.freeze({ servers: 'pulse-roblox', owner: 'pulse-owner' });
const DEVICES = ['PlayStation', 'Xbox', 'computer', 'gamepad', 'phone'];
const ROOM = /^(dry|in|full|out|oil-in|oil-full|oil-out)\+z\d{1,3}\+h\d{1,3}\+(practice|flying-heads|obby|other)\+(first|third)$/;
const whole = word => (/^\d{1,10}$/.test(word ?? '') ? +word : null);
const tenth = word => (/^\d{1,4}\.\d$/.test(word ?? '') ? +word : null);
const full = record => Object.values(record).every(value => value !== null);

// A server's line → { version, since, at, devices: { PlayStation: { n, mean, low, lowest, frames, f33, f50, falls, rooms: [[room, count]] } } } or null.
export function readLine(text) {
  if (typeof text !== 'string' || text.length > 2000) return null;
  const [head, ...parts] = text.split(';').map(part => part.trim().split(/\s+/));
  const [kind, version, since, at] = [head[0], whole(head[1]), whole(head[2]), whole(head[3])];
  if (kind !== '1' || head.length !== 4 || version === null || since === null || at === null) return null;
  const devices = {};
  for (const w of parts) {
    const sums = { n: whole(w[1]), mean: tenth(w[2]), low: tenth(w[3]), lowest: tenth(w[4]), frames: whole(w[5]), f33: whole(w[6]), f50: whole(w[7]), falls: whole(w[8]) };
    if (!DEVICES.includes(w[0]) || devices[w[0]] || !full(sums) || !sums.n) continue;
    const rooms = [];
    for (let i = 9; i < Math.min(w.length, 15); i += 2) if (ROOM.test(w[i]) && whole(w[i + 1]) !== null) rooms.push([w[i], +w[i + 1]]);
    devices[w[0]] = { ...sums, rooms };
  }
  return { version, since, at, devices };
}

// The owner's line → [{ at, version, device, mean, low, worst, over33, over50, w, h, q, room }], oldest first, or null.
export function readOwner(text) {
  if (typeof text !== 'string' || text.length > 4000) return null;
  const [head, ...parts] = text.split(';').map(part => part.trim().split(/\s+/));
  if (head.length !== 1 || head[0] !== '1') return null;
  return parts.map(w => ({
    at: whole(w[0]), version: whole(w[1]), device: DEVICES.includes(w[2]) ? w[2] : null, mean: tenth(w[3]), low: tenth(w[4]), worst: tenth(w[5]),
    over33: whole(w[6]), over50: whole(w[7]), w: whole(w[8]), h: whole(w[9]), q: whole(w[10]), room: ROOM.test(w[11]) ? w[11] : null,
  })).filter((sample, i) => parts[i].length === 12 && full(sample));
}

// Several servers' lines as one: the means by how many summaries each had, the frames added.
export function merge(lines) {
  const devices = {};
  for (const line of lines) for (const [name, s] of Object.entries(line.devices)) {
    const d = devices[name] ||= { n: 0, mean: 0, low: 0, lowest: Infinity, frames: 0, f33: 0, f50: 0, falls: 0, rooms: {} };
    d.mean = (d.mean * d.n + s.mean * s.n) / (d.n + s.n);
    d.low = (d.low * d.n + s.low * s.n) / (d.n + s.n);
    d.n += s.n; d.lowest = Math.min(d.lowest, s.lowest);
    d.frames += s.frames; d.f33 += s.f33; d.f50 += s.f50; d.falls += s.falls;
    for (const [room, count] of s.rooms) d.rooms[room] = (d.rooms[room] || 0) + count;
  }
  return devices;
}

const percent = (part, all) => (all ? (100 * part / all).toFixed(1) + '%' : '-');
// "oil-in+z6+h0+practice+first" → "oil-in, 6+ zombies, first person". `least`: the counts are bands.
export function room(word, least = false) {
  const [tide, z, h, scheme, view] = word.split('+');
  const some = (count, name) => (+count.slice(1) ? `${count.slice(1)}${least ? '+' : ''} ${name}` : null);
  return [tide === 'dry' ? 'no wave' : 'wave ' + tide, some(z, 'zombies'), some(h, 'heads'), scheme === 'practice' ? null : scheme, view + ' person'].filter(Boolean).join(', ');
}
function table(rows) {
  const wide = rows[0].map((_, i) => Math.max(...rows.map(row => String(row[i]).length)));
  return rows.map(row => row.map((cell, i) => (i ? String(cell).padStart(wide[i]) : String(cell).padEnd(wide[i]))).join('  ').trimEnd()).join('\n');
}
const when = seconds => new Date(seconds * 1000).toLocaleString('en-US', { month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit', second: '2-digit' });

export function report({ lines, owner }) {
  const out = [], devices = merge(lines);
  if (!lines.length) out.push('No server has written a line in the last two days.');
  else {
    const newest = Math.max(...lines.map(line => line.at)), versions = [...new Set(lines.map(line => line.version))].sort((a, b) => a - b);
    out.push(`By device, from ${lines.length} server${lines.length > 1 ? 's' : ''} (version ${versions.join(', ')}; last written ${when(newest)}). A sample is about 30 s of one screen.`);
    out.push(table([['device', 'samples', 'mean fps', '1% low', 'worst second', 'over 33 ms', 'over 50 ms', 'fell'],
      ...Object.entries(devices).map(([name, d]) => [name, d.n, d.mean.toFixed(1), d.low.toFixed(1), d.lowest.toFixed(1), percent(d.f33, d.frames), percent(d.f50, d.frames), `${d.falls} of ${d.n}`])]));
    for (const [name, d] of Object.entries(devices)) {
      const rooms = Object.entries(d.rooms).sort((a, b) => b[1] - a[1]).slice(0, 3);
      if (rooms.length) out.push(`${name} fell most with: ` + rooms.map(([word, count]) => `${room(word, true)} (${count})`).join('; '));
    }
  }
  out.push('');
  if (!owner?.length) out.push("The owner's own summaries: none in the last two days.");
  else {
    out.push("The owner's own summaries, newest first:");
    out.push(table([['when', 'device', 'mean fps', '1% low', 'worst second', 'over 33 ms', 'over 50 ms', 'screen', 'quality', 'version', 'at the worst second'],
      ...[...owner].reverse().map(s => [when(s.at), s.device, s.mean.toFixed(1), s.low.toFixed(1), s.worst.toFixed(1), (s.over33 / 10).toFixed(1) + '%', (s.over50 / 10).toFixed(1) + '%', `${s.w}x${s.h}`, s.q || 'auto', s.version, room(s.room)])]));
  }
  return out.join('\n');
}

// Every item of the map that is one of ours. An empty map, or one not yet made, has none.
export async function read(slug, fetcher = fetch) {
  const { target } = JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8'));
  const { baked } = await import(pathToFileURL(resolve(here, slug, 'export.mjs')));
  const { key } = config(), { map } = baked();
  if (!target.universeId) throw new Error(`${slug} has no Roblox experience yet.`);
  if (!map) throw new Error(`${slug} has no wire: its export.mjs names no map.`);
  if (!key) throw new Error('Missing ROBLOX_API_KEY.');
  const items = [], base = `https://apis.roblox.com/cloud/v2/universes/${target.universeId}/memory-store/sorted-maps/${map}/items?maxPageSize=100`;
  for (let page = '', turns = 0; turns < 20; turns++) {
    let found;
    try { found = await request(base + (page ? `&pageToken=${encodeURIComponent(page)}` : ''), { headers: { 'x-api-key': key } }, fetcher); }
    catch (error) { if (/HTTP 404/.test(error.message)) break; throw error; }
    items.push(...(found.items || []));
    page = found.nextPageToken;
    if (!page) break;
  }
  return {
    lines: items.filter(item => item.id.startsWith(KEYS.servers + '-')).map(item => readLine(item.value)).filter(Boolean),
    owner: readOwner(items.find(item => item.id === KEYS.owner)?.value) || [],
  };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [slug, flag] = process.argv.slice(2);
  try {
    if (!slug) throw new Error('node pulse.mjs <slug> [--json]');
    const found = await read(slug);
    console.log(flag === '--json' ? JSON.stringify({ devices: merge(found.lines), servers: found.lines, owner: found.owner }, null, 2) : report(found));
  } catch (error) { console.error(error.message); process.exitCode = 1; }
}
