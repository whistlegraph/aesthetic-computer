#!/usr/bin/env node
// Plays a built title in Roblox Studio, here or on another Mac over ssh, and brings
// back what it saw.
//
//   node play.mjs <slug> <script.luau> [--on poorslice] [--phone portrait|landscape] [--to dir] [--live]
//
// --live plays the place that live.mjs left open, and leaves it open.
//
// The script runs as the player. A line `-- shot` takes a picture there; each part
// between shots is a run of its own, so what they share goes in `shared`. A line `-- type`
// presses the keys of the number the part above it returned.
import { spawn, execFileSync } from 'node:child_process';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const wait = ms => new Promise(ok => setTimeout(ok, ms));
const MCP = '"$( [ -d ~/Applications/RobloxStudio.app ] && echo ~/Applications || echo /Applications )/RobloxStudio.app/Contents/MacOS/StudioMCP"';

// Studio's own MCP server, spoken to directly. → call(tool, args) → { text, images }
export async function studio(host) {
  const p = host ? spawn('ssh', ['-o', 'ConnectTimeout=8', host, MCP], { stdio: ['pipe', 'pipe', 'inherit'] })
    : spawn('sh', ['-c', `exec ${MCP}`], { stdio: ['pipe', 'pipe', 'ignore'] });
  const waiting = new Map();
  let id = 0;
  createInterface({ input: p.stdout }).on('line', line => { try { const m = JSON.parse(line); waiting.get(m.id)?.(m); } catch {} });
  const send = m => p.stdin.write(JSON.stringify({ jsonrpc: '2.0', ...m }) + '\n');
  const ask = (method, params, seconds) => new Promise((ok, no) => {
    const mine = ++id, late = setTimeout(() => no(Error(`${params.name || method}: no answer in ${seconds} s`)), seconds * 1000);
    waiting.set(mine, m => { clearTimeout(late); waiting.delete(mine); m.error ? no(Error(m.error.message)) : ok(m.result); });
    send({ id: mine, method, params });
  });
  await ask('initialize', { protocolVersion: '2024-11-05', capabilities: {}, clientInfo: { name: 'titles-play', version: '1' } }, 20);
  send({ method: 'notifications/initialized' });
  const call = async (name, args = {}, seconds = 60) => {
    const { content = [], isError } = await ask('tools/call', { name, arguments: args }, seconds);
    const text = content.filter(c => c.type === 'text').map(c => c.text).join('\n');
    if (isError) throw Error(`${name}: ${text}`);
    return { text, images: content.filter(c => c.type === 'image') };
  };
  return { call, close: () => p.kill() };
}
const list = async s => JSON.parse((await s.call('list_roblox_studios')).text).studios;

export async function play({ place, script, host, phone, to, live }) {
  const s = await studio(host);
  try {
    let one;
    for (let i = 0; i < 25 && !(one = (await list(s))[0]); i++) await wait(1000);
    if (!one) throw Error(`No Studio is open on ${host || 'this Mac'}.`);
    if (live && one.placeId !== live) throw Error('That place is not open: run live.mjs first.');
    if (!live && one.mode && one.mode !== 'Unavailable') throw Error(`Studio is busy with ${one.name}. Close it first.`);
    if (host && !live) execFileSync('scp', ['-q', place, `${host}:/tmp/titles-play.rbxlx`]);
    const on = { studio_id: one.id };
    if (!live) on.studio_id = JSON.parse((await s.call('open_place', { ...on, file_path: host ? '/tmp/titles-play.rbxlx' : place }, 90)).text).studio_id || one.id;
    const run = (datamodel_type, code, timeout = 60) => s.call('execute_luau', { ...on, datamodel_type, code, timeout }, timeout + 15);
    if (phone) await run('Edit', `local d = game:GetService("StudioDeviceSimulatorService") d:SetDeviceAsync("iphone_13") task.wait(0.4) d:SetOrientationAsync(Enum.ScreenOrientation.${phone === 'landscape' ? 'LandscapeRight' : 'Portrait'})`);
    await s.call('start_stop_play', { ...on, is_start: true }, 90);
    mkdirSync(to, { recursive: true });
    const parts = script.split(/^-- (?:shot|type).*$/m), marks = script.match(/^-- (?:shot|type)/gm) || [];
    for (const [i, part] of parts.entries()) {
      const said = part.trim() ? (await run('Client', part)).text : '';
      if (said) console.log(said);
      if (i === parts.length - 1) break;
      if (marks[i] === '-- type') {
        const names = ['Zero', 'One', 'Two', 'Three', 'Four', 'Five', 'Six', 'Seven', 'Eight', 'Nine'];
        const keys = (said.match(/\d+/)?.[0] || '').split('').flatMap(d => [{ action: 'keyPress', key_code: names[d] }, { action: 'wait', wait_time_ms: 120 }]);
        if (keys.length) await s.call('user_keyboard_input', { ...on, datamodel_type: 'Client', actions: keys });
        continue;
      }
      // The picture leaves out every AlwaysOnTop label, so the pads look bare in it; players see them.
      const { images } = await s.call('screen_capture', { ...on, datamodel_type: 'Client', capture_id: `ScreenCapture_${i + 1}` });
      const file = join(to, `shot-${i + 1}.${images[0]?.mimeType === 'image/png' ? 'png' : 'jpg'}`);
      if (images[0]) { writeFileSync(file, Buffer.from(images[0].data, 'base64')); console.log(file); }
    }
    console.log('console:', (await s.call('get_console_output', on)).text || 'nothing');
    await s.call('start_stop_play', { ...on, is_start: false }, 90);
    if (phone) await run('Edit', 'game:GetService("StudioDeviceSimulatorService"):StopSimulationAsync()');
    if (live) return;
    await s.call('save_place', on, 60);
    await s.call('close_place', on, 75);
  } finally { s.close(); }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [slug, file, ...rest] = process.argv.slice(2);
  const flag = name => { const i = rest.indexOf(`--${name}`); return i < 0 ? null : rest[i + 1]; };
  if (!slug || !file) { console.error('node play.mjs <slug> <script.luau> [--on host] [--phone portrait|landscape] [--to dir]'); process.exit(1); }
  const live = rest.includes('--live') && Number(JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8')).target.placeId);
  await play({ live, place: resolve(here, slug, 'build', `${slug}.rbxlx`), script: readFileSync(file, 'utf8'), host: flag('on'), phone: flag('phone'), to: resolve(flag('to') || join(here, slug, 'build', 'play')) });
  process.exit(0);
}
