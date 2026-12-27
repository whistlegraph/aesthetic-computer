#!/usr/bin/env node
// Read rax's walk log.
//   node rax/walks-cli.mjs [hours=24]            who visited, how long, how far
//   node rax/walks-cli.mjs --path <visit>        one visit's motion, every tick, as JSON
//   node rax/walks-cli.mjs --json [--hours 24] [--visit <id>] [--points 600]
//     the same as JSON (the analytics MCP's rax_walks): visits in the window,
//     or one visit with its path thinned to at most `points` samples.
//   node rax/walks-cli.mjs --sources --hours 168   aggregate referrers, no visit records
//   node rax/walks-cli.mjs --summary [--hours 840] [--house handle,handle]
//     the log folded by week: walkers, their minutes, who came back, time
//     spent moving in a room with someone else, and the guest funnel.
// Reads RAX_STATE_DIR (default ~/.local/share/rax), where the server writes.
import { readdir, readFile } from 'node:fs/promises';
import { join } from 'node:path';
import { once } from 'node:events';
import { stateHome } from './env.mjs';
import { motionFrames, visitFrame, readWalks, walkAudience } from './walks.mjs';
import { walkSummary } from './walk-summary.mjs';
import { HZ } from './world.mjs';

const dir = join(stateHome(), 'walks');
const args = process.argv.slice(2);
const flag = (name) => (args.includes(name) ? args[args.indexOf(name) + 1] : undefined);
const sources = args.includes('--sources');
const fold = args.includes('--summary');
const json = sources || fold || args.includes('--json');
const want = sources ? null : flag('--path') || flag('--visit') || null;
const hours = want ? 35 * 24 : Number(json ? flag('--hours') : args[0]) || (fold ? 35 * 24 : 24);
const points = Math.max(2, Math.min(5000, Math.floor(Number(flag('--points'))) || 600));
const until = Date.now(), since = until - hours * 3600000;
const summaryOnly = sources || args.includes('--audience');
// Look back a day for the first observation of connections spanning the cutoff.
const first = new Date(since - (sources ? 86400000 : 0)).toISOString().slice(0, 10);
const names = (await readdir(dir).catch(() => [])).filter((n) => n.slice(0, 10) >= first).sort();
const lines = [];
for (const name of names) {
  if (!name.endsWith('.jsonl')) continue;
  for (const line of (await readFile(join(dir, name), 'utf8')).split('\n'))
    if (!want || line.includes(want)) lines.push(line);
}
const audience = want ? null : walkAudience(lines, since, until, { sources });
const index = new Map(summaryOnly ? [] : readWalks(lines).filter(v => !want || v.id === want).map(v => [v.id, v]));
const path = [];
let step = 1;
const files = [];
async function* frames() {
  for (const name of files) yield* motionFrames(await readFile(join(dir, name)), want);
}
if (index.size) {
  const target = index.get(want);
  const day = t => new Date(t).toISOString().slice(0, 10);
  const firstDay = target ? day(target.start) : first;
  const lastDay = target?.left ? day(target.end) : day(until);
  for (const name of names)
    if (name.endsWith('.motion') && name.slice(0, 10) >= firstDay && name.slice(0, 10) <= lastDay) files.push(name);
  // Count the requested visit from headers only. Preserve both endpoints
  // without retaining all its poses, even when the visit spans days.
  let total = 0;
  if (want && json) {
    for await (const frame of frames()) total += frame.count;
    step = Math.max(1, Math.ceil((total - 1) / (points - 1)));
  }
  const previous = new Map();
  for await (const frame of frames()) {
    const v = index.get(frame.id);
    if (!v) continue;
    if (fold) { // the stretches a body moved, joined where one frame runs into the next
      const to = frame.start + frame.count * 1000 / HZ, last = v.spans?.at(-1);
      if (last && frame.start - last[1] < 500) last[1] = Math.max(last[1], to);
      else (v.spans ||= []).push([frame.start, to]);
    }
    visitFrame(frame, p => {
      // A live log may have grown since the header pass.
      if (want && json && v.ticks >= total) return;
      const prev = previous.get(v);
      if (prev) v.distance += Math.hypot(p.x - prev.x, p.z - prev.z);
      previous.set(v, p);
      if (want && json && (v.ticks % step === 0 || v.ticks === total - 1)) path.push(p);
      v.ticks++;
      v.end = Math.max(v.end, p.t);
    });
  }
}
const audienceNote = 'Foreground Rax observations on lith. First control per connection, attributed at input time. Guest profiles can reconnect, share a browser, clear storage or sign in. Handles and profiles can overlap. Null means no coverage in this window.';
const visits = [...index.values()].filter((v) => v.end >= since);
const row = (v) => ({ visit: v.id, room: v.room, who: v.who, ...(v.drone && { drone: v.drone }), ...(v.surface && { surface: v.surface }), guest: v.guest, seated: v.seated,
  country: v.country ?? null, referrerHost: v.referrerHost ?? null,
  entered: new Date(v.start).toISOString(), seconds: Math.round((v.end - v.start) / 1000),
  distance: Math.round(v.distance * 10) / 10, ticks: v.ticks, ...(v.seam ? { seam: v.seam } : {}), stillIn: !v.left });
if (summaryOnly) {
  console.log(JSON.stringify({ since: new Date(since), until: new Date(until), ...audience, note: audienceNote }));
} else if (fold) {
  console.log(JSON.stringify(walkSummary(visits, { since, until, house: (flag('--house') || '').split(',').filter(Boolean) })));
} else if (want) {
  const v = visits.find((v) => v.id === want);
  if (!v) { console.error(`No visit ${want}`); process.exit(1); }
  if (!json) {
    // Stream --path with stdout backpressure. A long visit can have millions of ticks.
    process.stdout.write(JSON.stringify(v).slice(0, -1) + ',"path":[');
    let sent = 0;
    for await (const frame of frames()) {
      if (sent >= v.ticks) break;
      const chunk = [];
      visitFrame(frame, p => {
        if (sent < v.ticks) chunk.push((sent++ ? ',' : '') + JSON.stringify(p));
      });
      if (!process.stdout.write(chunk.join(''))) await once(process.stdout, 'drain');
    }
    console.log(']}');
  } else {
    console.log(JSON.stringify({ ...row(v), every: step, path: path
      .map((p) => [p.t, p.x, p.y, p.z, p.yaw]), columns: ['t', 'x', 'y', 'z', 'yaw'] }));
  }
} else if (json) {
  const people = new Map();
  for (const v of visits) if (v.who) people.set(v.who, (people.get(v.who) || 0) + 1);
  console.log(JSON.stringify({ hours, since: new Date(since).toISOString(), audience, audienceNote, visits: visits.map(row),
    people: [...people].map(([who, n]) => ({ who, visits: n })),
    note: 'A visit is one connection. A guest who takes a trial seat has a distance and a path like a handle; `seated` says whether a visit had a body. Kept 35 days; nothing before 2026-11-18.' }));
} else if (!visits.length) console.log(`No walks in the last ${hours} hours (${dir}).`);
else {
  const clock = (t) => new Date(t).toISOString().slice(5, 16).replace('T', ' ');
  for (const v of visits) {
    const secs = Math.round((v.end - v.start) / 1000);
    console.log([v.id, clock(v.start), (v.room || '?').padEnd(12), (v.who || 'unnamed').padEnd(24),
      `${secs}s`.padStart(6), v.seated ? `${v.distance.toFixed(1)}u`.padStart(8) : 'watched'.padStart(8),
      v.left ? '' : 'still in'].join('  '));
  }
}
