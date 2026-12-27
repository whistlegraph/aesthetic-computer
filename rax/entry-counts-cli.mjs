#!/usr/bin/env node
// Read rax's labelled-link totals (entry-counts.mjs): how many pages opened
// from each ad take, how many of those touched a control, and how many jumped.
//   node rax/entry-counts-cli.mjs [--days 35]
// Totals only, as they were written. Nothing here can be joined to a walk.
import { readdir, readFile } from 'node:fs/promises';
import { join } from 'node:path';
import { stateHome } from './env.mjs';

const dir = join(stateHome(), 'entry-counts');
const at = process.argv.indexOf('--days');
const days = Math.max(1, Math.min(35, Math.floor(Number(at > 0 && process.argv[at + 1])) || 35));
const first = new Date(Date.now() - (days - 1) * 86400000).toISOString().slice(0, 10);
const steps = ['open', 'input', 'jump'];
const takes = new Map(), dates = new Map();
const add = (into, key, row, more) => {
  const sum = into.get(key) || into.set(key, { ...more, open: 0, input: 0, jump: 0 }).get(key);
  for (const step of steps) sum[step] += row[step] || 0;
};
for (const name of (await readdir(dir).catch(() => [])).sort()) {
  const date = name.slice(0, 10);
  if (!/^\d{4}-\d\d-\d\d\.jsonl$/.test(name) || date < first) continue;
  for (const line of (await readFile(join(dir, name), 'utf8')).split('\n')) {
    let row;
    try { row = JSON.parse(line); } catch { continue; }
    const { slot, take, profile } = row;
    add(takes, [slot, take, profile].join('/'), row, { slot, take, profile });
    add(dates, [date, slot, take].join('/'), row, { date, slot, take });
  }
}
console.log(JSON.stringify({ days, since: first, takes: [...takes.values()], byDay: [...dates.values()],
  note: 'A slot is one test (opening-N); a take is one of its two ads. open = a visible, focused page from that link; input = its first control; jump = its first takeoff. Each counts once a page. profile says whether the browser already held a game save (known), did not (fresh), or blocked the question (unknown). Browsers that ask not to be tracked are not counted, and a shared link counts like an ad click. Kept 35 UTC days.' }));
