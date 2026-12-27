import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, readFile, readdir, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { entryCounts } from '../entry-counts.mjs';
import { openingAudience } from '../entry-client.mjs';
import { startRaxAudience } from '../../system/public/aesthetic.computer/lib/rax-audience.mjs';

const address = 'https://rax.ac/?utm_campaign=opening-1&utm_source=meta&utm_medium=paid_social&utm_content=first&fbclid=NEVER';
function page(addr = address, overrides = {}) {
  const events = {}, sent = [];
  const win = { location:new URL(addr), localStorage:{}, navigator:{userAgent:'Mozilla'},
    document:{visibilityState:'visible', hasFocus:()=>true}, performance:{now:()=>100},
    addEventListener:(type, cb) => events[type]=cb, ...overrides };
  win.top = win.parent = win;
  let socket = {};
  const frame = openingAudience(win,startRaxAudience,{open:()=>true,socket:()=>socket,send:event=>{sent.push(event);return true;}});
  return { frame, win, click:()=>events.pointerdown({isTrusted:true}), reconnect:()=>socket={},
    data:()=>sent.filter(e=>e.type==='entry-milestone') };
}
test('qualified opening, input and first jump count once per document',()=>{
  const p = page();
  p.frame([]); p.frame.jump(); p.click(); p.click();
  p.win.navigator.globalPrivacyControl=true; p.frame.jump();
  assert.deepEqual(p.data().map(m=>m.step),['open','input']);
  p.win.navigator.globalPrivacyControl=false; p.frame.jump(); p.frame.jump();
  p.reconnect(); p.frame([]); p.click(); p.frame.jump();
  assert.deepEqual(p.data(),['open','input','jump'].map(step=>({
    type:'entry-milestone',version:1,slot:1,take:'first',profile:'fresh',step})));
});
test('existing game state is only a boolean, even on immediate input',()=>{
  const p=page(address.replace('=first','=control'),{localStorage:{'rax-owner':'SECRET'}});
  p.click(); p.frame.jump();
  assert.equal(p.data().length,3);
  assert.equal(p.data()[0].profile,'known');
  assert.equal(p.data()[0].take,'control');
  assert.doesNotMatch(JSON.stringify(p.data()),/SECRET|NEVER/);
  const locked=page(address,{localStorage:null}); locked.click();
  assert.equal(locked.data()[0].profile,'unknown');
});
test('no campaign events for other sources, arbitrary labels, automation or opt-outs',()=>{
  for (const [url,opts] of [[address+'&utm_content=control'],[address.replace('opening-1','opening-0')],
      [address.replace('=first','=untrusted')],[address.replace('=meta','=other')],['https://rax.ac/'],
      [address.replace('rax.ac','example.org')],[address+'&film=1'],[address,{acAutomation:true}],
      [address,{navigator:{doNotTrack:'1'}}],[address,{navigator:{globalPrivacyControl:true}}],
      [address,{acVisitTrackingDisabled:true}]]) {
    const p=page(url,opts);p.frame([]);p.click();p.frame.jump?.();
    assert.deepEqual(p.data(),[]);
  }
});
test('server stores only daily totals and rejects duplicates, label switches and skipped steps',async t=>{
  const directory=await mkdtemp(join(tmpdir(),'rax-opening-'));
  let now=Date.parse('2026-12-01T23:59:00Z');
  const stats=entryCounts({directory,now:()=>now});
  t.after(async()=>{await stats.close();await rm(directory,{recursive:true,force:true});});
  for(let i=0;i<6;i++){
    const conn={token:'SECRET'};
    const count=(step,more={})=>stats.observe(conn,{slot:1,take:'control',profile:'fresh',step,handle:'SECRET',...more});
    count('open',{take:'other'});count('open',{slot:0});count('jump');count('open');count('open');
    count('input',{take:'first'});count('input',{slot:2});count('input');count('jump');count('jump');
  }
  await stats.flush();
  const record=await readFile(join(directory,'2026-12-01.jsonl'),'utf8');
  assert.deepEqual(JSON.parse(record),{slot:1,take:'control',profile:'fresh',open:6,input:6,jump:6});
  now+=35*86400000;await stats.flush();
  assert.deepEqual(await readdir(directory),[]);
});
test('the reader sums the daily totals by take and by day, and nothing older than asked', async t => {
  const { execFileSync } = await import('node:child_process');
  const { mkdir, writeFile } = await import('node:fs/promises');
  const { fileURLToPath } = await import('node:url');
  const root = await mkdtemp(join(tmpdir(), 'rax-opening-read-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  await mkdir(join(root, 'entry-counts'));
  const day = back => new Date(Date.now() - back * 86400000).toISOString().slice(0, 10);
  const row = (take, open, input, jump) => JSON.stringify({ slot: 2, take, profile: 'fresh', open, input, jump });
  await writeFile(join(root, 'entry-counts', day(0) + '.jsonl'), [row('control', 3, 2, 1), row('control', 1, 0, 0), 'torn'].join('\n'));
  await writeFile(join(root, 'entry-counts', day(1) + '.jsonl'), row('first', 5, 1, 0) + '\n');
  await writeFile(join(root, 'entry-counts', day(9) + '.jsonl'), row('first', 99, 99, 99) + '\n');
  const read = JSON.parse(execFileSync(process.execPath,
    [fileURLToPath(new URL('../entry-counts-cli.mjs', import.meta.url)), '--days', '7'],
    { env: { ...process.env, RAX_STATE_DIR: root } }));
  assert.deepEqual(read.takes, [
    { slot: 2, take: 'first', profile: 'fresh', open: 5, input: 1, jump: 0 },
    { slot: 2, take: 'control', profile: 'fresh', open: 4, input: 2, jump: 1 },
  ]);
  assert.deepEqual(read.byDay.map(d => [d.date, d.take, d.open]), [[day(1), 'first', 5], [day(0), 'control', 4]]);
});
