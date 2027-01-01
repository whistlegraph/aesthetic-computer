import assert from 'node:assert/strict';
import test from 'node:test';
import { EventEmitter } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { AgentLane } from '../agent-lane.mjs';
import { AeselQueue } from '../aesel-queue.mjs';
import { askRows } from '../hud-strips.mjs';
import { painter } from '../panel.mjs';
import { askQueue, paint } from '../pieces/asks.mjs';
import { settings, describeChange } from '../ask-settings.mjs';

const base = '1'.repeat(40), rev = '2'.repeat(40), other = '3'.repeat(40);
const files = ['bowl-walk.mjs'], checks = 4;
const change = {key:'garden',from:23.12,to:26.53};
class Socket extends EventEmitter {
  readyState = 1;
  frames = [];
  send(line) { this.frames.push(JSON.parse(line)); }
  close() { this.readyState = 3; this.emit('close'); }
  all(type) { return this.frames.filter(m => m.type === type); }
  last(type) { return this.all(type).at(-1); }
}

async function setup(t, stateDir, sub = 'acct', codex) {
  const queue = new AeselQueue({stateDir});
  const tab = (accountId,handle) => ({accountId, handle, ws:new Socket(), signedIn:true});
  const keeper = tab(sub,'keeper'), guest = tab('B','guest'), tabs = [keeper,guest];
  const lane = new AgentLane({ queue, stateDir,
    keeps:name => name === 'keeper', verify:async token => token === 'ok' && {sub, handle:'keeper'},
    tabsOf:id => tabs.filter(a => a.accountId === id), sendTab:(ws,data) => ws.send(JSON.stringify(data)) });
  const worker = new Socket();
  lane.attach(worker);
  t.after(() => { worker.close(); return queue.saved; });
  const report = m => lane.fromAgent(lane.missions, JSON.stringify({type:'lane:report', ...m}));
  await lane.fromAgent([...lane.lanes][0], JSON.stringify({type:'lane:missions',token:'ok',autoDeploy:1,machine:'testbox',codex}));
  const ask = async (task = 'please move the garden') => {
    assert.ok(lane.mission(keeper,'aesel '+task));
    await lane.missions.runner.pending;
    return queue.list('all').at(-1);
  };
  const board = () => keeper.ws.last('aesel-board').board;
  return {worker,queue,keeper,guest,lane,ask,report,board};
}

test('a passing report deploys the exact candidate once and only a verified release settles it',async t => {
  const {worker,queue,keeper,guest,lane,ask,report,board} = await setup(t);
  const first = await ask(), {id} = first;
  const second = await ask('change the lights');
  assert.equal(worker.all('lane:job').length,1);
  assert.equal(board().waiting,1);
  assert.equal(board().asks[0].summary,'move the garden');
  assert.equal(guest.ws.frames.length,0);
  await report({id,phase:'live',rev});
  await report({id,phase:'tested',rev,checks});
  await report({id,phase:'testing',rev,base,files:['../other.mjs'],change});
  await report({id,phase:'testing',rev,base:rev,files,change});
  await report({id,phase:'testing',rev,base,files,change:{key:'garden',from:23.12,to:8}});
  assert.equal(first.run.phase,'working');
  await report({id,phase:'testing',rev,base,files,change,summary:'untrusted'});
  await report({id,phase:'tested',rev:other,checks});
  await report({id,phase:'tested',rev,checks:0});
  assert.equal(board().asks[0].status,'testing');
  assert.equal(board().asks[0].summary,'move the garden');
  assert.equal(queue.settle(id,'done').code,409);
  assert.equal(lane.mission(keeper,'aesel deploy '+id.slice(0,6),{source:'voice'}),true);
  assert.equal(queue.list('all').length,2);
  assert.equal(worker.all('lane:deploy').length,0);
  await Promise.all([1,2].map(() => report({id,phase:'tested',rev,checks})));
  assert.deepEqual(worker.all('lane:deploy'),[{type:'lane:deploy',id,rev,base}]);
  const row = board().asks[0];
  assert.equal(row.status,'deploying');
  assert.equal(row.checks,4);
  assert.deepEqual(row.change,{name:'Garden gap',values:'23.12 to 26.53 m'});
  assert.equal(row.rev,undefined);
  const hints = askRows(board(),240,str=>str.length*5,0).flatMap(r=>r.parts.map(p=>p.t));
  assert.ok(hints.includes('4 passed'));
  await report({id,phase:'live',rev:other});
  assert.equal(first.status,'claimed');
  await report({id,phase:'live',rev});
  assert.equal(first.status,'done');
  assert.equal(first.note,'live '+rev.slice(0,10));
  assert.equal(worker.last('lane:job').id,second.id);
  await report({id:second.id,phase:'failed',reason:'tests',detail:'arbitrary output'});
  assert.equal(second.status,'failed');
  assert.equal(second.run.detail,undefined);
  assert.equal(board().asks[0].reason,'tests');
});

test('login and voice controls never store codes, and pending work survives sign-in on restart',async t => {
  const dir = await mkdtemp(join(tmpdir(),'rax-login-'));
  t.after(() => rm(dir,{recursive:true,force:true}));
  const a = await setup(t,dir,'acct',false);
  for (const [text,source] of [['aesel login','voice'],['aesel login TEST-12345','chat']])
    assert.equal(a.lane.mission(a.keeper,text,{source}),true);
  assert.equal(a.worker.all('lane:login').length,0);
  assert.equal(a.queue.list('all').length,0);
  const {id} = await a.ask('please make the stones a little greener');
  await a.report({id,phase:'failed',reason:'login'});
  assert.equal(a.queue.get(id).status,'open');
  a.worker.close();
  const b = await setup(t,dir,'acct',false);
  assert.equal(b.worker.all('lane:job').length,0);
  assert.equal(b.board().asks[0].status,'login');
  b.worker.close();
  const c = await setup(t,dir,'acct',true);
  assert.equal(c.worker.last('lane:job').id,id);
  assert.equal(c.worker.all('lane:deploy').length,0);
});

test('a test resumes after restart and an interrupted release can only be verified',async t => {
  const dir = await mkdtemp(join(tmpdir(),'rax-asks-'));
  t.after(() => rm(dir,{recursive:true,force:true}));
  const a = await setup(t,dir);
  const {id} = await a.ask();
  await a.report({id,phase:'testing',rev,base,files,change});
  a.worker.close();
  assert.equal(a.board().machine,'offline');
  assert.equal(a.board().asks[0].status,'paused');
  const stranger = await setup(t,dir,'changed-account');
  assert.deepEqual(stranger.board().asks,[]);
  stranger.worker.close();
  const b = await setup(t,dir);
  assert.equal(b.worker.last('lane:job').phase,'testing');
  await b.report({id,phase:'tested',rev,checks});
  b.worker.close();
  const c = await setup(t,dir);
  assert.equal(c.worker.last('lane:job').phase,'deploying');
  await c.report({id,phase:'tested',rev,checks});
  assert.equal(c.worker.all('lane:deploy').length,0);
  await c.report({id,phase:'live',rev});
  assert.equal(c.queue.get(id).status,'done');
  c.worker.close();
  const d = await setup(t,dir);
  assert.equal(d.board().asks[0].status,'live');
  assert.equal(d.worker.all('lane:job').length,0);
});

test('a failed checkpoint cannot authorize a deployment', async t => {
  const s = await setup(t);
  const {id} = await s.ask();
  await s.report({id,phase:'testing',rev,base,files,change});
  s.queue.save = async () => false;
  await s.report({id,phase:'tested',rev,checks});
  assert.equal(s.worker.all('lane:deploy').length,0);
  assert.equal(s.queue.get(id).run.phase,'testing');
  assert.equal(s.lane.missions,null);
});

test('stopping in Rax stops a test from authorizing any release',async t => {
  const s = await setup(t);
  const {id} = await s.ask();
  await s.report({id,phase:'testing',rev,base,files,change});
  const runner = s.lane.missions.runner;
  assert.equal(s.lane.mission(s.keeper,'aesel stop'),true);
  await runner.receive({type:'lane:report',phase:'tested',id,rev,checks});
  assert.equal(s.worker.all('lane:deploy').length,0);
  assert.equal(s.queue.get(id).run.phase,'testing');
  assert.equal(s.queue.settle(id,'open',{recover:true}).ask.status,'open');
});

test('retry only stale tests, twice at most, never a release',async t => {
  const s = await setup(t);
  const {id} = await s.ask();
  for (const rev of ['a','b','c'].map(c => c.repeat(40))) {
    await s.report({id,phase:'testing',rev,base,files,change});
    await s.report({id,phase:'failed',reason:'stale',rev});
  }
  assert.equal(s.worker.all('lane:job').length,3);
  assert.equal(s.worker.all('lane:deploy').length,0);
  assert.equal(s.queue.get(id).status,'failed');
  const next = (await s.ask()).id;
  await s.report({id:next,phase:'testing',rev,base,files,change});
  await s.report({id:next,phase:'tested',rev,checks});
  await s.report({id:next,phase:'failed',reason:'stale',rev});
  assert.equal(s.worker.all('lane:job').length,4);
  assert.equal(s.worker.all('lane:deploy').length,1);
  assert.equal(s.queue.get(next).status,'failed');
});

test('a typed keeper retry reuses one ask and cannot replay a release',async t => {
  const {keeper,guest,queue,lane,worker,ask,report} = await setup(t);
  const {id} = await ask();
  const line = 'aesel retry '+id.slice(0,6);
  await report({id,phase:'failed',reason:'scope',detail:'review'});
  assert.equal(lane.mission(guest,line),false);
  assert.equal(lane.mission(keeper,line,{source:'voice'}),true);
  assert.equal(queue.get(id).run.phase,'manual');
  const retry = async () => {
    assert.equal(lane.mission(keeper,line),true);
    await lane.missions.runner.pending;
    assert.equal(queue.list('all').length,1);
  };
  await retry();
  assert.equal(worker.last('lane:job').id,id);
  await report({id,phase:'testing',rev,base,files,change});
  await report({id,phase:'failed',rev,reason:'tests',detail:'browser'});
  await retry();
  assert.equal(queue.get(id).run.phase,'working');
  await report({id,phase:'testing',rev,base,files,change});
  await report({id,phase:'tested',rev,checks});
  await report({id,phase:'failed',rev,reason:'verify'});
  await retry();
  assert.equal(queue.get(id).run.reason,'verify');
  assert.equal(worker.all('lane:job').length,3);
  assert.equal(worker.all('lane:deploy').length,1);
});

test('manual completion clears a failed ask from the board and keeps its worker history',async t => {
  const s=await setup(t);
  const {id}=await s.ask();
  await s.report({id,phase:'failed',reason:'model',detail:'source limit'});
  assert.equal(s.board().asks[0].status,'failed');
  s.queue.settle(id,'done',{note:'Completed manually'});
  s.lane.missions.runner.show();
  assert.equal(s.queue.get(id).run.phase,'failed');
  assert.deepEqual(s.board()?.asks ?? [],[]);
});

test('a settled ask leaves the board when its 45 minutes are up, with no other event',async t => {
  const s=await setup(t), runner=s.lane.missions.runner, waits=[];
  runner.timers={setTimeout:(fn,ms)=>{const w={fn,ms};waits.push(w);return w;},clearTimeout:w=>{const i=waits.indexOf(w);if(i>=0)waits.splice(i,1);}};
  let at=Date.now(); s.queue.now=()=>at;
  const {id}=await s.ask();
  await s.report({id,phase:'failed',reason:'model',detail:'source limit'});
  assert.equal(s.board().asks[0].status,'failed');
  assert.equal(waits.length,1,'one wait for the row, however often the board was sent');
  assert.ok(waits[0].ms>44*60000 && waits[0].ms<=45*60000+1000);
  at+=waits[0].ms;
  waits.shift().fn();
  assert.deepEqual(s.board()?.asks ?? [],[]);
  assert.equal(waits.length,0,'nothing left to wait for');
});

test('a new manual ask is visible ahead of an older release',async t => {
  const s = await setup(t);
  let now = 1000;
  s.queue.now = () => now++;
  const {id} = await s.ask();
  await s.report({id,phase:'testing',rev,base,files,change});
  await s.report({id,phase:'tested',rev,checks});
  await s.report({id,phase:'live',rev});
  const next = await s.ask('a feature needing code');
  await s.report({id:next.id,phase:'failed',reason:'scope'});
  assert.deepEqual(s.board().asks.map(a=>a.status),['manual','live']);
});

test('pause holds a passing test through disconnection and resume retests without a terminal',async t => {
  const dir = await mkdtemp(join(tmpdir(),'rax-paused-'));
  t.after(() => rm(dir,{recursive:true,force:true}));
  const a = await setup(t,dir);
  const {id} = await a.ask();
  await a.report({id,phase:'testing',rev,base,files,change});
  assert.equal(a.lane.mission(a.guest,'aesel pause'),false);
  assert.equal(a.lane.mission(a.keeper,'aesel pause',{source:'voice'}),true);
  await a.lane.missions.runner.pending;
  assert.equal(a.board().asks[0].status,'paused');
  await a.report({id,phase:'tested',rev,checks});
  await a.ask('another request');
  assert.equal(await a.queue.saved,true);
  assert.equal(a.worker.all('lane:deploy').length,0);
  a.worker.close();
  const b = await setup(t,dir);
  assert.equal(b.board().machine,'paused');
  assert.equal(b.worker.all('lane:job').length,0);
  assert.equal(b.lane.mission(b.keeper,'aesel resume'),true);
  await b.lane.missions.runner.pending;
  assert.equal(b.worker.last('lane:job').phase,'testing');
  assert.equal(b.worker.all('lane:deploy').length,0);
  await b.report({id,phase:'tested',rev,checks});
  assert.equal(b.worker.all('lane:deploy').length,1);
  assert.equal(b.queue.list('all').length,2);
});

test('the radio inset fits each value, palette, check count and remaining queue',() => {
  const queue = askQueue(), g = painter(156,155);
  for (const [key,option] of settings) {
    const [from,to] = option.unit === 'RGB' ? ['#ff2288','#1122cc'] :
      option.choices || [option.min,option.max];
    const change = describeChange({key,from,to},[option.file]);
    const ask = {id:'aff234',status:'deploying',checks:123,revision:'0123abcdef',summary:'W'.repeat(48),change};
    const lines = [];
    g.write = (value,{x,y,size=1}) => {
      const w = g.text.width(value,size);
      assert.ok(x >= 0 && x+w <= 156 && y>=0 && y+g.text.height(size)<=155, key+' '+value);
      for (const other of lines) if (other.y === y) assert.ok(other.x+other.w<=x || x+w<=other.x,key+' '+value);
      lines.push({x,y,w});
    };
    queue.receive({waiting:4,machine:'testbox',asks:[ask,...Array(4).fill({id:'123456',status:'queued',summary:'Waiting'})]},0);
    paint({...g,queue,force:true});
  }
});

test('only keeper TikTok tasks reach the runner and worker controls stay local', async t => {
  const {worker,queue,keeper,guest,lane} = await setup(t);
  const opts = {source:'tiktok',room:'origin',commentId:'1234567891234567890'};
  assert.equal(lane.mission(guest,'aesel add skates',opts),false);
  for (const cmd of ['pause','resume','stop','login','codex login','retry abcdef','deploy','skip','status'])
    assert.equal(lane.mission(keeper,'aesel '+cmd,opts),false);
  assert.equal(queue.list('all').length,0);
  assert.ok(lane.mission(keeper,'aesel add skates',opts));
  await lane.missions.runner.pending;
  const [ask] = queue.list('all');
  assert.equal(ask.task,'add skates');
  assert.equal(ask.source,'tiktok');
  assert.equal(worker.all('lane:job').length,1);
  assert.equal(worker.last('lane:job').id,ask.id);
});

test('a manual handoff stays visible on the keeper HUD without using the release slot',async t=>{
  const {ask,report,worker,board,guest,keeper,queue,lane} = await setup(t);
  const {id} = await ask();
  await report({id,phase:'failed',reason:'scope',detail:'review'});
  assert.equal(board().asks[0].status,'manual');
  queue.settle(id,'claim',{by:'helper',note:'private progress'});
  lane.refreshQueue(keeper.accountId);
  assert.equal(board().asks[0].status,'claimed');
  assert.equal(board().waiting,0);
  assert.equal(lane.keeperStatus(guest,'status '+id),false);
  assert.equal(lane.keeperStatus(keeper,'status '+id.slice(0,6)),true);
  assert.equal(keeper.ws.last('said').text,id.slice(0,6)+' claimed');
  assert.doesNotMatch(JSON.stringify(board()),/private progress|helper/);
  const next=await ask('Another task');
  assert.equal(worker.last('lane:job').id,next.id);
  assert.deepEqual(board().asks.map(a=>a.status),['working','claimed']);
  worker.close();
  assert.deepEqual(board().asks.map(a=>a.status),['paused','claimed']);
  queue.settle(id,'done');
  lane.refreshQueue(keeper.accountId);
  assert.deepEqual(board().asks.map(a=>a.status),['paused']);
  assert.equal(guest.ws.frames.length,0);
});

test('private fleet rows describe parallel projects without the single-worker wait estimate',()=>{
  const panel=askQueue();
  panel.receive({machine:'box',waiting:2,asks:[
    {id:'abcdef',project:'ac',prox:'moji',status:'working'},
    {id:'fedcba',project:'rax',prox:'pova',status:'queued'},
    {id:'aaaaaa',status:'queued'},
  ]},1);
  const {asks}=panel.read(2);
  assert.deepEqual(asks.map(a=>a.summary),['AC moji','RAX pova',undefined]);
  assert.deepEqual(asks.map(a=>a.time),['','','~6m left']);
});
