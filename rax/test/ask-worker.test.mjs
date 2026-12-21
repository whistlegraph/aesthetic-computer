import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { askWorker } from '../bin/ask-worker.mjs';

const rev = 'd'.repeat(40), base = 'c'.repeat(40);
const candidate = {rev,base,files:['bowl-walk.mjs'],change:{key:'garden',from:23.12,to:26.53}};
const task = 'move Bell Garden further from the radio';

async function until(fn) {
  for (let i=0;i<500;i++) {
    const result = await fn();
    if (result) return result;
    await delay(10);
  }
  assert.fail('Rax did not receive the expected message');
}

async function room(t) {
  const stateDir = await mkdtemp(join(tmpdir(),'ask-worker-'));
  const app = createRaxServer({
    sayFetch: async () => ({ ok: false }), stateDir,keeper:'keeper',listHandles:async () => [],
    verifyIdentity:async token => ['keeper','guest'].includes(token) && {sub:'account:'+token,handle:token}});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host = '127.0.0.1:'+app.server.address().port;
  const stop = [];
  t.after(async () => {
    for (const close of stop) await close();
    await app.close();
    await rm(stateDir,{recursive:true,force:true});
  });
  async function signIn(name) {
    const ws = new WebSocket('ws://'+host+'/play?room=asks&protocol='+PROTOCOL+'&account=1');
    const history = [], send = data => ws.send(JSON.stringify(data));
    ws.on('message',b => history.push(JSON.parse(b)));
    stop.push(() => ws.close());
    await until(() => history.some(m => m.type === 'welcome'));
    send({type:'identity'});
    send({type:'account',accessToken:name});
    await until(() => history.some(m => m.type === 'role' && m.seat >= 0));
    const board = () => history.findLast(m => m.type === 'aesel-board')?.board;
    const receipt = () => history.findLast(m => m.type === 'said' && m.name === 'Aesel')?.text;
    return {send,board,receipt,close:()=>ws.close(),receive:phase => until(() => board()?.asks.find(a => a.status === phase))};
  }
  const request = (path,method='GET',body) => fetch('http://'+host+'/aesel/queue'+path,{
    method,headers:{authorization:'Bearer keeper','content-type':'application/json'},
    body:body && JSON.stringify(body),
  });
  function start(adapter,model,codexAccount,code,options) {
    const worker = askWorker({machine:'worker',token:async () => 'keeper',adapter,model,codexAccount,code,
      connect:() => new WebSocket('ws://'+host+'/agent'),...options});
    const done = worker.start();
    const close = () => {worker.close();return done;};
    stop.push(close);
    return close;
  }
  return {signIn,request,start};
}

test('only the keeper can see the active model in status, without creating an ask',async t => {
  const {signIn,start,request} = await room(t);
  const keeper = await signIn('keeper'), guest = await signIn('guest');
  start({},'gpt-6.3-astra');
  await until(() => keeper.board()?.machine === 'worker');
  keeper.send({type:'say',text:'aesel status'});
  assert.equal(await until(keeper.receipt),'Listening · 0 waiting · gpt-6.3-astra');
  assert.equal(guest.receipt(),undefined);
  assert.deepEqual((await (await request('')).json()).asks,[]);
});

test('a worker waits while the slot is taken, then listens, and aesel stop stays final',async t => {
  const {signIn,start} = await room(t);
  const keeper = await signIn('keeper');
  const leave = start({},'gpt-6.3-astra');
  await until(() => keeper.board()?.machine === 'worker');
  const logs = [];
  start({},'gpt-6.3-astra',undefined,undefined,{machine:'backup',busyWait:20,log:(...a) => logs.push(a.join(' '))});
  await until(() => logs.filter(l => l === 'ended Another session is listening').length >= 2);
  assert.equal(keeper.board()?.machine,'worker');
  await leave();
  await until(() => keeper.board()?.machine === 'backup');
  keeper.send({type:'say',text:'aesel stop'});
  await until(() => logs.includes('ended Stopped in Rax'));
  await delay(200);
  assert.equal(logs.at(-1),'ended Stopped in Rax');
  assert.equal(logs.filter(l => l === 'listening backup').length,1);
});

test('Codex sign-in is private, unblocks pending asks and leaves explicit settings available',async t => {
  const {signIn,start,request} = await room(t);
  const keeper = await signIn('keeper'), guest = await signIn('guest');
  const loggedIn = Promise.withResolvers();
  let ready = false, codes = 0;
  const released = [];
  const codexAccount = async ({show} = {}) => {
    if (!show) return ready;
    codes++;
    show('TEST-12345');
    await loggedIn.promise;
    return ready = true;
  };
  start({
    prepare:async (_id,text) => {
      if (!ready && text !== task) throw Object.assign(new Error(),{reason:'login'});
      return candidate;
    },
    test:async () => 8, deploy:async id => released.push(id), verify:async () => rev,
  },'gpt-6.3-astra',codexAccount);
  await until(() => keeper.board()?.machine === 'worker');
  guest.send({type:'say',text:'aesel login'});
  const waiting = (await (await request('','POST',{task:'can I hear the radio a bit farther away?'})).json()).ask;
  await keeper.receive('login');
  const direct = (await (await request('','POST',{task})).json()).ask;
  await until(() => released.length === 1);
  assert.deepEqual(released,[direct.id]);
  assert.equal(codes,0);
  keeper.send({type:'say',text:'aesel login'});
  assert.equal(await until(keeper.receipt),'auth.openai.com/codex/device · TEST-12345');
  assert.equal(codes,1);
  assert.equal(guest.receipt(),undefined);
  assert.doesNotMatch(JSON.stringify(keeper.board()),/TEST-12345/);
  assert.doesNotMatch(await (await request('?status=all')).text(),/TEST-12345/);
  loggedIn.resolve();
  await until(() => keeper.receipt() === 'Codex connected');
  await until(async () => (await (await request('/'+waiting.id)).json()).ask.status === 'done');
  assert.deepEqual(released,[direct.id,waiting.id]);
  assert.equal((await (await request('?status=all')).json()).asks.length,2);
});

test('the game shows progress and release needs no game input or connected tab',async t => {
  const {signIn,start,request} = await room(t);
  const keeper = await signIn('keeper'), guest = await signIn('guest');
  const actions = [], release = Promise.withResolvers();
  const adapter = {
    prepare:async (id,text) => {actions.push(['prepare',text]);return candidate;},
    test:async (id,c) => {actions.push(['test',c.rev]);return release.promise;},
    deploy:async (id,c) => actions.push(['deploy',id,c.rev]),
    verify:async (id,c) => {actions.push(['verify',id,c.rev]);return c.rev;},
  };
  start(adapter);
  await until(() => keeper.board()?.machine === 'worker');
  keeper.send({type:'say',text:'aesel '+task});
  await keeper.receive('testing');
  const {asks:[{id}]} = await (await request('')).json();
  assert.equal(guest.board(),undefined);
  assert.equal((await request('/'+id,'DELETE')).status,409);
  assert.equal((await request('/'+id,'POST',{action:'done'})).status,409);
  assert.deepEqual(actions,[['prepare',task],['test',rev]]);
  keeper.close();
  release.resolve(7);
  await until(async () => (await (await request('/'+id)).json()).ask.status === 'done');
  assert.deepEqual(actions.slice(2),[['deploy',id,rev],['verify',id,rev]]);
  const back = await signIn('keeper');
  assert.equal((await back.receive('live')).checks,7);
  assert.equal(guest.board(),undefined);
});

test('unsupported asks stay open and a release serving the wrong revision fails verification',async t => {
  const {signIn,start,request} = await room(t);
  const keeper = await signIn('keeper');
  const unsupported = (await (await request('','POST',{task:'draw a map'})).json()).ask;
  const next = (await (await request('','POST',{task})).json()).ask;
  let releases = 0;
  start({
    prepare:async id => {
      if (id === unsupported.id) throw Object.assign(new Error(),{reason:'scope'});
      return candidate;
    },
    test:async () => 2,deploy:async () => {releases++;},verify:async () => base,
  });
  assert.equal((await keeper.receive('manual')).id,unsupported.id.slice(0,6));
  assert.equal((await keeper.receive('failed')).reason,'verify');
  assert.equal(releases,1);
  assert.equal((await (await request('/'+next.id)).json()).ask.status,'failed');
  assert.equal((await (await request('/'+unsupported.id)).json()).ask.status,'open');
});

test('the private board distinguishes declined review and browser failure without disclosing output',async t => {
  const {signIn,start,request} = await room(t);
  const keeper = await signIn('keeper'), guest = await signIn('guest');
  const manual = (await (await request('','POST',{task:'new idea'})).json()).ask;
  const failed = (await (await request('','POST',{task})).json()).ask;
  start({
    prepare:async id=>{
      if (id === manual.id) throw Object.assign(Error('private'),{reason:'scope',detail:'review'});
      return candidate;
    },
    test:async()=>{throw Object.assign(Error('private'),{detail:'browser'});},
    deploy:async()=>assert.fail('untested candidate'),
  });
  assert.equal((await keeper.receive('manual')).reason,'review');
  assert.equal((await keeper.receive('failed')).reason,'browser');
  const saved = (await (await request('/'+failed.id)).json()).ask;
  assert.equal(saved.run.reason,'tests');
  assert.equal(saved.run.detail,'browser');
  assert.doesNotMatch(JSON.stringify(saved),/private/);
  assert.equal(guest.board(),undefined);
});

test('libaesel uses the signed-in handle and a same-author reference through release',async t => {
  const {raxCoding} = await import('../../aesel/src/libaesel.mjs');
  const {signIn,request,start} = await room(t);
  const keeper = await signIn('keeper');
  const api = name => raxCoding({session:{token:async()=>name},fetchImpl:(url,init)=>{
    assert.equal(init.redirect,'error');
    const host = new URL(url);
    assert.equal(host.origin,'https://aesthetic.computer');
    if (init.body) assert.deepEqual(Object.keys(JSON.parse(init.body)),['task']);
    return fetch('http://'+roomHost+host.pathname.slice(4),init);
  }});
  const roomHost = new URL((await request('')).url).host;
  const own = api('keeper'), guest = api('guest');
  await assert.rejects(guest.submit('try'),/403/);
  await assert.rejects(own.status('../all'),/Invalid/);
  const old = await own.submit('keep the board');
  await request('/'+old.id,'POST',{action:'failed'});
  await assert.rejects(guest.status(old.id),/403/);
  const next = await own.submit('please fix '+old.id.slice(0,6));
  const game = {...candidate,change:{key:'code'},files:['match.mjs','view.mjs','test/board.test.mjs']};
  const calls = [];
  start({
    prepare:async (id,text,grant)=>{calls.push(grant);return game;},
    test:async()=>9,deploy:async id=>calls.push(id),verify:async()=>rev,
  },'astra',async()=>true,true);
  const live = await keeper.receive('live');
  assert.deepEqual(calls,[{code:true,reference:old.task},next.id]);
  assert.equal(live.change.name,'Gameplay code');
  assert.equal((await own.status(next.id)).status,'done');
  assert.equal((await own.status(old.id)).status,'failed');
});
