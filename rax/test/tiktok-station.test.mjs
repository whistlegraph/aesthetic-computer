import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { generateKeyPairSync, sign } from 'node:crypto';
import { setTimeout as wait } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { activityWindow, broadcastOwner, tvReport } from '../tiktok-station.mjs';
import { tiktokBadge, tiktokPanel } from '../tiktok-ui.mjs';

async function until(check) {
  for (let i = 0; i < 250; i++) {
    if (check()) return;
    await wait(15);
  }
  assert.fail('No response to ' + check);
}

test('only a verified body and accepted input in Origin can request a camera', {timeout: 25000}, async () => {
  const { publicKey, privateKey } = generateKeyPairSync('ed25519');
  const app = createRaxServer({
    prefix: '/rax', guests: true, oneRoom: false, cameraKeys: [publicKey],
    listHandles: async () => [], resolveHandleColors: async () => null,
    verifyIdentity: async token => ({handle: token, sub:'test-' + token}),
  });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    const url = 'ws://127.0.0.1:' + app.server.address().port + '/rax/';
    async function open(path, type) {
      const ws = new WebSocket(url + path);
      sockets.push(ws);
      const messages = [];
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type.startsWith('tv-') || ['welcome','presence','role','said','stream-audience'].includes(msg.type)) messages.push(msg);
      });
      await until(() => messages.some(m => m.type === type));
      return {
        ws, messages, latest: type => messages.findLast(m => m.type === type),
        send: msg => ws.send(JSON.stringify(msg)),
      };
    }
    const player = async (handle, room = 'origin', extra = '') => {
      const tab = await open('play?protocol=' + PROTOCOL + '&room=' + room + '&account=1' + extra, 'welcome');
      tab.send({type:'account',accessToken:handle});
      await until(() => tab.latest('presence')?.self?.signedIn);
      return tab;
    };
    const input = (tab, seq, fwd = 1) => tab.send({type:'input',
      commands:[{seq,fwd,right:0,yaw:0,pitch:0}]});
    const prove = (tab, domain = 'tv-control', source) => {
      const nonce = tab.latest('tv-challenge').nonce;
      const proof = sign(null, Buffer.from('rax:' + domain + ':' + nonce), privateKey).toString('base64');
      tab.send({type:'tv-auth',proof,source});
      return proof;
    };
    const forged = await open('tv', 'tv-challenge');
    prove(forged, 'tiktok');
    assert.equal((await once(forged.ws,'close'))[0],1008);
    assert.equal(forged.messages.length, 1);
    const worker = await open('tv', 'tv-challenge');
    const proof = prove(worker);
    await until(() => worker.latest('tv-presence'));
    let audience;
    const status = () => worker.send({type:'tv-status', phase:'live', chat:'incoming', studio:audience, extra:'never forwarded'});
    const pulse = setInterval(status, 1000);
    worker.ws.once('close', () => clearInterval(pulse));
    status();
    const copy = await open('tv', 'tv-challenge');
    copy.send({type:'tv-auth',proof});
    assert.equal((await once(copy.ws, 'close'))[0],1008);
    const duplicate = await open('tv', 'tv-challenge');
    prove(duplicate);
    assert.equal((await once(duplicate.ws,'close'))[0],1013);
    const viewer = await open('play?protocol=' + PROTOCOL + '&room=origin&watch=1', 'welcome');
    const other = await player('sue');
    const elsewhere = await player('jeffrey','studio');
    input(elsewhere,1);
    input(other,1);
    other.send({type:'tv-control',enabled:true});
    other.send({type:'tv-status',phase:'live',chat:'both'});
    viewer.send({type:'tv-control',enabled:true});
    await wait(1100);
    assert.equal(worker.latest('tv-presence').playing,false);
    assert.equal(worker.latest('tv-mode'),undefined);
    assert.equal(elsewhere.latest('tv-status'),undefined);
    elsewhere.ws.close();
    await once(elsewhere.ws, 'close');

    const host = await player('jeffrey');
    const room = app.rooms.get('origin');
    const owner = [...room.sessions.values()].find(r => r.handle === 'jeffrey');
    assert.ok(broadcastOwner(owner,room));
    assert.ok(!broadcastOwner({...owner, accountId:'swapped'},room));
    assert.ok(!broadcastOwner({...owner, signedIn:false},room));
    const mirror = await player('jeffrey', 'origin', '&mirror=1');
    assert.equal(mirror.latest('presence').self.seat,-1);
    mirror.send({type:'tv-control',enabled:false});
    host.send({type:'say',text:' /TiKtOk on'});
    host.send({type:'seat-active'});
    input(host,1,0);
    input(host,1); // duplicate movement sequence
    input(host,-1);
    await until(() => host.latest('tv-status'));
    assert.deepEqual(host.latest('tv-status'), {type:'tv-status',phase:'live',chat:'incoming'});
    assert.equal(worker.latest('tv-presence').playing,false);
    assert.equal(worker.latest('tv-mode'),undefined);
    assert.equal(host.latest('said'),undefined);
    input(host,2);
    await until(() => worker.latest('tv-presence').playing);
    host.send({type:'tv-control',enabled:false});
    await until(() => worker.latest('tv-mode')?.enabled === false);
    const studio = {tiktok:3,youtube:0,twitch:null};
    audience = studio;
    worker.send({type:'tv-status',phase:'live',chat:'incoming',studio,extra:'private'});
    await until(() => host.latest('tv-status')?.studio);
    assert.deepEqual(host.latest('tv-status'), {type:'tv-status',phase:'live',chat:'incoming',studio});
    await until(() => other.latest('stream-audience')?.studio);
    assert.deepEqual(other.latest('stream-audience'), {type:'stream-audience',studio});
    await until(() => mirror.latest('stream-audience')?.studio);
    assert.deepEqual(mirror.latest('stream-audience'), {type:'stream-audience',studio});
    assert.equal(viewer.latest('stream-audience'),undefined);
    const counts = await fetch('http://127.0.0.1:' + app.server.address().port + '/rax/people?actions=1').then(r=>r.json());
    assert.deepEqual(counts.studio,studio);
    const late = await player('late', 'studio');
    assert.deepEqual(late.latest('presence').studio,studio);
    assert.equal(late.latest('tv-status'),undefined);
    const extra = await open('tv','tv-challenge');
    prove(extra,'tv-control','instagram');
    await until(()=>extra.latest('tv-presence'));
    assert.equal(extra.latest('tv-presence').playing,false);
    const report = studio=>extra.send({type:'tv-status',phase:'unknown',chat:'off',studio});
    report({instagram:null});
    await until(()=>late.latest('stream-audience')?.studio?.instagram===null);
    assert.deepEqual(late.latest('stream-audience').studio,{...studio,instagram:null});
    report({instagram:0});
    await until(()=>host.latest('tv-status')?.studio?.instagram===0);
    assert.deepEqual(host.latest('tv-status').studio,{...studio,instagram:0});
    audience = {...studio,instagram:3};
    status();
    await until(()=>late.latest('stream-audience')?.studio?.instagram===3);
    report({instagram:12});
    report({twitch:77});
    assert.equal((await once(extra.ws,'close'))[0],1008);
    assert.deepEqual(late.latest('stream-audience').studio,audience);
    audience = undefined;
    status();
    await until(() => late.latest('stream-audience')?.studio === null);
    for (const tab of [other, viewer, mirror]) {
      assert.equal(tab.latest('tv-status'),undefined);
      assert.equal(tab.latest('tv-mode'),undefined);
      assert.equal(tab.latest('said'),undefined);
    }
    assert.ok(worker.messages.every(m => ['tv-challenge','tv-mode','tv-presence'].includes(m.type)));
    assert.deepEqual(worker.latest('tv-presence'),{type:'tv-presence',playing:true});
    owner.tvPlayedAt = Date.now() - activityWindow - 1;
    await until(() => worker.latest('tv-presence').playing === false);
    input(host,3);
    await until(() => worker.latest('tv-presence').playing);
    host.ws.close();
    await until(() => !worker.latest('tv-presence').playing);
    await until(() => mirror.latest('tv-status'));
    worker.ws.close();
    await until(() => mirror.latest('tv-status')?.phase === 'offline');
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close();
  }
});

test('a signed-in viewer has counts but no controls and loses them on sign-out', () => {
  let viewer = true;
  const sent = [], announced = [];
  const panel = tiktokPanel({eligible:()=>false, viewer:()=>viewer, send:m=>sent.push(m),
    openCenter:()=>assert.fail('operator only'), announce:s=>announced.push(s)});
  panel.audience({twitch:0,instagram:null,youtube:12,tiktok:2});
  assert.equal(panel.read().channels.length,4);
  assert.match(announced.at(-1),/Twitch 0 viewers/);
  assert.match(announced.at(-1),/Instagram live, viewer count unavailable/);
  panel.command('/tiktok off');
  panel.command('/tiktok center');
  assert.deepEqual(sent,[]);
  panel.audience(null);
  assert.equal(panel.read(),null);
  panel.audience({tiktok:1});
  viewer = false;
  assert.equal(panel.read(),null);
  assert.equal(announced.at(-1),'');
});

test('status expires and commands stay local to the verified host UI', () => {
  let now = 0, eligible = false;
  const sent = [], labels = [], opened = [];
  const panel = tiktokPanel({now:()=>now,eligible:()=>eligible,send:msg=>sent.push(msg),
    announce:text=>labels.push(text),openCenter:()=>opened.push(true)});
  const live = {phase:'live',chat:'both'};
  panel.receive(live);
  assert.equal(panel.read(),null);
  assert.equal(panel.command('/tiktok off'),true);
  assert.equal(panel.command('/tiktok center'),true);
  assert.deepEqual(sent,[]);
  assert.deepEqual(opened,[]);
  eligible = true;
  panel.receive({phase:'center',chat:'both'});
  assert.equal(panel.read().text,'preview  /tiktok center');
  panel.receive(live);
  panel.receive(live);
  assert.equal(panel.read().text,'LIVE  chat both');
  assert.equal(labels.length,2);
  assert.ok(panel.command('/tiktok'));
  panel.receive(live);
  assert.equal(panel.read().text,'LIVE  chat both');
  assert.ok(panel.read().hint.includes('/tiktok'));
  now += 5001;
  assert.equal(panel.read(),null);
  now += 4000;
  assert.equal(panel.read(),null);
  panel.command('/TiKtOk OFF');
  panel.command('/tiktok on');
  assert.deepEqual(sent,[{type:'tv-control',enabled:false},{type:'tv-control',enabled:true}]);
  panel.command('/tiktok center');
  assert.deepEqual(opened,[true]);
  assert.equal(panel.command('room message'),false);
  assert.equal(panel.command('/tiktoker'),false);
  eligible = false;
  assert.equal(panel.read(),null);
  assert.equal(labels.at(-1),'');
});

test('studio cards pair a service with its own count and expire without claiming a false zero', () => {
  let at=0, eligible=true, platforms=['youtube','twitch','tiktok'];
  const labels=[], controls=[];
  const panel=tiktokPanel({now:()=>at,eligible:()=>eligible,camera:()=>platforms,
    announce:label=>labels.push(label),send:row=>controls.push(row)});
  const live={phase:'live',chat:'incoming',studio:{twitch:null,tiktok:21,youtube:0}};
  panel.receive(live);
  panel.receive(live);
  assert.deepEqual(panel.read().channels.map(c=>[c.platform,c.value]),
    [['tiktok','21'],['youtube','0'],['twitch',null]]);
  assert.deepEqual(labels,['Live. TikTok 21 viewers. YouTube 0 viewers. Twitch live, viewer count unavailable']);
  panel.tap('menu');
  panel.command('/tiktok off');
  assert.equal(panel.read().buttons,undefined);
  assert.deepEqual(controls,[]);
  panel.receive({...live,studio:{youtube:1,twitch:15789}});
  assert.equal(panel.read().text,'Live. YouTube 1 viewer. Twitch 15789 viewers');
  assert.deepEqual(panel.read().channels.map(c=>c.value),['1','15K']);
  at=5001;
  assert.deepEqual(panel.read().channels.map(c=>c.value),[null,null,null]);
  platforms=['twitch'];
  assert.deepEqual(panel.read().channels.map(c=>c.platform),['twitch']);
  panel.receive({phase:'offline'});
  assert.equal(panel.read().channels[0].value,null);
  platforms=[];
  assert.equal(panel.read(),null);
  panel.receive(live);
  eligible=false;
  assert.equal(panel.read(),null);
  assert.equal(labels.at(-1),'');
});

test('studio reports only allow bounded concurrent counts from known services', () => {
  const base={type:'tv-status',phase:'live',chat:'off'};
  const studio={youtube:0,twitch:null,tiktok:42};
  assert.deepEqual(tvReport({...base,studio,extra:'private'}),{phase:'live',chat:'off',studio});
  for(const invalid of [null,[],false,{extra:0},{youtube:'2'},{twitch:-1},{tiktok:NaN},
    {twitch:1.5},{youtube:1e9},{tiktok:{user:'hidden'}}])
    assert.equal(tvReport({...base,studio:invalid}),undefined);
  assert.equal(tvReport({...base,phase:'ending',studio}),undefined);
});

test('the private startup report accepts only known phases and bounded durations', () => {
  const base = {type:'tv-status',phase:'booting',chat:'incoming',notes:'hidden'};
  const gpu = {elapsed:43,billed:39,remaining:7};
  assert.deepEqual(tvReport({...base,gpu:{...gpu,region:'hidden',providerData:'hidden'}}),
    {phase:'booting',chat:'off',gpu});
  assert.equal(tvReport({...base,phase:'unknown-status'}),undefined);
  for (const invalid of [null,{}, {elapsed:12.3}, {elapsed:'10'}, {elapsed:86401},
    {elapsed:1,billed:-1}, {elapsed:5,remaining:601}, {elapsed:0,billed:Infinity}])
    assert.equal(tvReport({...base,gpu:invalid}),undefined);
});

test('only the camera status and bounded frame count are visible to the owner', () => {
  const base = {type:'tv-status',phase:'live',chat:'incoming'};
  const quality = {fps:30,audio:'ok'};
  assert.deepEqual(tvReport({...base,quality:{...quality,secret:'private'}}),
    {phase:'live',chat:'incoming',quality});
  assert.equal(tvReport({...base,phase:'paused',quality}).quality,undefined);
  for (const fps of [-1,61,27.5,'25']) assert.equal(tvReport({...base,quality:{...quality,fps}}),undefined);
  assert.equal(tvReport({...base,quality:{fps:30,audio:'extra'}}),undefined);
  const good = tiktokBadge('live','incoming',null,quality);
  assert.equal(good.health,'30 fps  Audio OK');
  assert.ok(!good.warning);
  for (const issue of [{fps:30,audio:'gap'},{fps:25,audio:'ok'},{fps:30,audio:'peak'}])
    assert.ok(tiktokBadge('live','incoming',{elapsed:120},issue).warning);
});

test('the startup indicator shows elapsed time, estimated cost, and a direct preview action', () => {
  const step = (phase,extra={}) => tiktokBadge(phase,'incoming',{elapsed:123,...extra});
  const starting = step('arming',{remaining:5});
  assert.equal(starting.timer,'5s');
  assert.equal(starting.detail,'RTX 4000  $0.76/hr');
  assert.ok(starting.cancel);
  for (const [name,index] of [['starting',0],['ordering',1],['booting',1],['preparing',1],
    ['camera',2],['encoding',2],['checking',3]]) {
    const badge = step(name,{billed:1});
    assert.equal(badge.step,index);
    assert.equal(badge.timer,'2:03');
    assert.equal(badge.detail,'RTX 4000  est $0.01');
    assert.ok(badge.cancel);
    assert.ok(!badge.text.includes('LIVE'));
  }
  assert.equal(step('live',{billed:1800}).detail,'RTX 4000  est $0.38');
  const preview = step('center',{remaining:115});
  assert.equal(preview.timer,'1:55 left');
  assert.equal(preview.text,'Preview');
  assert.ok(preview.center && !preview.cancel);
  assert.equal(step('cleanup').action,null);
  assert.equal(step('releasing').timer,'2:03');
});

test('timers stay silent and stale taps never control a later phase', () => {
  const sent = [], spoken = [], opened = [];
  const panel = tiktokPanel({eligible:()=>true,send:m=>sent.push(m),announce:t=>spoken.push(t),
    openCenter:()=>opened.push(true),now:()=>0});
  for(let elapsed=0;elapsed<40;elapsed++) panel.receive({phase:'booting',gpu:{elapsed,billed:elapsed}});
  assert.equal(spoken.length,1);
  panel.tap('menu');
  assert.deepEqual(panel.read().buttons,['Open LIVE Center']);
  assert.ok(spoken.at(-1).includes('RTX 4000'));
  panel.tap('cancel');
  assert.deepEqual(sent,[{type:'tv-control',enabled:false}]);
  panel.receive({phase:'center',gpu:{elapsed:90,remaining:120}});
  panel.tap('cancel');
  panel.tap('open');
  panel.receive({phase:'paused'});
  panel.tap('open');
  panel.tap('cancel');
  assert.equal(sent.length,1);
  assert.deepEqual(opened,[true]);
});
