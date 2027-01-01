import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { generateKeyPairSync, sign } from 'node:crypto';
import { setTimeout as wait } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { showReport, showRequest } from '../tiktok-station.mjs';
import { liveCommand, showNote, tiktokPanel } from '../tiktok-ui.mjs';
import { connectSwitch } from '../../toolchain/tv/rax-live/live-switch.mjs';

async function until(check) {
  for (let i = 0; i < 250; i++) {
    if (check()) return;
    await wait(15);
  }
  assert.fail('No response to ' + check);
}

test('/live reads channels and minutes, and nothing else', () => {
  assert.deepEqual(liveCommand('/live tiktok 30'), {action:'on',channels:['tiktok'],minutes:30});
  assert.deepEqual(liveCommand('/LIVE on Insta yt 45m tiktok'), {action:'on',channels:['tiktok','youtube','instagram'],minutes:45});
  assert.deepEqual(liveCommand('/live studio 45'), {action:'on',channels:['tiktok','youtube','twitch'],minutes:45});
  assert.deepEqual(liveCommand('/live all 120'), {action:'on',channels:['tiktok','youtube','twitch','instagram'],minutes:120});
  assert.deepEqual(liveCommand('/live check all'), {action:'check',channels:['tiktok','youtube','twitch','instagram']});
  assert.deepEqual(liveCommand('/live off'), {action:'off'});
  assert.deepEqual(liveCommand('/live'), {action:'status'});
  assert.deepEqual(liveCommand('/live connect insta'), {action:'connect',channel:'instagram'});
  assert.equal(liveCommand('/live connect tiktok'), null);
  const code = 'c'.repeat(60), page = 'https://rax.ac/live-connect';
  assert.deepEqual(showRequest({type:'tv-show',action:'connect',channel:'instagram',code,page,token:'x'}),
    {action:'connect',channel:'instagram',page,code});
  for (const bad of [{code,page:'https://evil.example/live-connect'}, {code:'x',page}, {code:code+'&a=b',page}, {page}])
    assert.equal(showRequest({type:'tv-show',action:'connect',channel:'instagram',...bad}), undefined);
  for (const bad of ['/live tiktok', '/live 30', '/live tiktok 2', '/live tiktok 121', '/live tiktok 30 40',
    '/live facebook 30', '/live check tiktok 30', '/live off now', '/live tiktok 30; rm'])
    assert.equal(liveCommand(bad), null, bad);
  for (const request of ['/live tiktok 30', '/live all 45', '/live check studio', '/live off', '/live status'])
    assert.ok(showRequest({type:'tv-show', ...liveCommand(request)}), request);
  for (const bad of [{action:'on',channels:['tiktok']}, {action:'on',channels:['tiktok'],minutes:2},
    {action:'on',channels:['tiktok','tiktok'],minutes:30}, {action:'on',channels:['vimeo'],minutes:30},
    {action:'on',channels:[],minutes:30}, {action:'rent'}, {action:'check'}])
    assert.equal(showRequest({type:'tv-show', ...bad}), undefined);
  assert.deepEqual(showRequest({type:'tv-show',action:'on',channels:['twitch','tiktok'],minutes:30,title:'x',cmd:'id'}),
    {action:'on',channels:['tiktok','twitch'],minutes:30});
  assert.equal(showReport({type:'tv-show-result',id:1,ok:true,state:'billing'}), undefined);
  assert.equal(showReport({type:'tv-show-result',id:1,ok:false,error:'see http://x'}), undefined);
  assert.deepEqual(showReport({type:'tv-show-result',id:1,ok:true,state:'running',channels:['tiktok'],left:90,hourlyUSD:1}),
    {ok:true,state:'running',channels:['tiktok'],left:90});
  assert.equal(showNote({action:'on',ok:true,state:'accepted',channels:['tiktok']},30).text, 'Starting TikTok  30m');
  assert.equal(showNote({action:'status',ok:true,state:'running',channels:['tiktok'],left:1700}).text, 'LIVE TikTok  29m left');
  assert.equal(showNote({action:'on',ok:false,error:'seat-connection-lost-check-status'}).text, 'Operator seat offline');
});

test('the panel keeps the operator answer over the idle badge, for the owner only', () => {
  let time = 1000, owner = true;
  const sent = [], said = [];
  const panel = tiktokPanel({ eligible:() => owner, send:m => sent.push(m), announce:t => said.push(t), now:() => time });
  assert.equal(panel.command('/live tiktok 30'), true);
  assert.deepEqual(sent, [{type:'tv-show',action:'on',channels:['tiktok'],minutes:30}]);
  assert.equal(panel.read().text, 'Asking operator');
  panel.receive({phase:'offline',chat:'off'});
  time += 60000;
  assert.equal(panel.read().text, 'Asking operator');
  panel.answer({type:'tv-show',action:'on',ok:true,state:'accepted',channels:['tiktok']});
  assert.equal(panel.read().text, 'Starting TikTok  30m');
  assert.equal(said.at(-1), 'Starting TikTok  30m.');
  panel.receive({phase:'offline',chat:'off'});
  assert.equal(panel.read().text, 'Starting TikTok  30m');
  time += 16000;
  assert.equal(panel.read(), null);
  panel.command('/live nonsense');
  assert.equal(sent.length, 1);
  assert.match(panel.read().text, /^\/live tiktok 30/);
  owner = false;
  assert.equal(panel.command('/live all 45'), true);
  panel.answer({type:'tv-show',action:'on',ok:true,state:'accepted'});
  assert.equal(sent.length, 1);
  assert.equal(panel.read(), null);
});

test('only @jeffrey in his body reaches the switch, one request at a time', {timeout: 25000}, async () => {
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
    const base = 'ws://127.0.0.1:' + app.server.address().port + '/rax/';
    async function player(handle, extra = '') {
      const ws = new WebSocket(base + 'play?protocol=' + PROTOCOL + '&room=origin&account=1' + extra);
      sockets.push(ws);
      const messages = [];
      ws.on('message', raw => messages.push(JSON.parse(raw)));
      const tab = { ws, messages, latest: type => messages.findLast(m => m.type === type),
        send: msg => ws.send(JSON.stringify(msg)) };
      await until(() => tab.latest('welcome'));
      tab.send({type:'account',accessToken:handle});
      await until(() => tab.latest('presence')?.self?.signedIn);
      return tab;
    }
    const host = await player('jeffrey');
    const other = await player('sue');
    const mirror = await player('jeffrey', '&mirror=1');
    const ask = (tab, text) => tab.send({type:'tv-show', ...liveCommand(text)});

    // No switch: the owner is told, nobody else hears anything.
    ask(host, '/live tiktok 30');
    await until(() => host.latest('tv-show'));
    assert.deepEqual(host.latest('tv-show'), {type:'tv-show',action:'on',ok:false,error:'no-switch'});

    const requests = [];
    let release;
    const run = request => new Promise(resolve => { requests.push(request); release = resolve; });
    const signer = async (nonce, domain) => sign(null, Buffer.from('rax:' + domain + ':' + nonce), privateKey).toString('base64');
    const traded = [];
    const connect = async show => { traded.push([show.code, show.page]); return {ok:true,state:'connected',channels:{instagram:'live-api'},token:'never'}; };
    const lever = connectSwitch({ url: base + 'tv', sign: signer, run, connect, log: () => {} });
    sockets.push(lever);
    const forged = connectSwitch({ url: base + 'tv', run, log: () => {},
      sign: async nonce => sign(null, Buffer.from('rax:tiktok:' + nonce), privateKey).toString('base64') });
    assert.equal((await once(forged, 'close'))[0], 1008);
    await wait(200);
    const second = connectSwitch({ url: base + 'tv', sign: signer, run, log: () => {} });
    assert.equal((await once(second, 'close'))[0], 1013);

    ask(other, '/live all 45');
    ask(mirror, '/live all 45');
    other.send({type:'say', text:'/live all 45'});
    host.send({type:'say', text:' /LIVE tiktok 30'});
    await wait(300);
    assert.equal(requests.length, 0);
    assert.equal(other.latest('tv-show'), undefined);
    assert.equal(mirror.latest('tv-show'), undefined);
    assert.equal(other.latest('said'), undefined);

    host.messages.length = 0;
    host.send({type:'tv-show',action:'on',channels:['tiktok'],minutes:30,title:'x'});
    await until(() => requests.length === 1);
    assert.deepEqual(requests[0], {target:'live',action:'on',minutes:30,rentGpu:true,only:'tiktok'});
    ask(host, '/live off');
    await until(() => host.latest('tv-show'));
    assert.deepEqual(host.latest('tv-show'), {type:'tv-show',action:'off',ok:false,error:'busy'});
    release({ok:true,target:'live',state:'accepted',minutes:30,hourlyUSD:0.76,channels:{tiktok:'live-key'}});
    await until(() => host.latest('tv-show')?.state);
    assert.deepEqual(host.latest('tv-show'), {type:'tv-show',action:'on',ok:true,state:'accepted',channels:['tiktok']});

    ask(host, '/live instagram 30');
    await until(() => host.latest('tv-show')?.error === 'unsupported-channels');
    assert.equal(requests.length, 1);

    ask(host, '/live off');
    await until(() => requests.length === 2);
    assert.deepEqual(requests[1], {target:'live',action:'off'});
    release({ok:true,target:'live',state:'off',operator:{active:false}});
    await until(() => host.latest('tv-show')?.state === 'off');
    assert.deepEqual(host.latest('tv-show'), {type:'tv-show',action:'off',ok:true,state:'off'});
    assert.equal(other.latest('tv-show'), undefined);

    const code = 'k'.repeat(300), page = 'https://aesthetic.computer/rax/live-connect';
    other.send({type:'tv-show',action:'connect',channel:'instagram',code,page});
    host.send({type:'tv-show',action:'connect',channel:'instagram',code,page});
    await until(() => host.latest('tv-show')?.state === 'connected');
    assert.deepEqual(traded, [[code, page]]);
    assert.deepEqual(host.latest('tv-show'), {type:'tv-show',action:'connect',ok:true,state:'connected',channels:['instagram']});

    // A switch that drops mid-request says so instead of leaving the badge waiting.
    ask(host, '/live status');
    await until(() => requests.length === 3);
    lever.terminate();
    await until(() => host.latest('tv-show')?.error === 'switch-lost-check-status');
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close?.();
    app.server.close();
  }
});
