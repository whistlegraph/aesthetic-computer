import { freshComments, viewerName } from '../tiktok-chat.mjs';
import test from 'node:test';
import assert from 'node:assert/strict';
import { generateKeyPairSync, sign } from 'node:crypto';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { originQuery } from '../spectator-state.mjs';

test('only a signed TV camera gets an eye and relays verified host speech without taking a seat', {timeout: 16000}, async t => {
  const { publicKey, privateKey } = generateKeyPairSync('ed25519');
  const deliveries = [];
  const speechFetch = async (_, options) => {
    const body = JSON.parse(options.body);
    deliveries.push(body);
    const characters = [...body.from];
    return {ok:true, json:async () => ({
      url:'https://art.aesthetic.computer/tts-cache/test.mp3',
      alignment:{characters, character_start_times_seconds: characters.map((_, i) => i/10),
        character_end_times_seconds: characters.map((_, i) => (i+1)/10)},
    })};
  };
  const http = globalThis.fetch;
  t.mock.method(globalThis, 'fetch', speechFetch);
  const app = createRaxServer({ cameraKeys: [publicKey], keeper:'jeffrey', readComment:null,
    verifyIdentity:async token => token === 'keeper' ? {sub:'test',handle:'jeffrey'} : null, guests: true, listHandles: async () => [] });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    const connect = async (suffix = '', query = originQuery) => {
      const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?' + query + suffix);
      sockets.push(ws);
      const peer = {ws, chat:[], decks:[], voices:[]};
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'deck' || msg.type === 'deck-down') peer.decks.push(msg);
        if (msg.type === 'tv-zoom') peer.zooms = msg.list;
        if (msg.type === 'said') peer.chat.push(msg);
        if (msg.type === 'voiced') peer.voices.push(msg);
        if (msg.type === 'welcome' || msg.type === 'beyond') peer[msg.type] = msg;
      });
      await wait(() => peer.welcome);
      return peer;
    };
    async function wait(check) {
      for (let i=0; i<125; i++) { if (check()) return; await delay(20); }
      assert.fail('Timed out: ' + check);
    }
    const viewer = await connect();
    assert.equal(viewer.welcome.cameraChallenge, undefined);
    const tv = await connect('&camera=tiktok');
    assert.equal(tv.welcome.seat, -1);
    assert.match(tv.welcome.cameraChallenge, /^[a-f0-9]{48}$/);
    const proof = sign(null, Buffer.from('rax:tiktok:' + tv.welcome.cameraChallenge), privateKey).toString('base64');
    const pose = [1,3,-2,45,-15];
    const send = (peer, pose, proof) => peer.ws.send(JSON.stringify({ type:'tv-eye', pose, proof }));
    const fake = await connect('&camera=tiktok');
    send(fake, pose, proof);
    send(viewer, pose, proof);
    await delay(220);
    assert.equal(viewer.beyond?.tvEye, undefined);
    send(tv, pose, proof);
    await wait(() => viewer.beyond?.tvEye);
    assert.deepEqual(viewer.beyond.tvEye, pose);
    assert.deepEqual(viewer.beyond.tvPlatforms, ['tiktok']);
    tv.ws.send(JSON.stringify({type:'tv-eye',pose,platforms:['instagram','youtube','tiktok','unknown','youtube']}));
    await wait(() => viewer.beyond?.tvPlatforms?.length === 3);
    assert.deepEqual(viewer.beyond.tvPlatforms, ['tiktok','youtube','instagram']);
    tv.ws.send(JSON.stringify({type:'tv-eye',pose,platforms:['instagram']}));
    await wait(() => viewer.beyond?.tvPlatforms?.join() === 'instagram');
    assert.deepEqual(viewer.beyond.drones, []);
    const comment = peer => peer.ws.send(JSON.stringify({ type:'tv-chat', user:'guest', text:'hi\nthere', handle:'jeffrey', seat:0 }));
    comment(fake);
    comment(viewer);
    comment(tv);
    comment(tv);
    await wait(() => viewer.chat.length);
    await delay(80);
    assert.deepEqual(viewer.chat, [{type:'said', seat:-1, source:'tiktok', name:'TikTok @guest', text:'hi there'}]);
    await delay(720);
    send(tv, pose);
    comment(tv); // A repeated row after the 700 ms rate limit cannot displace a new comment.
    tv.ws.send(JSON.stringify({ type:'tv-chat', user:'@👩🏿‍🎨🌊', text:'hello', handle:'jeffrey', colors:['red'] }));
    await wait(() => viewer.chat.length === 2);
    assert.deepEqual(viewer.chat[1], { type:'said', seat:-1, source:'tiktok', name:'TikTok @👩🏿‍🎨🌊', text:'hello' });
    assert.deepEqual(tv.chat, viewer.chat);
    send(tv, [null, 1, 2, 3, 4]);
    await delay(180);
    assert.deepEqual(viewer.beyond.tvEye, pose);
    await wait(() => !viewer.beyond.tvEye);
    send(tv, [4, 3, 2, 1, 0]);
    await wait(() => viewer.beyond.tvEye?.[0] === 4);
    const player = await connect('', originQuery.replace('&watch=1', ''));
    assert.ok(player.welcome.seat >= 0);
    const seat = player.welcome.seat;
    app.rooms.get('origin').match.wristMode = 'attached';
    for (const peer of [viewer, player])
      for (const type of ['deck', 'deck', 'deck-down', 'deck-down'])
        peer.ws.send(JSON.stringify({ type, seat: 99 }));
    await wait(() => tv.decks.length >= 2);
    assert.deepEqual(tv.decks, [{ type: 'deck', seat }, { type: 'deck-down', seat }]);
    assert.deepEqual(player.decks, []);
    const zoom = (seq, focusZoom) => player.ws.send(JSON.stringify({ type: 'input', commands: [
      { seq, focusZoom, outside: true, fwd: 0, right: 0, yaw: 0, pitch: 0 },
    ] }));
    send(tv, pose);
    zoom(1, 50);
    await wait(() => tv.zooms?.length);
    assert.deepEqual(tv.zooms, [[player.welcome.seat, 2.5, true]]);
    assert.equal(viewer.zooms, undefined);
    assert.equal(fake.zooms, undefined);
    assert.equal(player.zooms, undefined);
    zoom(2, 1);
    await wait(() => tv.zooms?.length === 0);
    zoom(3, 1.8);
    await wait(() => tv.zooms?.length);
    send(tv, pose);
    await wait(() => tv.zooms?.length === 0); // no more inputs
    const room = app.rooms.get('origin');
    const actor = [...room.sessions.values()].find(r => r.seat === seat);
    const other = await connect('', originQuery.replace('&watch=1', ''));
    const relay = (peer, user, hostId, commentId, text) => {
      send(tv, pose);
      peer.ws.send(JSON.stringify({type:'tv-chat', user, hostId, commentId, text, seat:99, handle:'fake'}));
    };
    const first = ['whistlegraph','6747493538319287301','1234567891234567890','AeSeL add skates'];
    const second = ['rax.ac','7493858866959434757','1234567891234567891','/wave'];
    relay(tv, ...first);
    await wait(() => other.chat.length === 1);
    assert.equal(other.chat[0].seat, -1); // no signed-in host
    Object.assign(actor, { signedIn:true, accountId:'test', handle:'jeffrey', colors:['blue'] });
    await delay(720);
    relay(fake, ...second);
    relay(tv, 'rax.ac', '999', '1234567891234567892', 'aesel fake task');
    await wait(() => other.chat.length === 2);
    assert.equal(other.chat[1].seat, -1);
    assert.deepEqual(deliveries, []);
    await delay(720);
    first[2] = '1234567891234567893';
    relay(tv, ...first);
    await wait(() => other.voices.length === 1);
    await delay(720);
    relay(tv, ...first); // duplicate id cannot speak twice
    relay(tv, ...second); // literal text, never an emote command
    await wait(() => [other, player, tv].every(p => p.voices.length === 2));
    for (const peer of [other, player, tv]) {
      const said = peer.chat.filter(m => m.source === 'tiktok-host');
      assert.equal(said.length, 2);
      for (const [i, line] of said.entries()) {
        assert.equal(line.handle, 'jeffrey');
        assert.equal(line.seat, seat);
        assert.deepEqual(line.colors, ['blue']);
        assert.equal(peer.voices[i].seat, seat);
        assert.equal(peer.voices[i].voiceId, line.voiceId);
        assert.ok(peer.voices[i].words.length);
      }
    }
    player.ws.send(JSON.stringify({type:'say',text:'quiet here'}));
    await wait(() => other.voices.length === 3);
    assert.deepEqual(deliveries.map(d => d.from), ['AeSeL add skates','/wave','quiet here']);
    assert.ok(deliveries.every(d => d.provider === 'jeffrey' && d.speed === .92 &&
      d.style === .08 && d.stability === .75 && d.withTimestamps));
    await delay(720);
    relay(tv, 'rax.ac', second[1], '1234567891234567894', 'aesel scatter items on the rim');
    await wait(() => other.voices.length === 4);
    const q = await http('http://127.0.0.1:' + app.server.address().port + '/aesel/queue?status=all',
      {headers:{Authorization:'Bearer keeper'}});
    assert.equal(q.status, 200);
    const {asks} = await q.json();
    assert.deepEqual(asks.map(a => [a.task,a.source,a.room,a.from]), [
      ['add skates','tiktok','origin','jeffrey'],
      ['scatter items on the rim','tiktok','origin','jeffrey'],
    ]);
    for (const a of asks) {
      const receipt = m => m.name === 'Aesel' && m.text.includes(a.id.slice(0,6));
      assert.equal(player.chat.filter(receipt).length, 1);
      assert.ok(![tv,viewer,other,fake].some(peer => peer.chat.some(receipt)));
    }
    tv.ws.close();
    await wait(() => !viewer.beyond.tvEye);
  } finally {
    for (const ws of sockets) ws.close();
    await app.close();
  }
});

test('external labels keep joined emoji, scripts and flags without granting identity', () => {
  assert.equal(viewerName('@星 🌍 🇯🇵'), '星 🌍 🇯🇵');
  assert.equal(viewerName('👩🏿‍🎨'.repeat(30)), '👩🏿‍🎨'.repeat(24));
  assert.equal(viewerName('@@host\u202e!'), 'host');
  assert.equal(viewerName('\u200d\ufe0f\n @'), '');
});

test('reconnected cameras can only relay a recent comment once per viewer', () => {
  const fresh = freshComments();
  assert.ok(fresh('Alex', 'hi', 0));
  assert.equal(fresh('alex', 'ＨＩ', 8000), false);
  assert.ok(fresh('Blair', 'hi', 9000));
  assert.ok(fresh('Alex', 'hello', 10000));
  assert.ok(fresh('Alex', 'hi', 120000));
});
