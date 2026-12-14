import { freshComments, viewerName } from '../tiktok-chat.mjs';
import test from 'node:test';
import assert from 'node:assert/strict';
import { generateKeyPairSync, sign } from 'node:crypto';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { originQuery } from '../spectator-state.mjs';

test('only a signed TV camera has a gold eye, with no seat or drone', {timeout: 12000}, async () => {
  const { publicKey, privateKey } = generateKeyPairSync('ed25519');
  const app = createRaxServer({ cameraKeys: [publicKey], guests: true, listHandles: async () => [] });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    const connect = async (suffix = '', query = originQuery) => {
      const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?' + query + suffix);
      sockets.push(ws);
      const peer = {ws, chat:[], decks:[]};
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'deck' || msg.type === 'deck-down') peer.decks.push(msg);
        if (msg.type === 'tv-zoom') peer.zooms = msg.list;
        if (msg.type === 'said') peer.chat.push(msg);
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
