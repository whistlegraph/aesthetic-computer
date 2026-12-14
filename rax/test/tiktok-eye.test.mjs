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
    const connect = async (suffix = '') => {
      const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?' + originQuery + suffix);
      sockets.push(ws);
      const peer = {ws, chat:[]};
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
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
    assert.deepEqual(viewer.beyond.drones, []);
    const comment = peer => peer.ws.send(JSON.stringify({ type:'tv-chat', user:'guest', text:'hi\nthere', handle:'jeffrey', seat:0 }));
    comment(fake);
    comment(viewer);
    comment(tv);
    comment(tv);
    await wait(() => viewer.chat.length);
    await delay(80);
    assert.deepEqual(viewer.chat, [{type:'said', seat:-1, name:'TikTok @guest', text:'hi there'}]);
    send(tv, [null, 1, 2, 3, 4]);
    await delay(180);
    assert.deepEqual(viewer.beyond.tvEye, pose);
    await wait(() => !viewer.beyond.tvEye);
    send(tv, [4, 3, 2, 1, 0]);
    await wait(() => viewer.beyond.tvEye?.[0] === 4);
    tv.ws.close();
    await wait(() => !viewer.beyond.tvEye);
  } finally {
    for (const ws of sockets) ws.close();
    await app.close();
  }
});
