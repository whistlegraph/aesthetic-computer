import test from 'node:test';
import assert from 'node:assert/strict';
import { buildMarquee, laklokFeed } from '../laklok-marquee.mjs';
import { WALK } from '../bowl-walk.mjs';

function room() {
  let now = 0;
  const sockets = [];
  class Socket {
    constructor(url) {
      assert.equal(url, 'wss://chat-clock.aesthetic.computer');
      sockets.push(this);
    }
    send() { assert.fail('the marquee must never post'); }
    close() { this.closed = true; }
    sendPacket(type, content) {
      this.onmessage({ data: JSON.stringify({ type, content: JSON.stringify(content) }) });
    }
  }
  const feed = laklokFeed({ Socket, now: () => now });
  feed.tick(false);
  assert.equal(sockets.length, 0);
  feed.tick(true);
  const socket = sockets[0];
  socket.onopen();
  return { feed, socket, sockets, advance: ms => { now += ms; feed.tick(true); } };
}

test('the bowl shows the latest public Laklok line, follows edits and removes deletions', () => {
  const { feed, socket } = room();
  socket.sendPacket('connected', { messages: [
    { id: 'a', from: 'a', text: 'hej' }, { id: 'b', from: '@b', text: 'sø' },
    { id: 'c', text: 'gone', deleted: true }, { id: 'd', text: 'echo rax 1,2,3' }
  ] });
  assert.deepEqual(feed.line, { id: 'b', who: '@b', text: 'soe' });
  const prev = feed.line;
  socket.sendPacket('message:edit', { id: 'a', text: 'hello' });
  assert.equal(feed.line, prev);
  socket.sendPacket('message', { id: 'e', from: 'cat', text: 'meow' });
  socket.sendPacket('message:edit', { id: 'e', text: 'purr' });
  assert.deepEqual(feed.line, { id: 'e', who: '@cat', text: 'purr' });
  socket.sendPacket('message:delete', { id: 'e' });
  assert.equal(feed.line, prev);
  socket.sendPacket('message:delete', { id: 'b' });
  assert.equal(feed.line.text, 'hello');
  socket.sendPacket('connected', { messages: [] });
  assert.ok(!feed.line);
});

test('a dropped feed clears, retries once and closes on leaving the bowl', () => {
  const { feed, socket, sockets, advance } = room();
  socket.sendPacket('message', { id: 'one', text: 'a'.repeat(300) });
  assert.equal(feed.line.text.length, 128);
  socket.onclose();
  assert.ok(!feed.line);
  advance(4999);
  assert.equal(sockets.length, 1);
  advance(1);
  sockets[1].onopen();
  assert.ok(!feed.line);
  feed.tick(false);
  assert.ok(sockets[1].closed);
  assert.equal(sockets[1].onmessage, null);
});

test('the curved LED strip stays inside the existing handrail at both message limits', () => {
  for (const text of ['a', 'W'.repeat(128)]) {
    const mesh = buildMarquee({ who: '@test', text });
    assert.ok(mesh.length > 2 * WALK.cells * 36);
    for (let i = 0; i < mesh.length; i += 6) {
      const r = Math.hypot(mesh[i], mesh[i + 2]);
      assert.ok(r < WALK.railAt && r > WALK.railAt - .12);
      assert.ok(mesh[i+1] > WALK.y && mesh[i+1] < WALK.y + WALK.rail);
    }
  }
});
