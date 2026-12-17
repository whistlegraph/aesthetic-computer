import test from 'node:test';
import assert from 'node:assert/strict';
import { buildMarquee, laklokFeed, marqueeBorder, marqueeRuns } from '../laklok-marquee.mjs';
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

test('the bowl shows the recent public Laklok lines, follows edits and removes deletions', () => {
  const { feed, socket } = room();
  socket.sendPacket('connected', { messages: [
    { id: 'a', from: 'a', text: 'hej' }, { id: 'b', from: '@b', text: 'sø' },
    { id: 'c', text: 'gone', deleted: true }, { id: 'd', text: 'echo rax 1,2,3' }
  ] });
  assert.deepEqual(feed.display, { flashUntil: 0, lines: [
    { id: 'b', who: '@b', text: 'soe' }, { id: 'a', who: '@a', text: 'hej' }
  ] });
  const prev = feed.display;
  socket.sendPacket('message:edit', { id: 'a', text: 'hello' });
  assert.notEqual(feed.display, prev);
  assert.equal(prev.lines[1].text, 'hej');
  assert.equal(feed.display.lines[1].text, 'hello');
  assert.equal(feed.display.flashUntil, 0);
  socket.sendPacket('message', { id: 'e', from: 'cat', text: 'meow' });
  socket.sendPacket('message:edit', { id: 'e', text: 'purr' });
  assert.deepEqual(feed.display.lines[0], { id: 'e', who: '@cat', text: 'purr' });
  socket.sendPacket('message:delete', { id: 'e' });
  assert.equal(feed.display.lines[0], prev.lines[0]);
  socket.sendPacket('message:delete', { id: 'b' });
  assert.equal(feed.display.lines[0].text, 'hello');
  socket.sendPacket('connected', { messages: [] });
  assert.equal(feed.display, null);
});

test('new arrivals flash once, with no pulse on repeats, edits, history or filtered posts', () => {
  const {feed, socket, advance} = room();
  const post = id => ({id, text: 'post ' + id});
  socket.sendPacket('connected', {messages: ['a','b','c','d','e','e'].map(post)});
  const ids = () => feed.display.lines.map(line => line.id).join('');
  assert.equal(ids(), 'edcb');
  const history = feed.display;
  socket.sendPacket('message', post('e'));
  socket.sendPacket('message', {id:'f', text:'[deleted]'});
  assert.equal(feed.display, history);
  advance(2400);
  socket.sendPacket('message', post('f'));
  const fresh = feed.display;
  assert.equal(ids(), 'fedc');
  assert.ok(fresh.flashUntil > 2400 && fresh.flashUntil < 3400);
  advance(100);
  socket.sendPacket('message', post('g'));
  assert.equal(ids(), 'gfed');
  assert.equal(feed.display.flashUntil, fresh.flashUntil);
  advance(1500);
  socket.sendPacket('message', post('g'));
  socket.sendPacket('message:edit', {id:'d',text:'changed'});
  assert.equal(feed.display.flashUntil, fresh.flashUntil);
  socket.sendPacket('message', post('h'));
  assert.ok(feed.display.flashUntil > 4000);
  socket.sendPacket('connected', {messages:[post('h')]});
  assert.equal(feed.display.flashUntil, 0);
});

test('a dropped feed clears, retries once and closes on leaving the bowl', () => {
  const { feed, socket, sockets, advance } = room();
  socket.sendPacket('message', { id: 'one', text: 'a'.repeat(300) });
  assert.equal(feed.display.lines[0].text.length, 128);
  socket.onclose();
  assert.ok(!feed.display);
  advance(4999);
  assert.equal(sockets.length, 1);
  advance(1);
  sockets[1].onopen();
  assert.ok(!feed.display);
  feed.tick(false);
  assert.ok(sockets[1].closed);
  assert.equal(sockets[1].onmessage, null);
});

test('the ticker slopes toward the reader between the two rail bars, even during a flash', () => {
  const lines = ['a', 'W'.repeat(128)].map(text => ({who:'@test', text}));
  for (const mesh of [buildMarquee(lines), marqueeBorder(false), marqueeBorder(true)]) {
    assert.ok(mesh.length >= WALK.cells * 36);
    for (let i = 0; i < mesh.length; i += 6) {
      const inset = WALK.railAt - Math.hypot(mesh[i], mesh[i+2]);
      const h = mesh[i+1] - WALK.y;
      assert.ok(h > .55 && h < WALK.rail - .07);
      assert.ok(inset > .06 && inset < .20);
      if (h > .88) assert.ok(inset < .1);
      if (h < .6) assert.ok(inset > .16);
    }
  }
});

test('multiple posts stay legible without compressing long messages into tiny dots', () => {
  const full = {who:'@' + 'W'.repeat(20), text:'W'.repeat(128)};
  const short = {who:'@b', text:'hey there'};
  const ink = run => run.body.letters.map(({ch}) => ch).join('');
  assert.equal(ink(marqueeRuns([full])[0]), full.text);
  const lines = [full,full,full,full];
  const runs = marqueeRuns(lines);
  assert.equal(ink(marqueeRuns([full, short])[1]), 'heythere');
  assert.ok(ink(runs[0]).endsWith('...'));
  assert.ok(Math.abs(ink(runs[0]).length - ink(runs[3]).length) <= 1);
  const columns = runs.reduce((sum, run) => sum + run.author.width + run.body.width + 22, 0);
  assert.ok(columns <= 2 * Math.PI * (WALK.railAt - .18) / .034);
  assert.ok(buildMarquee(lines).every(Number.isFinite));
});
