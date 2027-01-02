import test from 'node:test';
import assert from 'node:assert/strict';
import { AGAIN, EVERY, FRESH, KEEP, LONGEST, chatFeed, chatLines, chatQueue, chatText, chatValue } from './chat.mjs';

test('a comment is sent as plain words', () => {
  assert.equal(chatText('  nice   kickflip\n'), 'nice kickflip');
  assert.equal(chatText('<img src=x> hello‮!'), '<img src=x> hello !'); // (the caption test in monitor.mjs)
  assert.equal(chatText('ｆｕｌｌ width'), 'full width');
  assert.equal(Array.from(chatText('é'.repeat(300))).length, LONGEST);
  assert.equal(chatText('do a #360 | now'), 'do a 360 now', 'the room keeps "#" and "|" for itself');
});
test('a name called out loses the name, and nothing of who wrote it is sent', () => {
  assert.equal(chatText('@some.body nice one'), 'nice one');
  assert.equal(chatText('hey @x_y do a flip'), 'hey do a flip');
  assert.equal(chatText('@onlyaname'), null);
  const line = chatQueue({ now: () => 5e12, name: () => 'k3f9a1' }).add('hello', 'viewer_name');
  assert.deepEqual(line, { id: 'k3f9a1', at: 5e9, service: 'tiktok', text: 'hello' });
  assert.equal(chatValue([line]), 'k3f9a1 5000000000 tiktok hello');
});
test('a comment that names a way off Roblox is not sent', () => {
  for (const off of ['see https://example.com', 'www.example.com', 'go to rax.ac now', 'example dot com is example.io',
    'join my discord', 'add me on snap', 'my insta is cool', 'follow me', 'dm me', 'text me later', 'whats app?', 'i am on Tik Tok',
    'call 555 867 5309', '+1 (213) 555-0100', 'my username is x', 'check my bio', 'e-mail me', 'YouTube channel'])
    assert.equal(chatText(off), null, off);
  for (const fine of ['that was a 360', 'score is 12 to 3', 'so cool...wow', 'snapped the board', 'rain at 3.5 mm'])
    assert.equal(chatText(fine), fine, fine);
});
test('no words, a command, or not a string: not sent', () => {
  for (const bad of ['', '   ', '🛹🛹', '?!', '/tiktok off', ' /live on', '\u0000\u0007', 12, null, undefined, {}])
    assert.equal(chatText(bad), null, String(bad));
});
test('one each 700 ms, and the same words from the same viewer not twice in two minutes', () => {
  let time = 1e12, n = 0;
  const queue = chatQueue({ now: () => time, name: () => 'id' + n++ });
  assert.ok(queue.add('hello', 'a'));
  assert.equal(queue.add('again', 'a'), null, 'too soon');
  time += EVERY;
  assert.equal(queue.add('Hello', 'A'), null, 'said already');
  assert.ok(queue.add('hello', 'b'), 'another viewer may say it');
  time += AGAIN;
  assert.ok(queue.add('hello', 'a'), 'and the first again, two minutes on');
  assert.equal(queue.add('join my discord', 'c'), null);
});
test('the item is the last six lines, and none older than a minute', () => {
  let time = 1e12, n = 0;
  const queue = chatQueue({ now: () => time, name: () => 'n' + n++ });
  assert.equal(queue.value(), '');
  for (let i = 0; i < 8; i++) { queue.add('line ' + i, 'v'); time += 1000; }
  assert.equal(queue.lines().length, KEEP);
  assert.equal(queue.value().split('\n')[0], 'n2 1000000002 tiktok line 2');
  assert.deepEqual(chatLines(queue.value(), time).map(l => l.text), [2, 3, 4, 5, 6, 7].map(i => 'line ' + i), 'and read back');
  time += (FRESH - 2) * 1000 + 999;
  assert.deepEqual(queue.lines().map(l => l.text), ['line 7']);
  time += 1000;
  assert.equal(queue.value(), '');
});
test('a line by hand joins the lines already there', () => {
  const now = 1e12, queue = chatQueue({ now: () => now, name: () => 'new' });
  queue.add('mine');
  queue.take(chatLines('old 999999990 tiktok theirs\nbad line\nstale 999999000 tiktok gone\nx 999999990 web no', now));
  assert.equal(queue.value(), 'old 999999990 tiktok theirs\nnew 1000000000 tiktok mine');
  assert.deepEqual(chatLines(42), []);
});
test('writes are gathered: the whole item, at most once each two seconds', async () => {
  let time = 1e12;
  const puts = [], timers = [];
  const say = chatFeed(value => { puts.push(value); }, { queue: chatQueue({ now: () => time, name: () => 'i' + time % 1e5 }), now: () => time, later: (run, ms) => timers.push({ run, at: time + ms }) });
  const run = async () => { for (const t of timers.splice(0)) { time = Math.max(time, t.at); t.run(); } await null; await null; };
  assert.ok(say('one', 'a'));
  assert.equal(timers.length, 1);
  assert.equal(timers[0].at, time, 'the first is written at once');
  await run();
  assert.equal(puts.length, 1);
  time += 800; say('two', 'a');
  time += 800; say('three', 'a');
  assert.equal(say('see www.example.com', 'a'), null);
  assert.equal(timers.length, 1, 'one write is waiting for both');
  assert.equal(timers[0].at, 1e12 + 2000);
  await run();
  assert.equal(puts.length, 2);
  assert.equal(puts[1].split('\n').length, 3);
  // A write that fails is a write missed, and the next is still made.
  const failing = chatFeed(() => { throw Error('offline'); }, { now: () => time, later: run => run() });
  assert.ok(failing('still here', 'a'));
  await null; await null;
});
