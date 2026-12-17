import test from 'node:test';
import assert from 'node:assert/strict';
import { drawMarquee, laklokFeed } from '../laklok-marquee.mjs';
import { chamber, shaft } from '../midlife.mjs';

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

test('the shop shows the recent public Laklok lines, follows edits and removes deletions', () => {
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

test('a dropped feed clears, retries once and closes on leaving the shop', () => {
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

function render(display, state, now = 0, still = false) {
  const draws = [];
  const projector = { draw(mesh,x,y,z,yaw,pitch,unit) { draws.push({mesh,x,y,z,unit}); } };
  drawMarquee(projector, state, display, now, still);
  return draws;
}
const hall = {phase:'hall'};
const lines = [{who:'@otto', text:'See you on the roof!'}, {who:'@mira', text:'Hej'}];

test('only the two shop interiors have a sign, below the shirts and above the floor', () => {
  const display = {lines, flashUntil:520};
  for (const phase of ['sink','pull','fall','enter','exit','return']) {
    assert.deepEqual(render(display,{phase}),[]);
  }
  assert.deepEqual(render(null,hall),[]);
  for (const [kind,room,floor,shirt] of [['water',chamber,-chamber.height,-1.9],['air',shaft,shaft.exit.y,-5.35]]) {
    const [face,post] = render(display,{kind,...hall});
    assert.ok(post.z < face.z && face.z < room.end && post.z > room.end-.5);
    assert.equal(post.unit,face.unit);
    let left = Infinity, right = -Infinity;
    for (let i=0;i<face.mesh.length;i+=6) {
      const x = face.x + face.unit*face.mesh[i], y = face.y + face.unit*face.mesh[i+1];
      left = Math.min(left,x);
      right = Math.max(right,x);
      assert.ok(y > floor && y < shirt);
    }
    assert.equal(left,-room.width);
    assert.equal(right,room.width);
  }
});

test('the rim flashes independently of the cached posts and reduced motion holds the latest line', () => {
  const display = {lines,flashUntil:520};
  const [lit,first] = render(display,hall);
  const [normal,after] = render(display,hall,600);
  assert.notEqual(lit.mesh,normal.mesh);
  assert.equal(first.mesh,after.mesh);
  const [,moving] = render(display,hall,2100);
  assert.equal(first.mesh,moving.mesh);
  assert.ok(moving.x>first.x,'in the rack camera +X scrolls to the left');
  const [quiet,held] = render(display,hall,250,true);
  assert.equal(quiet.mesh,normal.mesh);
  assert.equal(held.x,first.x);
  assert.equal(render(display,hall,50000,true)[1].x,first.x);
});

test('full posts pass in order at a fixed dot pitch, then wrap without an empty wall', () => {
  const full = {who:'@'+'W'.repeat(20), text:'W'.repeat(128)};
  const display = {lines:[full,...lines,full]};
  const [,first] = render(display,hall);
  const meshes = new Set();
  let wrapped = false;
  for (let t=0;t<120000;t+=200) {
    const [, ...posts] = render(display,hall,t);
    assert.ok(posts.length);
    for (const post of posts) {
      assert.equal(post.unit,first.unit);
      meshes.add(post.mesh);
    }
    if (meshes.size===4 && posts[0].mesh===first.mesh) { wrapped = true; break; }
  }
  assert.equal(meshes.size,4);
  assert.ok(wrapped);
  let width = 0;
  for (let i=0;i<first.mesh.length;i+=6) width=Math.max(width,-first.mesh[i]);
  assert.ok(width>=128*6,'all 128 wide characters fit on the moving strip');
  const short = render({lines:[{who:'@a',text:'hi'}]},hall);
  assert.ok(short.length>3);
  assert.equal(short[1].mesh,short[2].mesh,'a short line repeats the same mesh');
});
