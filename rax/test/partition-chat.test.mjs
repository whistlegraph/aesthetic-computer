import test from 'node:test';
import assert from 'node:assert/strict';
import { PARTITION_CHAT_MAX, stamp, stamped, isStamped, plain, heardLine, subOf, partitionChat } from '../partition-chat.mjs';

test('a line said in a partition carries where its body stood, within AC\'s cap', () => {
  assert.equal(stamp({ x: 63.46, y: 1.7, z: -2.2 }), 'rax 63.5,1.7,-2.2');
  assert.equal(stamp({ x: 64, y: 0, z: -0.04 }), 'rax 64,0,0');
  assert.equal(stamped('hej  alle', { x: 63.5, y: 1.7, z: -2.2 }), 'hej alle rax 63.5,1.7,-2.2');
  const long = stamped('a'.repeat(140), { x: -1234.5, y: 99.9, z: 1234.5 });
  assert.equal(long.length, PARTITION_CHAT_MAX);
  assert.ok(long.endsWith(' rax -1234.5,99.9,1234.5'), 'the words give way, not the stamp');
  assert.equal(stamped('   ', { x: 0, y: 0, z: 0 }), '');
  for (const yes of ['hej rax 63.5,1.7,-2.2', 'rax 0,0,0', long]) assert.equal(isStamped(yes), true, yes);
  for (const no of ['hej', 'rax 63.5,1.7', 'rax 1,2,3 hej', 'thorax 1,2,3', 'rax 1,2,3.45']) assert.equal(isStamped(no), false, no);
});

test('what is said in AC\'s room becomes a line of rax\'s buffer; a deleted one and one from a partition do not', () => {
  assert.equal(plain('går vi på øl? Ærø — “ja”…'), 'gaar vi paa oel? Aeroe - "ja"...');
  assert.equal(plain('hej 🔔🔔 你好 du'), 'hej * * du');
  assert.deepEqual(heardLine({ from: '@snakes', text: 'vi ses måske', when: 'x' }), { handle: 'snakes', name: null, text: 'vi ses maaske' });
  assert.deepEqual(heardLine({ from: 'a viewer', via: 'youtube', text: 'hi' }), { handle: null, name: 'aviewer', text: 'hi' }, 'a relayed guest is a name, not a handle');
  assert.equal(heardLine({ from: '@gone', text: '[deleted]', deleted: true }), null);
  assert.equal(heardLine({ from: '@alki', text: 'hej rax 63.5,1.7,-2.2' }), null, 'heard from rax already');
  assert.equal(heardLine({ from: '@e', text: '   ' }), null);
  assert.equal(heardLine(null), null);
});

// A stand-in for the chat server's socket: what was sent, and a way to say things to the page.
function fakeSocket() {
  const made = [];
  class Socket {
    constructor(url) { this.url = url; this.sent = []; this.closed = false; made.push(this); }
    send(data) { this.sent.push(JSON.parse(data)); }
    close() { this.closed = true; }
    hear(type, content) { this.onmessage?.({ data: JSON.stringify({ type, content: typeof content === 'object' ? JSON.stringify(content) : content }) }); }
  }
  return { Socket, made };
}
const jwt = (sub) => `x.${Buffer.from(JSON.stringify({ sub })).toString('base64url')}.y`;

test('only a new external message can be spoken, excluding history, notices and stamped echoes', () => {
  const { Socket, made } = fakeSocket(), spoken = [];
  const join = partitionChat({Socket, heard: (line, live) => { if (live) spoken.push(line); }});
  join.tick({host:'chat-clock.aesthetic.computer'});
  made[0].hear('connected', {messages:[{from:'@a',text:'earlier'}]});
  made[0].hear('message', {from:'@a',text:'now'});
  made[0].hear('message', {from:'@a',text:'again rax 1,2,3'});
  made[0].hear('muted', {});
  assert.deepEqual(spoken,[{handle:'a',name:null,text:'now'}]);
  join.close();
});

test('partition-chat: the room is heard only while in the partition, and a line is said there as the page\'s own account', async () => {
  const { Socket, made } = fakeSocket(), heard = [];
  let token = jwt('auth0|ada'), clock = 0;
  const join = partitionChat({ Socket, heard: (l) => heard.push(l), token: async () => token, now: () => clock, fetch: async () => { throw new Error('not asked'); } });
  join.tick(null);
  assert.equal(made.length, 0, 'no partition, no socket');
  assert.equal(await join.say('hej', { x: 1, y: 2, z: 3 }), 'no-join');
  const chat = {room:'laer-klokken',host:'chat-clock.aesthetic.computer'};
  join.tick(chat); join.tick(chat);
  assert.equal(made.length, 1, 'one socket');
  assert.equal(made[0].url, 'wss://chat-clock.aesthetic.computer');
  assert.deepEqual(made[0].sent, [], 'coming in says nothing: no token is sent to listen');
  made[0].onopen();
  made[0].hear('connected', { messages: [{ from: '@a', text: 'one' }, { from: '@b', text: 'two rax 1,2,3' }, { from: '@c', text: 'three' }, { from: '@d', text: 'four' }, { from: '@e', text: 'fem på' }] });
  assert.deepEqual(heard.map((l) => l.text), ['three', 'four', 'fem paa'], 'the last few on coming in, none of them from a partition');
  made[0].hear('message', { from: '@snakes', text: 'hej tårn' });
  made[0].hear('message', { from: '@ada', text: 'hej rax 63.5,1.7,-2.2' });
  made[0].hear('message:hearts', { for: 'x' });
  assert.deepEqual(heard.slice(3), [{ handle: 'snakes', name: null, text: 'hej taarn' }], 'heard as said; the page\'s own line is not heard twice');
  // Out: with the token and its account, and where the body stood.
  assert.equal(await join.say('hej fra taarnet', { x: 63.46, y: 1.7, z: -2.2 }), 'sent');
  assert.deepEqual(made[0].sent, [{ type: 'chat:message', content: { text: 'hej fra taarnet rax 63.5,1.7,-2.2', token, sub: 'auth0|ada' } }]);
  assert.equal(await join.say('  ', { x: 0, y: 0, z: 0 }), 'empty');
  // No sign-in: heard here, not said there, and told so once.
  token = null;
  assert.equal(await join.say('psst', { x: 0, y: 0, z: 0 }), 'no-sign-in');
  assert.equal(await join.say('psst', { x: 0, y: 0, z: 0 }), 'no-sign-in');
  assert.equal(made[0].sent.length, 1);
  assert.equal(heard.filter((l) => l.name === 'partition-chat').length, 1);
  // The chat server's refusal is said.
  made[0].hear('unauthorized', { message: 'Please login and/or subscribe.' });
  assert.match(heard.at(-1).text, /not sent on/);
  // Leaving the partition closes it; coming back opens another.
  join.tick(null);
  assert.equal(made[0].closed, true);
  made[0].hear?.('message', { from: '@late', text: 'too late' });
  assert.equal(heard.some((l) => l.text === 'too late'), false, 'nothing is heard after leaving');
  join.tick(chat);
  assert.equal(made.length, 2);
  // A dropped socket is tried again, not at once.
  made[1].onclose();
  join.tick(chat);
  assert.equal(made.length, 2);
  clock += 6000; join.tick(chat);
  assert.equal(made.length, 3);
});

test('the account a token is for: off the token, else asked of the sign-in service', async () => {
  assert.equal(await subOf(jwt('auth0|ada'), async () => { throw new Error('not asked'); }), 'auth0|ada');
  const asked = [];
  assert.equal(await subOf('opaque', async (url, o) => { asked.push([url, o.headers.Authorization]); return { ok: true, json: async () => ({ sub: 'auth0|bo' }) }; }), 'auth0|bo');
  assert.deepEqual(asked, [['https://aesthetic.us.auth0.com/userinfo', 'Bearer opaque']]);
  assert.equal(await subOf('opaque', async () => ({ ok: false })), null);
  assert.equal(await subOf('opaque', async () => { throw new Error('down'); }), null);
});

