// 🎨 A pad's chosen colour (pad-colour.mjs): what it is kept by, what the prompt takes, and what it does to the drawing.
import assert from 'node:assert/strict';
import { test } from 'node:test';
import { padArt } from '../pad-art.mjs';
import { PAD_COLOURS, adoptPadColour, colourOf, markInk, padColour, padCommand, padKey, padNames, setPadColour, tintArt } from '../pad-colour.mjs';

const XBOX = 'Xbox Wireless Controller (STANDARD GAMEPAD Vendor: 045e Product: 0b13)';
const store = () => { const m = new Map(); return { getItem: k => m.get(k) ?? null, setItem: (k, v) => m.set(k, String(v)) }; };

test('two pads of one model are kept apart by the browser\'s index, or by the machine\'s own name for them', () => {
  assert.equal(padKey({ id: XBOX, index: 0 }), '045e:0b13#0');
  assert.equal(padKey({ id: XBOX, index: 1 }), '045e:0b13#1');
  assert.equal(padKey({ id: 'Some Pad', index: 2 }), 'some pad#2');
  assert.equal(padKey({ id: XBOX, index: 1 }, 'a1b2'), 'pad:a1b2');
});

test('a colour is a name it is sold in, a plain word, or #rrggbb', () => {
  assert.equal(colourOf('Shock  Blue'), PAD_COLOURS['shock blue']);
  assert.equal(colourOf('red'), PAD_COLOURS['pulse red']);
  assert.equal(colourOf('#10ff20'), 0x10ff20);
  assert.equal(colourOf('plaid'), null);
});

test('the prompt takes `pad <colour>` and nothing else', () => {
  assert.deepEqual(padCommand('pad blue'), { said: 'blue' });
  assert.deepEqual(padCommand('Pad colour Robot White'), { said: 'robot white' });
  assert.deepEqual(padCommand('pad off'), { said: 'off' });
  assert.equal(padCommand('pad a tower of pads'), null); // (a thing to build, not a colour)
  assert.equal(padCommand('paddle'), null);
});

test('chosen once, kept for that pad and no other; off forgets it', () => {
  const s = store(), one = { id: XBOX, index: 0 }, two = { id: XBOX, index: 1 };
  assert.equal(padColour(one, s), null);
  assert.equal(setPadColour(one, 'shock blue', s), PAD_COLOURS['shock blue']);
  setPadColour(two, 'robot white', s);
  assert.equal(padColour(one, s), PAD_COLOURS['shock blue']);
  assert.equal(padColour(two, s), PAD_COLOURS['robot white']);
  assert.deepEqual(JSON.parse(s.getItem('rax:pad-colours')), { '045e:0b13#0': PAD_COLOURS['shock blue'], '045e:0b13#1': PAD_COLOURS['robot white'] });
  setPadColour(one, 'off', s);
  assert.equal(padColour(one, s), null);
  assert.equal(padColour(two, s), PAD_COLOURS['robot white']);
  assert.equal(padColour({ id: '', index: 0 }, s), null);
});

// (2026-12-06: the FF1's bridge names the physical pad, client.mjs pollPads publishes the names as raxPadKeys.)
test('the machine\'s names: one for each bound pad whose row has a well-made id, none for a row without', () => {
  const rows = [{ key: 'input31', mask: 0, level: 80, id: '1a2b3c4d' }, { key: 'input32', mask: 1, level: null, id: '99aabbcc' }, { key: 'input40', mask: 0 }, { key: 'input41', id: 'AA:BB:CC:DD:EE:FF' }];
  assert.deepEqual(padNames(new Map([[0, 'input32'], [1, 'input31']]), rows), { 0: '99aabbcc', 1: '1a2b3c4d' });
  assert.deepEqual(padNames(new Map([[0, 'input40'], [2, 'input41'], [3, 'gone']]), rows), {}, 'an old bridge, an address, a row that left: no name, the index key stands');
  assert.deepEqual(padNames(new Map(), rows), {});
});

test('a named pad keeps its colour whichever index it wakes at, and takes over once what was kept under its index', (t) => {
  const s = store(), blue = PAD_COLOURS['shock blue'], white = PAD_COLOURS['robot white'];
  setPadColour({ id: XBOX, index: 0 }, 'blue', s);
  setPadColour({ id: XBOX, index: 1 }, 'white', s);
  // The bridge arrives: the pad at 0 is 1a2b3c4d, the pad at 1 is 99aabbcc.
  assert.equal(adoptPadColour({ id: XBOX, index: 0 }, '1a2b3c4d', s), true);
  assert.equal(adoptPadColour({ id: XBOX, index: 1 }, '99aabbcc', s), true);
  assert.deepEqual(JSON.parse(s.getItem('rax:pad-colours')), { 'pad:1a2b3c4d': blue, 'pad:99aabbcc': white });
  assert.equal(adoptPadColour({ id: XBOX, index: 0 }, '1a2b3c4d', s), false, 'once');
  // Woken the other way round after a restart: each is still its own colour.
  globalThis.raxPadKeys = { 0: '99aabbcc', 1: '1a2b3c4d' };
  t.after(() => { delete globalThis.raxPadKeys; });
  assert.equal(padColour({ id: XBOX, index: 0 }, s), white);
  assert.equal(padColour({ id: XBOX, index: 1 }, s), blue);
  // A choice made now is the pad's, not the index's; and the pad gone from the names is the index again, which gave its colour up.
  setPadColour({ id: XBOX, index: 0 }, 'red', s);
  assert.equal(JSON.parse(s.getItem('rax:pad-colours'))['pad:99aabbcc'], PAD_COLOURS.red);
  delete globalThis.raxPadKeys[0];
  assert.equal(padColour({ id: XBOX, index: 0 }, s), null);
  // A pad that already has its own colour leaves the index's alone; a third pad then takes that.
  setPadColour({ id: XBOX, index: 0 }, 'green', s);
  assert.equal(adoptPadColour({ id: XBOX, index: 0 }, '99aabbcc', s), false);
  assert.equal(adoptPadColour({ id: XBOX, index: 0 }, '0badf00d', s), true);
  assert.deepEqual(JSON.parse(s.getItem('rax:pad-colours')), { 'pad:1a2b3c4d': blue, 'pad:99aabbcc': PAD_COLOURS.red, 'pad:0badf00d': PAD_COLOURS.green });
  assert.equal(adoptPadColour({ id: XBOX, index: 0 }, null, s), false);
});

test('the drawing wears it: the body in the colour, a held button still lit, an unchosen pad as it was', () => {
  const art = padArt(XBOX, 'standard', ['A']);
  assert.equal(tintArt(art, null), art);
  const white = tintArt(art, PAD_COLOURS['robot white']), black = tintArt(art, PAD_COLOURS['carbon black']);
  assert.equal(white.ink.o, PAD_COLOURS['robot white']);
  assert.equal(white.ink.A, 0xffffff);
  assert.equal(white.ink.B, art.ink.B);
  assert.notEqual(white.ink['+'], black.ink['+'], 'the d-pad stands off a pale shell and a dark one');
  assert.equal(white.rows, art.rows);
});

test('on the dark bar a dark shell is lifted, a bright one is itself, none is the bar\'s own', () => {
  assert.equal(markInk(PAD_COLOURS['electric volt']), PAD_COLOURS['electric volt']);
  assert.notEqual(markInk(PAD_COLOURS['carbon black']), PAD_COLOURS['carbon black']);
  assert.equal(markInk(null, 0x123456), 0x123456);
});

test('a pad colour is kept with the handle, across a restart, and forgotten by word', async () => {
  const { ScoreStore } = await import('../scores.mjs');
  const { mkdtemp } = await import('node:fs/promises');
  const { tmpdir } = await import('node:os');
  const { join } = await import('node:path');
  const dir = await mkdtemp(join(tmpdir(), 'rax-pad-'));
  const a = new ScoreStore(dir);
  await a.load();
  assert.equal(a.padOf('tester'), null);
  assert.equal(a.setPad('Tester', 0x1f6fe0), 0x1f6fe0);
  assert.equal(a.setPad('not a handle!', 5), null);
  await a.close();
  const b = new ScoreStore(dir);
  await b.load();
  assert.equal(b.padOf('TESTER'), 0x1f6fe0);
  assert.equal(b.setPad('tester', null), null);
  assert.equal(b.padOf('tester'), null);
  assert.equal(b.setPad('tester', 0x1000000), null);
  await b.close();
});
