// 🎨 A pad's chosen colour (pad-colour.mjs): what it is kept by, what the prompt takes, and what it does to the drawing.
import assert from 'node:assert/strict';
import { test } from 'node:test';
import { padArt } from '../pad-art.mjs';
import { PAD_COLOURS, colourOf, markInk, padColour, padCommand, padKey, setPadColour, tintArt } from '../pad-colour.mjs';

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
