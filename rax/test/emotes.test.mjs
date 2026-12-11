import test from 'node:test';
import assert from 'node:assert/strict';
import { EMOTES, EMOTE_MOST, emoteOf, emoteWeight, emoteArm } from '../emotes.mjs';

test('chat lines ask for emotes, and nothing else does', () => {
  assert.equal(emoteOf('/wave'), 'wave');
  assert.equal(emoteOf('  /CHEER '), 'cheer');
  assert.equal(emoteOf('wave'), null);
  assert.equal(emoteOf('/wave at you'), null);
  assert.equal(emoteOf('/constructor'), null);
  assert.equal(emoteOf(undefined), null);
});

test('an emote eases in and out and holds in between', () => {
  assert.equal(emoteWeight(-0.1, 2), 0);
  assert.equal(emoteWeight(0, 2), 0);
  assert.equal(emoteWeight(1, 2), 1);
  assert.ok(emoteWeight(0.1, 2) > 0 && emoteWeight(0.1, 2) < 1);
  assert.ok(emoteWeight(1.9, 2) > 0 && emoteWeight(1.9, 2) < 1);
  assert.equal(emoteWeight(2.01, 2), 0);
});

test('every emote keeps each hand inside the arm, and one-armed ones leave the left alone', () => {
  for (const name of Object.keys(EMOTES)) {
    for (const side of [1, -1]) {
      for (let t = 0; t <= EMOTE_MOST; t += 0.05) {
        const arm = emoteArm(name, side, t, [0.3, 0.1, -0.95]);
        if (EMOTES[name].arms === 1 && side === -1) { assert.equal(arm, null); continue; }
        assert.ok(arm, `${name} ${side}`);
        assert.ok(Math.hypot(...arm.hand) < 0.58, `${name} at ${t.toFixed(2)} reaches ${Math.hypot(...arm.hand).toFixed(3)}`);
        assert.ok(Math.hypot(...arm.pole) > 0.1);
      }
    }
  }
});

test('the room keeps an emote on the body, for a living body only', async () => {
  const { Match } = await import('../match.mjs');
  const match = new Match();
  const seat = match.join();
  const p = match.seats[seat].player;
  p.alive = true;
  assert.equal(match.emote(seat, 'wave'), true);
  assert.equal(p.emote.name, 'wave');
  assert.equal(p.emote.until - p.emote.at, Math.round(EMOTES.wave.seconds * 60));
  assert.equal(match.emote(seat, 'cheer', 99), true);
  assert.equal(p.emote.until - p.emote.at, EMOTE_MOST * 60);
  assert.equal(match.emote(seat, 'toString'), false);
  p.alive = false;
  assert.equal(match.emote(seat, 'clap'), false);
});

test('a tap reaches out to a shoulder just ahead and goes in on it twice, with the right hand only', async () => {
  const { emoteArm, EMOTES } = await import('../emotes.mjs');
  assert.ok(EMOTES.tap && EMOTES.tap.arms === 1);
  assert.equal(emoteArm('tap', -1, 0.5), null);
  const at = (t) => emoteArm('tap', 1, t).hand;
  for (let t = 0; t <= EMOTES.tap.seconds; t += 0.05) assert.ok(Math.hypot(...at(t)) < 0.58, `inside the reach at ${t}`);
  assert.ok(at(0.5)[0] > at(0.65)[0] + 0.03 && at(0.8)[0] > at(0.65)[0] + 0.03, 'in at 0.5 s and 0.8 s');
  assert.ok(at(0.5)[2] < at(0.65)[2], 'and down on it');
});
