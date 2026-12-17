import test from 'node:test';
import assert from 'node:assert/strict';
import { EMOTES, EMOTE_MOST, emoteOf, emoteWeight, emoteArm, mouthPose, speechMouth } from '../emotes.mjs';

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

test('the face reacts to movement, health and the timed gestures of each player', () => {
  const p = { alive:true, onGround:true, health:100 };
  const pose = (changes, reaction) => mouthPose({...p, ...changes}, 2000, reaction, 100);
  assert.equal(pose({}), 'smile');
  assert.equal(pose({onGround:false, vy:5}), 'gasp');
  assert.equal(pose({onGround:false, vy:-9, swimming:true}), 'smile');
  assert.equal(pose({health:20}), 'frown');
  assert.equal(pose({}, {grinAt:1000}), 'grin');
  assert.equal(pose({}, {grinAt:800}), 'smile');
  assert.equal(pose({}, {hurtAt:1900, grinAt:1700}), 'wince');
  assert.equal(pose({}, {hurtAt:1400}), 'smile');
  assert.equal(pose({alive:false, health:0}), 'flat');
  for (const name of ['cheer', 'wave', 'clap']) {
    const emote = {name, at:100, until:200};
    assert.equal(pose({emote}), name === 'cheer' ? 'cheer' : 'grin');
    assert.equal(mouthPose({emote}, 0, null, 200), 'smile');
  }
});

test('speech opens and closes between word boundaries and preserves episode lip sync', () => {
  const word = {s:1, e:1.4};
  assert.equal(speechMouth(word,.99), null);
  assert.equal(speechMouth(word,1), 'flat');
  assert.equal(speechMouth(word,1.05), 'talk');
  assert.equal(speechMouth(word,1.10), 'gasp');
  assert.equal(speechMouth(word,1.20), 'flat');
  assert.equal(speechMouth(word,1.30), 'gasp');
  assert.equal(speechMouth(word,1.40), null);
  assert.equal(mouthPose({}, 0, null, 0, 'talk'), 'talk');
  assert.equal(mouthPose({episodeRole:'host', mouth:3}, 0, null, 0, 'talk'), 3);
});
