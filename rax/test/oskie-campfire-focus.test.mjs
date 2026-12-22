import test from 'node:test';
import assert from 'node:assert/strict';
import { campfireTarget } from '../panel.mjs';
import { OSKIE_PANEL } from '../bowl-walk.mjs';

test('focused Oskie takes priority inside the Sad Campfire facing cone', () => {
  assert.equal(campfireTarget(OSKIE_PANEL), null);
});

test('direct Sad Campfire aim still activates the stone without a focused display', () => {
  assert.equal(campfireTarget(null), 'campfire');
  assert.equal(campfireTarget(false), 'campfire');
  assert.equal(campfireTarget(undefined), 'campfire');
});
