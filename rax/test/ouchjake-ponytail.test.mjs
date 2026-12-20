import test from 'node:test';
import assert from 'node:assert/strict';
import '../bin/ask-node.mjs';

const { hairStyle } = await import('../view.mjs');

test('OuchJake alone wears a high ponytail with a narrow tie and tapered tail', () => {
  const style = hairStyle('ouchjake');
  assert.ok(style);
  assert.equal(hairStyle('OuchJake'), style);
  assert.equal(style.rigid, true);
  for (const handle of ['ouchjake2', '@ouchjake', 'guest:ouchjake'])
    assert.equal(hairStyle(handle), null);
  assert.notEqual(style, hairStyle('cheese'));
  const { mesh, lift } = style;
  assert.ok(mesh.length > 0 && mesh.length % 18 === 0);
  assert.ok(mesh.every(Number.isFinite));
  let crown = 0, tie = 0, plume = 0, tip = 0, bottom = Infinity;
  for (let i = 0; i < mesh.length; i += 6) {
    const [x, y, z, r, g, b] = mesh.subarray(i, i + 6);
    assert.ok(z < .14 || y > 1.68);
    assert.ok(y < 2.15 + lift);
    if (z > -.15) crown = Math.max(crown, Math.abs(x));
    if (z < -.21 && g > r && b > r && g > .65) tie = Math.max(tie, Math.abs(x));
    if (z < -.33 && y > 1.8) plume = Math.max(plume, Math.abs(x));
    if (z < -.4 && y < 1.6) {
      tip = Math.max(tip, Math.abs(x));
      bottom = Math.min(bottom, y);
    }
  }
  assert.ok(crown > .22);
  assert.ok(tie > 0 && tie < plume && plume < crown);
  assert.ok(bottom < 1.5 && tip > 0 && tip < plume);
});
