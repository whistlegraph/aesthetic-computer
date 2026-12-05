import assert from 'node:assert/strict';
import test from 'node:test';
import { BankReflection } from '../bank-reflection.mjs';
import { bowlGrade, BOWL_COURT, BOWL_LIP } from '../skate-bowl.mjs';
import { setSkin, SKIN_FLOATS } from '../skin.mjs';

test('the normal meets the flat court continuously and the raised coping has a flat top', () => {
  assert.equal(bowlGrade(BOWL_COURT), 0);
  assert(bowlGrade(BOWL_COURT + 0.001) < 0.001);
  assert(bowlGrade(13.49) > 1 && bowlGrade(BOWL_LIP) === 0 && bowlGrade(13.99) === 0);
});

test('nearest transformed mesh supplies each bank texel, including skin alpha and colour', () => {
  const texel = [255, 190, 12, 255];
  const bank = new BankReflection(80, () => ({ width: 1, height: 1, pixels: texel }));
  const at = bank.bank.find((i) => bank.surface[6 * i] > 12 && Math.abs(bank.surface[6 * i + 2]) < 0.25);
  const [x, y, z, nx, ny, nz] = bank.surface.slice(at * 6, at * 6 + 6);
  const camera = { eye: { x: x - 4, y: y + 4, z }, forward: [1, 0, 0], right: [0, 0, 1], up: [0, 1, 0] };
  const d = 1 / Math.sqrt(2),
    dot = d * (nx - ny);
  const ray = [d - 2 * dot * nx, -d - 2 * dot * ny, -2 * dot * nz];
  const mesh = (color) => {
    const rgb = [(color >> 16) / 255, ((color >> 8) & 255) / 255, (color & 255) / 255];
    return Float32Array.from([-0.8, 0, -0.8, ...rgb, 0.8, 0, -0.8, ...rgb, 0, 0, 0.8, ...rgb]);
  };
  const near = mesh(0xffffff),
    far = mesh(0x2222ff);
  const skin = new Float32Array((near.length / 18) * SKIN_FLOATS);
  setSkin(near, skin);
  for (const opaque of [true, false]) {
    texel[3] = opaque ? 255 : 0;
    for (const [m, t] of [
      [far, 5],
      [near, 2],
    ])
      bank.add(m, x + t * ray[0], y + t * ray[1], z + t * ray[2], 0.57, 0.24, 0.85, 0.4);
    bank.render(camera);
    const [r, g, b, a] = bank.pixels.slice(at * 4, at * 4 + 4);
    assert.equal(a, 255);
    if (opaque) assert(r > 200 && g > 140 && b < 20);
    else assert(b > 200 && r < 50);
  }
  // This contact falls outside the unwarped vertical FOV, but inside the
  // wider intermediate image sampled by the curved lens.
  const card = { ...camera, card: true, sx: 1, sy: 1.5, stretch: 1 };
  for (const [stretch, alpha] of [[1, 0], [0.6, 255]]) {
    card.stretch = stretch;
    bank.add(far, x + 2 * ray[0], y + 2 * ray[1], z + 2 * ray[2]);
    bank.render(card);
    assert.equal(bank.pixels[at * 4 + 3], alpha, 'bank hit follows the camera projection');
  }
  bank.render(camera);
  assert.equal(bank.pixels[at * 4 + 3], 0, 'removed instances leave no stale reflection');
});
