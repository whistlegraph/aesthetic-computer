import assert from 'node:assert/strict';
import test from 'node:test';
import { avatarFace } from '../../system/public/aesthetic.computer/lib/rax-avatar.mjs';
import { binocularView, eyeSpread, faceSample } from '../binocular.mjs';
import { unlens } from '../planet.mjs';
import { portraitFace } from '../portrait.mjs';
import { Projector, LOOK_FOV, LOOK_LENS } from '../project.mjs';

const gaze = (pitch, zoom = 1, still = false) => binocularView(pitch, zoom, 1.7, [.8,.5,.3], still);
const cover = (view, x, y) => faceSample(view, x, y, []);

test('the near face enters on a downward glance and fades out as zoom closes', () => {
  for (const pitch of [85, 0, -20]) assert.equal(gaze(pitch), null);
  const down = gaze(-85);
  assert.ok(gaze(-45).skin[3] < down.skin[3]);
  assert.ok(gaze(-85, 1.05).skin[3] < down.skin[3]);
  assert.equal(gaze(-85, 1.1), null);
  assert.equal(gaze(-85, 2), null);
  assert.equal(down.converge, 3);
  let previous = 0;
  for (let pitch = 0; pitch >= -85; pitch--) {
    const view = gaze(pitch);
    const amount = view?.skin[3] ?? 0;
    assert.ok(amount >= previous && amount - previous < .05);
    previous = amount;
    if (!view) continue;
    assert.equal(cover(view, 0, 0), 0);
    assert.equal(cover(view, .13, -.13), 0);
    assert.equal(cover(view, -.3, .3), 0);
  }
});

test('both nose edges are soft and meet the cheeks without a gap', () => {
  const down = gaze(-85);
  const left = [], right = [];
  const alpha = faceSample(down, -.25, -.55, left);
  assert.equal(alpha, faceSample(down, .25, -.55, right));
  assert.deepEqual(left, right);
  assert.ok(alpha > .35 && alpha <= .5);
  assert.ok(left[0] > left[1] && left[1] > left[2]);
  assert.ok(cover(down, 0, -.55) < alpha / 2);
  assert.equal(cover(down, .72, -.55), 0);
  assert.ok(cover(gaze(-50), .25, -.55) < alpha);
  for (let y = -.55; y > -4; y -= .025) {
    const side = cover(down, .25, y);
    assert.ok(side >= .35 && side <= 1);
    if (y < -1.15) assert.equal(cover(down, 0, y), 1);
  }
});

test('a ray hits the same edge through the short-axis lens on wide and tall screens', () => {
  const p = new Projector({}), view = gaze(-85);
  for (const aspect of [16/9, 1, 390/844]) for (const lens of [0, .4, LOOK_LENS]) {
    p.camera({x:0,y:0,z:0}, {x:0,y:0,z:1}, aspect, 0, LOOK_FOV);
    p.lens = lens;
    const point = p.project(-.25, -.45, 1);
    const x = point.x / p.sx, y = point.y / p.sy, r = Math.hypot(x, y);
    const k = unlens(r, lens) / r;
    assert.ok(Math.abs(cover(view, x*k, y*k) - cover(view, .25, -.45)) < 1e-6);
  }
});

test('only close, off-axis details split and reduced motion keeps the face', () => {
  const view = gaze(-85), {eyes} = view;
  assert.equal(eyeSpread(eyes, 2, 0), 0);
  assert.equal(eyeSpread(eyes, 1/1.7, 1), 0);
  assert.equal(eyeSpread(eyes, 1/4, 1), 0);
  assert.equal(eyeSpread(binocularView(-85, 1, .8, [0,0,0]).eyes, 1/.8, 1), 0);
  assert.ok(eyeSpread(eyes, 2, 1) > eyeSpread(eyes, 1, 1));
  assert.ok(eyeSpread(eyes, 1, 1) > 0);
  const still = gaze(-85, 1, true);
  assert.equal(eyeSpread(still.eyes, 2, 1), 0);
  assert.equal(cover(still, .25, -.55), cover(view, .25, -.55));
});

test('convergence moves the pupils inward, respects a blink and stays inside both sockets', () => {
  function patches(x, converge, h = .07) {
    const rects = [];
    avatarFace((...r) => rects.push(r), x, -3, h, 'smile', false, 1, 2, converge);
    return rects.filter(r => r[5] === 1 || r[5] === 2);
  }
  const center = patches(0), down = gaze(-85).converge, crossed = patches(0, down);
  assert.ok(crossed[1][0] > center[1][0] && crossed[3][0] < center[3][0]);
  assert.deepEqual(patches(0, down, .012), patches(0, 0, .012));
  // The small portrait rounds head coordinates onto two different grids.
  for (const row of [9, 12]) {
    const pupils = converge => {
      const xs = [];
      const draw = portraitFace((x,y,w,h,ink) => { if (ink === 2) xs.push(x); }, row, true, false);
      avatarFace(draw, 0, -3, .07, 'smile', false, 1, 2, converge);
      return xs;
    };
    const [left, right] = pupils(0);
    assert.deepEqual(pupils(down), [left+1, right-1]);
  }
  for (const x of [-3, 3]) {
    const rects = patches(x, down);
    assert.deepEqual(rects, crossed);
    for (const i of [0, 2]) {
      const [eye,,,width] = rects[i], [pupil,,,size] = rects[i+1];
      assert.ok(pupil > eye && pupil + size < eye + width);
    }
  }
});
