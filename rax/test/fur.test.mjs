import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { FUR, furTag, furShells, createFurCoat } from '../fur.mjs';
import { furShader } from '../fur-shader.mjs';
import { sourceGeometry, sourceFrame, sourceFurs } from '../object-language.mjs';
import { SKIN_FLOATS, FUR_SURFACE, FUR_SHELLS, PORTAL_SURFACE, isFurSurface, isPigmentSurface, isObjectSurface, isLifeSurface, isFlowerSurface } from '../skin.mjs';

const body = (source) => sourceGeometry({ name: 'Furred', source: '; Furred\n' + source });
const BALL = '(material $coat) (ink 255 200 100) (fur .2 (orb 0 1 0 .5 8))';
const all = Array.from({ length: FUR_SHELLS }, (_, n) => n + 1);

test('a shell of fur is a pigment of its own, one tag a height, and no other surface', () => {
  assert.deepEqual(all.map(furTag), all.map((n) => FUR_SURFACE - n + 1));
  for (const n of all) {
    const tag = furTag(n);
    assert.ok(isFurSurface(tag) && isPigmentSurface(tag) && isObjectSurface(tag), String(tag));
    assert.ok(!isLifeSurface(tag) && !isFlowerSurface(tag) && tag !== PORTAL_SURFACE);
  }
  assert.ok(!isFurSurface(PORTAL_SURFACE) && !isFurSurface(FUR_SURFACE - FUR_SHELLS) && !isFurSurface(3));
});

test('shells are drawn close by, fewer further off and none far off', () => {
  assert.deepEqual(furShells(2), all);
  assert.ok(furShells(10).length < furShells(2).length && furShells(20).length < furShells(10).length && furShells(20).length > 0);
  assert.deepEqual(furShells(60), []);
  // (The outermost is always among them, so the fur is as long from anywhere.)
  for (const d of [1, 10, 20]) assert.equal(furShells(d).at(-1), FUR_SHELLS);
});

test('a furred part that wears a coat grows shells out to its fur, and a bare or plain part grows none', () => {
  const shape = body(`(material $coat) (ink 255 200 100)
    (fur .2 (orb 0 1 0 .5 8))
    (orb 2 1 0 .5 8)
    (material plain) (fur .2 (orb -2 1 0 .5 8))`);
  const furs = sourceFurs(shape);
  assert.deepEqual(furs, [{ length: .2, density: 60 }, null, { length: .2, density: 60 }]);
  const rest = sourceFrame(shape, 0), coat = createFurCoat(rest, furs);
  const m = coat(rest, [1, FUR_SHELLS]), tris = (rest.ranges[0][1] - rest.ranges[0][0]) / 18;
  assert.equal(m.vertices.length, tris * 18 * 2);
  assert.equal(m.skin.length, tris * SKIN_FLOATS * 2);
  assert.ok(m.vertices.every(Number.isFinite) && m.skin.every(Number.isFinite));
  const far = (i) => Math.hypot(m.vertices[i], m.vertices[i + 1] - 1, m.vertices[i + 2]);
  for (let i = 0; i < tris * 18; i += 6) {
    // The first shell is just off the skin, and the last a hair's length from it, give or take how the hair hangs.
    assert.ok(far(i) > .5 && far(i) < .56, `low ${far(i)}`);
    const tip = far(i + tris * 18);
    assert.ok(tip > .5 + .2 * FUR.out - .01 && tip < .5 + .2 * FUR.long + .01, `tip ${tip}`);
  }
  assert.equal(m.skin[0], furTag(1));
  assert.equal(m.skin[tris * SKIN_FLOATS], furTag(FUR_SHELLS));
  // A corner's place in the fur is where it is on the body at rest, in tufts.
  const tuft = [m.skin[1] * FUR.tuft, m.skin[2] * FUR.tuft].map(Math.abs).map((v) => +v.toFixed(4));
  const corner = [0, 1, 2].map((k) => +Math.abs(rest.vertices[rest.ranges[0][0] + k]).toFixed(4));
  assert.ok(tuft.every((value) => corner.includes(value)), `${tuft} of ${corner}`);
  assert.equal(coat(rest, []), null);
  assert.equal(createFurCoat(rest, []), null);
});

test('the fur has no gaps: corners at one place on a part stay together in every shell', () => {
  const shape = body(BALL), rest = sourceFrame(shape, 0), coat = createFurCoat(rest, sourceFurs(shape));
  const m = coat(rest, [FUR_SHELLS], { time: 3, flow: [0, 0, -.5], shiver: 1 }), places = new Map();
  for (let i = 0; i < m.vertices.length; i += 6) {
    const key = [0, 1, 2].map((k) => Math.round(rest.vertices[i + k] * 4e3)).join();
    const at = [...m.vertices.subarray(i, i + 6)];
    if (places.has(key)) assert.deepEqual(at, places.get(key));
    else places.set(key, at);
  }
  assert.ok(places.size < m.vertices.length / 6 / 2);
});

test('a tip follows its root late and catches up, and the air sweeps it', () => {
  const shape = body('(material $coat) (ink 255 200 100) (move (* 2 (sin time)) 0 0 (fur .2 (orb 0 1 0 .5 8)))');
  const coat = createFurCoat(sourceFrame(shape, 0), sourceFurs(shape));
  const middle = (m) => { let sum = 0; for (let i = 0; i < m.vertices.length; i += 6) sum += m.vertices[i]; return sum / (m.vertices.length / 6); };
  assert.ok(Math.abs(middle(coat(sourceFrame(shape, 0), [FUR_SHELLS], { time: 0 }))) < .02);
  // The ball jumps a quarter of a metre in a twentieth of a second: the tips are behind it, and held to their hairs.
  const moved = sourceFrame(shape, .05), behind = middle(coat(moved, [FUR_SHELLS], { time: .05 }));
  assert.ok(behind < .1 - .01 && behind > .1 - .2 * FUR.long, String(behind));
  let rest = behind;
  for (let t = .07; t < 1; t += .02) rest = middle(coat(moved, [FUR_SHELLS], { time: t }));
  assert.ok(Math.abs(rest - .1) < .01, String(rest));
  // Air from in front lays the hair back.
  const still = createFurCoat(sourceFrame(shape, 0), sourceFurs(shape)), swept = createFurCoat(sourceFrame(shape, 0), sourceFurs(shape));
  const z = (m) => { let sum = 0; for (let i = 2; i < m.vertices.length; i += 6) sum += m.vertices[i]; return sum / (m.vertices.length / 6); };
  assert.ok(z(swept(sourceFrame(shape, 0), [FUR_SHELLS], { flow: [0, 0, -.6] })) < z(still(sourceFrame(shape, 0), [FUR_SHELLS])) - .05);
});

test('the fur takes its colours from the coat as it runs, smooth between the roots', () => {
  const shape = body(BALL), rest = sourceFrame(shape, 0), coat = createFurCoat(rest, sourceFurs(shape));
  const plain = Array.from(coat(rest, [4]).vertices), pixels = new Uint8ClampedArray(8 * 8 * 4).fill(255);
  for (let i = 0; i < pixels.length; i += 4) pixels.set([0, 128, 255], i);
  const dyed = coat(rest, [4], { coat: { width: 8, height: 8, pixels } }).vertices;
  for (let i = 3; i < dyed.length; i += 6) {
    assert.equal(dyed[i], 0);
    assert.ok(Math.abs(dyed[i + 1] - plain[i + 1] * 128 / 255) < 1e-3 && Math.abs(dyed[i + 2] - plain[i + 2]) < 1e-3);
  }
});

test('both cards have the fur pigment and draw a shell with it before the pool wildlife', () => {
  const wgsl = furShader(true), glsl = furShader(false);
  assert.ok(wgsl.startsWith('fn furFinish(') && glsl.startsWith('vec4 furFinish('));
  assert.ok(!/vec[234]f|\blet\b/.test(glsl) && !/\b(float|vec3|vec2) /.test(wgsl));
  assert.ok(wgsl.includes(`(${FUR_SURFACE + 1}. - tag) / ${FUR_SHELLS}.`));
  for (const host of ['lens-host.mjs', 'lens-host-gl.mjs']) {
    const source = readFileSync(new URL('../' + host, import.meta.url), 'utf8');
    const fur = source.indexOf('FUR_SURFACE + .5} && c.r < 1.5'), life = source.indexOf('SCALE_SURFACE + .5} && c.r < 1.5');
    assert.ok(fur > 0 && fur < life, host);
    assert.ok(source.includes('furFinish(c,') && source.includes('if (fur.a <= 0.) { discard; }') && source.includes('pictureAlpha = fur.a'), host);
  }
});
