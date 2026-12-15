import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';
import { parseSource, sourceFrame, sourceTree } from '../object-language.mjs';
import { objectSkin, setSkin, SKIN_FLOATS, GLOSS_SURFACE, IRIDESCENT_SURFACE, SMOOTH_SURFACE } from '../skin.mjs';
import { GooPass } from '../goo.mjs';
import { Projector } from '../project.mjs';
import { Resident } from '../resident.mjs';

const model = (source, t = 0) => sourceFrame(parseSource(source), t);
const orb = '(orb 0 1 0 .5 4)';
const patch = Array.from({ length: 16 }, (_, i) => [i % 4, Math.floor(i / 4), [5,6,9,10].includes(i) ? -1 : 0].join(' ')).join(' ');

function setup() {
  const scene = new OskiewarScene3D({ maxTriangles: 1024 });
  scene.uvs = new Float32Array(scene.maxTriangles * 12);
  scene.goo = new GooPass(null);
  const p = new Projector(scene);
  p.card = true;
  p.camera({ x: 0, y: 1, z: -5 }, { x: 0, y: 1, z: 0 }, 1);
  p.frame();
  return { scene, p };
}

test('patch uses the 16-point control hull and a bounded grid', () => {
  const g = parseSource('(patch 8 ' + patch + ')');
  assert.equal(sourceFrame(g).vertices.length / 18, 128);
  assert.deepEqual(sourceTree(g)[0].bounds, { xMin: 0, xMax: 3, yMin: 0, yMax: 3, zMin: -1, zMax: 0 });
  assert.equal(model('(patch ' + patch + ')').vertices.length / 18, 72);
  assert.equal(model('(scale .5 (patch 2 ' + patch + '))').boxes[0].d, .28125);
  for (const n of [0, 1.5, 9, 10000])
    assert.throws(() => model('(patch ' + n + ' ' + patch + ')'), /segments/);
  assert.throws(() => model('(repeat 5 (patch 8 ' + patch + '))'), /512 triangles/);
  assert.throws(() => model('(patch 1 2 3)'), /arguments/);
});

test('surface names are scoped and propagate through the projected and resident paths', () => {
  const f = model(`(material gloss) ${orb}
    (move 1 0 0
      ; #surface iridescent
      ${orb})
    ${orb} (material plain) ${orb}`);
  const skin = objectSkin(f);
  const tags = [GLOSS_SURFACE, IRIDESCENT_SURFACE, GLOSS_SURFACE, -1];
  const sample = (a, stride, offset) => f.ranges.map(([start]) => a[start/18*stride+offset]);
  assert.deepEqual(sample(skin, SKIN_FLOATS, 0), tags);
  const { scene, p } = setup();
  setSkin(f.vertices, skin);
  p.draw(f.vertices);
  assert.deepEqual(sample(scene.uvs, 12, 3), tags);
  const resident = new Resident(null, scene);
  resident.store = (_k, _mesh, worn) => assert.deepEqual(sample(worn, SKIN_FLOATS, 0), tags);
  assert.equal(resident.upload(f.vertices, { tris: f.vertices.length/18 }, skin, p.worn(skin)), true);
  assert.throws(() => model('(material custom)' + orb), /surface/);
  assert.throws(() => model('(material #abc)' + orb), /painting/);
});

test('emissive keeps ink on every face and under near-plane clipping', () => {
  const f = model('(ink 255 123 0) (material emissive) (tri 0 1 -5 .2 1 -4 0 1.2 -4)');
  for (let i = 0; i < f.vertices.length; i += 6)
    assert.deepEqual(Array.from(f.vertices.slice(i+3, i+6)), [1, 123/255, 0]);
  const { scene, p } = setup();
  setSkin(f.vertices, objectSkin(f));
  p.draw(f.vertices);
  assert.equal(scene.triangleCount, 2);
  for (let i = 3; i < 24; i += 4) assert.equal(scene.uvs[i], SMOOTH_SURFACE);
});

test('goo follows transforms exactly, independent of fallback orb detail', () => {
  const g = parseSource(`(scale .5 (material gloss) (ink pink)
    (goo .4 (move (sin time) 0 0 ${orb}) (ink cyan) (orb 0 3 0 .5 7)))`);
  const f = sourceFrame(g, Math.PI / 2);
  const [field] = f.vertices.volumes;
  assert.equal(field.blend, .2);
  assert.equal(field.material, 'gloss');
  assert.deepEqual(field.balls, [
    { center: [.5,.5,0], radius: .25, color: [255,105,180] },
    { center: [0,1.5,0], radius: .25, color: [0,255,255] },
  ]);
  assert.equal(field.start, 0);
  assert.equal(field.end, f.vertices.length);
  assert.equal(f.boxes[1].d, .5);
  const next = sourceFrame(g, 0, false);
  assert.equal(next.boxes[0].x, 0);
  assert.equal(next.vertices.length, 0);
  assert.equal(sourceFrame(g, 0).vertices.volumes[0].balls[0].center[0], 0);
});

test('goo admission bounds work, transforms, and supported shapes', () => {
  const fitted = model('(goo .4 (repeat 2 (orb 0 1 0 1)))');
  assert.ok(Math.abs(fitted.boxes[0].y - 1.1) < 1e-6, 'leave room for the blended surface below the orbs');
  for (const s of [
    '(goo 0 ' + orb + ')', '(goo 3 ' + orb + ')', '(goo (sin time) ' + orb + ')',
    '(goo .5)', '(goo .3 (repeat 9 ' + orb + '))', '(repeat 5 (goo .3 ' + orb + '))',
    '(goo .3 (goo .3 ' + orb + '))', '(goo .3 (slab 0 0 0 1 1 1))',
    '(scale 2 1 1 (goo .3 ' + orb + '))', '(material metal) (goo .3 ' + orb + ')',
    '(fur .2 (goo .3 ' + orb + '))',
  ]) assert.throws(() => model(s), /goo/i, s);
});

test('mixed models send fields and mesh faces separately, with a bounded fallback', () => {
  const { scene, p } = setup();
  const { vertices } = model(`(goo .2 ${orb}) (slab -.2 0 -.2 .2 1 .2) (goo .2 ${orb})`);
  p.draw(vertices, 1, 0, 0, 0, 0, 2);
  assert.equal(scene.goo.count, 2);
  assert.deepEqual(Array.from(scene.goo.data.slice(20,24)), [-1, 1, 5, 1]);
  assert.equal(scene.triangleCount, 12);
  scene.beginFrame();
  scene.goo.begin();
  assert.equal(scene.goo.count, 0);
  scene.goo.area = 3;
  p.draw(vertices);
  assert.equal(scene.triangleCount, vertices.length / 18);
  scene.beginFrame();
  scene.goo = null;
  p.draw(vertices);
  assert.equal(scene.triangleCount, vertices.length / 18);
});

test('Bubblegum projects only fields and Hermit fits the object budget', async () => {
  const example = async name => model(await readFile(new URL('../examples/' + name + '.lisp', import.meta.url), 'utf8'));
  const { scene, p } = setup();
  const bubble = await example('goo');
  p.draw(bubble.vertices);
  assert.equal(scene.goo.count, 3);
  assert.equal(scene.triangleCount, 0);
  const hermit = await example('hermit');
  assert.equal(hermit.vertices.length / 18, 480);
  assert.equal(hermit.boxes.length, 32);
});

test('a studio light or finish override leaves the default object intact', () => {
  const shape=parseSource('(ink white) (slab 0 0 0 1 1 1)');
  const before=sourceFrame(shape).vertices.slice();
  const bright=sourceFrame(shape,0,true,{material:'emissive'}).vertices;
  assert.ok(bright.every((v,i)=>i%6<3 || v===1));
  const side=sourceFrame(shape,0,true,{direction:[1,0,0]}).vertices.slice();
  assert.notDeepEqual(side,before);
  assert.deepEqual(sourceFrame(shape).vertices,before);
});
