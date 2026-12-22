import assert from 'node:assert/strict';
import test from 'node:test';
import { Projector, LOOK_FOV, LOOK_LENS, screen } from '../project.mjs';
import { eyeCones } from '../binocular.mjs';
import { NEAR } from '../planet.mjs';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';

const triangle = (a, b, c) => new Float32Array([a, b, c].flatMap((p) => [...p, 1, 0, 0]));
function setup(maxTriangles = 16) {
  const scene = new OskiewarScene3D({ maxTriangles }),
    p = new Projector(scene);
  p.camera({ x: 0, y: 0, z: 0 }, { x: 0, y: 0, z: 1 }, 1);
  return { scene, p };
}
test('projection keeps rightward movement on the camera right and preserves depth', () => {
  const { scene, p } = setup();
  p.draw(triangle([-1, 0, 2], [0, 1, 2], [0, 0, 2]));
  assert.equal(scene.triangleCount, 1);
  assert.equal(scene.vertices[0], 0.5);
  const near = scene.vertices[2];
  p.draw(triangle([-1, 0, 4], [0, 1, 4], [0, 0, 4]));
  assert.ok(scene.vertices[20] > near);
  assert.ok(near > 0 && near < 1);
});
test('a near triangle still visible to one eye survives camera culling', () => {
  for (const card of [true,false]) for (const side of [1,-1]) {
    const {scene,p}=setup();
    p.card=card;
    const corner=triangle([side*.51,0,.5],[side*.52,.02,.5],[side*.52,0,.5]);
    p.draw(corner);
    assert.equal(scene.triangleCount,0);
    p.setEyeCones(eyeCones(8));
    p.draw(corner);
    assert.equal(scene.triangleCount,1);
    p.draw(corner,side*.5,0,0);
    assert.equal(scene.triangleCount,1,'cull beyond both eyes');
    p.camera({x:0,y:0,z:0},{x:0,y:0,z:1},1);
    p.draw(corner);
    assert.equal(scene.triangleCount,1,'independent camera resets the field');
  }
});

test('HUD ranges merge adjacent overlays and stop at world triangles and the frame budget', () => {
  const { scene, p } = setup(5);
  const face = triangle([0, 0, 0], [1, 0, 0], [0, 1, 0]);
  p.under = 1;
  p.hudRuns = [];
  p.overlay(face, 100, 100);
  p.overlay(face, 100, 100);
  p.draw(face, 0, 0, 4);
  p.overlay(new Float32Array([...face, ...face, ...face]), 100, 100);
  assert.deepEqual(p.hudRuns, [0, 2, 3, 5]);
  assert.equal(scene.triangleCount, 5);

  scene.beginFrame();
  p.hudRuns = [];
  face[8] = 0.6;
  p.overlay(face, 100, 100);
  assert.equal(p.hudRuns, null);
});
test('the wrist pointer projects onto glass inside the usual marker cutoff', () => {
  const { p } = setup();
  const depth = 0.0985;
  assert.equal(p.project(0, 0, depth), null);
  assert.deepEqual(p.project(0, 0, depth, NEAR), { x: 0, y: 0, depth });
  assert.equal(p.project(0, 0, NEAR / 2, NEAR), null);
});
test('near-plane crossings clip to finite triangles instead of exploding across the screen', () => {
  const { scene, p } = setup();
  p.draw(triangle([-0.01, 0, -1], [0.01, 0.01, 1], [0.01, -0.01, 1]));
  assert.equal(scene.triangleCount, 2);
  assert.ok([...scene.frameVertices()].every(Number.isFinite));
  for (let i = 2; i < scene.frameVertices().length; i += 6)
    assert.ok(scene.vertices[i] >= -1e-7 && scene.vertices[i] <= 1);
});
test('geometry behind the camera or wholly outside the viewport does not consume the stream', () => {
  const { scene, p } = setup();
  p.draw(triangle([-1, 0, -2], [0, 1, -2], [0, 0, -2]));
  p.draw(triangle([10, 0, 2], [12, 1, 2], [11, 0, 2]));
  assert.equal(scene.triangleCount, 0);
});
test('a shifted split camera culls complete meshes and keeps the faces crossing its edges', () => {
  const { p, scene } = setup(32);
  p.camera({ x: 0, y: 0, z: 0 }, { x: 0, y: 0, z: 1 }, 0.5);
  Object.assign(p, { card: true, stretch: 1.25, shiftX: .4, shiftY: -.25 });
  const face = triangle([-.2, -.2, 0], [.2, -.2, 0], [0, .2, 0]);
  const mesh = new Float32Array(12 * face.length);
  for (let i = 0; i < mesh.length; i += face.length) mesh.set(face, i);
  for (const [x, y] of [[-2.2, 0], [4.6, 0], [0, -4.1], [0, 7.1], [0, 0]]) {
    for (let i = 0; i < 12; i++) p.draw(face, x, y, 5);
    const expected = scene.frameVertices().slice();
    scene.beginFrame();
    p.draw(mesh, x, y, 5);
    assert.deepEqual(scene.frameVertices(), expected);
    scene.beginFrame();
  }
  assert.equal(p.unseen(mesh, 15, 0, 5, 0, 0, 1, 0), true);
});

test('model placement and camera position agree, and overflow is explicit', () => {
  const { scene, p } = setup(1),
    face = triangle([-0.1, 0, 0], [0.1, 0.1, 0], [0.1, 0, 0]);
  p.draw(face, 0, 0, 2);
  assert.equal(scene.triangleCount, 1);
  // Overflow drops geometry and flags it; it never throws (a throw froze the frame loop).
  p.draw(face, 0, 0, 2);
  assert.equal(p.overflow, true);
  scene.beginFrame();
  p.camera({ x: 5, y: 0, z: 0 }, { x: 5, y: 0, z: 1 }, 1);
  p.draw(face, 5, 0, 2);
  assert.ok(Math.abs(scene.vertices[0] - 0.05) < 1e-7);
});

test('a scaled, rotated model projects like its world-space corners in a tilted camera', () => {
  const { p, scene } = setup();
  p.camera({ x: 4, y: 2, z: -3 }, { x: 2, y: 3, z: 5 }, 1.6, -0.18);
  const points = [[-0.2, 0.1, 0], [0.2, 0.1, -0.1], [0, 0.5, 0.1]];
  const yaw = 0.7, pitch = -0.3, roll = 0.4, scale = 1.7;
  p.draw(triangle(...points), 2, 3, 5, yaw, pitch, scale, roll);
  assert.equal(scene.triangleCount, 1);
  points.forEach(([x, y, z], i) => {
    const rx = x * Math.cos(roll) - y * Math.sin(roll), ry = x * Math.sin(roll) + y * Math.cos(roll);
    const py = ry * Math.cos(pitch) - z * Math.sin(pitch), pz = ry * Math.sin(pitch) + z * Math.cos(pitch);
    const screen = p.project(2 + scale * (rx * Math.cos(yaw) + pz * Math.sin(yaw)),
      3 + scale * py, 5 + scale * (pz * Math.cos(yaw) - rx * Math.sin(yaw)));
    assert.ok(Math.abs(scene.vertices[i * 6] - screen.x) < 1e-6);
    assert.ok(Math.abs(scene.vertices[i * 6 + 1] - screen.y) < 1e-6);
  });
});

test('a face between the eye and the body it follows is looked through; faces beside and beyond stay', () => {
  const { scene, p } = setup();
  const wall = (z, x = 0) => triangle([x - 1, -1, z], [x + 1, -1, z], [x, 2, z]);
  p.look([{ x: 0, y: 0, z: 4 }]); // the body stands four metres ahead
  p.draw(wall(2));
  assert.equal(scene.triangleCount, 0, 'a wall across the sight line is not drawn');
  p.draw(wall(2, 3));
  assert.equal(scene.triangleCount, 1, 'a wall off to the side is');
  p.draw(wall(6));
  assert.equal(scene.triangleCount, 2, 'and so is one behind the body');
  p.draw(wall(3.8));
  assert.equal(scene.triangleCount, 3, 'the last 0.45 m is the body itself: never cut');
  p.look();
  p.draw(wall(2));
  assert.equal(scene.triangleCount, 4, 'with nothing to look for, everything is drawn');
  p.look([{ x: 0, y: 0, z: 0.2 }]);
  assert.equal(p.cut, null, 'a body closer than the margin asks for nothing');
});

test('85-degree free look keeps central angular scale on rotation and extends the periphery', async () => {
  const { unlens } = await import('../planet.mjs');
  const { p } = setup(), focal = 1 / Math.tan(85 * Math.PI / 360);
  for (const [w, h] of [[400, 900], [900, 400], [600, 600], [2100, 900]]) {
    p.camera({ x: 0, y: 0, z: 0 }, { x: 0, y: 0, z: 1 }, w / h, 0, LOOK_FOV);
    assert.ok(Math.abs(p.sx * w - focal * Math.min(w, h)) < 1e-9);
    assert.ok(Math.abs(p.sy * h - p.sx * w) < 1e-9);
    p.lens = LOOK_LENS;
    const shortAngle = 2 * Math.atan(unlens(1 / Math.max(p.sx, p.sy), p.lens)) * 180 / Math.PI;
    assert.ok(shortAngle > 94 && shortAngle < 95);
    assert.ok(Math.abs(p.squeeze(0.001, 0) - 1) < 1e-6);
    for (const [x, y] of [[1 / p.sx, 0], [0, 1 / p.sy], [1 / p.sx, 1 / p.sy]]) {
      const r = Math.hypot(x, y), t = unlens(r, p.lens);
      assert.ok(t > r);
      assert.ok(Math.abs(t * p.squeeze(t, 0) - r) < 1e-8);
    }
  }
});


test('a fragment portal carries a separate flag from screens and never clips a whole GPU triangle', () => {
  const {scene,p}=setup();
  p.card=true;
  p.marks=true;
  p.screenBounds=[1,1,-1,-1];
  p.look([{x:0,y:0,z:4}]);
  const wall=triangle([-1,-1,2],[1,-1,2],[0,1,2]);
  p.draw(wall);
  assert.equal(scene.triangleCount,1);
  assert.equal(scene.vertices[4],8);
  assert.deepEqual(p.screenBounds,[1,1,-1,-1]);
  assert.ok(p.portalUniforms()[3]>1/4,'the cut stops in front of the subject');
  p.draw(screen(wall.slice()));
  assert.equal(scene.vertices[22],12);
  assert.ok(p.screenBounds[0]<0 && p.screenBounds[2]>0);
  p.look();
  assert.equal(p.portalUniforms(),null);
  p.draw(wall);
  assert.equal(scene.vertices[40],0);
});
