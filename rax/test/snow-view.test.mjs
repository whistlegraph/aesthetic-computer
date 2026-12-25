import assert from 'node:assert/strict';
import test from 'node:test';
import { Holiday, snowGround } from '../holiday.mjs';
import { Projector } from '../project.mjs';

// The falling snow passes over flakes outside the picture before it makes
// them. What reaches the picture must be the same, triangle for triangle.
const MOST = 20000;
function shown(eye, aim, aspect, { cull, eyes, ride, shift = 0 }) {
  const scene = { triangleCount: 0, maxTriangles: MOST, vertices: new Float32Array(MOST * 18), uvs: new Float32Array(MOST * 12) };
  const p = new Projector(scene);
  p.card = true;
  p.camera(eye, aim, aspect);
  p.shiftX = shift;
  if (eyes) p.setEyeCones([[-.03, .2, .02, .01], [.03, .2, .02, .01]]);
  p.frame();
  const holiday = new Holiday();
  let mesh;
  for (const now of [1000, 1090, 1180]) mesh = holiday.air({ eye, ride, right: p.right, up: p.up, now, wind: 3, blown: { x: .6, z: .8 }, density: 1,
    still: false, players: [{ x: eye.x, y: eye.y, z: eye.z, vx: 6, vy: 0, vz: 3 }], soft: true, ground: snowGround, quads: 1700, misses: cull ? p.misses() : null });
  p.draw(mesh, 0, 0, 0);
  const seen = [], v = scene.vertices;
  for (let t = 0; t < scene.triangleCount; t++) {
    const at = t * 18, xs = [v[at], v[at + 6], v[at + 12]], ys = [v[at + 1], v[at + 7], v[at + 13]], edge = eyes ? 1.02 : 1;
    if (Math.max(...xs) < -edge || Math.min(...xs) > edge || Math.max(...ys) < -edge || Math.min(...ys) > edge) continue;
    seen.push(Array.from(v.subarray(at, at + 18)).join());
  }
  return { seen, made: mesh.length / 18 };
}

test('flakes outside the picture are never made, and the picture is the same', () => {
  let made = 0, all = 0;
  for (const aspect of [430 / 775, 16 / 9]) for (const eyes of [false, true]) for (const shift of [0, .3])
    for (const ride of [null, { x: 9, y: 0, z: 4 }])
      for (const aim of [[0, 1.6, 0], [4, 4, 9], [-6, 0, 3], [2.1, 9, -4]]) {
        const eye = { x: 2, y: 1.7, z: -5 }, at = { x: aim[0], y: aim[1], z: aim[2] };
        const whole = shown(eye, at, aspect, { cull: false, eyes, ride, shift }), cut = shown(eye, at, aspect, { cull: true, eyes, ride, shift });
        assert.ok(whole.seen.length > 20);
        assert.deepEqual(cut.seen, whole.seen);
        made += cut.made; all += whole.made;
      }
  assert.ok(made < all * .5, `${made} of ${all} made`);
  console.log(`# made ${made} of ${all} triangles`);
});
