import test from 'node:test';
import assert from 'node:assert/strict';
import { registerHooks } from 'node:module';
import { skinOf, SKIN_FLOATS, SMOOTH_SURFACE } from '../skin.mjs';
import { balloonRadii } from '../balloons.mjs';

// The Rax HTTP server serves xbox/live under /engine.
const engine = registerHooks({resolve(specifier, context, next) {
  return specifier === './engine/block-font.mjs'
    ? next(new URL('../../xbox/live/block-font.mjs',import.meta.url).href,context)
    : next(specifier, context);
}});
const { drawBalloons } = await import('../balloon-props.mjs');
engine.deregister();

function envelope(squash) {
  let mesh;
  drawBalloons((made, x, y, z, yaw, pitch, scale) => { if (scale === 1) mesh = made; },
    [{id:0,x:0,y:4,z:0,r:1,squash,rope:[]}],90);
  return mesh;
}
function points(mesh) {
  const skin = skinOf(mesh), result = new Map();
  for (let t=0; t < mesh.length/18; t++) {
    if (skin[t*SKIN_FLOATS] !== SMOOTH_SURFACE) continue;
    const triangle = [];
    for (let j=0; j<3; j++) {
      const i=t*18+j*6, pos=[...mesh.subarray(i,i+3)], rgb=[...mesh.subarray(i+3,i+6)];
      const key=pos.join(',');
      if (result.has(key)) assert.deepEqual(result.get(key),rgb,'the adjoining face has the same corner light');
      result.set(key,rgb);
      triangle.push(key);
    }
    assert.equal(new Set(triangle).size,3,'no collapsed triangles at the poles');
  }
  return result;
}
test('balloon shell shares a smooth gradient across its seam and both poles, while its knot stays faceted', () => {
  const mesh=envelope(0), color=points(mesh), skin=skinOf(mesh);
  assert.equal([...color.keys()].filter(k=>k.startsWith('0,1,')||k.startsWith('0,-1,')).length,2);
  assert.ok(new Set([...color.values()].map(c=>c.join(','))).size > 100);
  assert.equal(Array.from({length:mesh.length/18},(_,i)=>skin[i*SKIN_FLOATS]).filter(k=>k===-1).length,12,'six hard knot faces');
});
test('squashing moves the top and re-lights inclined normals, with an immutable cached mesh for film', () => {
  const rest=envelope(0), squashed=envelope(.375), radii=balloonRadii({r:1,squash:.375});
  assert.equal(squashed,envelope(.376));
  assert.equal(rest,envelope(0));
  assert.equal(envelope(9),envelope(.43));
  const before=points(rest), after=points(squashed);
  assert.equal(before.size,after.size);
  let relit=0;
  for (let i=0; i<rest.length-12*18; i+=6) {
    assert.ok(Math.abs(squashed[i]-rest[i]*radii.horizontal)<1e-6);
    assert.ok(Math.abs(squashed[i+1]-rest[i+1]*radii.vertical)<1e-6);
    if (Math.abs(squashed[i+3]-rest[i+3])>.04) relit++;
  }
  assert.ok(relit>200,'inclined faces change light as well as position');
});
