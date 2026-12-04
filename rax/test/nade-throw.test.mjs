import test from 'node:test';
import assert from 'node:assert/strict';
import { nadeArc, nadeLaunch, nadePower } from '../nade-throw.mjs';
import { DT } from '../world.mjs';

const p = {x:0,y:3,z:0,yaw:0,pitch:8,vx:2,vz:0};

test('a short toss and full draw use the same launch and gravity as the preview', () => {
  assert.deepEqual([-100, 0, 375, 750, 1500].map(nadePower), [0, 0, .5, 1, 1]);
  for (const power of [0,.5,1]) {
    const start = nadeLaunch(p,power), points = nadeArc(p,power,[],0,30);
    assert.equal(start.vx, 1);
    assert.equal(points[0].x, start.x + start.vx * DT);
    assert.equal(points[0].y, start.y + (start.vy - 22 * DT) * DT);
    assert.equal(points[0].z, start.z + start.vz * DT);
    assert(points.every(q => q.y >= -1e-6));
  }
  assert(nadeArc(p,1,[],0,30).at(-1).z > nadeArc(p,0,[],0,30).at(-1).z + 3);
});

test('the guide ends on fixed stage scenery in its path', () => {
  const box = {xMin:-2,xMax:2,yMin:0,yMax:6,zMin:2,zMax:3};
  const dots = nadeArc(p,1,[],0,30,[box]);
  assert(dots.length > 0);
  assert(Math.abs(dots.at(-1).z - box.zMin) < 1e-6);
});
