import test from 'node:test';
import assert from 'node:assert/strict';
import { actorRay, bossBody, bossCollider, formedEnemy } from '../boss-shape.mjs';
import { sourceFrame } from '../object-language.mjs';
import { moving } from '../hitboxes.mjs';
import { Match } from '../match.mjs';
import { HZ } from '../world.mjs';

test('every animated Brass Molar vertex and debug wire follows the rendered pivot, yaw and arrival scale', () => {
  for (const stage of [0, 1, 2])
    for (const age of [0.05, 1])
      for (const time of [0, 1.33]) {
        const h = { id: 'm', x: 3, y: 7, z: -4, yaw: 37, kind: 'brass-molar', stage, boss: true };
        const hull = bossCollider(h, time, age),
          body = bossBody(h.kind, stage);
        const drawn = sourceFrame(body.shape, time).vertices,
          scale = formedEnemy(age),
          yaw = (h.yaw * Math.PI) / 180;
        const wire = moving({ heads: [[h.id, h.x, h.y, h.z, h.yaw, h.kind, stage, age]], time })[0];
        assert.deepEqual(wire.mesh, hull.mesh);
        for (let i = 0; i < drawn.length; i += 6) {
          const x = drawn[i],
            y = drawn[i + 1],
            z = drawn[i + 2];
          assert(Math.abs(hull.mesh[i / 2] - (h.x + scale * (x * Math.cos(yaw) + z * Math.sin(yaw)))) < 1e-6);
          assert(Math.abs(hull.mesh[i / 2 + 1] - (h.y + scale * (y - body.centerY))) < 1e-6);
          assert(
            Math.abs(hull.mesh[i / 2 + 2] - (h.z + scale * (z * Math.cos(yaw) - x * Math.sin(yaw)))) < 1e-6,
          );
        }
      }
});
test('a ray hits the animated tooth root and passes between roots in both the room and the client', () => {
  const match = new Match(),
    h = {
      id: 'm',
      kind: 'brass-molar',
      boss: true,
      head: true,
      stage: 0,
      r: 1.5,
      x: 0,
      y: 5,
      z: 0,
      yaw: 0,
      born: 0,
    };
  match.tick = HZ * 2;
  match.heads = [h];
  match.aimHeads();
  const clientHull = bossCollider(h, match.tick / HZ, 1);
  for (const [x, hit] of [
    [-0.6, true],
    [0, false],
  ]) {
    const from = { x, y: 4.2, z: -3 },
      dir = { x: 0, y: 0, z: 1 };
    const contact = match.projectileContact(from, dir, 6, match.tick / HZ, -1);
    const predicted = actorRay(from, dir, { collider: clientHull }, 6);
    assert.equal(contact.zombie === h, hit);
    assert.equal(Number.isFinite(predicted), hit);
    if (hit) assert(Math.abs(contact.at - predicted) < 1e-6);
  }
});

test('an arcade rocket hits the visible root and passes through its gap',()=>{
  const match=new Match(), h={id:'m',kind:'brass-molar',boss:true,head:true,stage:0,r:1.5,x:0,y:5,z:0,yaw:0,born:0,hp:12,max:12};
  match.tick=2*HZ;match.heads=[h];match.aimHeads();
  match.rockets=[-.6,0].map((x,i)=>({x,y:4.15,z:-.96,dir:{x:0,y:0,z:1},owner:-1,born:match.tick,id:i+1}));
  match.stepRockets(); assert.deepEqual(match.rockets.map(r=>r.id),[2]);assert.equal(h.hp,11);
});
