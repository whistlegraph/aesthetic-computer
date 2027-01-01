// Only the picture of the sea travels here. Player motion, buoyancy, dye
// and the live wake all stay on their original clock in the game.
import { voyage, oceanGrid, incomingWave, WASH_END, skylightRadius } from './bowl-ship.mjs';
import { paintWash, waveFire } from './bowl-wash.mjs';
import { poolLife, skylightLife, lifeMesh } from './pool-life.mjs';
import { trampFloor } from './tramp-bowl.mjs';
import { model, skinOf } from './paint.mjs';
import { Wake } from './bowl-wake.mjs';

let grid;
const eye = {x:0,y:1,z:0}, wake = new Wake();

// Two 60 Hz poses per water sample, shared by each species. Positions and
// headings still come from the live frame, as do all player interactions.
function school(wash, time, buffers) {
  if (!Number.isFinite(time)) return;
  const animals=poolLife(wash);
  if (skylightRadius(wash)) animals.push(...skylightLife(wash.age));
  if (!animals.length) return;
  const kinds=new Set(animals.map(a=>a.kind));
  let size=0;
  for (const kind of kinds) size+=2*lifeMesh(kind,time).vertices.length;
  if (!buffers.school || buffers.school.length<size) buffers.school=new Float32Array(size);
  const poses={}, data=buffers.school;
  let offset=0;
  for (const kind of kinds) {
    const {vertices}=lifeMesh(kind,time), middle=offset+vertices.length, end=middle+vertices.length;
    data.set(vertices,offset);
    data.set(lifeMesh(kind,time+1/60).vertices,middle);
    poses[kind]=[data.subarray(offset,middle),data.subarray(middle,end)];
    offset=end;
  }
  return poses;
}

export function sampleBowl({tick, ocean, second, height, poseTime, buffers}) {
  const course = voyage(tick/30);
  buffers ||= {};
  if (ocean) {
    grid ||= oceanGrid(false,3);
    grid.update(course,eye,true,second ? trampFloor(course) : null);
    (buffers.sea ??= new Float32Array(grid.vertices.length)).set(grid.vertices);
    (buffers.uv ??= new Float32Array(grid.skin.length)).set(grid.skin);
  }
  let water, skin, fire;
  if (course.surge || incomingWave(course.wash).age < WASH_END) {
    if (height) wake.height = height;
    water = model(mesh => paintWash(mesh,course,true,null,height ? wake : null),undefined,buffers);
    skin = skinOf(water);
    fire = waveFire(course);
  }
  const poses=water && school(course.wash,poseTime,buffers);
  return {tick, second, ocean, buffers, water, skin, fire, poseTime, poses};
}

if (typeof DedicatedWorkerGlobalScope !== 'undefined' && self instanceof DedicatedWorkerGlobalScope) {
  self.onmessage = ({data}) => {
    const result = sampleBowl(data);
    self.postMessage(result,Object.values(result.buffers).map(a => a.buffer));
  };
}
