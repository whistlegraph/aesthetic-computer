// The dye jet uses the same spray simulation as the can. Keep its game
// dependencies off the worker that only draws the water surface.
import { SprayCloud, sprayPeriod } from './spray-particles.mjs';
import { sprayRadius } from './bowl-paint.mjs';
import { DYE_X, FULL_AT, bowlLevel } from './bowl-ship.mjs';
import { WALK } from './bowl-walk.mjs';
import { dyePort, mouth } from './bowl-wash.mjs';
import { tint } from './paint.mjs';

// Use the can's aerosol paths. Bake births once, then sample by wash age so
// a seek, a late join, or a second view sees the same specks in flight.
const nozzle = new SprayCloud();
const interval = sprayPeriod(1), spraySpan = 5000;
export const SPRAY_END = FULL_AT + (spraySpan+600)/1000;
let births;
function nozzleBirths() {
  let seed=73;
  const emitter=new SprayCloud(()=> (seed=seed*16807%2147483647)/2147483647);
  const distance=mouth[0]-DYE_X;
  const aim={x:DYE_X, y:bowlLevel(FULL_AT), z:0, water:true};
  const wind={x:0,y:0,z:0};
  const radius=sprayRadius(distance)*1.65;
  for(let ms=0;ms<=spraySpan;ms+=50) {
    const tip={...aim, z:.29*Math.sin(ms*.007), x:DYE_X+.17*Math.sin(ms*.015)};
    emitter.emit(ms,'pool',mouth,tip,radius,{},wind,WALK.inner);
  }
  return emitter.grains.filter(g=>g.born>=0);
}

export function paintJet({box}, age, ink, cycle=0) {
  const ms=(age-FULL_AT)*1000;
  if (ms<0 || age>SPRAY_END) return;
  births ??= nozzleBirths();
  const first=Math.max(0,Math.floor((ms-600)/interval));
  nozzle.grains=births.slice(first,Math.floor(ms/interval)+1);
  const port=dyePort(cycle), side=tint(ink,.76), top=tint(ink,1.26);
  nozzle.draw(ms,WALK.inner,(x,y,z,w)=>{
    const size=w*1.45;
    box(x*port.x-z*port.z,y,x*port.z+z*port.x,size,size,size,ink,side,top);
  });
}
