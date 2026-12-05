import {model, tint} from './paint.mjs';
import {CFG, HZ, PLATFORM_DEPTH, STAGE_HALF, TOWER_OFFICE, towerOfficeBoxes} from './world.mjs';
import {buildOfficeFurniture} from './office-furniture.mjs';

const {floor, radius, bridgeX} = TOWER_OFFICE;
const solid = (box, b, color, top=color) => box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,
  b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,color,tint(color,.82),top);

export const officeStairs = model(({box}) => {
  for (const b of towerOfficeBoxes()) {
    const tread=b.office==='step';
    if (!tread && !['rail','bridge','landing'].includes(b.office)) continue;
    solid(box,b,b.office==='rail'?0x456168:0x607176,b.office==='rail'?0xd7ad60:0x869495);
    if (tread) box(b.xMin+.023,b.yMax+.004,(b.zMin+b.zMax)/2,.043,.008,b.zMax-b.zMin-.12,0xe5bc69);
  }
});
export const officeInterior = model(({box}) => {
  for (const b of towerOfficeBoxes()) {
    if (b.office==='floor') solid(box,b,0x4f636a,0x5d7377);
    if (b.office==='ceiling') solid(box,{...b,yMin:b.yMin-.002,yMax:b.yMin},0xbfc6bd);
    if (b.office==='wall') {
      solid(box,b,0xb9baaf);
      if (b.yMin>floor+.1) continue;
      solid(box,{...b,xMin:b.xMin-.006,zMin:b.zMin-.006,xMax:b.xMax+.006,zMax:b.zMax+.006,yMax:floor+.14},0x40595c);
      solid(box,{...b,xMin:b.xMin-.008,zMin:b.zMin-.008,xMax:b.xMax+.008,zMax:b.zMax+.008,yMin:floor+1.1,yMax:floor+1.20},0x648389);
    }
  }
  for (let x=-6; x<=6; x+=6) for(let z=-6; z<=6; z+=6) {
    box(x,-PLATFORM_DEPTH-.065,z,1.95,.035,.44,0xf0e8b8);
    box(x,-PLATFORM_DEPTH-.025,z,2.05,.05,.50,0x647477);
  }
  buildOfficeFurniture(floor,box);
});
const makeSign = (label,width) => model(({box,small}) => {
  box(0,0,0,width,.46,.035,0x203f47);
  small(label,0,.095,-.022,.028,0xf4dc98);
});
const entranceSign=makeSign('OFFICE',1.32), exitSign=makeSign('EXIT',.9);
export function drawOffice(draw,eye) {
  draw(officeStairs,0,0,0);
  const bridge=bridgeX+TOWER_OFFICE.stairWidth;
  const inner=-Math.sqrt(STAGE_HALF*STAGE_HALF-bridge*bridge);
  draw(entranceSign,bridge,TOWER_OFFICE.bridgeTop+.85,inner-.15,Math.PI);
  if (!eye || eye.y<.4 || Math.hypot(eye.x,eye.z)>radius-.7) {
    draw(officeInterior,0,0,0);
    draw(entranceSign,0,floor+3.48,-radius-.045);
    draw(exitSign,0,floor+3.48,-radius+.54,Math.PI);
  }
}

const jacket=0x466560, armor=0x344749, boot=0x283638, skin=0xc29572;
const torso=model(({box})=>{
  box(0,.13,0,.57,.52,.32,jacket);
  box(0,.07,.08,.52,.30,.21,armor);
  box(0,-.13,0,.49,.09,.33,0x303434);
  box(-.16,.20,.201,.06,.09,.015,0xffcb70);
  box(0,.40,0,.28,.14,.22,skin);
  box(0,.55,0,.33,.29,.30,skin);
  box(0,.69,0,.38,.12,.34,0x526a64);
  box(0,.62,.15,.38,.04,.14,0x33484b);
  box(0,.55,.158,.27,.08,.016,0x22404d);
});
const arm=model(({box})=>{box(0,-.12,0,.18,.29,.21,jacket);box(0,-.30,.04,.14,.16,.19,armor);box(0,-.37,.10,.13,.11,.15,skin);});
const leg=model(({box})=>{box(0,-.19,0,.22,.40,.25,0x3d4c50);box(0,-.51,0,.17,.29,.21,0x465858);box(0,-.69,.065,.22,.17,.35,boot);});
export const soldierStride = (p,time) => time*8 + (p.x+p.z)*.22;
export function drawOfficeSoldier(draw,p,time,tell=0) {
  const yaw=(p.yaw || 0)*Math.PI/180, dx=Math.cos(yaw),dz=-Math.sin(yaw);
  const speed=Math.min(1,(p.speed || 0)/2), stride=Math.sin(soldierStride(p,time))*speed;
  const y=p.y-CFG.eyeHeight+.78+Math.abs(stride)*.035, swing=stride*.48;
  draw(torso,p.x,y+.22,p.z,yaw,-tell*.11);
  for(const side of [-1,1]) {
    draw(leg,p.x+dx*side*.15,y,p.z+dz*side*.15,yaw,swing*side);
    draw(arm,p.x+dx*side*.345,y+.54,p.z+dz*side*.345,yaw,-swing*side-.20-tell*(side===1?1.08:.32));
  }
}

// Interpolate positions on the same presentation tick as heads. New runs, kills
// and health changes use the newest authoritative identity and health.
export function sampleOfficePatrol(history,tick) {
  const latest=history.at(-1)?.officePatrol;
  if (!latest) return null;
  let i=Math.max(0,history.length-2);
  while(i>0 && history[i].tick>tick) i--;
  const a=history[i], b=history[i+1] || a, before=a.officePatrol, after=b.officePatrol;
  if (!before || !after || before.run!==latest.run || after.run!==latest.run) return latest;
  const span=Math.max(1,b.tick-a.tick), t=Math.max(0,Math.min(1,(tick-a.tick)/span));
  return {...latest,soldiers:latest.soldiers.map(p=>{
    const from=before.soldiers.find(s=>s.id===p.id), to=after.soldiers.find(s=>s.id===p.id);
    if (!from || !to) return p;
    const dx=to.x-from.x,dz=to.z-from.z,turn=((to.yaw-from.yaw+540)%360)-180;
    return {...p,x:from.x+t*dx,y:from.y+(to.y-from.y)*t,z:from.z+t*dz,
      yaw:from.yaw+t*turn,speed:Math.hypot(dx,dz)*HZ/span};
  })};
}
