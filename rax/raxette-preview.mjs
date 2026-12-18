import { MOVES, SABERS, duelCount, saberCenter, saberContact, saberFacing, saberRange } from './raxette.mjs';
import { rayBox, surfaceHit } from './world.mjs';

// The check is against the two bodies on screen. Damage, a successful
// parry and the start of recoil still require the room's verdict.
export function duelPreview({duel,me,seat,players,trainingTick,hitboxes,half,worldTime}, ready, objects) {
  if (duelCount(duel,trainingTick)!==0 || !me?.alive) return null;
  const own=duel.holders.indexOf(seat);
  if (own<0) return null;
  const bodies=duel.holders.map(id=>id===seat ? me : players[id]);
  if (!bodies.every(p=>p?.alive)) return null;
  const court={
    firstSurface(from,dir,max) {
      const walls=hitboxes.fixed, slab=walls.find(b=>b.slab);
      let t=surfaceHit(from,dir,max,objects,worldTime,half,hitboxes.open,slab)?.t ?? Infinity;
      for (const wall of walls) if (!wall.water && !wall.slab) {
        const d=rayBox(from,dir,wall,max);
        if (d>0) t=Math.min(t,d);
      }
      return t;
    },
  };
  const rows=[own,1-own].map(i=>{
    const p=bodies[i], q=bodies[1-i], move=duel.moves?.[i];
    const name=move?.name ?? (own===i ? ready : null);
    const spec=MOVES[name], age=move?.age ?? 0, tick=Math.floor(age);
    const phase=!move ? 'ready' : tick<spec.guard ? 'guard' : tick<spec.contact ? 'windup' :
      tick===spec.contact ? 'contact' : 'recovery';
    const left=phase==='ready' ? 0 : (phase==='guard' ? spec.guard :
      phase==='windup' ? spec.contact : phase==='contact' ? spec.contact+1 : spec.ticks)-tick;
    const inRange=spec?.reach ? saberContact(court,p,q,spec) :
      spec?.guard ? saberFacing(p,q.x-p.x,q.z-p.z,spec.arc) : false;
    return {seat:duel.holders[i],color:SABERS[i].color,center:saberCenter(p),yaw:p.yaw,
      name,phase,left,inRange,age,sample:move?.sample,pending:!!move?.pending};
  });
  const [p,q]=rows.map(r=>r.center);
  return {rows,distance:Math.hypot(q.x-p.x,q.z-p.z)};
}

// Each move has a horizontal sector, a height limit and a limit on the
// full 3D distance. At the top and bottom the sector can be narrower.
export function saberLines({rows,distance}) {
  const lines=[];
  for (const [i,row] of rows.entries()) {
    const {center:{x,y,z},yaw,name,color,phase}=row;
    const spec=MOVES[name];
    if (i && MOVES[rows[0].name]?.arc && rows[0].phase!=='recovery') {
      const ink=rows[0].inRange ? 0x65fa80 : 0xff7759;
      const a=rows[0].yaw*Math.PI/180;
      for (const side of [-1,1]) {
        const dx=side*Math.cos(a), dz=-side*Math.sin(a);
        const edge=[x+.38*dx,y,z+.38*dz];
        for (const lift of [-.06,.06]) lines.push([...edge,x+.45*dx,y+lift,z+.45*dz,ink]);
      }
    }
    if (!spec?.arc || phase==='recovery') continue;
    const ink=phase==='contact' || phase==='guard' ? 0x65fa80 : row.pending ? 0xffaa42 : color;
    const at=(angle,dy)=>{
      const a=(yaw+angle)*Math.PI/180;
      // Parry tests facing alone. Draw a short brace toward the rival.
      const r=spec.guard ? Math.min(1,distance) :
        Math.min(spec.reach,Math.sqrt(saberRange(spec)**2-dy**2));
      return [x+Math.sin(a)*r,y+dy,z+Math.cos(a)*r];
    };
    const stroke=(a,b)=>lines.push([...a,...b,ink]);
    const n=Math.ceil(spec.arc/4);
    for (const dy of spec.guard ? [0] : [-spec.height,0,spec.height]) {
      let last=at(-spec.arc,dy);
      for (let j=1;j<=n;j++) {
        const next=at(spec.arc*(2*j/n-1),dy);
        if (!dy || j%2) stroke(last,next);
        last=next;
      }
    }
    for (const a of [-spec.arc,spec.arc]) {
      stroke([x,y,z],at(a,0));
      if (spec.height) for (const sign of [-1,1]) {
        let last=at(a,0);
        for (let j=1;j<=5;j++) {
          const next=at(a,sign*spec.height*j/5);
          stroke(last,next);
          last=next;
        }
      }
    }
  }
  return lines;
}

export function timingLabel(row) {
  if (row.phase==='ready') return 'ready';
  if (row.phase==='contact') return 'check';
  const action=row.phase==='guard' ? 'guard' : row.phase==='windup' ? 'in' : 'rest';
  return action+' '+row.left+'t';
}
