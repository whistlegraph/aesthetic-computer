// Skin the Wand strokes once for both rendering and ray tests.
// Coordinates are in the bind pose. +X is screen left from the south stone.
import { flowerModel, flowerLevel } from './flower-cast.mjs';
import { ff80 } from './ff80-mesh.mjs';
import { flowerScore, flowerPulse, syllable, howlLength, protestJaw } from './flower-score.mjs';

export const parts = ['left', 'top', 'right', 'face', 'stem'];
export const WINDUP = .8;
const point = (x,y,z) => [-x*.00011, (y+33468)*.00011, 5.5-z*.00011];
const hinges = [point(-7400,20400,30000), point(1800,24700,30100), point(6500,20000,31600)];
// The lock points lie on paint, including the front fold of the loop.
const anchors = [point(-19000,22400,32000), point(3000,33200,30600), point(17000,18800,31600),
  point(900,18200,34800), point(-1000,3600,30400)];
const clamp = x => Math.min(1, Math.max(0,x));
const mix = (a,b,t) => [a[0]+(b[0]-a[0])*t, a[1]+(b[1]-a[1])*t, a[2]+(b[2]-a[2])*t];
const dot = (a,b) => a[0]*b[0]+a[1]*b[1]+a[2]*b[2];

// Each bone maps a point in the original drawing into the parent's frame.
// Skin weights follow the pen along the loop (it crosses itself in height).
const root = {at:p => p};
function bone(parent, pivot, yaw, pitch, roll, slide=0) {
  const c=Math.cos(yaw), s=Math.sin(yaw), a=Math.cos(pitch), b=Math.sin(pitch);
  const u=Math.cos(roll), v=Math.sin(roll);
  const rotate = ([x,y,z]) => {
    const right=u*x-v*y, up=v*x+u*y, back=b*up+a*z;
    return [c*right-s*back, a*up-b*z, s*right+c*back];
  };
  const around = p => {
    const r=rotate([p[0]-pivot[0], p[1]-pivot[1], p[2]-pivot[2]]);
    return parent.at([pivot[0]+r[0], pivot[1]+r[1], pivot[2]+r[2]+slide]);
  };
  // Flatten the chain to an affine transform before touching any vertices.
  const o=around([0,0,0]);
  const axis = p => around(p).map((n,i) => n-o[i]);
  const X=axis([1,0,0]), Y=axis([0,1,0]), Z=axis([0,0,1]);
  return {X,Y,Z,at:([x,y,z]) => [
    o[0]+x*X[0]+y*Y[0]+z*Z[0], o[1]+x*X[1]+y*Y[1]+z*Z[1], o[2]+x*X[2]+y*Y[2]+z*Z[2],
  ]};
}

const skin = (bones,k,p) => {
  const i=Math.floor(k), q=bones[i].at(p);
  return k===i ? q : mix(q, bones[i+1].at(p), k-i);
};

function ribbon([color,...coords]) {
  const points=[];
  for (let j=0;j<coords.length;j+=3) points.push(point(...coords.slice(j,j+3)));
  return {color,points};
}
const strokes=parts.map(name => ff80[name].map(ribbon)), marks=ff80.marks.map(ribbon);
function paint(runs, move, flash=false) {
  const count=runs.reduce((n,r) => n+r.points.length/2-1,0);
  const mesh=new Float32Array(36*count), ends=[];
  let offset=0;
  for (const [index,{color,points}] of runs.entries()) {
    const rgb=[color>>16, color>>8&255, color&255].map(c => flash ? .7+.3*c/255 : c/255);
    const posed=points.map((p,j) => move(p,index,Math.floor(j/2)/(points.length/2-1)));
    for (let j=0;j+3<posed.length;j+=2) {
      for (const k of [0,2,3,0,3,1]) {
        mesh.set(posed[j+k],offset);
        mesh.set(rgb,offset+3);
        offset+=6;
      }
    }
    ends.push(offset);
  }
  return {mesh,ends};
}

// The stone keeps the unanimated original.
export function flowerRelief(draw) {
  for (const runs of [...strokes,marks]) draw(paint(runs,p => p).mesh);
}

export function flowerPose(f,time) {
  const age=f.spit == null ? Infinity : Math.max(0,time-f.spit);
  const heat=f.charge ? clamp((time-f.charge.at)/(f.charge.windup ?? WINDUP)) : clamp(1-age/.09);
  const kick=age < .33 ? Math.sin(age*Math.PI/.33) : 0;
  const blink=(time-f.startedAt)%3.1;
  const wink=Math.max(0,1-Math.abs(blink-1.7)/.105);
  // A severed petal makes both eyes flinch.
  let flinch=0;
  for (let i=0;i<3;i++) if (!f.hp[i]) flinch=Math.max(flinch,1-Math.abs(time-f.hit[i]-.075)/.085);
  const pose={number:f.number,gaze:f.gaze,heat,kick,blink:Math.max(wink,flinch)};
  const score=flowerScore(f.number);
  if (!score) return pose;
  // Freeze these values with a detached brush stroke, just like its gaze.
  const elapsed=Math.max(0,time-f.startedAt);
  pose.talk=syllable(score,elapsed);
  if (f.protest && f.hp[3]) {
    const line=score.protests[f.protest.line];
    pose.talk=Math.max(pose.talk,protestJaw(line,time-f.protest.at));
  }
  if (f.gaze && !f.charge && age<howlLength(score)) {
    const t=age/howlLength(score), vibrato=Math.sin(2*Math.PI*(3+f.number%3)*t);
    pose.howl=Math.min(1,t*18,(1-t)*7)*(.78+.2*vibrato);
  }
  pose.beat=flowerPulse(elapsed/score.beat);
  pose.sore=0;
  pose.tilt=0;
  // Keep the recoil in the shared skeleton. A round in flight and a
  // detached stroke both see exactly the same bend as the camera.
  for (let i=0;i<5;i++) {
    if (!f.hp[i] || f.hit[i]==null) continue;
    const t=(time-f.hit[i])/.26;
    if (t<=0 || t>=1) continue;
    const recoil=Math.sin(2*Math.PI*t)*(1-t)**2*1.65;
    (pose.recoil??=[])[i]=recoil;
    if (i===4) continue;
    const wince=Math.min(1,t*5)*(1-t*t)**2;
    pose.blink=Math.max(pose.blink,(f.hp[i]%2 ? .87 : .42)*wince);
    pose.talk=Math.max(pose.talk,(i===3 ? 1 : .82)*wince);
    pose.tilt+=(i===0 ? 1 : i===2 ? -1 : f.hp[i]%2 ? .6 : -.6)*.48*recoil;
  }
  for (let i=0;i<3;i++) {
    if (f.hp[i]) continue;
    const t=time-f.hit[i], wince=t>0 && t<.45 ? Math.sin(Math.PI*t/.45) : 0;
    pose.sore=Math.max(pose.sore,wince);
    pose.tilt+=(1-i)*wince;
  }
  pose.bare=Number(!f.hp[0] && !f.hp[1] && !f.hp[2]);
  return pose;
}

// Slide the original dark stripe across each eye. The bordering whites
// share its edges, even when the lids shut or the player passes overhead.
function eye(runs, head, gaze, open) {
  const [left,iris,right]=runs;
  const [a,b]=left.points, [,,c,d]=right.points;
  const origin=head.at(mix(a,d,.5));
  const to=gaze ? [gaze.x-origin[0], gaze.y-origin[1], gaze.z-origin[2]] : [0,0,0];
  const depth=Math.max(.5,-dot(to,head.Z));
  const look=axis => Math.max(-1,Math.min(1,3.8*dot(to,axis)/depth));
  const x=.5-.29*look(head.X), y=.5-.16*look(head.Y);
  const at=(u,v) => mix(mix(a,c,u),mix(b,d,u),.5+(v-.5)*open);
  const panel=(color,u,v,l,h) => ({color,points:[at(u,v),at(u,h),at(l,v),at(l,h)]});
  return [
    panel(left.color,0,0,x-.16,1), panel(right.color,x+.16,0,1,1),
    panel(left.color,x-.16,0,x+.16,y-.32), panel(right.color,x-.16,y+.32,x+.16,1),
    panel(iris.color,x-.16,y-.32,x+.16,y+.32),
  ];
}

function expression(head,{gaze,heat,kick,blink}) {
  const face=strokes[3], gape=Math.max(heat,kick);
  const open=.055+.945*(1-blink)*(1-.25*heat);
  const teeth=face.slice(7).map(({color,points},i) => ({color,
    points:points.map(([x,y,z]) => [x,y+(i%2 ? .105 : -.13)*gape,z])}));
  return [face[0], ...eye(face.slice(1,4),head,gaze,open), ...eye(face.slice(4,7),head,gaze,open), ...teeth];
}

export function flowerRig(pose,time) {
  if (pose.number) return seriesRig(pose,time);
  // Unnumbered recordings use the original Low Poly sculpture (FF 80).
  const {gaze,heat,kick,blink}=pose;
  const pulse=Math.sin(time*2.7), sway=Math.sin(time*1.9);
  const stalk=bone(root,[.13,2,5.73],gaze?.yaw || 0,.018*pulse,.028*sway);
  // Gather the loop behind the foot when someone runs underneath.
  const loop=bone(stalk,[.15,4,4.5],.025*sway,.025*pulse-.08*heat+.1*kick,0,gaze?.tuck);
  const neck=bone(loop,[.15,6.65,5.6],0,.035*pulse+.1*heat-.14*kick,-.025*sway);
  const head=bone(neck,[0,5.95,2.12],0,(gaze?.pitch || 0)+.1*heat-.17*kick,.045*Math.sin(time*2.1));
  const stem=[root,stalk,loop,neck,head];
  const stemWeight=k => clamp((k-5)/2.4)+clamp((k-7.4)/5)+clamp((k-19)/6)+clamp((k-32)/3);
  function part(i,flash=false) {
    if (i===4) {
      const move=(p,j,t) => skin(stem,stemWeight(j+t),p);
      return {...paint(strokes[i],move,flash), anchor:move(anchors[i],32,.55)};
    }
    if (i===3) return {...paint(expression(head,{gaze,heat,kick,blink}),head.at,flash), anchor:head.at(anchors[i])};
    const side=[1,0,-1][i], wave=Math.sin(time*(3+i*.5));
    const roll=wave*[-.075,.065,.18][i]+side*(.13*heat-.18*kick);
    const petal=bone(head,hinges[i],side*.08*wave,side ? 0 : .09*wave,roll);
    const curl=.19*Math.sin(time*4+i)+.26*(heat-kick);
    const tip=bone(petal,mix(hinges[i],anchors[i],.65),side*curl,side ? 0 : curl,0);
    const move=p => skin([petal,tip],clamp((side ? side*p[0]-1.35 : p[1]-6.92)*1.15),p);
    return {...paint(strokes[i],move,flash), anchor:move(anchors[i]),
      marks:i===2 ? paint(marks,move).mesh : null};
  }
  const [x,y,z]=head.at([-.12,5.56,1.54]);
  return {part,mouth:{x,y,z}};
}

// Blink the original lids, whites and pupils about the same center. When
// there is no separate pupil, the whole ink mark follows the player.
function lookAt(head,eye,gaze,open) {
  const {mid,width,whole}=eye, pos=head.at(mid);
  const to=gaze ? [gaze.x-pos[0],gaze.y-pos[1],gaze.z-pos[2]] : [0,0,0];
  const look=axis=>Math.max(-1,Math.min(1,3.8*dot(to,axis)/Math.max(.5,-dot(to,head.Z))));
  const dx=width*.36*look(head.X), dy=width*.26*look(head.Y);
  const move=track=>([x,y,z])=>head.at([x+(track ? dx : 0),
    mid[1]+(y-mid[1]+(track ? dy : 0))*open,z]);
  return [move(whole),move(true)];
}

function seriesRig({number,gaze,heat,kick,blink,talk=0,howl=0,beat=0,sore=0,tilt=0,bare=0,recoil},time) {
  const model=flowerModel(number), {neck,mouth}=model;
  const score=flowerScore(number), voice=score.hz/320;
  const sway=Math.sin(time*(1.22+.63*voice)+number), breath=Math.sin(time*2.6);
  // Leave the painted foot at the stone. Gather the upper stem on the
  // inhale, lean into the throw, then rock back as the jaw flies open.
  const reach=flowerLevel(number)/16, drive=heat*heat*(.28+.61*reach)-kick*(.16+.25*reach);
  const stalk=bone(root,[.13,0,5.73],gaze?.yaw||0,.023*breath,(.039+.046*reach)*sway);
  const stemHit=recoil?.[4]||0, faceHit=recoil?.[3]||0;
  const bend=bone(stalk,[.13,2.8,4.8],0,.037*(heat-kick)+.037*sore-.019*beat+.09*stemHit,
    .02*sway+.042*howl*breath+.11*stemHit,(gaze?.tuck||0)-drive+.12*breath+.24*(stemHit+faceHit));
  talk=Math.max(talk,.76*howl);
  // Look up on a syllable. Pull back from the side that was hit, then
  // hunch forward once the face loses its last cover.
  const nod=.105*heat-.16*kick+.09*talk+.13*sore-.041*bare+.145*faceHit;
  const roll=.044*sway+.125*tilt+talk*.105*(number%2 ? 1 : -1)+.023*beat;
  const head=bone(bend,neck,0,(gaze?.pitch||0)+nod,roll);
  const gape=Math.max(heat,kick,talk,sore,howl);
  const open=.06+.94*(1-blink)*(1-.24*heat+.25*kick+.2*talk+.09*howl-.12*bare);
  const jaw=bone(head,mouth,0,-.14*gape,.045*kick);
  const [x,y,z]=head.at(mouth);
  function part(i,flash=false,damage=0) {
    const {points,indices,runs,ends,aim}=model.parts[i];
    let move, expression;
    if (i===4) {
      move=p=>{
        const high=p[4] ? mix(bend.at(p),head.at(p),p[4]) : bend.at(p);
        return p[3]===1 ? high : mix(p,high,p[3]);
      };
    } else if (i===3) {
      const [l,r]=model.eyes.map((e,k)=>lookAt(head,e,gaze,open*(1+(k ? 1 : -1)*.23*tilt)));
      const speak=([x,y,z])=>jaw.at([x+(x-mouth[0])*(.12*talk-.08*heat),
        y+(y-mouth[1])*(.28*gape+.2*talk)-.11*gape,z-.065*heat]);
      // Plane Pals has a continuous face with no separate mouth stroke.
      const cheek=([x,y,z])=>head.at([x,y-.19*talk*clamp(1.35-(y-mouth[1])**2-(x-mouth[0])**2),z]);
      expression={face:number===14 ? cheek : head.at,eyeL:l[0],eyeR:r[0],pupilL:l[1],pupilR:r[1],jaw:speak};
    } else {
      const side=1-i, wave=Math.sin(time*(2.6+.37*i)+i);
      const hit=recoil?.[i]||0;
      const flare=.072*heat-.13*kick+.072*talk+.034*beat-.081*sore-.12*hit;
      // Plane Pals has two long loops growing out of the lower stem.
      // Nodding those from the face pivot sweeps them behind the stem.
      const petal=number===14 && i<2
        ? bone(bend,[.13,3.3,5.73],.034*wave,.11*hit,.038*wave+.12*flare,.14*hit)
        : bone(head,neck,side*(.057*wave+.08*heat+.17*hit),side ? 0 : .065*wave+flare+.29*hit,.053*wave+side*flare);
      move=petal.at;
    }
    const posed=[], mesh=new Float32Array(indices.length*6);
    let j=0,k=0;
    for (const {name,color,until,end} of runs) {
      const apply=move||expression[name];
      while (posed.length<until) posed.push(apply(points[posed.length]));
      // Heat the dye, then char it. Keep eyes and teeth legible on the
      // last hit. Never write the damage back to the shared palette.
      let rgb=color;
      if (damage && (i!==3 || name==='face')) {
        const [r,g,b]=color, heat=damage*(1.6-.6*damage);
        const ember=.56+.44*Math.max(r,g,b);
        rgb=mix(color,[ember*(1.36-.86*damage),.27*(1-damage)+.035,.047],heat);
      }
      if (flash) rgb=rgb.map(c=>c+(.58-.26*damage)*(1-c));
      while (j<end) {
        const p=posed[indices[j++]];
        mesh[k++]=p[0]; mesh[k++]=p[1]; mesh[k++]=p[2];
        mesh[k++]=rgb[0]; mesh[k++]=rgb[1]; mesh[k++]=rgb[2];
      }
    }
    const a=aim*6;
    const anchor=[0,1,2].map(k=>(mesh[a+k]+mesh[a+k+6]+mesh[a+k+12])/3);
    return {mesh,ends,anchor};
  }
  return {part,mouth:{x,y,z}};
}
