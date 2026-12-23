import { HIGH_BAR as bar, canReachBar, swingPower, barGravity } from './high-bar.mjs';
import { WALK } from './bowl-walk.mjs';
import { backflipPose } from './trick-hud.mjs';
import { LEG, NECK, turnedPoint } from './gait.mjs';
import { headNod } from './binocular.mjs';

const TAU=2*Math.PI;
const red=0xff355c, gold=0xffcc45, mint=0x59ffe3, navy=0x172640;
const steel=[0xfffeef,0xd8f5ff,0x7c9ebd,0x253a59,0x8cb0d4,0xe3f8ff,
  0x7da4c9,0x35476a,0xacc6dc,0xefffff,0x607d9e,0xa3c0df];

// The same curled glove used on a handle, rolled onto the horizontal
// rail. Both thumbs point in and both cuffs meet the extended forearms.
export const barGloves=[-1,1].map(side=>({
  roll:-side*Math.PI/2, curl:.064,
  wrist:[0,0,-.13],palm:[-side*.065,0,-.036],thumb:[side*.051,.068,.023],
  fingers:[.054,.018,-.018,-.054].map(y=>[side*.061,y,-.011]),
}));
const reaching=barGloves.map(glove=>({...glove,curl:0,
  fingers:glove.fingers.map(([x,y])=>[-x*.65,y,.11])}));
const ease=t=>t*t*(3-2*t);
const held=p=>p.highBar ? 1 : 1-ease(Math.min(1,p.footFrames/Math.min(bar.tuckTicks,p.flipTicks)));

// The body travels between two grips. Move the leading palm first,
// then the trailing palm, leaving the other hand fixed in world space.
export function barHand(p,side) {
  const g=p.highBar || p.flipOpen, step=g.shimmy;
  let shift=0, lift=0;
  if (step) {
    const dx=step.to-step.from, lead=dx*side*(g.facing || g.bar)<0;
    const t=p.highBar ? Math.min(1,Math.max(0,(p.x-step.from)/dx)) : step.tick/bar.strideTicks;
    const reach=Math.min(1,Math.max(0,2*t-(lead ? 0 : 1)));
    shift=dx*(ease(reach)-t)*held(p);
    lift=4*reach*(1-reach)*held(p);
  }
  return {shift,lift,glove:(lift>.25 ? reaching : barGloves)[side>0 ? 1 : 0]};
}

// The body hangs from the hands as a chain: upper back, lower back,
// thigh, shin, foot. Each link reads the swing a little later than the
// one above and answers a little harder, so a change of direction runs
// down to the toes: thrown past the line at each high point, trailing
// through the bottom. It keeps no history. Every eye works it out from
// the same grip, and a tape played twice shows the same body.
const CHAIN=[[.02,.13],[.05,.2],[.085,.34],[.125,.4],[.165,.3]]; // (seconds behind the hands, radians at full throw)
const calmSway=.16, kick=.14;
export function barFlow(p,t=0) {
  const g=p.highBar || p.flipOpen, grip=held(p), tuck=ease(g.tuck || 0)*grip;
  const speed=g.speed || 0, angle=g.angle ?? Math.sign(speed || 1)*g.t0*TAU;
  const power=swingPower({angle,speed,tuck:g.tuck}), calm=Math.max(0,1-6*power);
  const pull=-barGravity*Math.sin(angle), drag=10*(1+power*power);
  // Where the link is in the swing: thrown out by the turn (the sine)
  // and left behind by the speed. A still body only breathes and drifts.
  const [upper,lower,hip,knee,foot]=CHAIN.map(([late,most])=>most*Math.tanh(
    Math.sin(angle-late*speed+.5*late*late*pull)-(speed-late*pull)/drag+
    calm*calmSway*Math.sin(1.3*(t-8*late))));
  const open=grip*(1-.75*tuck);
  const tap=(g.tap || 0)*kick*(1+Math.cos(angle))*open;
  // A knee only folds back. Thrown ahead the leg stays long, a pike.
  const thigh=tap+(lower+hip)*open+2.24*tuck;
  const shin=thigh-2.61*tuck-(Math.max(0,-knee)+.05*calm)*open;
  const load=Math.cos(angle)+speed*speed/barGravity;
  return {thigh,shin,shoePitch:1.02-shin-(foot<0 ? foot : .4*foot)*open+.12*open*(1-calm), // (toes stay pointed: they give less than they trail)
    flex:(upper+lower)/2*open+.3*tuck, wave:(lower-upper)/2*open,
    head:(1.4*upper*open+.2*tuck), shrug:grip*.028*Math.tanh(Math.max(0,load)/2.5)};
}

// Rotate thigh and shin separately so the knees come up to the chest
// and the heels fold back. Open from that exact pose on a dismount.
export function barLeg(p,hip,side,right,ahead,flow=barFlow(p)) {
  const bone=(root,d,angle)=>{
    const x=-side*.058, reach=Math.sqrt(1-x*x), z=reach*Math.sin(angle);
    return [root[0]+d*(right.x*x+ahead.x*z),root[1]-d*reach*Math.cos(angle),
      root[2]+d*(right.z*x+ahead.z*z)];
  };
  const knee=bone(hip,LEG[0],flow.thigh);
  return {knee,ankle:bone(knee,LEG[1],flow.shin),shoePitch:flow.shoePitch};
}

// The back takes the same wave: one bow from pelvis to neck, and an S
// where the low back has moved and the upper back has yet to follow.
// Both ends stay where the hips and the hands have them (spine.mjs).
export function barSpine(fl,flow) {
  fl.flex=flow.flex;
  fl.flexV=0;
  fl.wave=flow.wave;
}

// A turned steel rail in two enamel uprights. Keep the hand span clear
// between the tape marks. A row of lamps in each post shows the swing.
export function createHighBar(model,metal) {
  const frame=model(({quad,tri,box})=>{
    const finish={texture:metal,uv:[[0,0],[.4,0],[.4,1],[0,1]]};
    function turn(point,rings) {
      for (let i=0;i<steel.length;i++) {
        const at=(j,[d,r])=>point(d,r*Math.cos(j*TAU/steel.length),r*Math.sin(j*TAU/steel.length));
        const a=steel[i], b=steel[(i+1)%steel.length];
        for (let k=1;k<rings.length;k++) {
          const lo=rings[k-1],hi=rings[k],ink=hi[2];
          quad(at(i,lo),at(i+1,lo),at(i+1,hi),at(i,hi),ink ?? [a,b,b,a],ink ? null : finish);
        }
        for (const end of [rings[0],rings.at(-1)])
          tri(at(i,end),at(i+1,end),point(end[0],0,0),gold);
      }
    }
    const half=bar.half, h=bar.y-WALK.y;
    turn((x,y,z)=>[x,h+y,z],[
      [-half-.16,.09],[-half-.12,.14,navy],[-half+.12,.14,red],
      [-half+.16,.08,navy],[-half+.21,.08,gold],[-half+.22,.044,navy],
      [-.57,.044],[-.50,.045,navy],[-.45,.045,mint],
      [.45,.045],[.50,.045,mint],[.57,.044,navy],
      [half-.22,.044],[half-.21,.08,navy],[half-.16,.08,gold],
      [half-.12,.14,navy],[half+.12,.14,red],[half+.16,.09,navy],
    ]);
    for (const x of [-half,half]) {
      turn((y,z,u)=>[x+u,y,z],[
        [0,.23],[.06,.23,navy],[.1,.17,gold],[.19,.12,navy],
        [.38,.12,red],[.42,.095,navy],[.52,.095],
        [.57,bar.post,mint],[h-.54,bar.post,red],[h-.49,bar.post,navy],
        [h-.2,bar.post],[h-.16,.11,gold],[h,.11,navy],
      ]);
      for (const s of [-1,1]) box(x,h/2,s*.082,.084,1.36,.018,navy,navy,navy);
    }
  });
  const lights=[];
  return (draw,players,me,seat)=>{
    draw(frame,0,WALK.y,bar.z);
    // Each gymnast sees their own cue. Spectators see the strongest swing.
    let power=me?.alive && me.highBar ? swingPower(me.highBar) : 0;
    if (!me?.highBar) for (let i=0;i<players.length;i++) {
      if (i===seat && me) continue;
      const p=players[i];
      if (p?.alive && p.highBar) power=Math.max(power,swingPower(p.highBar));
    }
    const n=Math.floor(power*10);
    if (!n) return;
    const lit=lights[n] ??= model(({quad})=>{
      for (const x of [-bar.half,bar.half]) for (const z of [-.093,.093]) {
        for (let j=0;j<n;j++) {
          const y=(bar.y-WALK.y)/2-.634+j*.13;
          quad([x-.033,y,z],[x+.033,y,z],[x+.033,y+.098,z],[x-.033,y+.098,z],n===10 ? gold : mint);
        }
      }
    });
    draw(lit,0,WALK.y,bar.z,0,0,1,0,false);
  };
}

// Interpolated positions follow a chord, and a movement datagram may
// carry a newer position than angle. Project back onto the orbit so
// neither hand leaves the rail, including across the handstand seam.
const gripAngle=(p,eyeHeight,facing)=>Math.atan2(facing*(p.z-bar.z),bar.y+eyeHeight-.9-p.y);
export function highBarPose(p,eyeHeight) {
  const g=p.highBar, facing=g?.facing ?? p.flipOpen.bar;
  const body={...p,yaw:facing>0 ? 0 : 180,pitch:0};
  if (g) {
    const angle=gripAngle(p,eyeHeight,facing);
    body.highBar={...g,angle};
    body.z=bar.z+bar.length*facing*Math.sin(angle);
    body.y=bar.y+eyeHeight-.9-bar.length*Math.cos(angle);
  }
  return body;
}

// With both hands fixed, a sideways glance ends along the rail. Stop
// the input there too, so reversing the stick moves the eyes at once.
export function barLookYaw(yaw,facing) {
  const centre=facing>0 ? 0 : 180;
  const delta=yaw-centre;
  const side=delta-360*Math.round(delta/360);
  return (centre+Math.max(-90,Math.min(90,side))+360)%360;
}

// Work in the upright body's coordinates. The eye, its axes and the
// arms then take the same turn about the hip even through handstand.
export function highBarCamera(p,eyeHeight,aspect=16/9,lastGrip) {
  // Drop and a soft release end the grip without starting a flip. Ease
  // the last tilt out over the existing cooldown, local to this eye.
  const drop=lastGrip && p.barCooldown && !p.footTrick && !p.onGround && !p.swimming ? lastGrip : null;
  if (!p.highBar && !p.barReach && !p.flipOpen?.bar && !drop) return null;
  const inputYaw=p.lookYaw ?? p.yaw ?? 0;
  const look=(p.highBar ? barLookYaw(inputYaw,p.highBar.facing) : inputYaw)*Math.PI/180;
  const facing=p.highBar?.facing ?? p.flipOpen?.bar ?? drop?.facing ?? (Math.cos(look)<0 ? -1 : 1);
  const t=p.barReach ? Math.min(1,(bar.reachTicks-p.barReach)/5)
    : p.highBar ? 1 : drop ? p.barCooldown/bar.cooldown
    : Math.max(0,1-p.footFrames/Math.min(22,p.flipTicks));
  const grip=ease(t);
  // Lean toward the bar while still rising. At contact the shoulders
  // have already turned into the swing, even for a catch from the bank.
  const body=p.barReach || drop ? {...p,highBar:{facing,angle:(drop?.angle ?? gripAngle(p,eyeHeight,facing))*grip}}
    : highBarPose(p,eyeHeight);
  const narrow=grip*Math.max(0,Math.min(1,(1.35-aspect)/.35));
  // Look along the rail without turning the head into a raised arm.
  // The eyes finish the sideways glance while the shoulders stay put.
  const yaw=p.barReach ? look-Math.atan2(facing*Math.sin(look),facing*Math.cos(look))*grip : look;
  const headYaw=yaw-.6*facing*Math.sin(yaw)*grip;
  const tilt=p.lookPitch ?? p.pitch ?? 0;
  const lift=38;
  const pitch=tilt+grip*(p.barReach ? lift-tilt : lift*(1-Math.abs(tilt)/90));
  // avatarFace centres the eyes at 1.625 m, .19 m forward of the
  // neck. Tip the head back to see the rail and nod it toward the feet.
  const lean=pitch>0 ? -Math.min(1.1,pitch*1.1/lift) : headNod(pitch);
  const [x,y,z]=turnedPoint([0,1.625-NECK,.19],headYaw,lean);
  const eye={x:body.x+x*grip,y:body.y+(NECK+y-eyeHeight)*grip,z:body.z+z*grip};
  const a=pitch*Math.PI/180;
  const aim={x:eye.x+Math.sin(yaw)*Math.cos(a),y:eye.y+Math.sin(a),z:eye.z+Math.cos(yaw)*Math.cos(a)};
  return {eye,aim,grip,lean,yaw,headYaw,pitch,widen:10*grip+16*narrow,turn:backflipPose(body,body.y-eyeHeight),
    hold:p.highBar ? body.highBar : drop};
}

const jumpKey=input=>input==='pad' ? 'A' : input==='touch' ? 'JUMP' : 'SPACE';
const pushKey=(input,dir)=>input==='keys' ? (dir>0 ? 'W' : 'S') : (dir>0 ? 'UP' : 'DOWN');

// Lead the turnaround by a few frames so a player can follow with a thumb.
// Once there is enough energy to clear the top, keep driving the same way.
export function swingCue(g) {
  if (swingPower(g)>=1) return Math.sign(g.speed);
  if (Math.abs(g.speed)<=.1 && Math.abs(g.angle)<=.1) return 0;
  return Math.sign(g.speed-1.5*Math.sin(g.angle));
}

export function highBarLabel(p,input) {
  const jump=jumpKey(input), g=p.highBar;
  if (!g) return 'High bar. Press '+jump+' to catch as you jump into reach.';
  const action=swingPower(g)>=1 ? 'Hold '+pushKey(input,g.speed)+' for giants.' :
    'Alternate '+(input==='keys' ? 'W and S' : 'up and down on the left stick')+' at each high point.';
  const shimmy=input==='keys' ? 'with A and D' : 'by moving the left stick sideways';
  const tuck=input==='keys' ? 'Shift' : input==='pad' ? 'B' : 'Duck';
  return 'High bar. '+action+' Shimmy '+shimmy+'. Hold '+tuck+' to tuck. Press '+
    jump+' to release or '+(input==='touch' ? 'tap Drop to let go gently.' : 'X to drop.');
}

export function highBarHint(p,input) {
  const jump=jumpKey(input);
  const g=p?.highBar;
  if (!g) return canReachBar(p) ? jump+'  CATCH HIGH BAR' : null;
  const pump=input==='keys' ? 'W / S' : 'UP / DOWN';
  return (swingPower(g)>=1 ? 'HOLD '+pushKey(input,g.speed) : 'PUMP '+pump)+'   '+jump+' RELEASE';
}

export function barHud(model,p,input,W,H,unit) {
  const g=p.highBar, hint=highBarHint(p,input);
  const count=g?.giants ? g.giants+' '+(g.speed>0 ? 'BACK' : 'FRONT')+' GIANT'+(g.giants===1?'':'S') : '';
  const tips=input==='keys' ? 'A/D SHIMMY  SHIFT TUCK  X DROP' :
    input==='pad' ? 'L/R SHIMMY  B TUCK  X DROP' : 'L/R SHIMMY  DUCK TO TUCK';
  const label=g?.tuck>0 ? (count ? count+'  ' : '')+'TUCK' :
    count || (g && (g.shimmy || swingPower(g)<.15) ? tips : '');
  const w=hint.length*6+8, wide=label.length*6+8;
  const u=Math.max(1,Math.min(unit,Math.floor((W-8)/Math.max(w,wide)),Math.floor(H/140)));
  const y=H/2-Math.min(H-11*u,Math.round(H*(H>W*1.25 ? .22 : .93)));
  const x=W%2===u%2 ? 0 : .5;
  const full=g && swingPower(g)>=1;
  const next=g && !full && swingCue(g);
  return model(({rect,text})=>{
    rect(-w*u/2,y-9*u,.000004,w*u,13*u,navy);
    if (next) {
      const key=pushKey(input,next);
      const at=hint.indexOf(' '+key+' ')+1;
      text(hint.slice(0,at)+' '.repeat(key.length)+hint.slice(at+key.length),x,y,0,u,0xffffff);
      text(key,x+(2*at+key.length-hint.length)*3*u,y,0,u,mint);
    } else text(hint,x,y,0,u,full ? gold : 0xffffff);
    if (label) {
      rect(-wide*u/2,y+4*u,.000004,wide*u,12*u,count ? gold : mint);
      text(label,x,y+12*u,0,u,navy);
    }
  });
}
