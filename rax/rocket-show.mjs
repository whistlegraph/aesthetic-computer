// Rocket Fight uses the room's trajectories and confirmed blasts. All the
// debris, smoke and light are functions of the shot and its age, so seeking
// a replay or dropping frames doesn't change the shape of the explosion.
import { HZ } from './world.mjs';
import { AFTERGLOW, isLauncher, showsRox, ROCKET_BUTTON, ROCKET_SPEED } from './raxette.mjs';
import { model, smallWidth } from './paint.mjs';
import { rocketCloud, FIRE, SOOT, EXHAUST, GLARE } from './rocket-fire.mjs';
import { pressureRadius, rocketPulse } from './rocket-wave.mjs';
import { rocketHit } from './rocket-calls.mjs';

const clamp=t=>Math.max(0,Math.min(1,t));
const smooth=t=>clamp(t)**2*(3-2*clamp(t));
const tau=2*Math.PI;
export { AFTERGLOW };

export function replayRocketBursts(log,tick) {
  const bursts=new Map();
  // Include the first packet after the playhead. Even after a long gap,
  // each confirmed impact belongs at its own tick, never the packet's.
  let lo=0,hi=log.length;
  while (lo<hi) {
    const mid=(lo+hi)>>>1;
    if (log[mid].tick<tick) lo=mid+1;
    else hi=mid;
  }
  for (let i=Math.min(lo,log.length-1);i>=0 && tick-log[i].tick<=AFTERGLOW*HZ;i--) {
    for (const e of log[i].events || []) if (e.type==='blast' && e.rocket && !bursts.has(e.id)) {
      const age=(tick-e.tick)/HZ;
      if (age>=0 && age<AFTERGLOW) bursts.set(e.id,{...e,age});
    }
  }
  return [...bursts.values()].sort((a,b)=>a.tick-b.tick);
}

export function rocketLights(duel,tick,rockets=[],bursts=[],still,doorTick) {
  if (duel?.kind!=='rocket') {
    // Leave the yard's sky and lamps alone while the pressure front passes.
    if (still) return null;
    const burst=bursts.findLast(b=>b.rocket.coop && b.age<.78);
    const rocket=burst?.at || rockets.find(r=>r.coop);
    return rocket ? {rocket, open:0, power:.9, heat:burst ? (1-burst.age/.78)**2 : .14,
      wave:burst ? pressureRadius(burst.age) : 0} : null;
  }
  const start=doorTick ?? duel.startedAt;
  if (!duel.result && start==null) return null;
  const end=duel.result ? (tick-duel.result.endedAt)/HZ : -1;
  const open=duel.result ? 1-smooth((end-1.4)/.95) : smooth((tick-start)/(.62*HZ));
  const beat=still ? 0 : tick/HZ*2;
  const pulse=still ? .5 : .5+.5*Math.cos(tau*beat);
  const last=bursts.at(-1);
  const blast=last && last.age<.78 && (duel.result || last.tick>=(duel.startedAt ?? start));
  // Light the dark socket as it opens, then give the light to the shot.
  const at=(blast ? last.at : rockets.find(r=>isLauncher(r.weaponId))) || ROCKET_BUTTON;
  const socket=doorTick==null || duel.result ? 0 : .14*(1-smooth(((tick-doorTick)/HZ-.55)/.45));
  const heat=still ? 0 : blast ? (1-last.age/.78)**2 : at.dir ? .14 : socket;
  const wave=!still && blast ? pressureRadius(last.age) : 0;
  return {rocket:at,open,beat,pulse,heat,wave,won:!!duel.result,still,power:open*(.82+.09*pulse),
    score:{lamp:[1,.27,.045],rim:[.04,.87,1]}};
}

// The round carries the launcher's colours. Swept fins and the bright
// exhaust ring give it a silhouette from behind, the shooter's usual view.
const missile=model(({quad,tri})=>{
  const rim=(n,r,z)=>[r*Math.sin(n*tau/12),r*Math.cos(n*tau/12),z];
  const mint=0x66fff4, berry=0xff3969;
  for (let i=0;i<12;i++) {
    const tube=(a,b,r,s,ink,end=ink)=>quad(rim(i,r,a),rim(i+1,r,a),rim(i+1,s,b),rim(i,s,b),[ink,ink,end,end]);
    const shell=[0xfffbec,0xb7cbff,0x7274ba,0x494079,0x979bd9,0xf6f5ff][i>>1];
    tube(-.26,-.208,.086,.113,0x251939,0x6a5aa5);
    tube(-.208,-.18,.113,.117,mint);
    tube(-.18,-.02,.117,.127,shell);
    tube(-.02,.114,.127,.124,0x332b56,0x100f2e);
    tube(.114,.135,.124,.118,shell);
    tube(.135,.235,.118,.089,berry,i<4 ? 0xffac7b : 0xe12261);
    tri(rim(i,.089,.235),rim(i+1,.089,.235),[0,0,.365],[berry,berry,0xffdb94]);
    tube(-.31,-.26,.115,.086,0x7761a1,0x2f2a4b);
    tube(-.334,-.31,.116,.115,berry);
    tube(-.34,-.334,.08,.116,0xf9fbff,mint);
    tri(rim(i,.08,-.34),rim(i+1,.08,-.34),[0,0,-.364],0xffffd2);
  }
  for (const sign of [-1,1]) {
    // Narrow eyes on the curved glass of both flanks.
    for (const side of [-1,1]) {
      const p=(y,z)=>[sign*(.128-Math.abs(y)*.26),side*y,z];
      quad(p(.012,.042),p(.065,.06),p(.065,.085),p(.012,.068),mint);
    }
    for (const across of [true,false]) {
      const p=(u,v,z)=>across ? [u*sign,v,z] : [v,u*sign,z];
      const root=p(.09,0,-.055), end=p(.27,0,-.343), back=p(.1,0,-.26);
      for (const face of [-1,1]) {
        const ridge=p(.14,.026*face,-.205), tip=p(.255,0,-.285);
        tri(root,ridge,tip,[0xffd58d,berry,0xff735e]);
        tri(tip,ridge,end,[mint,0xc22067,mint]);
        tri(back,end,ridge,[0x6b3290,berry,0xbd1553]);
        tri(root,back,ridge,0xec3661);
      }
    }
  }
});
const jet=model(({tri})=>{
  for (let i=0;i<12;i++) {
    const p=n=>[.088*Math.sin(n*tau/12),.088*Math.cos(n*tau/12),0];
    tri(p(i),p(i+1),[0,0,-(i%2 ? .87 : .58)],[0x75faff,0xfffff8,0xff792c]);
  }
});

// Emit from the path in metres, not from the last frame's position.
// A blast carries the final segment even if no in-flight packet arrived.
export function rocketWake(at,dir,flight,age,seed,emit,cheap=false) {
  const step=cheap ? .4 : .25;
  const end=ROCKET_SPEED*flight, start=Math.max(.32,end-ROCKET_SPEED*(.64-age));
  for (let n=Math.ceil(start/step); n*step<=end; n++) {
    const back=.34+end-n*step, t=(age+(back-.34)/ROCKET_SPEED)/.64;
    const a=n*2.4+seed, spread=.016+.14*t;
    emit(EXHAUST,t,(cheap ? .5 : .32)*(1-t)**2,
      at.x-dir.x*back+Math.sin(a)*spread,at.y-dir.y*back+.52*t*t+.05*Math.cos(a),
      at.z-dir.z*back+Math.cos(a)*spread,.23+.41*t,a+.5*t);
  }
}

export function rocketPlume(e,emit,cheap,still) {
  const {at,age,rocket}=e, seed=rocket.id*.735, scale=still ? .8 : 1.17;
  if (age<0 || age>=AFTERGLOW) return;
  // Each shot keeps the same rim through all its lobes and replays.
  const tint=rocket.id%5;
  const lift=age*age*.76;
  if (age<.7) {
    // A single luminous pressure front breaks into faster rising lobes.
    const t=age/.7, r=.36+1.64*(1-Math.exp(-15*age));
    emit(FIRE,t,1-smooth((t-.56)/.44),at.x,at.y+.2+lift,at.z,r*scale,seed+.28*t,tint);
    if (!still && age<.25) emit(GLARE,t,.96*(1-age/.25)**2,at.x,at.y+.14,at.z,3.75,0);
  }
  for (let i=0;i<(cheap ? 6 : 11);i++) {
    const a=seed+2.39996*i, k=Math.sin(a*3.14), b=Math.cos(a*2.06);
    const dt=age-.018*(i%5);
    if (dt<=0) continue;
    // Drag arrests the initial expansion. Hot parcels then buoy up
    // through the cooler smoke, whose lit underside cools to charcoal.
    const reach=(1-Math.exp(-10*dt))*(1.29+.52*k)*scale;
    const x=at.x+reach*Math.cos(a), z=at.z+reach*Math.sin(a);
    const y=at.y+.15+(.54+.65*b)*reach+dt*(.75+.38*k);
    const flame=dt/(.61+.14*b), soot=dt/(1.89+.25*k);
    const radius=scale*(.24+(.96+.28*b)*(1-Math.exp(-11*dt)));
    if (flame<1) emit(FIRE,flame,.95*(1-smooth((flame-.57)/.43)),x,y,z,radius,a+k*dt,tint);
    if (soot<1 && dt>.14) emit(SOOT,soot,.74*smooth((dt-.14)/.37)*(1-smooth((soot-.27)/.73)),
      x+.28*dt*dt,y+dt*.71,z+.14*dt,radius*(1+.66*soot),a+.36*k*dt);
  }
}

// Each streak is a hot tip and a trailing sliver oriented across the
// line of sight. Integrate drag and gravity analytically in deck space.
export function rocketSparks(e,camera,cheap,emit,volumes) {
  const {at,age,rocket}=e;
  if (age<0 || age>1.15) return null;
  return model(({tri})=>{
    const [fx,fy,fz]=camera.forward;
    for (let i=0;i<(cheap ? 24 : 56);i++) {
      const angle=i*2.39996+rocket.id*1.42;
      const k=.5+.5*Math.sin(i*47.51+rocket.id);
      const t=age/(.34+.8*k);
      if (t>=1) continue;
      const speed=6+15*k, vx=speed*Math.cos(angle), vz=speed*Math.sin(angle);
      const vy=3+9*Math.cos(i*17.81)+3*k;
      const d=(1-Math.exp(-3.3*age))/3.3, drag=1-3.3*d;
      const x=at.x+vx*d, y=at.y+vy*d-5.8*age*age, z=at.z+vz*d;
      // Burning fragments leave short curls of ash. Sample their earlier
      // positions at fixed instants so the trail hangs as the tip falls.
      const burning=!cheap && k>.95;
      if (burning && emit) for (let j=2;j<=11;j++) {
        const atTime=j*.041, life=(age-atTime)/.44;
        if (life<0 || life>=1) continue;
        const dist=(1-Math.exp(-3.3*atTime))/3.3;
        const h=at.y+vy*dist-5.8*atTime*atTime;
        if (h<.015) break;
        emit(SOOT,.17+.8*life,.57*(1-life)**2,at.x+vx*dist,
          h+.36*life*life,at.z+vz*dist,.125+.29*life,angle+j*.7+life);
      }
      if (y<.015) continue;
      const dx=vx*drag, dy=vy*drag-11.6*age, dz=vz*drag;
      const nx=dy*fz-dz*fy, ny=dz*fx-dx*fz, nz=dx*fy-dy*fx;
      const w=(.032+.028*k)*(1-.73*t)/Math.max(.05,Math.hypot(nx,ny,nz));
      const tail=.012+.062*(1-t)**2, end=[x-dx*tail,y-dy*tail,z-dz*tail];
      tri([x+nx*w,y+ny*w,z+nz*w],[x-nx*w,y-ny*w,z-nz*w],end,
        [t<.48 ? 0xfffece : 0xff9d30,0xffce51,0xff4d13]);
      if (burning && t<.66 && volumes) volumes.line([x,y,z],end,.21,[1,.33,.045],.55*(1-t/.66));
    }
  });
}

export function drawRocketFight({rockets,bursts,tick,eye,camera,draw,clouds,cheap,still,volumes}) {
  const f=camera.forward;
  const emit=(kind,life,alpha,x,y,z,r,roll,tint)=>{
    const far=(x-eye.x)*f[0]+(y-eye.y)*f[1]+(z-eye.z)*f[2];
    // Don't let the camera fly inside a flat wall of smoke. In particular,
    // leave the bore and the reticle clear when looking along one's trail.
    const weight=alpha*smooth((far/r-.25)/1.1);
    if (far<.12 || weight<.025) return;
    clouds.push([far,rocketCloud(kind,life,weight,tint),x,y,z,r,roll]);
  };
  for (const r of rockets) if (showsRox(r)) {
    const {x,y,z,dir}=r, yaw=Math.atan2(dir.x,dir.z), pitch=-Math.atan2(dir.y,Math.hypot(dir.x,dir.z));
    const flight=Math.max(0,(tick-r.born)/HZ);
    const burn=still ? 1 : 1+.14*rocketPulse(flight);
    draw(missile,x,y,z,yaw,pitch,1,still ? 0 : flight*6,false);
    draw(jet,x-dir.x*.33,y-dir.y*.33,z-dir.z*.33,yaw,pitch,burn,0,false);
    if (!still) {
      const toward=clamp(-(f[0]*dir.x+f[1]*dir.y+f[2]*dir.z));
      emit(GLARE,0,.74,x,y,z,(.64+.36*toward)*burn,0);
      if (!cheap && volumes) volumes.glint([x,y,z],1.06*burn,[1,.35,.055],.23+.24*toward);
    }
    for (let i=0;i<4;i++) {
      const d=.49+.23*i;
      emit(FIRE,.12+i*.13,.91-i*.14,x-dir.x*d,y-dir.y*d,z-dir.z*d,(.16+.034*i)*burn,i+flight*2);
    }
    rocketWake(r,dir,flight,0,r.id,emit,cheap);
  }
  for (const e of bursts) {
    if (e.rocket.dir && e.age<.64)
      rocketWake(e.at,e.rocket.dir,(e.tick-e.rocket.born)/HZ,e.age,e.rocket.id,emit,cheap);
    rocketPlume(e,emit,cheap,still);
    const sparks=!still && rocketSparks(e,camera,cheap,emit,volumes);
    if (sparks?.length) draw(sparks,0,0,0,0,0,1,0,false);
  }
}

const titles={air:'AIR STRIKE',direct:'DIRECT HIT',splash:'SPLASH',jump:'ROCKET JUMP',own:'BACKFIRE',ko:'KNOCKOUT'};
export function rocketHighlight(bursts,seat,camera,W,H,hud,still) {
  const e=bursts.findLast(e=>e.age<1.05 && e.rocket.hits.length &&
    (seat<0 || seat===e.seat || e.rocket.hits.some(h=>h.seat===seat)));
  if (!e) return;
  const hit=rocketHit(e);
  const victim=seat===hit.seat;
  const ink=victim ? 0xff715b : hit.ko ? 0xffdb4d : 0x68fff2;
  const target=camera.project(e.at.x,e.at.y,e.at.z);
  const x=target ? Math.round(target.x*W/2) : 0, y=target ? Math.round(target.y*H/2) : 0;
  const u=hud.unit, age=e.age;
  const mark=!victim && target && age<.39 && model(({quad})=>{
    const gap=still ? 7 : 4+6*smooth(age/.39);
    for (const s of [-1,1]) for (const t of [-1,1]) {
      const p=(d,w,z)=>[-x-s*(d+w)*u,y+t*(d-w)*u,z];
      for (const j of [1,0]) {
        const w=.86+.72*j, a=gap-j, b=gap+5+j, z=.000001*j;
        quad(p(a,w,z),p(b,w,z),p(b,-w,z),p(a,-w,z),j ? 0x281333 : ink);
      }
    }
  });
  // Keep the damage above the blast on phones and off to one side on
  // wide screens. A short word like SPLASH still needs the same clearance.
  const title=hit.recoil && !hit.ko && hit.dmg<18 ? '' : titles[hit.call];
  const damage=(victim ? '-' : '')+hit.dmg;
  const digits=(smallWidth(damage)*2+7)*u;
  const w=digits+(title ? smallWidth(title)+10 : 2)*u, h=19*u;
  const gap=Math.min(54*u,W*.14), bound=W/2-hud.safeX;
  const side=x+gap+w>bound && x>0 ? x-gap-w : x+gap;
  const above=H>W || bound+Math.abs(x)<w+gap;
  const left=Math.round(Math.max(-bound,Math.min(bound-w,above ? x-w/2 : side)));
  const rise=(above ? 67 : 17)+(still ? 0 : 12*smooth(age/.66));
  const top=Math.round(Math.max(-H*.24,Math.min(H*.29,y+rise*u)));
  const label=model(({rect,small})=>{
    const dark=0x1f132a;
    rect(-left-w,top-h,.000004,w,h,dark);
    rect(-left-digits-u,top-h+u,.000003,digits,h-2*u,ink);
    small(damage,left+u+digits/2,top-4*u,.000001,2*u,dark);
    if (title) small(title,left+(w+digits)/2+u,top-7*u,.000001,u,ink);
  });
  return {mark,label};
}
