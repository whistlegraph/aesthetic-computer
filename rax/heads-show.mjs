import { HZ, SCHEME_LEAD } from './world.mjs';
import { reelAt, hatchPoint, HATCHES, HATCH_HOMES, HATCH_OPEN_TICKS, REEL_STOPS } from './heads-round.mjs';
import { pickupAvailable } from './stage-furniture.mjs';
import { ENEMIES } from './enemies.mjs';
import { stonePlug, band } from './stone-plug.mjs';
import { model, smallWidth } from './paint.mjs';

const clamp = t => Math.max(0,Math.min(1,t));
const ease = t => t*t*(3-2*t);
const candy = {
  head:[1,.21,.41], kite:[.76,.28,1], gnat:[.09,.84,1],
  anvil:[.46,.38,1], bell:[1,.56,.12],
};
// Use the same dome and eight banks of spotlights as Flowers. Send a
// concentric pool across centre court on a reel stop or a new arrival.
export function headsLights(round,tick,heads,still=false) {
  const age = tick-round.start, ended = round.result ? tick-round.ended : -1;
  const open = still ? 1 : ease(clamp(age/(HZ*.55))) * (1-ease(clamp((ended/HZ-.7)/1.6)));
  if (!open) return null;
  const landed = REEL_STOPS.filter(t => t<=age).length;
  const last = age<SCHEME_LEAD ? (REEL_STOPS[landed-1] ?? 0) : SCHEME_LEAD;
  let dt = ended<0 ? (age-last)/HZ : ended/HZ;
  if (ended<0) for (const h of heads) if (h[7]!=null) dt = Math.min(dt,h[7]);
  const beat = still ? 0 : age/HZ*2;
  const won = round.result==='won';
  const pulse = still ? .4 : .5+.5*Math.cos(beat*Math.PI*2);
  const heat = still ? 0 : .48*(1-ease(clamp(dt/.32)));
  const lamp = won ? [1,.84,.24] : candy[round.lineup[Math.max(0,landed-1)]] || candy.head;
  const rim = lamp[2]>.8 ? [1,.38,.61] : [.08,.94,.94];
  return {center:true,score:{lamp,rim},open,beat,won,pulse,heat,still,
    power:open*(.82+.12*pulse+.1*heat), wave:!still && dt>0 && dt<1 ? 16*dt : 0};
}

// The socket is already cut through the flagstones. Retract the insert
// along the local normal, leaving the stepped lining and delivery rails.
export function hatchModels(texture) {
  const bays = HATCHES.map((site,i)=>{
    const hole = stonePlug(site,undefined,1), {rim,normal}=hole, point = hole.face;
    const plug = hole.plug(texture);
    const pivot = point(0,0);
    const rimLight = model(({quad})=>{
      band(quad,rim(.974,-.021),rim(.91,-.015),0x231937);
      band(quad,rim(.91,-.015),rim(.85,-.024),[0xffad33,0xffad33,0xfff1a1,0xfff1a1]);
      band(quad,rim(.85,-.024),rim(.82,-.084),0x4d354d);
      band(quad,rim(.82,-.084),rim(.81,-.131),0x80fff1);
      band(quad,rim(.81,-.131),rim(.79,-.216),0x292139);
    });
    const rack = model(({quad})=>{
      for (const side of [-1,1]) {
        const u = side*.37;
        for (let j=0;j<3;j++) {
          const d = -.142+.23*j;
          const a = point(u,-.33,d), b = point(u+.066*side,-.33,d);
          const c = point(u+.066*side,-.33,d+.18), e = point(u,-.33,d+.18);
          quad(a,b,c,e,0x87efff);
          quad(e,c,point(u+.066*side,-.386,d+.18),point(u,-.386,d+.18),0x45639c);
        }
      }
    });
    return {site,plug,pivot,normal,rimLight,rack,home:HATCH_HOMES[i]};
  });
  return (draw,age,still,volumes,only=null,slide=null)=>{
    const t=still ? 1 : ease(clamp(age/HATCH_OPEN_TICKS));
    for(const {site,plug,pivot,normal,rimLight,rack,home} of bays) {
      if (only && site!==only) continue;
      draw(rimLight,0,0,0,0,0,1,0,false);
      if (slide) slide(draw,t);
      else if (t<1) {
        const scale = 1-.21*t;
        const [x,y,z] = pivot.map((v,i)=>v*(1-scale)-[normal.x,normal.y,normal.z][i]*t*.29);
        draw(plug,x,y,z,0,0,scale);
      }
      if (t>.72) draw(rack,0,0,0,0,0,1,0,false);
      if (volumes) volumes.glint([home.x,home.y+.08,home.z],.85,[1,.62,.2],.32*t);
    }
  };
}

// The Flower and Rocket panels lend guns immediately. Travel from the
// actual opening to the moving hand without changing who can shoot.
export function loanPose(site,age,doorAge) {
  // Keep the first Rox behind the moving door. The next one is already
  // on the rails when a second player takes it.
  const pop=doorAge==null ? age : doorAge-HATCH_OPEN_TICKS;
  const reach=Math.min(age,pop);
  if (!site || reach>=HZ*.54) return null;
  const slot=HATCHES.indexOf(site);
  const pose=hatchPoint(slot,clamp(pop/(HZ*.25)));
  return {pose:{...pose,yaw:site.bearing+Math.PI/2,pitch:0},t:ease(clamp((reach/HZ-.19)/.35))};
}

// Each reel has a fixed ten-pixel window. Crop both faces to it as they
// turn, so the final three portraits are exactly the server's spawn order.
export function headsPanel(round,tick,remaining,armed,still,place,face,flip,unit,W,H) {
  const spinning = !round.result && tick-round.start<SCHEME_LEAD && !remaining;
  const result = round.result==='won' ? 'All clear!' : 'Try again!';
  const text = round.result ? result : !armed ? 'Get a gun' :
    spinning ? 'Heads up!' : remaining+' left';
  const ink = round.result==='won' ? 0x8fffd1 : !armed && !round.result ? 0xffe480 : 0xff9cb8;
  const width = Math.max(spinning ? 53 : 0,smallWidth(text)+6);
  const id = round.result ? 'heads-result' : spinning ? 'heads-spin' : 'enemies-left';
  const at = place(id,width*unit,(spinning ? 29 : 11)*unit) || spinning && place(id,width*unit,11*unit);
  if (!at) return;
  const x = at.x+at.w/2-W/2, y=H/2-at.y;
  return model(({small,rect:raw})=>{
    const rect=flip(raw), dark=0x211931;
    const bar=(a,b,w,h,color,z=0)=>rect(x+a*unit,y-(b+h)*unit,z,w*unit,h*unit,color);
    const row=at.h>11*unit ? 18 : 0;
    bar(-width/2+1,row,width-2,11,dark,.000004);
    bar(-width/2,row+1,width,9,dark,.000004);
    small(text,x,y-(row+2)*unit,0,unit,ink);
    if (!row) return;
    bar(-25,0,50,19,dark,.000005);
    bar(-26,1,52,17,dark,.000005);
    for (let i=0;i<3;i++) {
      const reel = reelAt(round,tick,i,still), cx=(i-1)*16;
      const rim = reel.landed ? 0xffd95d : 0x8f79ca;
      bar(cx-7,2,14,14,rim,.000003);
      bar(cx-6,3,12,12,0x393056,.000002);
      bar(cx-2,16,4,1,reel.landed ? 0xa0ffea : 0x574373);
      const portrait=(kind,dy)=>{
        const pixels=face(kind,0);
        if (!pixels) return;
        for(let r=0;r<10;r++) if (r+dy>=0 && r+dy<10) {
          for(let c=0;c<10;) {
            const first=c++, color=pixels[r*10+first];
            while (c<10 && pixels[r*10+c]===color) c++;
            if(color>=0) bar(cx-5+first,4+r+dy,c-first,1,color);
          }
        }
      };
      const offset = Math.round(reel.offset*11);
      portrait(reel.kind,offset);
      if(reel.next) portrait(reel.next,offset-11);
    }
  });
}

// No targets through a closed flower, and no aim tips for an unarmed
// player until their gun reaches their hand. Prioritize by actual distance.
export function combatGuide(me,seat,active,items,heads,armed,flowerParts=[],duel,players,availableBay=null) {
  let targets, scheme;
  const range = to => Math.hypot(to.x-me.x,to.y-me.y,to.z-me.z);
  if (availableBay && !armed) {
    const {x,y,z}=HATCH_HOMES[HATCHES.indexOf(availableBay)];
    return {scheme:duel?.kind==='rocket' ? 'rocket' : 'flower', targets:[{x,y:y+.13,z,r:.6,pickup:true}]};
  }
  if (active) {
    scheme='heads';
    if (armed) {
      targets=heads.map(([,x,y,z,,kind])=>({x,y,z,r:ENEMIES[kind]?.r ?? .42}));
    } else {
      if (items.some(it=>it.grabber===seat)) return;
      targets=items.filter(it=>it.kind==='shoot' && (pickupAvailable(it) || it.onHatch && !it.away && it.grabber==null))
        .map(it=>({x:it.x,y:it.y+.18,z:it.z,r:.63,pickup:true}));
    }
  } else if (armed && flowerParts.length) {
    scheme='flower';
    targets=flowerParts.filter(p=>p.exposed).map(({x,y,z})=>({x,y,z,r:.57}));
  } else if (duel?.kind==='rocket' && !duel.result && duel.holders.includes(seat)) {
    const other = players[duel.holders.find(s=>s!=null && s!==seat)];
    if (!other?.alive) return;
    return {scheme:'rocket',targets:[{x:other.x,y:other.y-.54,z:other.z,r:.56}]};
  } else return;
  if (!targets.length) return;
  targets.sort((a,b)=>range(a)-range(b));
  if (!armed) targets.length=1;
  return {scheme,targets};
}
