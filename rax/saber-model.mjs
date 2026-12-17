import { model, smallGlyphs, smallWidth, tint } from './paint.mjs';
import { stonePlug, band } from './stone-plug.mjs';
import { RACK, SABERS, MOVES } from './raxette.mjs';
import { gripPoint } from './sights.mjs';
import { clamp } from './world.mjs';

const gold = 0xffcb65, light = 0xfff8d2, night = 0x221931;
// The stone bevel brightens this trim by up to four percent.
const rack = stonePlug(RACK,0xf4c165);
export const saberSocket = rack.socket;

// Local +y runs from the pommel through the fist to the tip. The very
// same blade fits the pegs on the wall and the moving hand in the bowl.
function saber({tri,quad},pt,ink) {
  const circle = (y,r,n=8) => Array.from({length:n},(_,i)=>{
    const a = i*2*Math.PI/n;
    return pt(Math.cos(a)*r,y,Math.sin(a)*r);
  });
  const ferrule = (a,b,color,r,r2=r) => band(quad,circle(a,r),circle(b,r2),
    i=>tint(color,.74+.26*Math.cos(i*Math.PI/4)));
  ferrule(-.16,.12,night,.035);
  for (let i=0;i<6;i++) ferrule(-.12+i*.04,-.109+i*.04,ink,.036);
  ferrule(-.17,-.13,gold,.046,.038);
  ferrule(-.20,-.17,ink,.002,.046);
  ferrule(.10,.15,gold,.045,.072);
  // Six scalloped petals of enamel with gold lips form the hand guard.
  const rim = (y,scale) => Array.from({length:24},(_,i)=>{
    const a = i*Math.PI/12, r = scale*(.125-.034*Math.cos(a*6));
    return pt(r*Math.cos(a),y,r*Math.sin(a));
  });
  const back = rim(.106,.98), front = rim(.13,1), inner = rim(.133,.85);
  band(quad,back,front,i=>i%4<2 ? gold : 0xb57036);
  band(quad,front,inner,light);
  for (let i=0;i<24;i++) {
    const k=(i+1)%24;
    tri(inner[i],inner[k],pt(0,.18,0),i%4<2 ? ink : tint(ink,.75));
    tri(back[k],back[i],pt(0,.094,0),i%4<2 ? tint(ink,.8) : tint(ink,.52));
  }
  ferrule(.156,.22,gold,.06,.036);
  // A silver ridge divides the two coloured edges. A gentle sweep
  // towards +z keeps the point visible even with the blade edge on.
  const blade = (y,r,z) => [pt(-r,y,z),pt(0,y,z+r*.54),pt(r,y,z),pt(0,y,z-r*.54)];
  const a=blade(.207,.045,0), b=blade(1.13,.032,.017);
  band(quad,a,b,i=>[ink,0xf6fcff,tint(ink,.75),0xffffff][i]);
  for (let i=0;i<4;i++) tri(b[i],b[(i+1)%4],pt(0,1.38,.082),i%2 ? 0xffffff : ink);
}

function onWall(face,i) {
  const side=i ? -1 : 1;
  return (x,y,z) => face(side*.454+.495*x-side*.642*y,
    -.406+side*.642*x+.495*y,.947+i*.069+z*.81);
}

export function saberRack(texture) {
  let point;
  const plaque = rack.plug(texture,({quad,face})=>{
    point=face;
    const tile = (x,y,w,h,d,color) =>
      quad(face(x,y,d),face(x-w,y,d),face(x-w,y+h,d),face(x,y+h,d),color);
    tile(.654,.423,1.308,.295,.914,gold);
    tile(.629,.448,1.258,.245,.925,night);
    const name='RAXETTE', u=.03;
    let left=smallWidth(name)*u/2;
    for (const ch of name) {
      const glyph=smallGlyphs[ch];
      for (const r of glyph.rects) tile(left-r.left*u,.645+r.y*u,(r.right-r.left)*u,r.h*u,.936,light);
      left-=glyph.advance*u;
    }
    for (const i of [0,1]) {
      const color = SABERS[i].color, side = i ? -1 : 1;
      tile(.052+side*.52,.51,.102,.102,.936,color);
      const pt=onWall(face,i);
      for (const y of [-.031,1.09]) {
        const pin = (r,z) => [[-r,-r],[r,-r],[r,r],[-r,r]].map(([x,v])=>pt(x,y+v,z));
        const end=pin(.037,.048);
        band(quad,pin(.043,-.29),end,0x956639);
        quad(...end,gold);
        quad(...pin(.024,.051),color);
      }
    }
  });
  const blades = SABERS.map(({color},i)=>model(brush=>saber(brush,onWall(point,i),color)));
  return (draw,duel) => {
    draw(plaque);
    for (const i of [0,1]) if (duel?.holders[i]==null) draw(blades[i]);
  };
}

const socket = {
  palm:[-.055,.003,-.027], wrist:[-.036,-.072,-.106], thumb:[.049,.067,.01],
  fingers:[.069,.028,-.012,-.053].map(y=>[.015,y,.065]),
};
const blades = SABERS.map(({color})=>model(brush=>saber(brush,(...v)=>v,color)));

// right, up, forward, pitch, roll. The middle pose is the contact tick.
// The closing sweep travels through that pose before the arm recovers.
const ready=[.335,-.355,.435,.96,-.14];
const frames = {
  slash:  [[.45,-.27,.29,.86,1.12],[.235,-.34,.64,1.47,-.16],[-.20,-.39,.36,1.57,-1.12]],
  thrust: [[.32,-.40,.19,1.32,-.25],[.09,-.31,.83,1.40,-.055],[.12,-.33,.76,1.42,-.09]],
  air:    [[.31,.19,.26,-.1,.32],[.17,-.40,.62,1.91,-.13],[.11,-.74,.34,2.44,-.17]],
  parry:  [[.31,-.23,.42,1.16,-1.11],[.31,-.23,.42,1.16,-1.11],[.33,-.26,.39,1.11,-1.08]],
  recoil: [[.28,-.23,.38,.68,.24],[.51,-.1,.26,.29,.78],[.45,-.17,.27,.43,.61]],
  hurt:   [[.39,-.46,.37,1.27,.33],[.48,-.51,.26,1.62,.57],[.46,-.48,.31,1.58,.52]],
};
function stance(move,tick) {
  if (!move) return ready;
  const {ticks,contact=move.name==='parry' ? 9 : 3}=MOVES[move.name];
  const age=clamp(tick-move.at,0,ticks);
  const wind=Math.min(3,contact*.5), through=contact+(move.name==='parry' ? 4 : (ticks-contact)*.3);
  const times=[0,wind,contact,through,ticks], poses=[ready,...frames[move.name],ready];
  const k=times.findIndex(t=>t>=age);
  if (k<1) return ready;
  const u=(age-times[k-1])/(times[k]-times[k-1]);
  const t=k===1 || k===4 ? u*u*(3-2*u) : u;
  return poses[k-1].map((v,i)=>v+(poses[k][i]-v)*t);
}

export function saberPose(p,move,tick) {
  const [right,up,fwd,angle,roll]=stance(move,tick);
  const yaw=p.yaw*Math.PI/180, pitch=clamp(p.pitch,-55,55)*Math.PI/180;
  const d=fwd*Math.cos(pitch)-up*Math.sin(pitch);
  return {x:p.x+d*Math.sin(yaw)-right*Math.cos(yaw), y:p.y+up*Math.cos(pitch)+fwd*Math.sin(pitch),
    z:p.z+d*Math.cos(yaw)+right*Math.sin(yaw), yaw,pitch:angle-pitch,roll};
}

export function drawSabers(draw,duel,players,me,seat,tick,grips,still) {
  duel?.holders.forEach((id,i)=>{
    if (id==null) return;
    const p = id===seat && me ? me : players[id];
    if (!p?.alive || p.obbyGrip || p.limp) return;
    const move=duel.moves?.[i];
    const pose=saberPose(p,move,tick), {x,y,z,yaw,pitch,roll}=pose;
    grips.set(id,{...pose,pose,reach:1,socket,wrist:gripPoint(pose,socket.wrist)});
    draw(blades[i],x,y,z,yaw,pitch,1,roll);
    if (still || !move || !['slash','air'].includes(move.name)) return;
    const age=tick-move.at;
    if (age<3 || age>MOVES[move.name].contact+6) return;
    // A thin wake at the swept tip, calculated from the blade arc.
    const trail=model(({quad})=>{
      let at=pose;
      for (let j=1;j<=5;j++) {
        const from=saberPose(p,move,tick-j*.65);
        const edge=1.365-.012*j;
        quad(gripPoint(at,[0,edge-.055, .072]),gripPoint(at,[0,edge,.072]),
          gripPoint(from,[0,edge-.018,.072]),gripPoint(from,[0,edge-.055,.072]),
          j===1 ? light : tint(SABERS[i].color,1.14-j*.11));
        at=from;
      }
    });
    draw(trail,0,0,0,0,0,1,0,false);
  });
}
