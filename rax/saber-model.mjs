import { model, tint } from './paint.mjs';
import { stonePlug, band, stoneMesh, STONE_INK } from './stone-plug.mjs';
import { stoneSign } from './neon.mjs';
import { RACK, SABERS, MOVES } from './raxette.mjs';
import { gripPoint } from './sights.mjs';
import { clamp, playerTurn } from './world.mjs';

const gold = 0xffcb65, light = 0xfff8d2, night = 0x221931;
const rack = stonePlug(RACK);
export const saberSocket = rack.socket;

// Local +y runs from the pommel through the fist to the tip.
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

export function saberRack(texture) {
  const stone = rack.plug(texture);
  const ready = rack.plug(texture,null,true);
  // A flat silhouette leaves the stone when its saber is drawn.
  const inlays = SABERS.map((_,i) => {
    const side = i ? -1 : 1;
    const p = (x,y) => rack.mark(side*.44+.705*x-side*.67*y,-.414+side*.67*x+.705*y);
    return stoneMesh(texture,({quad,tri})=>{
      const strip = (a,b,r,s=r) => quad(p(-r,a),p(r,a),p(s,b),p(-s,b),STONE_INK);
      strip(-.19,-.13,.05);
      strip(-.13,.10,.032);
      strip(.10,.15,.144);
      strip(.15,1.13,.052,.031);
      tri(p(-.031,1.13),p(.031,1.13),p(0,1.38),STONE_INK);
    });
  });
  // The ring hangs on the rack, and each saber's outline lights in its own colour while it is there.
  stoneSign('saber',rack.plane,[ready]);
  inlays.forEach((inlay,i) => stoneSign('saber',rack.plane,[inlay],[inlay],{pitch:.07,bulbs:null,ink:SABERS[i].color}));
  return (draw,duel,enabled = true) => {
    draw(enabled ? ready : stone);
    if (!enabled) return;
    for (let i=0; i<inlays.length; i++) if (duel?.holders[i]==null) draw(inlays[i]);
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

export function drawSabers(drawOther,duel,players,me,seat,worldTick,grips,still,drawOwn=drawOther) {
  duel?.holders.forEach((id,i)=>{
    if (id==null) return;
    const draw=id===seat ? drawOwn : drawOther;
    const p = id===seat && me ? me : players[id];
    if (!p?.alive || p.obbyGrip || p.limp) return;
    const move=duel.moves?.[i];
    const tick=move?.age==null ? worldTick : move.at+move.age;
    const pose=saberPose(p,move,tick);
    grips.set(id,{...pose,pose,reach:1,socket,wrist:gripPoint(pose,socket.wrist)});
    const turn = playerTurn(p);
    const blade = turn ? turn.pose(pose) : pose;
    draw(blades[i],blade.x,blade.y,blade.z,blade.yaw,blade.pitch,1,blade.roll);
    if (still || !move || !['slash','air'].includes(move.name)) return;
    const age=tick-move.at;
    if (age<3 || age>MOVES[move.name].contact+6) return;
    // A thin wake at the swept tip, calculated from the blade arc.
    const trail=model(({quad})=>{
      let at=blade;
      for (let j=1;j<=5;j++) {
        const prior=saberPose(p,move,tick-j*.65);
        const from=turn ? turn.pose(prior) : prior;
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
