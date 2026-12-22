// The handset and the chase view share an actual second 3D camera.
import {model, tint} from './paint.mjs';
import {nearbyRemote, rcHandset, rcSurface, RC_COLORS, RC_GATES} from './rc-cars.mjs';
import {bowlGrade} from './skate-bowl.mjs';
import {canGrabPole} from './raxbowlpole.mjs';

const ink=0x131626, rubber=0x22243a, white=0xe8fbff, glow=0x90fff4, TAU=Math.PI*2;
const clamp=(n,a,b)=>Math.max(a,Math.min(b,n));
const lerp=(a,b,k)=>a+(b-a)*k;
const time=t=>((t||0)/60).toFixed(2)+'s';
export function chaseCamera(car,course) {
  const sx=Math.sin(car.yaw),sz=Math.cos(car.yaw);
  const speed=Math.hypot(car.vx,car.vz);
  const back=2.65+speed*.035;
  const x=car.x-back*sx, z=car.z-back*sz;
  // Pull up over the bank and the glass when the nose is pointing downhill.
  let y=Math.max(car.y+1.30+speed*.016,rcSurface(course,x,z)+.56);
  if (Math.hypot(x,z)>15.2) y=Math.max(y,5.78);
  const half=rcSurface(course,(car.x+x)*.5,(car.z+z)*.5);
  y=Math.max(y,2*(half+.20)-car.y);
  return {eye:{x,y,z},aim:{x:car.x+1.45*sx,y:car.y+.36,z:car.z+1.45*sz}};
}
function chassis({box,quad},color,id) {
  const deep=tint(color,.53);
  box(0,.18,0,.65,.15,1.09,rubber,ink,rubber);
  box(0,.28,0,.71,.15,1.12,color,deep,color);
  box(0,.276,-.565,.56,.068,.025,ink);
  box(0,.25,.564,.36,.067,.02,ink);
  // Twin rear lamps, water jets, a wide spoiler, racing stripes and aerial.
  for (const s of [-1,1]) {
    box(s*.239,.30,.57,.179,.078,.025,white,glow,glow);
    box(s*.235,.30,-.583,.149,.067,.022,0xff432b);
    box(s*.196,.143,-.56,.114,.105,.097,ink);
    box(s*.196,.143,-.612,.065,.056,.008,glow);
    box(s*.22,.409,-.49,.052,.13,.04,ink);
    box(s*.079,.359,.4,.073,.011,.32,white);
    box(s*.355,.286,.05,.012,.066,.39,white);
  }
  box(0,.495,-.494,.84,.052,.13,color,deep,color);
  const lip=[[.29,.357,-.35],[-.29,.357,-.35],[-.29,.357,.31],[.29,.357,.31]];
  const roof=lip.map(([x,,z])=>[x*.79,.555,z*.49-.028]);
  for(let j=0;j<4;j++){
    const k=(j+1)%4;
    quad(lip[j],roof[j],roof[k],lip[k],[0x111e34,0x356084,0x538fa4,0x1c2941]);
  }
  box(0,.56,-.036,.468,.04,.355,color,deep,color);
  box(0,.582,-.036,.294,.011,.175,white);
  for(let j=0;j<3;j++) if ((id+1)&(1<<j)) box((j-1)*.07,.59,-.036,.045,.012,.134,ink);
  box(.278,.534,-.392,.014,.36,.014,ink);
  box(.278,.733,-.392,.046,.046,.046,color);
}
function tyres({quad,tri},spin) {
  const n=10;
  for (const s of [-1,1]) {
    const point=(a,r,d)=>[s*d,r*Math.cos(a+spin),r*Math.sin(a+spin)];
    for (let i=0;i<n;i++) {
      const a=i*TAU/n, b=(i+1)*TAU/n;
      const outer=point(a,.177,.456),next=point(b,.177,.456);
      const hub=point(a,.103,.46),hub2=point(b,.103,.46);
      quad(outer,next,point(b,.177,.306),point(a,.177,.306),i%2?rubber:ink);
      quad(outer,next,hub2,hub,ink);
      tri(hub,hub2,[s*.468,0,0],i%2 ? 0x64729a : white);
    }
  }
}
function handset({box},color,id) {
  box(0,0,0,.67,.29,.115,color,tint(color,.52),color);
  box(0,.047,-.065,.394,.244,.036,ink);
  box(0,.047,-.089,.346,.196,.014,0x2d7996);
  box(0,.09,-.099,.345,.091,.012,0x87cfea);
  box(0,.002,-.106,.103,.049,.014,color);
  box(.255,.237,0,.019,.184,.02,ink);
  box(.255,.34,0,.037,.038,.04,color);
  for (const s of [-1,1]) {
    box(s*.262,-.121,.006,.131,.169,.127,color);
    box(s*.262,0,-.068,.111,.109,.03,rubber);
    box(s*.262,0,-.104,.074,.071,.04,ink);
    box(s*.262,.126,-.009,.08,.052,.1,white);
  }
  for (let j=0;j<id+1;j++) box((j-id/2)*.033,-.104,-.061,.021,.024,.02,white);
}

const gateHeight=1.82, gold=0xffec50;
function gatePost({box,quad},lit) {
  const c=lit?gold:0xb2eff8;
  box(0,gateHeight/2,0,.07,gateHeight,.083,ink);
  box(0,1.37,0,.087,.83,.11,c);
  box(0,.08,0,.34,.16,.39,ink);
  box(0,.18,0,.28,.064,.35,c);
  for (let j=0;j<4;j++) box(0,.32+j*.17,0,.095,.076,.11,j%2?ink:white);
  quad([0,1.47,0],[.46,1.66,0],[.48,1.73,0],[0,gateHeight,0],c);
}
function crossbar({box}) {
  box(0,0,0,RC_GATES[0].width+.06,.044,.068,gold);
  for (let j=-5;j<=5;j++) for(let i=0;i<2;i++)
    box(.124*j,.06+i*.113,0,.124,.113,.062,(j+i)%2?white:ink);
}
function chevrons({quad}) {
  // Local -Z is the direction through an arch.
  for (let j=0;j<2;j++) for (let s of [-1,1])
    quad([0,.06,.58+j*.43],[s*.56,.06,.92+j*.43],[s*.56,.06,1.1+j*.43],[0,.06,.76+j*.43],gold);
}

export function makeRCView() {
  // Only older recordings need the other liveries.
  const models=[];
  function kitFor(id) {
    const [,color]=RC_COLORS[id];
    return models[id] ??= {
      body:model(mesh=>chassis(mesh,color,id)),
      remote:model(mesh=>handset(mesh,color,id)),
      base:model(({box})=>{
        box(0,.065,0,.66,.13,.29,rubber);
        box(0,.133,0,.597,.048,.24,color);
      })
    };
  }
  // Tread and spokes repeat every two facets. Spin in axle space before
  // applying the same pitch and roll as the body, including on a sidehill.
  const axles=Array.from({length:12},(_,i)=>model(mesh=>tyres(mesh,i*TAU/60)));
  const posts=[false,true].map(lit=>model(mesh=>gatePost(mesh,lit)));
  const bar=model(crossbar), arrows=model(chevrons);
  const trail=model(({quad})=>{
    for(const s of [-1,1]) for(let i=0;i<5;i++){
      const d=.34+i*.21, x=s*(.24+d*.34);
      quad([x,.025,-d],[x+.055,.038,-d],[x+s*.09+.05,.03,-d-.175],[x+s*.09,.025,-d-.175],i%2?white:glow);
    }
  });
  const turbo=model(({quad})=>{
    for(const s of [-1,1]) {
      const x=s*.196;
      quad([x-.05,.1,-.62],[x+.05,.1,-.62],[x+.02,.165,-1.37],[x-.02,.165,-1.37],[white,glow,0x3487ff,0x87d6ff]);
      quad([x,.22,-.62],[x,.064,-.62],[x,.132,-1.21],[x,.164,-1.28],[glow,white,0x1664ee,0x85b7ff]);
    }
  });
  const shown=[];
  let last,heldId,focus=0;
  function prepare(rc,course,me,now,reduced) {
    const dt=clamp((now-(last||now))/1000,0,.2);
    last=now;
    if (!rc || !course?.wash) { shown.length=0; heldId=null; focus=0; return null; }
    const id=rc.mine?.id;
    if (id!==heldId) { focus=0; heldId=id; }
    focus=reduced?Number(rc.driving):clamp(focus+dt*(rc.driving?2.35:-3.8),0,1);
    const t=focus*focus*(3-2*focus);
    shown.length=rc.cars.length;
    for(const c of rc.cars) {
      const old=shown[c.id];
      const speed=Math.hypot(c.vx,c.vy,c.vz);
      const car=shown[c.id]={...c,speed,spin:(old?.spin||0)+dt*(c.vx*Math.sin(c.yaw)+c.vz*Math.cos(c.yaw))/.177};
      if (old && old.owner===c.owner && Math.hypot(c.x-old.x,c.z-old.z)<2.25) {
        const k=1-Math.exp(-dt*(id===c.id?40:24));
        car.x=lerp(old.x,c.x,k); car.z=lerp(old.z,c.z,k);
        car.y=lerp(old.y,c.y,k);
        car.yaw=old.yaw+k*Math.atan2(Math.sin(c.yaw-old.yaw),Math.cos(c.yaw-old.yaw));
      }
      // Water is drawn at the render clock. Keep a floating chassis on that
      // surface even if the last packet came in on a different swell.
      const level=rcSurface(course,car.x,car.z);
      car.y=car.air ? Math.max(car.y,level) : level;
    }
    const mine=shown[id], near=rc.canTake ? nearbyRemote(shown,me,course) : null;
    return {...rc,cars:shown,near,mine,mast:!!course.wash.pool,focus:t,shot:mine?chaseCamera(mine,course):null};
  }
  function drawFleet(draw,race,course,players,now,seat,third,reduced) {
    const {mine,cars,near}=race;
    for (const car of cars) {
      const {x,y,z,yaw,id,air,vy,wet,spin,speed,owner}=car, kit=kitFor(id);
      const sx=Math.sin(yaw), sz=Math.cos(yaw);
      const r=Math.hypot(x,z), grade=!wet && !air && r ? bowlGrade(r)/r : 0;
      const tilt=car.pipe ? -Math.atan2(vy,Math.hypot(car.pipe.along,car.pipe.out/Math.hypot(1,bowlGrade(car.pipe.r))))
        : air ? clamp(-vy*.05,-.35,.35)
        : wet ? Math.atan2(rcSurface(course,x-sx*.44,z-sz*.44)-rcSurface(course,x+sx*.44,z+sz*.44),.88)
        : -Math.atan(grade*(x*sx+z*sz));
      const lift=y+(wet?-.023:0)+(reduced || !wet?0:.021*Math.sin(now*.008+id));
      const bank=grade ? Math.atan(grade*(x*sz-z*sx)*Math.cos(tilt))
        : air?0:clamp(.061*(car.vx*sz-car.vz*sx),-.19,.19);
      draw(kit.body,x,lift,z,yaw,tilt,1,bank,false);
      const axle=axles[reduced?0:(Math.round(spin*60/TAU)%12+12)%12];
      const side=-.18*Math.sin(bank), up=.18*Math.cos(bank);
      for (const d of [-.343,.343]) {
        const ahead=up*Math.sin(tilt)+d*Math.cos(tilt);
        draw(axle,x+sx*ahead+sz*side,lift+up*Math.cos(tilt)-d*Math.sin(tilt),
          z+sz*ahead-sx*side,yaw,tilt,1,bank,false);
      }
      if (car.boost) draw(turbo,x,lift,z,yaw,tilt,1,bank,false);
      if (!reduced && wet && speed>2) draw(trail,x,y,z,yaw,tilt,Math.min(1,speed*.15),0,false);
      if (owner<0) {
        const {rx,rz}=car, viewer=near===car && players[seat];
        const angle=viewer ? Math.atan2(rx-viewer.x,rz-viewer.z) : Math.atan2(rx,rz)+Math.PI;
        const h=rcHandset(course,rx,rz), bob=reduced?0:.035*Math.sin(now*.003+id);
        const pitch=viewer ? clamp(Math.atan2(viewer.y-h,Math.hypot(rx-viewer.x,rz-viewer.z)),.2,1) : .20;
        draw(kit.base,rx,h-.35,rz,angle,0,1,0,false);
        draw(kit.remote,rx,h+bob,rz,angle,pitch,viewer?1.11:1,0,false);
      } else if (owner!==seat || third) {
        const p=players[owner];
        if (p?.alive) {
          const a=p.yaw*Math.PI/180;
          draw(kit.remote,p.x+.41*Math.sin(a),p.y-.32,p.z+.41*Math.cos(a),a,.52,.72,0,false);
        }
      }
    }
    // The outer post sits up the bank on dry laps. On a wave either
    // post can be higher. Tilt only the crossbar between their tops.
    for (const [i,g] of RC_GATES.entries()) {
      const lit=!!mine && (mine.next<0 ? inFrontOf(mine,g) : mine.next===i);
      const {x,z,yaw,width,ux,uz}=g, dx=ux*width/2, dz=uz*width/2;
      const outer=rcSurface(course,x+dx,z+dz), inner=rcSurface(course,x-dx,z-dz);
      draw(posts[+lit],x+dx,outer,z+dz,yaw,0,1,0,false);
      draw(posts[+lit],x-dx,inner,z-dz,yaw+Math.PI,0,1,0,false);
      if (lit) {
        const rise=inner-outer;
        draw(bar,x,(outer+inner)/2+gateHeight,z,yaw,0,Math.hypot(width,rise)/width,Math.atan2(rise,width),false);
        draw(arrows,x,rcSurface(course,x,z),z,yaw,0,1,0,false);
      }
    }
  }
  return {prepare,drawFleet};
}

function inFrontOf(c,g) {
  const dx=g.x-c.x,dz=g.z-c.z;
  return Math.hypot(dx,dz)<10.3 && dx*Math.sin(c.yaw)+dz*Math.cos(c.yaw)>0;
}

export function rcHint(race,p,input) {
  if (!race || !p?.alive) return null;
  const pad=input==='pad', touch=input==='touch';
  if (p.pole) return pad?'[LS] climb + spin   [A] launch':touch?'swipe to climb and spin':'{W}{S} climb  {A}{D} spin  {space} launch';
  if (race.mast && canGrabPole(p)) return pad?'[A] grab mast':touch?'jump to grab mast':'{space} grab mast';
  if (race.mine) return null;
  if (race.near) return (pad?'[Y]':touch?'tap':'{Y}')+' take RC remote';
  return null;
}

// The LCD sits inside the rim throughout the zoom. The first-person lens
// bends both together. The shell leaves the frame as the screen fills it.
function handsetLayout(W,H,touch) {
  // Keep the screen above the steering thumb and the two rows of buttons.
  if (touch) return {width:Math.min(W*.45,H*.40), y:-H*(W<H ? .04 : .075)};
  return {width:Math.min(W*.313,H*.49),y:-H*.222};
}
export function remoteFace(race,W,H,stretch,now,reduced,touch=false) {
  const {mine:c,focus:t}=race, [,color]=RC_COLORS[c.id];
  const {width:normal,y:center}=handsetLayout(W,H,touch);
  const w=lerp(normal*stretch,W*1.015,t),h=lerp(normal*stretch*.5625,H*1.015,t);
  const y=lerp((center+(reduced?0:Math.sin(now*.003)*H*.004))*stretch,0,t);
  const u=w/82,low=y-h/2,high=y+h/2;
  const face=model(({rect,small})=>{
    const slab=(x,y,w,h,color,z=4)=>rect(-x-w,y,z*.000001,w,h,color);
    const rim=(x,y,w,h,col,edge=3,z=3)=>{
      slab(x+edge*u,y,w-2*edge*u,h,col,z);
      slab(x,y+edge*u,w,h-2*edge*u,col,z);
    };
    // Battery, brushed grips, two knurled sticks and a lanyard socket.
    for (const s of [-1,1]) {
      const x=s*(w/2+14*u);
      rim(x-14*u,low-14*u,28*u,h+16*u,ink,5,7);
      rim(x-12*u,low-11*u,24*u,h+13*u,tint(color,.72),4,6);
      rim(x-12*u,low-7*u,24*u,h+9*u,color,4,5);
      for(let j=0;j<3;j++) slab(x-6*u,low+j*2*u,12*u,u,tint(color,.59));
      const q=y+3*u;
      rim(x-9*u,q-9*u,18*u,18*u,ink,4,3);
      rim(x-6*u,q-6*u,12*u,12*u,0x536079,3,2);
      rim(x-5*u,q-4*u,10*u,9*u,rubber,3,1);
      slab(x-3*u,q+3*u,6*u,u,0xbbc4db,0);
      slab(x-5*u,high-2*u,10*u,3*u,ink,4);
    }
    slab(-w/2-10*u,high+u,2*u,13*u,ink,9);
    slab(-w/2-11*u,high+13*u,4*u,2*u,color,7);
    rim(-w/2-6*u,low-10*u,w+12*u,h+17*u,ink,3,5);
    rim(-w/2-5*u,low-7*u,w+10*u,h+13*u,color,2,4);
    slab(-w/2-2*u,low-2*u,w+4*u,h+4*u,ink,3);
    slab(-w/2,high+3*u,22*u,u,white,2);
    for(let i=0;i<4;i++) slab(w/2-(i+1)*4*u,high+3*u,3*u,1.5*u,i===3?white:ink,1);
    for(let j=0;j<8;j++) slab((j-4)*4*u,low-5*u,3*u,2*u,j<=c.id?white:ink,1);
  });
  const quad=[[-1,high],[1,high],[1,low],[-1,low]].map(([side,Y])=>
    ({x:side*w/W,y:2*Y/H,invZ:1,near:.000006}));
  return {face,quad,aspect:w/h};
}

export function rcHud(race,W,H,input,unit,playerName,pack) {
  const c=race.mine, [,color]=RC_COLORS[c.id], name='RC car', pad=input==='pad', touch=input==='touch';
  const stat=!!(race.driving && race.focus>.92);
  const pace=(race.tick-c.start)/60;
  const next=c.next<0?'pass a gate':c.last && pace<2 ? 'lap '+time(c.last) : (c.passed+1)+'/6  '+time(race.tick-c.start);
  const record=race.record && playerName(race.record[0]);
  const k=Math.max(1,Math.min(unit,Math.floor(Math.min(W/178,H/95))));
  const cols=Math.max(10,Math.floor((W/k-8)/6));
  const controls=touch?'':pad?'RT drive  X drop':'F drive  X drop';
  const speed=Math.round(c.speed*3.6)+' km/h';
  const text=stat?speed+'  '+next:
    name.length+controls.length+2<=cols ? name+(touch?'':'  '+controls) : controls || name;
  const keys=touch?null:pad?'LS steer  A jump  RT boost  B back':'WASD  space jump  shift boost  B back';
  // Leave the corners clear for the driver's portrait and score.
  const first=keys?.length>cols*2/3 ? pad?'A hop  RT boost  B back':'space  shift  B back' : keys;
  const recent=c.laps && pace<2;
  const second=stat && (record ? record.slice(0,Math.max(3,cols-11))+'  '+time(race.record[1]) : first);
  const pixelY=y=>H/2-Math.round(H/2-y);
  const screen=handsetLayout(W,H,touch);
  // The guest invitation and connection notices also occupy the top edge.
  const width=str=>(str.length*6+6)*k;
  const stacked=touch && second;
  const at=stat && pack?.reserve('rc-speed','tc',Math.max(width(text),stacked?width(second):0),
    (stacked?31:15)*k,15*k);
  const bottom=H-(H/k<110?19:32)*k;
  const foot=second && !touch && pack?.reserve('rc-controls','bc',width(second),12*k,bottom);
  const x=at ? at.x+at.w/2-W/2 : 0;
  const y=pixelY(stat?H/2-(at?.y??15*k)-3*k:screen.y+screen.width*.42+14*k);
  return model(({rect,text:label})=>{
    const plate=(str,x,y,col)=>{
      const w=width(str);
      rect(-x-w/2,y-9*k,.000004,w,12*k,ink);
      label(str,x+((W%2===k%2)?0:.5),y,0,k,col);
    };
    plate(text,x,y,recent?0xffeb51:white);
    if (stacked) plate(second,x,pixelY(y-16*k),0xcef9ff);
    else if (second) plate(second,foot ? foot.x+foot.w/2-W/2 : 0,pixelY(H/2-(foot?.y??bottom)-3*k),0xcef9ff);
    const w=width(text);
    rect(-x-w/2,y-12*k,.000004,w,2*k,rubber);
    rect(-x+w/2-w*c.charge,y-12*k,.000002,w*c.charge,2*k,c.boost?white:color);
  });
}
