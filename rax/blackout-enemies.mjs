// Blackout's shift crew. Each kind shares a set of rigid mesh parts.
// Pose the bones in the world so cached meshes can stay on the card.
import { model, tint } from './paint.mjs';
import { CFG, HZ } from './world.mjs';
import { lightTransform } from './light-volume.mjs';
import { parseSource, sourceFrame } from './object-language.mjs';
import { objectSkin, setSkin, SKIN_FLOATS, SMOOTH_SURFACE } from './skin.mjs';
import { blackoutHeadSource, blackoutChestSource } from './blackout-creature.mjs';

const crew = {
  walker:  {coat:0x356574, trim:0xe7ab3f, skin:0xc7bf98, eyes:0xffd96e, width:1,   pace:10.6, tilt:.12},
  runner:  {coat:0x962d25, trim:0xded3b0, skin:0xc79d86, eyes:0xff5b2e, width:.84, pace:14.5, tilt:.23},
  brute:   {coat:0x855231, trim:0xfda338, skin:0x9daea6, eyes:0xff9e3e, width:1.3, pace:9,    tilt:.10},
  spitter: {coat:0x556343, trim:0xccdd55, skin:0xa0c076, eyes:0xdfff61, width:.93, pace:11.2, tilt:.18},
};
const boot=0x241e26, coal=0x130f19, dried=0x5e1120, blood=0xaa1923, raw=0xeb4341, bone=0xf8ddb0;
const pants=0x39404a, steel=0xabbcc3, acid=0xbde93c, tau=Math.PI*2;
const unit=v=>Math.min(1,Math.max(0,v));
const cache=new Map();

// The object compiler reuses its vertex buffer. Take a private, retained
// copy at each key pose so two attackers can bite at different times.
function cast(shape,time=0,dy=0) {
  const frame=sourceFrame(shape,time), mesh=new Float32Array(frame.vertices);
  if (dy) for(let i=1;i<mesh.length;i+=6) mesh[i]+=dy;
  const surface=objectSkin(frame);
  if (surface) setSkin(mesh,surface);
  return mesh;
}

// Sections are [height, x radius, z radius, z offset, pigment, x offset]
// in centimetres. Shade the folds at their shared corners. The changing
// radii and offsets carry the contours around the back as well as the front.
function sculpt(build) {
  const mesh=model(({tri,quad})=>{
    function skin(rows,n=8) {
      let prev;
      for (const [y,w,d,z,ink,x=0] of rows) {
        const row=[];
        for(let i=0;i<n;i++) {
          const a=tau*i/n, u=Math.sin(a), v=Math.cos(a);
          const light=.78+.14*v+.06*Math.cos(a*3+y*.25)+.02*u;
          row.push({p:[x+w*u,y,z+d*v],ink:tint(ink,light)});
        }
        if(prev) for(let i=0;i<n;i++) {
          const j=(i+1)%n, a=prev[i], b=prev[j], c=row[j], e=row[i];
          quad(a.p,b.p,c.p,e.p,[a.ink,b.ink,c.ink,e.ink]);
        }
        if(!prev || y===rows.at(-1)[0]) {
          for(let i=1;i<n-1;i++){
            const a=row[0],b=row[i],c=row[i+1];
            tri(a.p,b.p,c.p,[a.ink,b.ink,c.ink]);
          }
        }
        prev=row;
      }
    }
    // A four-sided taper between two points, used for sinew, torn hems,
    // fingers and glints of exposed metal. The joint covers the open root.
    function taper(a,b,w,h,ink,end=ink) {
      const dx=b[0]-a[0],dy=b[1]-a[1],dz=b[2]-a[2],d=Math.hypot(dx,dy,dz);
      const m=Math.hypot(dx,dy), u=m ? [-dy/m,dx/m,0] : [1,0,0];
      const v=[-dz*u[1]/d,dz*u[0]/d,(dx*u[1]-dy*u[0])/d];
      const along=(p,k,r)=>[p[0]+k*r[0],p[1]+k*r[1],p[2]+k*r[2]];
      const a0=along(a,w,u),a1=along(a,w,v),a2=along(a,-w,u),a3=along(a,-w,v);
      const b0=along(b,h,u),b1=along(b,h,v),b2=along(b,-h,u),b3=along(b,-h,v);
      const shade=tint(ink,.55),hi=[ink,ink,end,end],lo=[shade,ink,end,tint(end,.62)];
      quad(a0,a1,b1,b0,hi);
      quad(a1,a2,b2,b1,lo);
      quad(a2,a3,b3,b2,hi);
      quad(a3,a0,b0,b3,lo);
      quad(b0,b1,b2,b3,end);
    }
    build({tri,quad,skin,taper});
  });
  const finish=new Float32Array(mesh.length/18*SKIN_FLOATS);
  for(let i=0;i<mesh.length;i+=6) {
    mesh[i]*=.01; mesh[i+1]*=.01; mesh[i+2]*=.01;
    if(i%18===0) finish[i/18*SKIN_FLOATS]=SMOOTH_SURFACE;
  }
  setSkin(mesh,finish);
  return mesh;
}

function buildCrew(kind,near) {
  const {coat,trim,skin:flesh,eyes,width:w}=crew[kind];
  const brute=kind==='brute', runner=kind==='runner', spit=kind==='spitter';
  const fold=tint(coat,.49), pale=tint(flesh,.66), thick=brute ? 1.25 : runner ? .88 : 1;
  const n=near ? 10 : 6;
  const body=sculpt(({skin,quad,tri,taper})=>{
    skin([
      [-10,17*w,10,0,boot],[3,19*w,12,0,pants],[10,17*w,11,0,fold],
      [25,18*w,12,-1,coat],[44,25*w,16,-1,coat],[54,25*w,15,-1,fold],
      [60,19*w,14,-1,coat],[65,11*w,10,1,fold],[67,8,9,3,pale],[76,8,8,4,flesh],
    ],n);
    // Reflective strips on both shoulders and the two torn lapels.
    for (const side of [-1,1]) {
      const x=side*w;
      quad([22*x,50,7],[11*x,48,14.6],[11*x,51,14.4],[23*x,53,6],[trim,trim,bone,trim]);
      tri([17*x,55,10],[10*x,28,13.6],[4*x,48,16],[fold,coat,coal]);
      // The collar and open neckline carry the light up to the jaw.
      tri([16*x,63,5],[8*x,46,15],[0,59,15],[fold,coat,coal]);
      tri([0,56,15],[10*x,65,8],[5*x,68,9],[dried,pale,flesh]);
      tri([13*x,22,10],[9*x,-11+side*5,13],[19*x,12,3],[fold,fold,coat]);
      if (near) {
        taper([x*5,49,15],[x*11,26,14],1.4,.5,trim,dried);
        taper([x*3,49,-17],[x*15,18,-10],1.4,1,boot,fold);
        taper([x*20,53,6],[x*13,38,13],2.1,1.35,boot,fold);
        taper([side*4.5,70,9],[x*4,58,14],1.3,.65,flesh,dried);
        taper([x*16,63,5],[x*8,46,15],1.5,.4,coat,dried);
        // Strips hanging off the belt.
        for(let i=0;i<3;i++) {
          const z=i*6-8;
          tri([16*x,14,z+5],[x*(20+i),-16+7*Math.sin(i+side),z+3],[18*x,5,z-3],[fold,dried,coat]);
        }
      }
    }
    if (near) {
      skin([[3,18*w,13,0,coal],[8,19*w,13.5,0,boot],[9,18.6*w,13.6,0,steel]],10);
      quad([-4,4,14],[4,4,14],[4,8,14],[-4,8,14],steel);
      // The ripped side and a hanging ID tag distinguish the two lapels.
      tri([-14*w,44,13],[-7*w,47,16],[-10*w,30,14],[dried,raw,blood]);
      tri([-11*w,43,14],[-6*w,36,17],[-13*w,26,13],[dried,blood,dried]);
      quad([12*w,41,14],[17*w,40,12],[17*w,34,11],[12*w,35,14],[steel,steel,boot,coal]);
      tri([11*w,35,14],[15*w,35,13],[11*w,23,13],[blood,dried,blood]);
      for(let i=0;i<5;i++){
        const a=6*Math.cos(i*2.4),z=17-i*.55;
        tri([a-1.4,26,z],[a+1.2,28,z],[a+Math.sin(i)*2,3+i*3,z-3],[blood,raw,dried]);
      }
    } else {
      tri([-10,45,15],[9,44,16],[-1,12,13],[dried,blood,boot]);
    }
    if (spit) {
      // Swollen glands rise past the collar and break the silhouette.
      for(const side of [-1,1]) {
        const x=side*13;
        skin([[45,6,6,-9,fold,x],[54,12,12,-9,0x5b7b30,x],[64,11,12,-8,acid,x],[70,4,5,-7,0x849939,x]],near?7:4);
      }
    }
    if (brute) {
      skin([[51,11,14,0,coal,-26],[60,15,16,0,0x66412a,-26],[66,11,12,-1,trim,-24],[68,6,5,0,steel,-24]],n);
      if(near) for(let i=0;i<3;i++) taper([-31+i*4,65,0],[-37+i*6,74-3*i,0],2,.2,boot,steel);
    }
  });

  const skull=near && parseSource(blackoutHeadSource(kind));
  const chest=near && cast(parseSource(blackoutChestSource(kind)));
  const jaw=[];
  const headgear=sculpt(({skin,taper,tri,quad})=>{
    if(!near) {
      skin([[-14,6,6,4,dried],[-6,10,11,0,pale],[3,12,12,-1,flesh],[13,9,9,-2,flesh],[16,5,6,-2,pale]],6);
      quad([-6,-5,11],[6,-5,11],[4.2,-11,10],[-5,-12,10],coal);
      for(const s of [-5,5]) {
        quad([s-4,3,11.5],[s+4,3,11.5],[s+3,-3,11.5],[s-3,-3,11.5],coal);
        tri([s-2,1.6,12],[s+2,1.6,12],[s,-1.4,12],eyes);
        tri([s*.8,-5,11.5],[s*.1,-5,11.5],[s*.5,-7,11.5],bone);
      }
    }
    if (brute) {
      // A dented pit helmet with a broken headlamp.
      skin([[4,15,15,-1,boot],[5.4,15,18,1,trim],[6.3,13.5,14,-1,fold],[13,12,13,-2,trim],[17,9,10,-2,trim],[19,3,6,-1,fold]],n);
      if(near) {
        taper([0,10,10],[0,10,15],4.8,4.7,boot,steel);
        taper([0,10,15],[0,10,15.5],4,3.6,boot,coal);
        taper([-9,5,15],[-5,-2,11],1,.2,dried,blood);
      }
    } else if(runner) {
      for(let i=0;i<(near ? 9:4);i++) {
        const z=6-i*(near ? 2.1 : 5);
        taper([0,10,z],[Math.sin(i*2.9)*4,19+3*Math.cos(i*1.7),z-5],3.4,.22,blood,boot);
      }
    } else if(spit) {
      skin([[-21,4,5,3,fold],[-17,8,7,3,acid],[-12,6,5,3,0x89b220]],n);
      for(const s of [-1,1]) taper([s*4,-9,11],[s*3,-20+s*3,13],.75,.19,acid,0x68852e);
    } else {
      // Hair plastered to one side. The other side has a split scalp.
      skin([[8,10.2,10.3,-3,boot,-2],[13,9,9,-3,0x403336,-1],[16.5,4,4,-2,coal]],n);
      if (near) for(let i=0;i<5;i++)
        tri([-12+i*2,10,4+i],[-10+i*2,10,4+i],[-12+i*2.1,1+i,4.4+i],boot);
    }
    if(near) {
      if(!brute) {
        taper([3,15,2],[7.3,7.5,5.5],1.28,1.8,raw,dried);
        for(let i=0;i<3;i++) {
          const y=8+i*2.2, x=7-i*1.1, z=6.5-i*1.2;
          taper([x-1.9,y-.27,z+.7],[x+1.6,y+.71,z-.8],.35,.23,steel,boot);
        }
      }
      tri([9,6,6],[6,6,9],[8,-5,10],[blood,raw,dried]);
      taper([-8,-3,8],[-6,-7.6,8.5],1.4,.55,dried,raw);
      taper([-5,-7,10],[-5,-15,10.3],.66,.1,blood,dried);
      for(const s of [-1,1]) {
        const a=s*5,y=s*.36-.18;
        quad([a-.46,y-.46,11.35],[a+.46,y-.46,11.35],[a+.46,y+.46,11.35],[a-.46,y+.46,11.35],coal);
        tri([a+.06,y+.63,11.45],[a+.85,y+.6,11.45],[a+.37,y-.12,11.45],0xffffff);
      }
    }
  });

  const arm=sculpt(({skin,taper})=>{
    const k=thick;
    skin([[-34,5*k,5*k,0,dried],[-27,6*k,7*k,-1,pale],[-17,7*k,8*k,0,runner?flesh:fold],[-7,9*k,9*k,0,coat],[1,9*k,9*k,0,coat],[6,5*k,6*k,0,fold]],near?8:5);
    if (near) {
      skin([[-13,8.4*k,9*k,0,trim],[-10,9.1*k,9.3*k,0,trim]],8);
      taper([2,-17,8*k],[4,-27,6*k],2.3,.45,dried,raw);
      taper([-6*k,-10,3],[-8*k,-25,2],1.4,.16,fold,dried);
    }
  });
  const forearm=[-1,1].map(side=>sculpt(({skin,taper})=>{
    const k=thick;
    skin([[-36,4.8*k,3,1,dried],[-31,5*k,3,1,flesh],[-27,3.9*k,4,0,pale],[-12,6*k,6.5*k,0,flesh],[-5,6*k,6*k,-1,blood],[2,4*k,4*k,0,pale]],near?8:5);
    if(near) {
      taper([-2,-9,6],[1,-24,4],1.2,.4,raw,dried);
      taper([3,-6,5],[-1,-18,5],.6,.3,bone,raw);
      for(let i=0;i<4;i++){
        const x=(i-1.5)*k*2.2,y=-42+1.9*Math.abs(i-1.2);
        taper([x,-35,1],[x*1.38,y,1.8],1.27,.9,flesh,dried);
        taper([x*1.38,y,1.8],[x*1.46,y-2.9,runner?-7:-3.8],.95,.19,blood,bone);
      }
      taper([-side*3,-30,-1],[-side*6.3,-35,-5],2,1.3,pale,dried);
    } else taper([0,-35,1],[0,-43,3],4,2,flesh,dried);
  }));
  const thigh=[-1,1].map(side=>sculpt(({skin,taper})=>{
    const k=thick;
    skin([[-43,6*k,7*k,1,boot],[-35,7.3*k,8*k,1,fold],[-12,9.6*k,11*k,0,pants],[-2,10*k,11*k,0,pants],[5,8*k,9*k,0,boot]],near?8:5);
    if (near) {
      if(side===-1) {
        taper([-3,-23,10*k],[4,-28,9*k],2.7,.4,blood,dried);
        taper([-4,-19,9*k],[2,-22,10*k],1.4,.5,boot,fold);
        taper([0,-26,10*k],[2,-34,9*k],.93,.15,raw,dried);
      } else {
        skin([[-24,8.8*k,10*k,0,boot],[-21,9.3*k,10.4*k,0,0x695442]],7);
        taper([6,-11,6*k],[7,-20,7*k],2.9,2.2,boot,fold);
      }
    }
  }));
  const shin=sculpt(({skin,taper})=>{
    skin([[-42,4.7,5,0,boot],[-24,6,7,-1,boot],[-16,7,8,-2,pants],[-7,6,7,0,pants],[2,7,7,1,boot]],near?7:4);
    if(near) {
      skin([[-5,6.8,4,5,coal],[1,7.4,5,5,fold],[6,6,4,5,boot]],6);
      skin([[-28,6.5,7.1,-1,boot],[-25,6.8,7.6,-1,0x645243]],7);
      for(let i=0;i<2;i++)
        taper([-3.7,-30-i*4,5.5],[3.7,-32-i*4,5.5],.65,.41,0x907c67,boot);
    }
  });
  const shoe=sculpt(({skin})=>{
    skin([[-8,7,14,6,coal],[-5,7.6,14.5,6,boot],[-1,7,13,6,0x55443a],[4,5.5,7,1,boot]],near?8:5);
  });
  return {body,chest,headgear,arm,forearm,thigh,shin,shoe,
    skull:near ? i=>jaw[i]??=cast(skull,i*Math.PI/6,-.25) : null};
}

const splash=model(({quad})=>{
  const point=(i,r)=>[Math.sin(i*tau/32)*r,0,Math.cos(i*tau/32)*r];
  for(let i=0;i<32;i++)
    quad(point(i,1.33),point(i,1.45),point(i+1,1.45),point(i+1,1.33),i%2 ? acid : 0x589535);
});

// The foot travels backwards at walking speed while planted. Solve both
// joint angles from the ankle's tread so the knee always bends forward.
function step(draw,body,hip,floor,yaw,phase,move,run,index) {
  const contact=run ? .34 : .51, at=phase-Math.floor(phase);
  const swing=unit((at-contact)/(1-contact)), fold=Math.sin(Math.PI*swing);
  const reach=move*(run ? .33 : .30)*(at<contact ? 1-2*at/contact : -Math.cos(Math.PI*swing));
  const lift=move*fold*(run ? .26 : .135), drop=hip[1]-floor-.08-lift;
  const angle=Math.atan2(-reach,drop), bend=Math.acos(Math.min(1,Math.hypot(drop,reach)/.80));
  const upper=angle-bend, lower=angle+bend;
  const knee=lightTransform(...hip,yaw,upper)([0,-.4,0]);
  const ankle=lightTransform(...knee,yaw,lower)([0,-.4,0]);
  draw(body.thigh[index],...hip,yaw,upper);
  draw(body.shin,...knee,yaw,lower);
  draw(body.shoe,...ankle,yaw,fold*(.45-swing)*move);
}

const irisGlare={
  walker:[1,.82,.3], runner:[1,.17,.08], brute:[1,.54,.17], spitter:[.74,1,.16],
};
const eyeSide=[-1,1];
function reflections(volumes,eye,kind,at,yaw,pitch,roll) {
  if(!volumes || !eye?.forward) return;
  const dx=at[0]-eye.x, dy=at[1]-eye.y, dz=at[2]-eye.z;
  const distance=Math.hypot(dx,dy,dz) || .01;
  if(distance>=24) return;
  const f=eye.forward, cone=(dx*f.x+dy*f.y+dz*f.z)/distance;
  const front=-(dx*Math.sin(yaw)+dz*Math.cos(yaw))/distance;
  const shine=unit((cone-.899)/.062)*unit(front*2)*unit((24-distance)/12)*unit(eye.light??1);
  if(!(shine>0)) return;
  const face=lightTransform(...at,yaw,pitch,1,roll);
  for(const s of eyeSide) volumes.glint(face([s*.05,0,.114]),.071,irisGlare[kind],shine*.69);
}

export function drawBlackoutZombie(draw,p,tick,volumes,eye) {
  const {kind,x,z,wind}=p, run=kind==='runner', heavy=kind==='brute', spit=!!wind?.aim;
  const near=!eye || (x-eye.x)**2+(p.y-eye.y)**2+(z-eye.z)**2<9*9;
  const key=kind+(near ? '-near' : '-far');
  if(!cache.has(key)) cache.set(key,buildCrew(kind,near));
  const body=cache.get(key), role=crew[kind];
  const yt=p.y-CFG.eyeHeight, yaw=p.yaw*Math.PI/180, time=tick/HZ;
  const t=wind ? unit((tick-wind.start)/Math.max(1,wind.end-wind.start)) : 0;
  const prepare=Math.sin(Math.PI*t), strike=unit((t-.55)/.45);
  const seed=(parseInt(p.id?.slice(1),10)||0)*2.39996;
  const phase=time*role.pace+seed, move=unit((p.speed||0)/(run?4:1.9))*(1-prepare);
  const stride=Math.cos(phase)*move, breath=Math.sin(3.2*time+seed);
  const side=heavy ? .126 : .10, up=.84-.031*Math.abs(Math.cos(phase))*move;
  // The head stays on the server's .4 m half-width even at full reach.
  const spine=Math.min(.216,role.tilt+.03*stride-.19*prepare+(spit ? -.11 : .14)*strike);
  const twist=yaw+.12*stride-.15*prepare, roll=.052*Math.sin(phase*.5)+.025*breath;
  const transform=lightTransform(x,yt+up,z,twist,spine,1,roll);
  draw(body.body,x,yt+up,z,twist,spine,1,roll);
  if(body.chest) draw(body.chest,x,yt+up,z,twist,spine,1,roll);
  const head=transform([0,.819+.009*breath,.053]);
  const nod=.048*breath+.042*Math.sin(phase*.71)-.24*prepare+.18*strike;
  const tilt=roll+.12*Math.sin(seed+time*1.45)+.05;
  const turn=yaw+.082*Math.sin(seed+time*2);
  if(body.skull) {
    const jaw=wind ? Math.round(2+4*prepare) : Math.round(1.15+breath);
    draw(body.skull(jaw),...head,turn,nod,1,tilt);
  }
  draw(body.headgear,...head,turn,nod,1,tilt);
  reflections(volumes,eye,kind,head,turn,nod,tilt);
  const pelvis=lightTransform(x,yt+up,z,yaw);
  for(let index=0;index<2;index++) {
    const s=index*2-1;
    const hip=pelvis([s*side,0,0]);
    step(draw,body,hip,yt,yaw,phase/tau+(index===0 ? .5 : 0),move,run,index);
    const shoulder=transform([s*role.width*.228,.532+.018*s*stride,0]);
    const pitch=(run ? -.11 : heavy ? -.56 : -.88)+s*(.27+(run ? .83 : .36)*stride)
      +.24*prepare-(run ? 1.48 : heavy ? 1.12 : .82)*strike+.08*breath;
    const reach=twist+.18*s, spread=s*(.21+.14*prepare);
    const elbow=lightTransform(...shoulder,reach,pitch,1,spread)([0,-.32,0]);
    draw(body.arm,...shoulder,reach,pitch,1,spread);
    const bend=(run ? 1.12 : .66)*(1-.82*strike)+.5*prepare;
    draw(body.forearm[index],...elbow,yaw-.28*s,pitch-bend,1,-.16*s);
  }
  if (!wind) return;
  volumes?.glint(transform([0,.764,.23]),.095+.13*t,spit ? [.66,1,.04] : [1,.22,.03],.45);
  if (spit) {
    const [x,y,z]=wind.aim;
    draw(splash,x,y+.027,z,0);
    draw(splash,x,y+.032,z,0,0,Math.max(.035,1-t));
  }
}

// The pelvis follows a low arc while the upper body pitches back. The
// shoulder and knee frames keep the limbs attached throughout the fall.
export function drawFallen(draw,e,age) {
  const kind=e.blackout, role=crew[kind];
  if (!role || age<0) return;
  const near=age<1.1, key=kind+(near ? '-near' : '-far');
  if(!cache.has(key)) cache.set(key,buildCrew(kind,near));
  const body=cache.get(key);
  const t=unit(age/.48), fall=t*t*(3-2*t), spread=Math.sin(t*Math.PI);
  const bounce=age<.48 ? 0 : Math.sin(unit((age-.48)/.17)*Math.PI);
  const direction=Math.atan2(-e.dir.x,-e.dir.z);
  const tilt=Math.sin(e.id*3.4);
  const yaw=direction+tilt*.52*fall;
  const slide=clampSlide(.8*fall+.22*spread);
  function clampSlide(length) { return Math.min(length,Math.max(0,(e.gap ?? 3)-.91)); }
  const x=e.at.x-Math.sin(direction)*slide, z=e.at.z-Math.cos(direction)*slide;
  const y=.84-.683*fall+.063*bounce-.019*unit((age-12)/2);
  const pitch=-1.54*fall-.47*spread+.093*bounce, roll=.25*tilt*fall;
  const spine=lightTransform(x,y,z,yaw,pitch,1,roll);
  draw(body.body,x,y,z,yaw,pitch,1,roll);
  if(body.chest) draw(body.chest,x,y,z,yaw,pitch,1,roll);
  if (e.zone!=='head') {
    const head=spine([0,.82,.046]), twist=yaw+tilt*.81*fall;
    if(body.skull) draw(body.skull(4),...head,twist,pitch-.14,1,roll);
    draw(body.headgear,...head,twist,pitch-.14,1,roll);
  }
  const hips=lightTransform(x,y,z,yaw);
  for(let i=0;i<2;i++) {
    const side=2*i-1, shoulder=spine([side*.226*role.width,.52,0]);
    const a=-.78-.79*fall-.1*spread;
    const bend=yaw+side*(.36+fall*(.65+tilt*.33));
    const elbow=lightTransform(...shoulder,bend,a)([0,-.32,0]);
    draw(body.arm,...shoulder,bend,a);
    draw(body.forearm[i],...elbow,bend+side*.7,a-.55*(1-fall));
    const hip=hips([.106*side,0,0]);
    const splay=yaw+(.31+.15*tilt)*side*fall;
    const thigh=-1.6*fall-.85*spread, leg=-1.45*fall+.53*spread;
    const knee=lightTransform(...hip,splay,thigh)([0,-.4,0]);
    const ankle=lightTransform(...knee,splay,leg)([0,-.4,0]);
    draw(body.thigh[i],...hip,splay,thigh);
    draw(body.shin,...knee,splay,leg);
    draw(body.shoe,...ankle,splay,leg,1,side*.31*fall);
  }
}
