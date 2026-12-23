// The same scale and coordinates as the collision stones in world-paths.
// Travellers get the pink edge on the way home, even in the dark.
import { model } from './paint.mjs';
import { screen } from './project.mjs';
import { landingWalls } from './world-paths.mjs';

const cream=0xffedbc, clay=0xd55e49, wine=0x873e3e, pink=0xff9988, gold=0xffbd3b;
const ink=0x20384b, lagoon=0x208d86, fern=0x347147, lime=0x94c645;
const halfTurn=Math.PI;
const tint=(a,k)=>((a>>16)*k<<16)|(((a>>8&255)*k)<<8)|(a&255)*k;

function palm({tri,box},x,y,z,h,lean=1) {
  const dx=h*.042*lean;
  for(let i=0;i<6;i++) {
    const w=h*.044-i*.01;
    box(x+dx*i,y+(i+.5)*h/6,z,w,h/5.8,w,i%2 ? 0xa6653c : 0x915435,0x774235,0xcb8755);
  }
  x+=dx*5;
  y+=h;
  for(let i=0;i<12;i++) {
    const a=i*2.4+lean;
    const radius=h*(i%2 ? .54 : .39), s=Math.sin(a), c=Math.cos(a);
    const p=(k,v=0)=>[x+radius*(s*k+c*v),y+h*((i%2 ? .08 : .16)*Math.sin(k*3.7)-k*k*.14-.13*Math.abs(v)),z+radius*(c*k-s*v)];
    const shade=[fern,0x2b9662,0x4caa48,lime][i%4];
    for (const side of [-1,1]) for (let j=0;j<4;j++) {
      const k=j/4,m=k+.25;
      const edge=p(m-.08,side*(.05+.12*Math.sin(k*halfTurn)));
      tri(p(k),edge,p(m),side>0?shade:tint(shade,.74));
      tri(p(k),p(k-.03,side*.11),edge,shade);
    }
  }
  for (const a of [-1,1]) box(x+a*.16,y-.2,z-.12,.28,.38,.32,0xae5f2d,0x90502e,gold);
}

function leaves({tri},x,y,z,size) {
  for(let j=0;j<10;j++) {
    const a=j*2.4, s=Math.sin(a), c=Math.cos(a);
    const p=(u,h,w)=>[x+size*(u*s+w*c),y+h*size,z+size*(u*c-w*s)];
    const k=j%3,mid=p(.46,.36+k*.31,0),tip=p(.96-k*.18,.22+k*.45,0);
    for(const i of [-1,1]) {
      const edge=p(.42,.24+k*.3,i*.2);
      tri(p(0,0,0),mid,edge,i===1?0x2c7552:0x309161);
      tri(edge,mid,tip,i===1?0x56b443:lime);
    }
  }
}

function flower({tri},x,y,z,r) {
  for (let i=0;i<6;i++) {
    const p=(a,k)=>[x+Math.cos(a)*r*k,y+Math.sin(a)*r*k,z];
    tri([x,y,z-.1],p(i*1.047-.6,1),p(i*1.047+.6,1),i%2 ? 0xff9977 : 0xff5472);
  }
}

// Each wedge has its own sunlit edge and a dark inner face.
function arch({quad}) {
  const n=23, point=(a,r,d)=>[r*Math.cos(a),1.68+r*.81*Math.sin(a),.3+d];
  for (let i=0;i<n;i++) {
    const a=i*halfTurn/n,b=(i+1)*halfTurn/n,r=i===11?3.68:3.88;
    const c=[0xe77153,0xde664b,0xf38b69,0xd65946][i%4];
    for(const d of [-.65,.65]) {
      const face=(l,h,t,c)=>quad(point(a,l,d+t),point(b,l,d+t),point(b,h,d+t),point(a,h,d+t),c);
      face(r,5.03,0,i===11 ? gold : c);
      face(r,r+.145,d*.025,i===11 ? cream : 0xffb790);
      face(4.91,5.07,d*.025,0xffab78);
      quad(point(a,r,d*1.03),point(a+.008,r,d*1.03),point(a+.008,4.95,d*1.03),point(a,4.95,d*1.03),wine);
    }
    quad(point(a,r,-.65),point(b,r,-.65),point(b,r,.65),point(a,r,.65),i%2?0x853d37:0x9b4031);
    quad(point(a,5,-.65),point(b,5,-.65),point(b,5,.65),point(a,5,.65),0xfca171);
  }
}

export function paintLanding(mesh) {
  const {box,quad,tri}=mesh;
  // A path of rose-coloured stone branches at the palm and at the bridge.
  box(0,-.28,0,36,.5,36,0x9c6052,0x96584a,0xab7467);
  for(let i=-12;i<11;i++) for(let j=-12;j<9;j++) {
    const x=1.5*i,z=1.5*j,u=x+.75,v=z+.75;
    const row=Math.abs(u)<1.52 || Math.abs(v+6)<1.52 || Math.abs(v-4.5)<1.52 ||
      (v>1 && Math.abs(Math.abs(u)-6.75)<1.6) || (u<0 && v<-9 && v>-12);
    const inks=row ? [0xf69282,0xf3a28a,0xffb59b,0xfeac8f] : [0xffdba9,0xffebc9,0xffdeb9,0xffd1a6];
    const c=inks[Math.abs(i*3+j*7+i*j)%4];
    quad([x,0,z],[x+1.48,0,z],[x+1.48,0,z+1.48],[x,0,z+1.48],c);
  }
  for (const wall of landingWalls) {
    const {xMin:a,xMax:b,zMin:c,zMax:d,yMax:h,landing:k}=wall;
    const x=(a+b)/2,z=(c+d)/2,w=b-a,l=d-c;
    if (k==='pier') continue; // part of the opening
    if (k==='garden') {
      box(x,h/2,z,w,h,l,0x24715f,0x206051,0x52a84d);
      for (let t=-Math.max(w,l)/2+1;t<Math.max(w,l)/2;t+=2.6) {
        const u=x+(w>l?t:0),v=z+(w<l?t:0),r=1+.7*Math.abs(Math.sin(4*t));
        leaves(mesh,u,h-.12,v,r);
        box(u,h*.32,v,w>l?2.65:1.15,h*.64,w<l?2.65:1.15,0x388369,0x2e6955,0x509e55);
      }
    } else if (k==='back') {
      box(x,h/2,z,w,h,l,ink,0x2b4246);
    } else if(k==='arch') {
      for(let i=0;i<5;i++) box(x,.17+i*.34,z,1.15,.33,1.34,i%2 ? clay:0xeb7354,wine);
      for(const y of [.15,1.61]) box(x,y,z,1.36,.24,1.55,0xf49476,0xbf5445,0xffb17f);
      for(let j=0;j<6;j++) {
        const u=x*(1.10-j*.042),v=4.45-j*.5;
        leaves(mesh,u,v,z-.69,.68-j*.047);
        flower(mesh,u,v+.42,z-1,.18);
      }
      leaves(mesh,x,.08,z-1,.84);
    } else if (k==='bridge') {
      // Painted iron trusses frame a level timber crossing.
      for(const y of [.1,1.07]) box(x,y,z,w,.17,l,lagoon,ink,0x63e1c8);
      for(let i=0;i<6;i++){
        const u=a+w*i/6, y=i%2 ? 1.02 : .1;
        quad([u,y,z],[u+.16,y,z],[u+w/6+.16,1.12-y,z],[u+w/6,1.12-y,z],0xba4e31);
        box(u+.1,y,z,.17,.17,l+.04,gold);
      }
      if(z<-6) for(let i=0;i<14;i++) {
        const u=a+w*i/14;
        quad([u,.02,-7.96],[u+.36,.02,-7.96],[u+.36,.02,-4],[u,.02,-4],i%2?0xbb7650:0xbc855e);
      }
    } else if(k==='cabinet') {
      box(x,.91,z,w,1.8,l,0x144577,0x173351);
      box(x,1.69,z,w+.14,.32,l+.08,gold,0xed852c);
      box(x,1.2,z-.55,1.09,.57,.11,0x66e9ff,lagoon);
      box(x,.77,z-.59,w,.16,.31,clay,ink,gold);
      for(let i=0;i<3;i++) box(x-.35+i*.18,.92,z-.64,.115,.12,.12,i?pink:clay);
      box(x+.32,1,z-.64,.14,.37,.12,ink);
      box(x+.32,1.23,z-.64,.2,.2,.19,0xfa3b53);
    } else {
      box(x,h/2,z,w,h,l,0xd37655,0xbd6245);
      box(x,h-.08,z,w+.12,.17,l+.12,0xfa9a6f,clay,cream);
      if(k==='planter') palm(mesh,x,h,z,x>5?6:5,x>0?1:-1);
      for(let j=-1;j<=1;j++) {
        leaves(mesh,x+j*w*.32,h,z-l*.27,w*.29);
        flower(mesh,x+j*w*.32,h+.42,z-l*.47,.21);
      }
    }
  }
  arch(mesh);
  for (const [x,z,h,k] of [[13,-9,5,1],[13,3,6,1],[-4,10,6,1],[5,10,7,-1],[13,-13,8,-1],[-7,-15,5,-1]])
    palm(mesh,x,0,z,h,k);
  for(let i=0;i<3;i++) {
    const x=-15+i*1.8,h=6+i*.8;
    box(x,h/2,10,.86,h,.86,0xae4d37,0x843939);
    for (const t of [.88,1]) box(x,t*h,10,1.06,.32,1.06,cream);
  }
  // Gold discs on the trail are wayfinding stones. No pickup or prompt.
  for(let i=0;i<5;i++) {
    const x=3.4+i*1.57, z=-6-.9*Math.sin(i*.95);
    for(let t=0;t<12;t++) {
      const edge=i=>[x+.42*Math.sin(i*Math.PI/6),.016,z+.42*Math.cos(i*Math.PI/6)];
      tri([x,.016,z],edge(t),edge(t+1),t%2?gold:0xffcf59);
    }
  }
}

// Portal faces are plain geometry, so the main depth buffer can hide a
// visitor behind a column. Recessed scenery fills the other bays while
// the one you look through gets the live eye in jungle-portal.mjs.
const frames=new WeakMap();
export function walkMouth(w,back) {
  const k=back?w.home:w.site;
  if(frames.has(k)) return frames.get(k);
  const {width,height}=k, r=width/2, floor=k.y-height/2, id=w.via;
  const nx=back?0:w.n.x,nz=back?-1:w.n.z;
  const p=(u,v,d=0)=>[k.x+u*nz-d*nx,floor+v,k.z-u*nx-d*nz];
  const home=back || id==='east';
  const colour=home ? 0xe77767 : k.colour, shadow=tint(colour,.57);
  const top=home?pink:cream;
  const opening=(radius,h,base,d)=>{
    const point=(x,y)=>p(x,y,d);
    const cut=Math.min(.55,radius*.24);
    return [point(-radius,base),point(radius,base),point(radius,h-cut),point(radius-cut,h),
      point(-radius+cut,h),point(-radius,h-cut)];
  };
  const band=(quad,a,b,c)=>{
    for(let i=0;i<a.length;i++) {
      const j=(i+1)%a.length;
      quad(a[i],a[j],b[j],b[i],typeof c==='function'?c(i):c);
    }
  };
  const local=({box})=>(x,y,z,width,h,d,c,s,t)=>box(...p(x,y,z),nx?d:width,h,nx?width:d,c,s,t);
  const stone=model(mesh=>{
    const {quad}=mesh,brick=local(mesh),pad=home ? .64 : .48;
    for(const side of [-1,1]) {
      for(let i=0;i<7;i++) brick(side*(r+pad/2),height*(i+.5)/7,0,pad,height/7-.012,.55,
        i%2 ? colour : tint(colour,.91),tint(colour,.79),colour);
      for(const v of [.15,height-.15]) brick(side*(r+pad/2),v,0,pad+.14,.25,.66,top,colour,cream);
    }
    brick(0,height+.22,0,width+pad*2+.18,.53,.69,colour,shadow,top);
    brick(0,height+.54,0,width+pad*2+.3,.14,.84,top,colour,cream);
    band(quad,opening(r+.28,height+.25,-.14,.29),opening(r+.13,height+.13,-.08,.34),colour);
    band(quad,opening(r+.075,height+.075,-.025,.34),opening(r,height,0,.21),shadow);
    band(quad,opening(r,height,0,.21),opening(r,height,0,0),tint(colour,.69));
    if(home) {
      for(const i of [-1,0,1]) brick(i*1.05,.026,.81,.92,.04,1.07,colour,shadow,pink);
    }
    if (back) return;
    // Form and silhouette above each opening remain visible from the fork.
    const stroke=(x,y,X,Y,d,c,depth=.61)=>{
      const t=d/Math.hypot(X-x,Y-y),dx=(Y-y)*t,dy=(x-X)*t;
      quad(p(x-dx,y-dy,depth),p(x+dx,y+dy,depth),p(X+dx,Y+dy,depth),p(X-dx,Y-dy,depth),c);
    };
    if (id==='playrooms') {
      for(let i=0;i<11;i++) {
        const a=(i/11-.5)*(width+1.1),b=a+(width+1.1)/11,c=i%2?cream:gold;
        quad(p(a,4,.1),p(b,4,.1),p(b,3.17,2.21),p(a,3.17,2.21),c);
        brick((a+b)/2,3.02,2.20,b-a,.34,.12,c,0xf9a431);
      }
    } else if (id==='saber') {
      for (const s of [-1,1]) {
        const z=s<0?.66:.67;
        stroke(-1.16*s,height+.08,.83*s,height+1.45,.128,ink,z);
        stroke(-.62*s,height+.44,.82*s,height+1.44,.075,s<0?0x9ef4ff:cream,z+.002);
        stroke(-.92*s,height+.8,-.44*s,height+.08,.07,gold,z+.005);
      }
    } else if (id==='flower') {
      for(let i=0;i<9;i++) {
        const a=i*.698;
        stroke(0,height+.9,Math.cos(a)*.96,height+.9+Math.sin(a)*.94,.19,i%2?0xff5989:pink);
      }
      brick(0,height+.9,.69,.76,.76,.27,gold,clay,cream);
    } else if(id==='rocket') {
      brick(0,height+1,.61,.49,1.18,.39,cream,clay);
      mesh.tri(p(-.34,height+1.5,.85),p(.34,height+1.5,.85),p(0,height+2.02,.85),clay);
      for(const s of [-1,1])stroke(s*.5,height+.16,s*.18,height+.77,.11,clay,.84);
      brick(0,height+.23,.65,.27,.44,.29,gold);
    } else if(id==='flying-heads') {
      brick(0,height+.9,.54,1.5,1.25,.75,0x808dc7,0x383858,cream);
      for(const s of [-1,1]) {
        brick(s*.32,height+.96,.94,.31,.31,.15,ink);
        stroke(s*.68,height+.64,s*1.64,height+1.37,.22,0x77d5dc);
      }
      brick(0,height+.51,.94,.46,.17,.17,cream);
    } else if(id==='drawing') {
      for(const s of [-1,1]) {
        brick(s*.74,height+.75,.39,.59,1.24,.45,cream);
        brick(s*.74,height+1.25,.39,1.28,.5,.72,0xba4165);
        brick(s*.74,height+1.56,.39,.76,.22,.61,pink);
      }
    } else if(id==='jungle') {
      for(const s of [-1,1]) leaves(mesh,...p(s*1.96,height+.42,.26),1.05);
    } else if(w.part) {
      // A bright, straight entablature on the street. A descending
      // flight and a pair of green eyes mark the route beneath it.
      if (w.zombies || id==='blackout') {
        for(let i=0;i<5;i++)brick((i-2)*.48,height+.68,.34,.48,.29+(4-i)*.32,.44,ink);
        for(const s of [-1,1])brick(s*.23,height+.83,.62,.23,.18,.09,lime);
      } else {
        brick(0,height+.86,.19,2.5,.57,.69,colour);
        for(let i=-2;i<=2;i++)brick(i*.47,height+.86,.57,.32,.37,.19,cream);
      }
    }
  });
  const seam=screen(model(({quad})=>{
    band(quad,opening(r+.13,height+.13,-.06,.34),opening(r+.075,height+.075,-.025,.34),
      i=>i===0||home?0xffb09a:0xffdf8a);
  }));
  const face=screen(model(({tri})=>{
    const centre=p(0,height/2),edge=opening(r,height,0,0);
    for(let i=0;i<edge.length;i++) tri(centre,edge[i],edge[(i+1)%edge.length],ink);
  }));
  const diorama=model(({quad,tri})=>{
    const sky=id==='blackout'?0x373e61:home?0x94dcce:0x78cfcf;
    const edge=opening(r+.07,height+.1,-.01,-.28);
    for(let i=0;i<edge.length;i++) tri(p(0,height*.32,-.28),edge[i],edge[(i+1)%edge.length],sky);
    for(let i=-5;i<5;i++) {
      const x=i*r/5,X=x+r/5;
      const h=.5+1.26*Math.abs(i/5)**2;
      const tint=i%2?colour:shadow;
      quad(p(x,0,-.24),p(X,0,-.24),p(X,h,-.24),p(x,h,-.24),tint);
      quad(p(x,0,-.16),p(X,0,-.16),p(X,.45,-.16),p(x,.45,-.16),i%2?top:cream);
    }
  });
  const frame={stone,seam,face,diorama,normal:{x:-nx,y:0,z:-nz}};
  frames.set(k,frame);
  return frame;
}
