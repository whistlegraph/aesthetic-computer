// Tabletop samples in metres. Each origin sits on the top of its table.
// The print and its close-up share the same local artwork.
import { placement, proof } from './gib-t-product.mjs';
import { model, tint } from './paint.mjs';
import { drawPop } from './pop.mjs';
import { drawSunglasses, lenses, paneRect } from './sunglasses.mjs';
import { drawHandle, gibHandle } from './gib-handle.mjs';
import { teeInk } from './gib-tee.mjs';

function stand(box,h,w=.31) {
  box(0,.015,.035,w,.03,.24,0x899297,0x92999b,0xe5eaec);
  box(0,h/2,.09,.029,h,.029,0xb0babd,0x828b8e);
}

function shirt(item,texture,picture) {
  const patch=placement(1,1);
  return model(({quad,tri,box})=>{
    if(item.tee) {
      // Hung on a steel rail, clear of the glass.
      box(0,1.34,.06,1.5,.03,.03,0xb9ccd6,0x758899,0xf4f9fb);
      box(0,1.31,.03,.026,.09,.03,0xb9ccd6,0x758899);
    } else stand(box,.96,.46);
    // Cloth faces the entrance. The side seams and sleeves turn away from it.
    const point = ([x,y,z=0]) => [(240-x)*.0029,(480-y)*.0029,z*.17];
    const panel = (points,ink,wear) => quad(...points.map(point),ink,wear);
    const tint = gain => item.hex.slice(1).match(/../g).reduce((c,byte)=>c*256+Math.min(255,Math.round(parseInt(byte,16)*gain)),0);
    const cloth=tint(1), fold=tint(.74), rim=0x7bd5ce;
    panel([[100,96],[380,96],[385,443],[95,443]],[fold,cloth,fold,cloth]);
    for (const side of [-1,1]) {
      const half = (points,ink) => panel(points.map(([x,y,z])=>[240+side*x,y,z]),ink);
      half([[52,31],[142,61,.08],[140,96],[0,96]],[tint(1.2),fold,cloth,fold]);
      half([[142,61,.08],[231,178,.44],[152,223,.39],[140,197]],[tint(1.1),fold,cloth,fold]);
      half([[140,96],[142,61,.08],[140,197,-.02],[119,265,-.04]],[cloth,fold,cloth,fold]);
      half([[225,170,.39],[230,177,.41],[152,222,.36],[151,215,.34]],fold);
      half([[142,61,.08],[144,60,.08],[233,178,.44],[231,178,.44]],rim);
      half([[51,30],[53,32],[142,63,.08],[144,60,.08]],rim);
      half([[140,197],[142,197],[147,445],[145,443]],0x3a676e);
      half([[0,96],[0,70],[52,31],[90,96]],fold);
    }
    for (let i=0;i<24;i++) {
      const edge = (j,r) => [240+r*Math.cos(j*Math.PI/24),31+.68*r*Math.sin(j*Math.PI/24),-.04];
      tri(point([240,38]),point(edge(i,52)),point(edge(i+1,52)),0x050a10);
      panel([edge(i,52),edge(i+1,52),edge(i+1,58),edge(i,58)],0x42616b);
    }
    panel([[96,437,-.01],[384,437,-.01],[385,443,-.01],[95,443,-.01]],fold);
    const x=proof.left+patch.left/10, y=proof.top+patch.top/10;
    const r=x+patch.width/10, b=y+patch.height/10;
    if(item.tee) {
      for(const c of teeInk(item,picture)) {
        const u=x+c.x*(r-x), v=y+c.y*(b-y), s=u+c.w*(r-x), t=v+c.h*(b-y), z=-.05-.02*c.lift;
        panel([[u,v,z],[s,v,z],[s,t,z],[u,t,z]],c.ink);
      }
      return;
    }
    panel([[x,y,-.05],[r,y,-.05],[r,b,-.05],[x,b,-.05]],texture==null ? 0x79b7ce : 0xffffff,{ texture });
  });
}

// Four UVs in reading order. The Rax camera mirrors world x.
const uv = (a,b,c,d) => [[a,b],[c,b],[c,d],[a,d]];
const tau = 2*Math.PI;

function mug({tri,quad},texture,ink) {
  const r=.232, h=.56, rim=ink===0xffffff ? 0xd5d6dd : 0x575664;
  const point=(t,y,radius=r)=>[Math.cos(t)*radius,y,-Math.sin(t)*radius];
  const shade=t=>tint(texture==null ? ink : 0xffffff,.79+.19*Math.cos(t-.91));
  for(let i=0;i<32;i++) {
    const a=i*tau/32,b=(i+1)*tau/32;
    const A=point(a,h),B=point(b,h),C=point(b,h,r-.024),D=point(a,h,r-.024);
    const u=13/16;
    quad(A,B,point(b,0,r-.02),point(a,0,r-.02),[shade(a),shade(b),shade(b),shade(a)],
      {texture,uv:uv(i*u/32,0,(i+1)*u/32,1)});
    quad(A,B,C,D,rim);
    quad(C,D,point(a,.03,r-.03),point(b,.03,r-.03),[ink,ink,tint(ink,.34),tint(ink,.34)]);
    tri([0,.03,0],point(a,.03,r-.03),point(b,.03,r-.03),tint(ink,.55));
  }
  const handle=(a,b)=>[-.204-(.164+.031*Math.cos(b))*Math.sin(a),
    .292+(.184+.031*Math.cos(b))*Math.cos(a),.039*Math.sin(b)];
  for(let i=0;i<12;i++) for(let j=0;j<6;j++) {
    const a=i*Math.PI/12,b=j*tau/6;
    quad(handle(a,b),handle(a,b+tau/6),handle(a+Math.PI/12,b+tau/6),handle(a+Math.PI/12,b),
      tint(ink,.81+.17*Math.cos(a+b)));
  }
}

function round({tri,quad},texture,ink,x,y,r,depth) {
  const at=(a,z=0)=>[x+r*Math.cos(a),y+r*Math.sin(a),z];
  const print=a=>[.5-.5*Math.cos(a),.5-.5*Math.sin(a)];
  for(let i=0;i<32;i++) {
    const a=i*tau/32, b=(i+1)*tau/32;
    tri([x,y,0],at(a),at(b),texture==null ? ink : 0xffffff,
      {texture,uv:[[.5,.5],print(a),print(b)]});
    quad(at(a),at(b),at(b,depth),at(a,depth),tint(ink,.66+.24*Math.sin(a)));
    tri([x,y,depth],at(a,depth),at(b,depth),tint(ink,.72));
  }
}

function ribbon({quad},x,y,endX,endY,z,width,color) {
  const angle=Math.atan2(endY-y,endX-x);
  const a=Math.sin(angle)*width/2,b=-Math.cos(angle)*width/2;
  quad([x+a,y+b,z],[endX+a,endY+b,z],[endX-a,endY-b,z],[x-a,y-b,z],color);
}

// A small billow carries the artwork over the face of cloth and the
// sides of the pillow. The pennant's taper cuts through the same UVs.
function fabric({quad,box},item,texture,ink) {
  const {sku,aspect}=item;
  const flag=item.section==='Flags', pillow=sku==='pillow';
  const w=Math.min(.94,.96*aspect), h=w/aspect, base=flag ? .165 : pillow ? 0 : .03;
  if(flag) {
    stand(box,h+base+.07);
    box(0,base+h+.014,0,w+.09,.031,.032,0xcc965e,0x94643f,0xe5c390);
  } else if (!pillow) {
    stand(box,h+base);
    box(0,h,0,w+.05,.025,.12,0xcfc8bf);
  }
  const cols=8,rows=6;
  const shape=(u,v,back)=>{
    const cut=sku==='pennant'?Math.max(0,v-.5)*.89:0;
    const x=(.5-u)*(1-cut*2);
    const puff=Math.sin(Math.PI*u)*Math.sin(Math.PI*v);
    const wave=.048*Math.sin(10*u+v*2)*(flag?v:1);
    const z=pillow ? (.03+.19*puff)*(back?1:-1) : wave+(back ? .025 : 0);
    return {pt:[w*x,base+(1-v)*h,z],uv:[.5-x,v]};
  };
  for(let j=0;j<rows;j++) for(let i=0;i<cols;i++) {
    const face=back=>[[i,j],[i+1,j],[i+1,j+1],[i,j+1]].map(([u,v])=>shape(u/cols,v/rows,back));
    const front=face(false), rear=face(true);
    for(const side of [front,rear]) {
      const k=pillow ? .8+.19*Math.sin((i+.5)*Math.PI/cols) : .89+.1*Math.sin(i*1.25+j*.34);
      quad(...side.map(c=>c.pt),tint(texture==null?ink:0xffffff,k),{texture,uv:side.map(c=>c.uv)});
    }
    for(const [a,b,edge] of [[0,1,j===0],[1,2,i===cols-1],[2,3,j===rows-1],[3,0,i===0]])
      if(edge) quad(front[a].pt,front[b].pt,rear[b].pt,rear[a].pt,ink);
  }
}

function socks({box,quad},texture,ink) {
  stand(box,.82);
  box(0,.84,0,.69,.024,.047,0x91949d);
  for(const x of [-.145,.145]) {
    const at=(u,v,z)=>[x+(.5-u)*.205+Math.max(v-.72,0)*.61,.84-.82*v,z];
    for(const [a,b] of [[0,.7],[.7,.84],[.84,1]]) {
      for(const z of [-.03,.03]) quad(at(0,a,z),at(1,a,z),at(1,b,z),at(0,b,z),
        texture==null ? ink : 0xffffff,{texture,uv:uv(0,a,1,b)});
      for(const u of [0,1]) quad(at(u,a,-.03),at(u,a,.03),at(u,b,.03),at(u,b,-.03),ink);
    }
    box(x,.81,0,.208,.063,.07,ink);
  }
}

function panel({quad,box},item,texture,ink) {
  const {sku,aspect}=item;
  const mat=['gaming','desk','mouse','coaster'].includes(sku);
  const depth=({sleeve:.085,deck:.13,tin:.18,canvas:.092,notebook:.056,puzzle:.077})[sku]||.025;
  const w=Math.min(mat ? .99 : item.section==='Paper' ? .77 : .89,.79*aspect,
    ({holo:.55,coaster:.49,magnet:.47,sticker:.52,diecut:.42,tag:.38,deck:.39})[sku]||1);
  const h=w/aspect, lift=mat ? .06 : .105;
  const lean=mat ? .75 : .16;
  const at=(u,v,z=0)=>[(.5-u)*w,lift+(1-v)*h*Math.cos(lean),(.5-v)*h*Math.sin(lean)+z];
  const light=texture==null ? ink : 0xffffff, edge=tint(ink,.66);
  stand(box,lift+h*.68,Math.min(.36,w*.8));
  const trim=sku==='diecut' ? .15 : item.cut||sku==='holo'||mat ? .074 : .012;
  const path=[[trim,0],[1-trim,0],[1,trim],[1,1-trim],[1-trim,1],[trim,1],[0,1-trim],[0,trim]];
  const paper=['notebook','deck','puzzle'].includes(sku);
  const side=paper?0xeee9d9:sku==='tin'?0xadb8c2:sku==='coaster'?0xc69862:edge;
  for(let i=0;i<8;i++) {
    const a=path[i],b=path[(i+1)%8];
    quad(at(...a),at(...b),at(...b,depth),at(...a,depth),[ink,ink,side,side]);
  }
  for(const indices of [[0,1,2,7],[7,2,3,6],[6,3,4,5]]) {
    const corners=indices.map(i=>path[i]);
    quad(...corners.map(p=>at(...p)),[light,light,tint(light,.9),tint(light,.9)],{texture,uv:corners});
    quad(...corners.map(p=>at(...p,depth)),ink);
  }
  if(sku==='notebook') for(let i=1;i<16;i++) {
    const [x,y,z]=at(0,i/16);
    box(x,y,z+.024,.082,.014,.11,0xc8d1da,0x848e9a,0xfeffff);
  }
  if(sku==='sleeve') box(w*.43,lift+h-.038,-.008,.032,.127,.024,0xcdd2dd);
  if(sku==='tag') for(const side of [-1,1])
    box(side*.046,lift+h+.07,.058,.025,.16,.024,0x303539);
  if(sku==='tag') box(0,lift+h+.15,.058,.11,.027,.024,0x39444d);
  if(sku==='card') quad(at(0,0,depth),at(1,0,depth),[-w/2,lift,.27],[w/2,lift,.27],0xfffdf5);
}

// A little palette keyboard with the player's name on its display.
function colorStand({box,rect},handle) {
  const name=handle || gibHandle({handle:'handle'});
  const dot=Math.min(.036,.94/name.width);
  stand(box,.56,.49);
  box(0,.61,0,1.08,.47,.105,0x3c2952,0x644d78,0xb29abc);
  box(0,.61,-.054,1.035,.421,.012,0x150f23);
  drawHandle((x,y,w,h,c,outline)=>rect(-x-w,-y-h,outline?-.063:-.066,w,h,c),
    name,-dot*name.width/2,-.61-5*dot,dot);
  box(0,.081,-.095,1.03,.082,.37,0xd1c3dd,0xb7abbc,0xfff3ff);
  const keys=[0xff5795,0xff834b,0xffd938,0x66ed85,0x49def3,0x5981fa,0xb778f8];
  keys.forEach((ink,i)=>box((3-i)*.14,.154,-.15,.117,.08,.18,ink,tint(ink,.64),tint(ink,.94)));
}

// A stepped optician's stand. The front of each frame faces the entrance,
// with the temples folded back over a pair of bright metal pegs.
function sunglassesStand(mesh) {
  const {box}=mesh, rect=paneRect(mesh);
  const metal=0xb9ccd6, edge=0x758899, rim=0x151325;
  box(0,.034,.035,1.34,.068,.49,rim,0x303851,0x485670);
  box(0,.046,-.212,1.24,.013,.006,0x82ffdb);
  box(0,.54,.18,.052,.95,.055,metal,edge);
  for(const y of [.24,.55]) box(0,y,.18,.79,.036,.044,metal,edge);
  const positions=[[0,.91,.02],[.37,.55,-.04],[-.37,.55,-.04],[.37,.24,-.1],[-.37,.24,-.1]];
  lenses.forEach((lens,i)=>{
    const [x,y,z]=positions[i], u=i ? .014 : .021;
    box(x,y+.01,(z+.16)/2,.04,.036,.16-z,metal,edge);
    for(const sign of [-1,1]) box(x+sign*21*u,y+5*u,z+.135,u*2,u*2,.27,rim,0x46455a);
    drawSunglasses((a,b,w,h,ink,layer,coverage)=>{
      if(!layer) box(x-(a+w/2)*u,y+(b+h/2)*u,z,w*u,h*u,.032,ink,0x323446,0x42475d);
      else rect(x-(a+w)*u,y+b*u,z-.016-.003*layer,w*u,h*u,ink,coverage);
    },lens);
  });
}

export function mockup(item,texture,handle,picture) {
  if(item.color || item.tee) return shirt(item,texture,picture);
  return model(m=>{
    const {box}=m, {sku}=item, ink=parseInt(item.hex.slice(1),16);
    switch(sku) {
      case 'sunglasses':
        sunglassesStand(m);
        break;
      case 'handle-colors':
        colorStand(m,handle);
        break;
      case 'pop':
        box(.085,.025,0,.26,.05,.23,0xcc9d66,0xaf7743,0xffcf91);
        drawPop((x,y,w,h,color)=>box((5.5-x-w/2)*.048,.045+(18-y-h/2)*.048,
          0,w*.048,h*.048,y<11 ? .109 : .06,color,tint(color,.77)));
        break;
      case 'mug': case 'blackmug':
        mug(m,texture,ink);
        break;
      case 'clock':
        stand(box,.45);
        round(m,texture,ink,0,.454,.414,.089);
        ribbon(m,0,.454,.179,.57,-.008,.035,0x0f1520);
        ribbon(m,0,.454,-.25,.608,-.012,.023,0x0f1520);
        box(0,.454,-.018,.045,.045,.019,0xfc5352);
        break;
      case 'ornament':
        stand(box,.85);
        box(0,.85,.03,.08,.04,.16,0xecc573);
        for(const sign of [-1,1]) ribbon(m,0,.85,sign*.042,.566,-.015,.028,0xf2455a);
        round(m,texture,ink,0,.342,.256,.038);
        break;
      case 'pins':
        stand(box,.35);
        box(0,.35,.038,.813,.6,.042,0x313246,0x1c1930,0x9099a2);
        for(const [x,y] of [[-.257,.487],[0,.487],[.257,.487],[-.128,.217],[.128,.217]])
          round(m,texture,ink,x,y,.117,.021);
        break;
      case 'socks':
        socks(m,texture,ink);
        break;
      case 'pillow': case 'blanket': case 'pennant': case 'garden': case 'flag':
        fabric(m,item,texture,ink);
        break;
      default:
        panel(m,item,texture,ink);
    }
  });
}
