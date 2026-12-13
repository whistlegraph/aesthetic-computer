import { OCEAN_SURFACE } from './skin.mjs';
import { WALK } from './bowl-walk.mjs';

// The deck is the multiplayer coordinate frame. The bowl sails a great
// circle, so a reconnect or another observer gets the same position.
export const SHIP_SEA = Object.freeze({water:true, level:-3.1, bottom:-72});
const epoch = Date.UTC(2026,11,13)/1000, speed = 1.8, radius = 6371000;
export function voyage(seconds) {
  const distance=(seconds-epoch)*speed, angle=(distance/radius)%(2*Math.PI);
  const latitude=Math.asin(.5*Math.sin(angle));
  return {latitude:latitude*180/Math.PI, longitude:Math.atan2(Math.sqrt(.75)*Math.sin(angle),Math.cos(angle))*180/Math.PI,
    heading:Math.atan2(Math.sqrt(.75),.5*Math.cos(angle))*180/Math.PI, speed,
    offset:distance%(20*Math.PI), crestOffset:distance%32, ...adrift(seconds-epoch)};
}
const RAD=Math.PI/180;
export const SEA_PERIOD = 60;
export const WASH_AT = 10;
export function tide(seconds) {
  const t = seconds - epoch, cycle = Math.floor(t / SEA_PERIOD);
  return { cycle, age: t - cycle * SEA_PERIOD };
}

// Steady-state response of a damped floating body to crossing swells.
// Average the slope across the waterline beam. Long swells lift the whole
// tub, short ones partly cancel. No integration history is needed on join.
// Height in metres, period in seconds, direction and crest sharpening.
// Deep water dispersion sets the wavelength. The short cross seas do
// most of the breaking but have little leverage across the full beam.
const swells = [
  [.77,11,.28,.08], [.46,7.3,1.96,.12], [.82,5.2,-.39,.28],
  [.48,3.95,.81,.29], [.29,3.16,-1.28,.31], [.18,2.56,.18,.32],
].map(([height,period,bearing,sharp]) => {
  const w=2*Math.PI/period, k=w*w/9.81, beam=k*13.1;
  const response = natural => {
    const r=w/natural, spring=1-r*r, damping=1.3*r;
    return [height/Math.hypot(spring,damping), Math.atan2(damping,spring)];
  };
  return {w, k, height, sharp, x:Math.sin(bearing), z:Math.cos(bearing), heave:response(1.45),
    tilt:response(1.05), spread:Math.sin(beam)/beam};
});
function adrift(t) {
  const spin=(t*.36+16*Math.sin(t/97)+7*Math.sin(t/41+1.3))%360;
  const drift=[7*Math.sin(t/53)+3*Math.sin(t/23+.7),4*Math.sin(t/71+2)];
  let lift=0, sx=0, sz=0;
  const waves=[], angle=spin*RAD, ca=Math.cos(angle), sa=Math.sin(angle);
  for (const {w,k,x,z,height,sharp,heave,tilt,spread} of swells) {
    const phase=w*t+k*(x*drift[0]+z*(t*speed+drift[1]));
    waves.push({phase:phase%(2*Math.PI), kx:k*(x*ca-z*sa), kz:k*(z*ca+x*sa),height,sharp,k});
    lift+=heave[0]*Math.cos(phase-heave[1])*spread;
    const slope=-k*tilt[0]*Math.sin(phase-tilt[1])*spread;
    sx+=x*slope; sz+=z*slope;
  }
  const wash=tide(t+epoch);
  // The approaching crest raises the bow, then the shipped water weighs
  // down that side. The hull settles with a damped return swing.
  const hit=wash.age-5, rise=Math.exp(-hit*hit/2.8);
  const ring=hit>0 ? Math.sin(hit*1.55)*Math.exp(-hit*.38) : 0;
  const load=Math.max(0,Math.min(1,(hit-1)/3,(16-hit)/11));
  sz+=.105*rise-.12*ring;
  lift+=.87*rise-.52*ring-.32*load;
  const pitch=Math.atan(sz), roll=-Math.atan(sx), yaw=-spin*RAD;
  const c=Math.cos(yaw), s=Math.sin(yaw), cp=Math.cos(pitch), sp=Math.sin(pitch), cr=Math.cos(roll), sr=Math.sin(roll);
  // Columns of the sea-to-deck rotation, in the renderer's Y-X-Z order.
  const right=[c*cr+s*sp*sr,cp*sr,-s*cr+c*sp*sr];
  const up=[-c*sr+s*sp*cr,cp*cr,s*sr+c*sp*cr];
  const forward=[s*cp,-sp,c*cp];
  return {spin,drift,heave:-lift,pitch,roll,right,up,forward,wash,waves,
    ripples:[drift[0]+(t*.55)%(20*Math.PI),drift[1]+(t*(speed+1.25))%(20*Math.PI)]};
}
export const bowBearing = course => ((course.heading+course.spin)%360+360)%360;
export function fromDeck(course, v) {
  const {right,up,forward}=course, a=-course.heading*RAD, c=Math.cos(a), s=Math.sin(a);
  const x=v.x*c+v.z*s, z=v.z*c-v.x*s;
  const component=i=>right[i]*x+up[i]*v.y+forward[i]*z;
  return {...v,x:component(0),y:component(1),z:component(2)};
}
export function skyFrame(course) {
  const n=fromDeck(course,{x:0,y:0,z:1}), e=fromDeck(course,{x:1,y:0,z:0});
  return {yaw:Math.atan2(n.x,n.z),pitch:-Math.asin(n.y),roll:Math.atan2(e.y,course.up[1])};
}
export function seaLevel({up,heave},x,z) {
  return SHIP_SEA.level+heave-(x*up[0]+z*up[2])/up[1];
}
const smooth = x => {
  const t=Math.min(1,Math.max(0,x));
  return t*t*(3-2*t);
};
// Polar cross section shared by the wave mesh and swimmer buoyancy.
export function breaker(t,a) {
  const crest=WALK.outer+(5-t)*6+3*(1-Math.cos(a))+.45*Math.sin(7*a+t);
  const height=(14.8+.85*Math.cos(19*a+3*t))*(.42+.58*Math.cos(a)**2)*smooth((1.48-Math.abs(a))/.45)*smooth(t/2)*smooth((8-t)/2);
  return {crest,height};
}
export function breakerRise({crest,height},r) {
  const band=(r-crest)/(r<crest?3.7:8.5);
  return height*Math.exp(-band*band)-.4;
}
// Height and analytic gradient in the rotating, heaving deck frame.
// The second harmonic concentrates the top of each swell. Filter short
// wavelengths only on the coarse rings of the distant render mesh.
export function openWater(course,x,z,out=null,spacing=0) {
  let y=seaLevel(course,x,z), dx=-course.up[0]/course.up[1], dz=-course.up[2]/course.up[1], crest=0;
  for (const w of course.waves) {
    const h=w.height*(spacing ? 1-smooth((w.k*spacing-.9)/1.6) : 1);
    if (!h) continue;
    const phase=w.phase+x*w.kx+z*w.kz, c=Math.cos(phase);
    y+=h*(c+w.sharp*(c*c-.5));
    if (out) {
      const slope=-h*Math.sin(phase)*(1+2*w.sharp*c);
      dx+=w.kx*slope; dz+=w.kz*slope;
      crest+=h*w.k*c;
    }
  }
  if (out) { out.dx=dx; out.dz=dz; out.crest=crest; }
  return y;
}
// Hear the swell against the closest part of the hull, then the
// water at the listener when swimming. The bowl shields the centre.
export function surfAt(course,{x,y,z}) {
  const r=Math.hypot(x,z);
  const u=r<16 ? x*16/Math.max(3,r) : x, v=r<16 ? z*16/Math.max(3,r) : z;
  const height=openWater(course,u,v)-seaLevel(course,u,v);
  const exposure=(.28+.72*smooth(r/16))*(1-smooth((y-5)/38));
  return exposure*(.18+.82*smooth(.5+height*.26));
}
export function waterSurface(course,x,z) {
  const r=Math.hypot(x,z);
  if(r<13) return seaLevel(course,x,z);
  const level=openWater(course,x,z), t=course.wash.age;
  if(t>=8 || r<WALK.outer) return level;
  const a=Math.atan2(x,z)+course.spin*RAD;
  const wave=breaker(t,Math.atan2(Math.sin(a),Math.cos(a)));
  return level+Math.max(0,breakerRise(wave,r));
}
// Outside the rail a drone can keep the horizon level. Rotate its basis
// from deck up toward sea up without changing its compass heading.
export function stabilize(camera,course,weight) {
  const [x,y,z]=course.up;
  const length=Math.hypot(x*weight,1+(y-1)*weight,z*weight);
  const a=x*weight/length, b=(1+(y-1)*weight)/length, c=z*weight/length;
  for(const key of ['right','up','forward']) {
    const [u,v,w]=camera[key], dot=a*u+c*w, k=v-dot/(1+b);
    camera[key]=[u+a*k,b*v-dot,w+c*k];
  }
}
export function seaFrame(course,eye) {
  const {right,up,forward,drift,crestOffset}=course;
  const vector=([x,y,z])=>[right,up,forward].map(axis=>axis[0]*x+axis[1]*y+axis[2]*z);
  const level=SHIP_SEA.level+course.heave;
  const [ex,ey,ez]=vector([eye.x,(eye.y ?? 0)-level,eye.z]);
  const wx=ex+drift[0], wz=ez+drift[1]+crestOffset;
  const tx=Math.round(wx/160)*160, tz=Math.floor(wz/32)*32;
  const point=(x,z)=>[0,1,2].map(i=>right[i]*x+forward[i]*z+(i===1?level:0));
  const tiles=[tx-160,tx,tx+160].map(x=>point(x-drift[0],tz-drift[1]-crestOffset));
  return {yaw:-course.spin*RAD,vector,water:[wx,wz+course.offset-crestOffset],height:ey,tiles};
}

// 🛟 The bowl is its own raft (2026-12-12, @jeffrey: "can we remove the boat elements … i just wanted the raxbowl in water … like it itself was a raft"). There is no hull, bridge or mast: the bowl's outside runs on down from the walkway as a round tub that sits in the sea. (A stair came up out of the water on the port side until 2026-12-13, @jeffrey: "lets remove the stairs for now": a swimmer leaps out of the sea and flaps up on the wings, basement.mjs LEAP.)
const TURN=Math.PI*2, at=(angle,r)=>[Math.sin(angle)*r,Math.cos(angle)*r]; // (the rim's own angle: 0 north (+z), a quarter turn east)
// The tub's cross-section from the walkway's outer edge down and in to the keel: [radius, height, colour of the band below].
const tub=[[16.4,3.88,0x6d6a68],[16.25,2.3,0x625f5e],[15.5,.4,0x595757],[14.1,-1.5,0x4d4c4e],[13.3,-2.75,0xb65946],[12.6,-3.45,0x3d3f45],[10.4,-4.7,0x34363c],[0,-5.1,0]];
const parts=[];
function plate(x,z,w,d,lo,hi,color,top=color,drawn=true) {
  parts.push({type:'box',ship:true,xMin:x-w/2,xMax:x+w/2,zMin:z-d/2,zMax:z+d/2,yMin:lo,yMax:hi,color,top,drawn});
}
// What a swimmer meets under the bowl: square posts shoulder to shoulder on the tub's circle at the waterline (a ring cannot be one box), not drawn.
const posts=96, wall=13.1, side=wall*Math.sin(Math.PI/posts)*2+.06;
for(let k=0;k<posts;k++) { const [x,z]=at(k*TURN/posts,wall); plate(x,z,side,side,-5.2,-.4,0,0,false); }
export const shipBoxes=Object.freeze(parts.flatMap(b=>[b,{...b,yMin:b.yMax-.03,platform:true}]));
export function paintShip({box,quad}) {
  for(const b of parts) if(b.drawn) box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,
    b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,b.color,b.color,b.top);
  if(!quad) return;
  const sides=64;
  for(let band=0;band+1<tub.length;band++) {
    const [r0,y0,color]=tub[band], [r1,y1]=tub[band+1];
    for(let k=0;k<sides;k++) {
      const a=k*TURN/sides, b=(k+1)*TURN/sides, [ax,az]=at(a,r0), [bx,bz]=at(b,r0), [cx,cz]=at(a,r1), [dx,dz]=at(b,r1);
      quad([ax,y0,az],[cx,y1,cz],[dx,y1,dz],[bx,y0,bz],k%2?color:color+0x050505); // (seen from outside)
    }
  }
}

// Concentric rings put the resolution at the waterline. The same buffers
// are refilled for each time sample and shared by both eyes.
const spokes=112;
const rings=[0,5,9,11,12,12.7,13.3,14,14.8,15.6,16.5,17.5,18.6,20,21.5,23,24.6,26.4,
  28.4,30.6,33,35.6,38.6,42,46,50.5,55.5,61,67,74,82,92,104,119,138,161,190,230,300,460,900,2400];
export function oceanGrid() {
  const count=spokes*(rings.length-1)*2;
  const vertices=new Float32Array(count*18), skin=new Float32Array(count*7);
  const rows=new Float32Array(spokes*rings.length*8), sample={};
  const directions=Array.from({length:spokes},(_,i)=>at(i*TURN/spokes,1));
  function update(course,eye,shaded=true) {
    const offshore=Math.hypot(eye.x,eye.z)>40;
    const cx=offshore?Math.round(eye.x/4)*4:0, cz=offshore?Math.round(eye.z/4)*4:0;
    const c=Math.cos(course.spin*RAD),s=Math.sin(course.spin*RAD);
    let index=0;
    for(let j=0;j<rings.length;j++) {
      const r=rings[j], spacing=Math.max(r*TURN/spokes,r-(rings[j-1] || 0));
      for(const [u,v] of directions) {
        const x=cx+r*u,z=cz+r*v, a=c*x+s*z,b=c*z-s*x;
        const y=openWater(course,x,z,sample,spacing);
        const {dx,dz,crest}=sample;
        // The bow parts the water. Two trails spread astern and disperse.
        const hull=13+.85*(y-seaLevel(course,x,z));
        const rim=Math.abs(Math.hypot(x,z)-hull);
        const bow=smooth(1-rim/2.6)*(.85+.32*b/14);
        const trail=Math.abs(Math.abs(a)-13+b*.21);
        const wake=b<0 ? smooth(-b/6)*smooth(1+b/68)*smooth(1-trail/(1.7-b*.04)) : 0;
        const foam=Math.min(1,Math.max(bow,.72*wake,smooth((crest-.16)/.24)));
        rows[index++]=x; rows[index++]=y; rows[index++]=z;
        if(shaded) {
          rows[index++]=.5+.5*dx; rows[index++]=.5+.5*dz; rows[index++]=foam;
        } else {
          const light=.42+.4*dz+.3*dx;
          rows[index++]=.04+.72*foam; rows[index++]=.17+.46*light+.53*foam; rows[index++]=.29+.45*light+.4*foam;
        }
        rows[index++]=a+course.ripples[0]; rows[index++]=b+course.ripples[1];
      }
    }
    let k=0,m=0;
    const corner=i=>{
      let offset=i*8;
      for(let j=0;j<6;j++) vertices[k++]=rows[offset++];
      skin[m++]=rows[offset++]; skin[m++]=rows[offset];
    };
    for(let i=0;i<spokes;i++) for(let j=0;j<rings.length-1;j++) {
      const a=j*spokes+i,b=j*spokes+(i+1)%spokes;
      skin[m++]=OCEAN_SURFACE; corner(a);corner(a+spokes);corner(b+spokes);
      skin[m++]=OCEAN_SURFACE; corner(a);corner(b+spokes);corner(b);
    }
    return vertices;
  }
  return {vertices,skin,update};
}

// Both renderers light the same gradient. Small ripples are filtered by
// their pixel footprint. The longer swells remain visible at the horizon.
export function oceanShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec3', v3=wgsl?'vec3f':'vec3';
  const head=wgsl
    ? 'fn oceanPixel(p:vec2f, field:vec3f, eye:vec3f, up:vec3f, east:vec3f, lamp:vec3f, sky:vec4f, zenith:vec3f, footprint:f32) -> vec3f'
    : 'vec3 oceanPixel(vec2 p, vec3 field, vec3 eye, vec3 up, vec3 east, vec3 lamp, vec4 sky, vec3 zenith, float footprint)';
  return `${head} {
    ${f} fine=1.-smoothstep(.035,.32,footprint);
    ${f} mid=1.-smoothstep(.18,1.2,footprint);
    ${f} a=sin(p.x*.7+p.y*1.3+sin(p.x*.4-p.y*.6));
    ${f} b=cos(p.x*1.2-p.y*1.1+1.7*a);
    ${f} d=sin(3.2*p.x+4.7*p.y-2.8*b+.8*a);
    ${f} e=cos(6.4*p.y-3.7*p.x+3.*a+1.4*d);
    ${f} grain=sin(16.2*p.x+13.5*p.y+2.*e-4.*d)*cos(12.1*p.y-9.3*p.x+3.*d);
    ${f} sx=field.r*2.-1.+mid*.047*a+fine*(.042*e+.026*grain);
    ${f} sz=field.g*2.-1.+mid*.064*b+fine*(.052*d-.019*grain);
    ${v} n=normalize(up-sx*east-sz*cross(up,east));
    ${v} ray=normalize(eye);
    ${v} refl=reflect(ray,n);
    ${f} grazing=1.-clamp(abs(dot(n,ray)),0.,1.);
    ${f} facing=clamp(dot(n,lamp),0.,1.);
    ${f} sparkle=clamp(dot(refl,lamp),0.,1.);
    ${f} sun=pow(sparkle,55.)*.38+pow(sparkle,480.)*1.6;
    ${f} day=.35+.65*sky.a;
    ${v} reflected=mix(sky.rgb,zenith,smoothstep(.0,.77,dot(refl,up)));
    ${f} scatter=clamp(.15+.52*facing+.48*field.b+.16*(sx-sz)+.07*mid*(a+b),0.,1.);
    ${v} body=mix(${v3}(.012,.095,.205),${v3}(.012,.64,.66),scatter*scatter)*day;
    ${f} haze=smoothstep(90.,880.,length(eye));
    ${v} sea=mix(body,reflected,.045+.64*pow(grazing,4.))+sun*sky.a*${v3}(1.,.94,.78);
    ${f} lace=.12*mid*(a+b)+fine*(.10*d*e+.20*grain);
    ${f} foam=smoothstep(.35,.84,field.b+lace)*smoothstep(.08,.42,field.b);
    ${v} cap=${v3}(.78,.975,.98)*day*(.77+.25*facing+.10*lace);
    return mix(mix(sea,cap,foam),sky.rgb,haze*.88);
  }`;
}
