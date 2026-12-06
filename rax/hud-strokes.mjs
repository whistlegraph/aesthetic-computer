// World annotations use the HUD grid. Each visible chord contributes one
// instance. Its mask coordinates and inverse depth keep it behind scenery.
import { bend, NEAR } from './planet.mjs';

// How a debugging line's ink goes with its distance: [how far toward white, how bright], from a metre and a half to forty.
export const depthInk = far => { const near=Math.min(1,1.5/Math.max(far,1.5)), t=Math.min(1,Math.max(0,(far-1.5)/38.5)); return [.45*near*near, 1-.58*Math.sqrt(t)]; };

export class HudStrokes {
  data = new Float32Array(16 * 256);
  count = 0;

  // Bound the chord length so long building edges follow the lens and planet.
  static chords(lines, length) {
    const out = [];
    for (const [x,y,z,X,Y,Z,ink] of lines) {
      const steps = Math.min(256,Math.ceil(Math.hypot(X-x,Y-y,Z-z)/length));
      for (let i=0;i<steps;i++) {
        const a=i/steps,b=(i+1)/steps;
        out.push([x+(X-x)*a,y+(Y-y)*a,z+(Z-z)*a,x+(X-x)*b,y+(Y-y)*b,z+(Z-z)*b,ink]);
      }
    }
    return out;
  }

  project(lines, camera, width, height) {
    const {eye, right, up, forward} = camera;
    const view = (out,x,y,z) => {
      let dx=x-eye.x, dy=y-eye.y, dz=z-eye.z;
      if (camera.planet) [dx,dy,dz]=bend(dx,y-camera.ground,dz,camera.planet,eye.y-camera.ground);
      out[0]=dx*right[0]+dy*right[1]+dz*right[2];
      out[1]=dx*up[0]+dy*up[1]+dz*up[2];
      out[2]=dx*forward[0]+dy*forward[1]+dz*forward[2];
    };
    const projectEnd = (out,a,b) => {
      let [x,y,z]=a;
      if (z<NEAR) {
        const t=(NEAR-z)/(b[2]-z);
        x+=(b[0]-x)*t; y+=(b[1]-y)*t; z=NEAR;
      }
      const k=camera.squeeze(x/z,y/z), sx=x/z*camera.sx, sy=y/z*camera.sy;
      const ox=camera.shiftX || 0, oy=camera.shiftY || 0;
      out[0]=Math.floor((1+sx*k+ox)*width/2); out[1]=Math.floor((1-sy*k-oy)*height/2);
      out[2]=sx*camera.stretch+ox; out[3]=sy*camera.stretch+oy; out[4]=1/z;
    };
    let a=[0,0,0], b=[0,0,0], lastX,lastY,lastZ;
    const p=[0,0,0,0,0], q=[0,0,0,0,0];
    for (const [x,y,z,X,Y,Z,ink] of lines) {
      if (x===lastX && y===lastY && z===lastZ) { const swap=a; a=b; b=swap; }
      else view(a,x,y,z);
      view(b,X,Y,Z);
      lastX=X; lastY=Y; lastZ=Z;
      if (a[2]<NEAR && b[2]<NEAR) continue;
      projectEnd(p,a,b); projectEnd(q,b,a);
      if (Math.max(p[0],q[0])<0 || Math.min(p[0],q[0])>=width ||
          Math.max(p[1],q[1])<0 || Math.min(p[1],q[1])>=height) continue;
      if (this.count*16===this.data.length) {
        const larger=new Float32Array(2*this.data.length);
        larger.set(this.data); this.data=larger;
      }
      // 🌗 A line's ink by how far off it is (2026-12-05, @jeffrey: "hitboxes / bounding boxes can have zdepth coloring … they dont need to be fully flat"): lifted toward white close to, let down to under half far off, so a box's near edges stand before its far ones and a far box behind a near one.
      const [lift,dim]=depthInk((Math.max(a[2],NEAR)+Math.max(b[2],NEAR))/2);
      const tone=c=>(c/255+(1-c/255)*lift)*dim;
      this.data.set([p[0],p[1],q[0],q[1],p[2],p[3],q[2],q[3],p[4],q[4],width,height,
        tone((ink>>16)&255),tone((ink>>8)&255),tone(ink&255),0],16*this.count++);
    }
  }
}

// Expand only a narrow strip about the snapped endpoints. The pixel test
// samples along the longer axis, so a diagonal is also one cell thick.
export const strokeWGSL = `
struct Stroke { @builtin(position) position:vec4f, @location(0) pixel:vec2f,
  @location(1) ends:vec4f, @location(2) maskEnds:vec4f, @location(3) depth:vec2f, @location(4) ink:vec3f }
@vertex fn strokeVertex(@builtin(vertex_index) i:u32,@location(0) ends:vec4f,
  @location(1) masks:vec4f,@location(2) info:vec4f,@location(3) color:vec4f)->Stroke {
  let d=ends.zw-ends.xy; let axis=select(vec2f(1.,0.),d/max(length(d),.001),length(d)>.1);
  let head=f32(i/2u); let side=f32(i%2u)*2.-1.;
  let p=mix(ends.xy,ends.zw,head)+.5+(head*2.-1.)*axis*1.5+side*vec2f(-axis.y,axis.x)*1.5;
  var out:Stroke; out.position=vec4f((p/info.zw*2.-1.)*vec2f(1.,-1.),0.,1.);
  out.pixel=p; out.ends=ends; out.maskEnds=masks; out.depth=info.xy; out.ink=color.rgb; return out;
}
@fragment fn strokeFragment(in:Stroke)->@location(0) vec4f {
  let d=in.ends.zw-in.ends.xy; let cell=floor(in.pixel);
  let delta=cell-in.ends.xy; let major=abs(d.x)>=abs(d.y);
  let t=select(delta.y,delta.x,major)/select(1.,select(d.y,d.x,major),any(d!=vec2f(0.)));
  if (t<0. || t>1. || any(cell!=floor(in.ends.xy+t*d+.5))) {discard;}
  let ndc=mix(in.maskEnds.xy,in.maskEnds.zw,t);
  let inner=(ndc-u.detailCenter)/max(.0001,u.fovea);
  let within=u.fovea>0. && max(abs(inner.x),abs(inner.y))<.985;
  let uv=select(ndc,inner,within)*vec2f(.5,-.5)+.5;
  let m=maskAt(uv,within,shadowPoint); let g=m.g+m.a/255.;
  if (2.*g*g>mix(in.depth.x,in.depth.y,t)*1.025+.0005) {discard;}
  return vec4f(in.ink,1.);
}`;

export const strokeVertexGL = `#version 300 es
precision highp float;
layout(location=0) in vec4 ends; layout(location=1) in vec4 masks;
layout(location=2) in vec4 info; layout(location=3) in vec4 color;
out vec2 pixel; flat out vec4 lineEnds,maskEnds; flat out vec2 depth; flat out vec3 ink;
void main(){
  vec2 d=ends.zw-ends.xy, axis=length(d)>.1?normalize(d):vec2(1.,0.);
  float head=float(gl_VertexID/2),side=float(gl_VertexID%2)*2.-1.;
  pixel=mix(ends.xy,ends.zw,head)+.5+(head*2.-1.)*axis*1.5+side*vec2(-axis.y,axis.x)*1.5;
  gl_Position=vec4((pixel/info.zw*2.-1.)*vec2(1.,-1.),0.,1.);
  lineEnds=ends;maskEnds=masks;depth=info.xy;ink=color.rgb;
}`;
export const strokeFragmentGL = `#version 300 es
precision highp float;
in vec2 pixel; flat in vec4 lineEnds,maskEnds; flat in vec2 depth; flat in vec3 ink;
uniform sampler2D farMask,middleMask; uniform float fovea; uniform vec2 detailCenter;
out vec4 outColor;
void main(){
  vec2 cell=floor(pixel), d=lineEnds.zw-lineEnds.xy, delta=cell-lineEnds.xy;
  float t=all(equal(d,vec2(0.)))?0.:(abs(d.x)>=abs(d.y)?delta.x/d.x:delta.y/d.y);
  if(t<0. || t>1. || any(notEqual(cell,floor(lineEnds.xy+t*d+.5)))) discard;
  vec2 ndc=mix(maskEnds.xy,maskEnds.zw,t),inner=(ndc-detailCenter)/max(.0001,fovea);
  bool inside=fovea>0. && max(abs(inner.x),abs(inner.y))<.985;
  vec2 uv=(inside?inner:ndc)*.5+.5;
  vec4 m=inside?textureLod(middleMask,uv,0.):textureLod(farMask,uv,0.);
  float g=m.g+m.a/255.;
  if(2.*g*g>mix(depth.x,depth.y,t)*1.025+.0005) discard;
  outColor=vec4(ink,1.);
}`;
