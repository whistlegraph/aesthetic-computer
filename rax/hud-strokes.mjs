// World annotations use the HUD grid. Each visible chord contributes one
// instance. Its mask coordinates and inverse depth keep it behind scenery.
import { bend, NEAR } from './planet.mjs';

// How a debugging line's ink goes with its distance: [how far toward white, how bright], from a metre and a half to forty.
export const depthInk = far => { const near=Math.min(1,1.5/Math.max(far,1.5)), t=Math.min(1,Math.max(0,(far-1.5)/38.5)); return [.45*near*near, 1-.58*Math.sqrt(t)]; };

// wasm/strokes.c reads a 21-double camera and seven doubles per chord,
// then writes the same 16 floats per visible line as project() below.
const MAX_CHORDS = 65536;
export async function wasmStrokes(bytes) {
  const { instance } = await WebAssembly.instantiate(bytes);
  const { memory, strokes, __heap_base } = instance.exports;
  const base = Number(__heap_base), input = base + 21 * 8;
  let previous, params, buffer, output;
  return (target, lines, camera, width, height) => {
    const n = lines.length;
    if (!n || n > MAX_CHORDS || camera.planet) return false;
    // wireKept replaces its entire list when any fixed geometry changes.
    if (previous !== lines) {
      output = input + n * 7 * 8;
      const pages = Math.ceil((output + n * 16 * 4 - memory.buffer.byteLength) / 65536);
      if (pages > 0) memory.grow(pages);
      params = new Float64Array(memory.buffer, base, 21);
      const src = new Float64Array(memory.buffer, input, n * 7);
      for (let i = 0, at = 0; i < n; i++) {
        const row = lines[i];
        src[at++] = row[0]; src[at++] = row[1]; src[at++] = row[2];
        src[at++] = row[3]; src[at++] = row[4]; src[at++] = row[5];
        src[at++] = row[6] >>> 0;
      }
      buffer = new Float32Array(memory.buffer, output, n * 16);
      previous = lines;
    }
    const { eye, right, up, forward } = camera;
    params[0] = eye.x; params[1] = eye.y; params[2] = eye.z;
    params.set(right, 3); params.set(up, 6); params.set(forward, 9);
    params[12] = camera.sx; params[13] = camera.sy; params[14] = camera.stretch;
    params[15] = camera.lens || 0; params[16] = camera.shiftX || 0; params[17] = camera.shiftY || 0;
    params[18] = width; params[19] = height; params[20] = NEAR;
    const count = strokes(base, input, n, output);
    const at = target.count * 16, end = at + count * 16;
    if (end > target.data.length) {
      const larger = new Float32Array(Math.max(end, 2 * target.data.length));
      larger.set(target.data.subarray(0, at));
      target.data = larger;
    }
    target.data.set(buffer.subarray(0, count * 16), at);
    target.count += count;
    return true;
  };
}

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

  // The debug overlay is optional. Fetch its accelerator once on demand
  // and keep drawing the same frame in JS during startup or on failure.
  async loadFixedProjector() {
    this.fixedProjector = null;
    if (typeof WebAssembly === 'undefined' || typeof fetch !== 'function' || import.meta.url.startsWith('file:')) return;
    try {
      const response = await fetch(new URL('./wasm/strokes.wasm', import.meta.url));
      if (response.ok) this.fixedProjector = await wasmStrokes(await response.arrayBuffer());
    } catch {
      // An older server, offline client or CSP can leave only the JS path.
    }
  }

  projectFixed(lines, camera, width, height) {
    if (lines.length >= 1024 && lines.length <= MAX_CHORDS && !camera.planet) {
      if (this.fixedProjector === undefined) void this.loadFixedProjector();
      try {
        if (this.fixedProjector?.(this, lines, camera, width, height)) return;
      } catch {
        this.fixedProjector = null;
      }
    }
    this.project(lines, camera, width, height);
  }

  project(lines, camera, width, height, radius = 0) {
    const {eye, right, up, forward} = camera;
    const planet=camera.planet, ground=camera.ground, eyeUp=eye.y-ground;
    const lens=camera.lens || 0, camSx=camera.sx, camSy=camera.sy, stretch=camera.stretch;
    const ox=camera.shiftX || 0, oy=camera.shiftY || 0, halfW=width/2, halfH=height/2;
    const r0=right[0], r1=right[1], r2=right[2], u0=up[0], u1=up[1], u2=up[2], f0=forward[0], f1=forward[1], f2=forward[2];
    const view = (out,x,y,z) => {
      let dx=x-eye.x, dy=y-eye.y, dz=z-eye.z;
      if (planet) [dx,dy,dz]=bend(dx,y-ground,dz,planet,eyeUp);
      out[0]=dx*r0+dy*r1+dz*r2;
      out[1]=dx*u0+dy*u1+dz*u2;
      out[2]=dx*f0+dy*f1+dz*f2;
    };
    // One end on the screen. (`squeeze` is the lens, inlined: it runs for
    // every end of every chord, thousands a frame.) An end in front of the
    // near plane is the same point however its line is read, so a chord that
    // starts where the last one stopped takes that end as it was projected.
    const projectEnd = (out,a,b) => {
      let x=a[0], y=a[1], z=a[2];
      if (z<NEAR) {
        const t=(NEAR-z)/(b[2]-z);
        x+=(b[0]-x)*t; y+=(b[1]-y)*t; z=NEAR;
      }
      const px=x/z, py=y/z, k=lens ? 1+(2/(1+Math.sqrt(1+px*px+py*py))-1)*lens : 1, sx=px*camSx, sy=py*camSy;
      out[0]=Math.floor((1+sx*k+ox)*halfW); out[1]=Math.floor((1-sy*k-oy)*halfH);
      out[2]=sx*stretch+ox; out[3]=sy*stretch+oy; out[4]=1/z;
    };
    let a=[0,0,0], b=[0,0,0], lastX,lastY,lastZ;
    let p=[0,0,0,0,0], q=[0,0,0,0,0], kept=false; // (kept: q is the last chord's far end, whole)
    let data=this.data, at=this.count*16;
    for (const [x,y,z,X,Y,Z,ink] of lines) {
      const joined = x===lastX && y===lastY && z===lastZ;
      if (joined) { const swap=a; a=b; b=swap; }
      else view(a,x,y,z);
      view(b,X,Y,Z);
      lastX=X; lastY=Y; lastZ=Z;
      const reuse = joined && kept;
      kept=false;
      if (a[2]<NEAR && b[2]<NEAR) continue;
      if (reuse) { const swap=p; p=q; q=swap; } // (the far end of the last chord is this one's near end)
      else projectEnd(p,a,b);
      projectEnd(q,b,a);
      kept = b[2]>=NEAR;
      if (Math.max(p[0],q[0]) < -radius || Math.min(p[0],q[0]) >= width+radius ||
          Math.max(p[1],q[1]) < -radius || Math.min(p[1],q[1]) >= height+radius) continue;
      if (at===data.length) {
        const larger=new Float32Array(2*data.length);
        larger.set(data); this.data=data=larger;
      }
      // 🌗 A line's ink by how far off it is (2026-12-05, @jeffrey: "hitboxes / bounding boxes can have zdepth coloring … they dont need to be fully flat"): lifted toward white close to, let down to under half far off, so a box's near edges stand before its far ones and a far box behind a near one.
      const far=(Math.max(a[2],NEAR)+Math.max(b[2],NEAR))/2;
      const nearness=Math.min(1,1.5/Math.max(far,1.5)), span=Math.min(1,Math.max(0,(far-1.5)/38.5));
      // Keep the speed colours distinct across the whole landing arc.
      const lift=.45*nearness*nearness, dim=1-(radius ? .14 : .58)*Math.sqrt(span);
      data[at]=p[0]; data[at+1]=p[1]; data[at+2]=q[0]; data[at+3]=q[1];
      data[at+4]=p[2]; data[at+5]=p[3]; data[at+6]=q[2]; data[at+7]=q[3];
      data[at+8]=p[4]; data[at+9]=q[4]; data[at+10]=width; data[at+11]=height;
      data[at+12]=((ink>>16&255)/255+(1-(ink>>16&255)/255)*lift)*dim;
      data[at+13]=((ink>>8&255)/255+(1-(ink>>8&255)/255)*lift)*dim;
      data[at+14]=((ink&255)/255+(1-(ink&255)/255)*lift)*dim;
      data[at+15]=radius;
      at+=16;
    }
    this.count=at/16;
  }
}

// Single-cell lines sample along the longer axis. A positive radius selects
// round caps in HUD pixels, with the same inverse-depth test along the stroke.
export const strokeWGSL = `
struct Stroke { @builtin(position) position:vec4f, @location(0) pixel:vec2f,
  @location(1) ends:vec4f, @location(2) maskEnds:vec4f, @location(3) depth:vec2f, @location(4) ink:vec4f }
@vertex fn strokeVertex(@builtin(vertex_index) i:u32,@location(0) ends:vec4f,
  @location(1) masks:vec4f,@location(2) info:vec4f,@location(3) color:vec4f)->Stroke {
  let d=ends.zw-ends.xy; let axis=select(vec2f(1.,0.),d/max(length(d),.001),length(d)>.1);
  let head=f32(i/2u); let side=f32(i%2u)*2.-1.;
  let pad=1.5+color.w;
  let p=mix(ends.xy,ends.zw,head)+.5+(head*2.-1.)*axis*pad+side*vec2f(-axis.y,axis.x)*pad;
  var out:Stroke; out.position=vec4f((p/info.zw*2.-1.)*vec2f(1.,-1.),0.,1.);
  out.pixel=p; out.ends=ends; out.maskEnds=masks; out.depth=info.xy; out.ink=color; return out;
}
@fragment fn strokeFragment(in:Stroke)->@location(0) vec4f {
  let d=in.ends.zw-in.ends.xy; let cell=floor(in.pixel);
  let delta=cell-in.ends.xy; let major=abs(d.x)>=abs(d.y);
  var t=select(delta.y,delta.x,major)/select(1.,select(d.y,d.x,major),any(d!=vec2f(0.)));
  if (in.ink.w>0.) {
    t=clamp(dot(delta,d)/max(1.,dot(d,d)),0.,1.);
    if (length(delta-t*d)>in.ink.w) {discard;}
  } else if (t<0. || t>1. || any(cell!=floor(in.ends.xy+t*d+.5))) {discard;}
  let ndc=mix(in.maskEnds.xy,in.maskEnds.zw,t);
  let inner=(ndc-u.detailCenter)/max(.0001,u.fovea);
  let within=u.fovea>0. && max(abs(inner.x),abs(inner.y))<.985;
  let uv=select(ndc,inner,within)*vec2f(.5,-.5)+.5;
  let m=maskAt(uv,within,shadowPoint); let g=m.g+m.a/255.;
  if (2.*g*g>mix(in.depth.x,in.depth.y,t)*1.025+.0005) {discard;}
  return vec4f(in.ink.rgb,1.);
}`;

export const strokeVertexGL = `#version 300 es
precision highp float;
layout(location=0) in vec4 ends; layout(location=1) in vec4 masks;
layout(location=2) in vec4 info; layout(location=3) in vec4 color;
out vec2 pixel; flat out vec4 lineEnds,maskEnds; flat out vec2 depth; flat out vec4 ink;
void main(){
  vec2 d=ends.zw-ends.xy, axis=length(d)>.1?normalize(d):vec2(1.,0.);
  float head=float(gl_VertexID/2),side=float(gl_VertexID%2)*2.-1.;
  float pad=1.5+color.w;
  pixel=mix(ends.xy,ends.zw,head)+.5+(head*2.-1.)*axis*pad+side*vec2(-axis.y,axis.x)*pad;
  gl_Position=vec4((pixel/info.zw*2.-1.)*vec2(1.,-1.),0.,1.);
  lineEnds=ends;maskEnds=masks;depth=info.xy;ink=color;
}`;
export const strokeFragmentGL = `#version 300 es
precision highp float;
in vec2 pixel; flat in vec4 lineEnds,maskEnds; flat in vec2 depth; flat in vec4 ink;
uniform sampler2D farMask,middleMask; uniform float fovea; uniform vec2 detailCenter;
out vec4 outColor;
void main(){
  vec2 cell=floor(pixel), d=lineEnds.zw-lineEnds.xy, delta=cell-lineEnds.xy;
  float t=all(equal(d,vec2(0.)))?0.:(abs(d.x)>=abs(d.y)?delta.x/d.x:delta.y/d.y);
  if(ink.w>0.) {
    t=clamp(dot(delta,d)/max(1.,dot(d,d)),0.,1.);
    if(length(delta-t*d)>ink.w) discard;
  } else if(t<0. || t>1. || any(notEqual(cell,floor(lineEnds.xy+t*d+.5)))) discard;
  vec2 ndc=mix(maskEnds.xy,maskEnds.zw,t),inner=(ndc-detailCenter)/max(.0001,fovea);
  bool inside=fovea>0. && max(abs(inner.x),abs(inner.y))<.985;
  vec2 uv=(inside?inner:ndc)*.5+.5;
  vec4 m=inside?textureLod(middleMask,uv,0.):textureLod(farMask,uv,0.);
  float g=m.g+m.a/255.;
  if(2.*g*g>mix(depth.x,depth.y,t)*1.025+.0005) discard;
  outColor=vec4(ink.rgb,1.);
}`;
