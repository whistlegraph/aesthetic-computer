// An instance is a bounded raycast volume (a glow) or a perspective-correct
// flat surface (a triangle or a parallelogram). Both share a draw so the
// artwork can be composited at its chart depth.
import { SPLAT_FLOATS } from "./gpu-frame.mjs";
const stride = SPLAT_FLOATS*4;
// A surface is one flat colour: uni's solids are lit a face at a time on the CPU.
// A compatibility-mode device takes only `flat, either`; older core ones may not know the word.
const wgsl = flat => `
struct U { resolution: vec2f, pad: vec2f }
@group(0) @binding(0) var<uniform> u: U;
struct Out {
  @builtin(position) pos: vec4f, @location(0) ray: vec3f,
  @location(1) @interpolate(${flat}) origin: vec3f, @location(2) @interpolate(${flat}) ink: vec4f, @location(3) uv: vec2f, @location(4) @interpolate(${flat}) kind: f32
}
@vertex fn vs(@builtin(vertex_index) i: u32, @location(0) center: vec3f,
              @location(1) radii: vec3f, @location(2) lens: vec2f, @location(3) ink: vec4f, @location(4) surfaceV: vec4f) -> Out {
  let corner = vec2f(f32(i & 1u), f32(i >> 1u))*2.0-1.0;
  var o: Out;
  o.kind=surfaceV.w; o.ink=ink; o.uv=(corner+1.0)*0.5;
  if (surfaceV.w>0.0) {
    var offset=corner;
    if(surfaceV.w==2.0) {
      if(i==3u) { offset=vec2f(-1,1); o.uv=vec2f(0,1); }
      offset+=vec2f(1.0/3.0);
    }
    let point=center+radii*offset.x+surfaceV.xyz*offset.y;
    o.pos=vec4f(point.x*lens.x*2.0/u.resolution.x,point.y*lens.x*2.0/u.resolution.y+(1.0-2.0*lens.y/u.resolution.y)*point.z,0.0,point.z);
    o.origin=vec3f(0); o.ray=vec3f(0); return o;
  }
  let slope = center.xy/max(center.z,.0001);
  let mid = vec2f(u.resolution.x*.5,lens.y);
  let extent = lens.x*(radii.xy+abs(slope)*radii.z)/max(center.z-radii.z,.0001);
  let pixel = clamp(mid + slope*vec2f(lens.x,-lens.x) + corner*extent,vec2f(0),u.resolution);
  o.pos = vec4f(pixel/u.resolution*vec2f(2,-2)+vec2f(-1,1),0,1);
  o.origin = center/radii;
  o.ray = vec3f((pixel-mid)*vec2f(1,-1)/lens.x,1)/radii;
  o.ink = ink;
  return o;
}
@fragment fn fs(i: Out) -> @location(0) vec4f {
  if(i.kind>0.0) { return vec4f(i.ink.rgb*i.ink.a,i.ink.a); }
  let dir = normalize(i.ray);
  let off = cross(i.origin,dir);
  let d2 = dot(off,off);
  let chord = sqrt(max(0.0,1.0-d2));
  let reach = dot(i.origin,dir);
  let path = clamp(reach+chord,0.0,2.0*chord)*.5;
  let light = exp2(-3.75*d2);
  let a = i.ink.a*path*light;
  return vec4f(i.ink.rgb*a,a);
}`;

const glVertex = `#version 300 es
precision highp float;
layout(location=0) in vec3 center;
layout(location=1) in vec3 radii;
layout(location=2) in vec2 lens;
layout(location=3) in vec4 ink; layout(location=4) in vec4 surfaceV;
uniform vec2 resolution;
out vec3 ray; flat out vec3 origin; flat out vec4 tint; out vec2 uv; flat out float kind;
void main() {
  vec2 corner = vec2(gl_VertexID & 1,gl_VertexID >> 1)*2.-1.;
  kind=surfaceV.w; tint=ink; uv=(corner+1.)*.5;
  if(kind>0.) {
    vec2 offset=corner;
    if(kind==2.) {
      if(gl_VertexID==3){ offset=vec2(-1,1); uv=vec2(0,1); }
      offset+=vec2(1./3.);
    }
    vec3 point=center+radii*offset.x+surfaceV.xyz*offset.y;
    gl_Position=vec4(point.x*lens.x*2./resolution.x,point.y*lens.x*2./resolution.y+(1.-2.*lens.y/resolution.y)*point.z,-point.z,point.z);
    ray=vec3(0); origin=vec3(0); return;
  }
  vec2 slope=center.xy/max(center.z,.0001), mid=vec2(resolution.x*.5,lens.y);
  vec2 extent=lens.x*(radii.xy+abs(slope)*radii.z)/max(center.z-radii.z,.0001);
  vec2 pixel=clamp(mid+slope*vec2(lens.x,-lens.x)+corner*extent,vec2(0),resolution);
  gl_Position=vec4(pixel/resolution*vec2(2,-2)+vec2(-1,1),-1,1);
  origin=center/radii; ray=vec3((pixel-mid)*vec2(1,-1)/lens.x,1)/radii; tint=ink;
}`;
const glFragment = `#version 300 es
precision highp float;
in vec3 ray; flat in vec3 origin; flat in vec4 tint; in vec2 uv; flat in float kind; out vec4 color;
void main() {
  if(kind>0.) { color=vec4(tint.rgb*tint.a,tint.a); return; }
  vec3 dir=normalize(ray), off=cross(origin,dir);
  float d2=dot(off,off), chord=sqrt(max(0.,1.-d2));
  float path=clamp(dot(origin,dir)+chord,0.,2.*chord)*.5;
  float a=tint.a*path*exp2(-3.75*d2);
  color=vec4(tint.rgb*a,a);
}`;

const offsets=[0,12,24,32,48], sizes=[3,3,2,4,4];
export function splatsWebGPU(device,format,blend,uniform,compat=false) {
  const module=device.createShaderModule({label:"Ellipsoid splats",code:wgsl(compat?"flat, either":"flat")});
  const pipeline=device.createRenderPipeline({label:"Ellipsoid splats",layout:"auto",
    vertex:{module,entryPoint:"vs",buffers:[{arrayStride:stride,stepMode:"instance",
      attributes:sizes.map((n,i)=>({shaderLocation:i,offset:offsets[i],format:"float32x"+n}))}]},
    fragment:{module,entryPoint:"fs",targets:[{format,blend}]},primitive:{topology:"triangle-strip"},
    depthStencil:{format:"depth24plus",depthWriteEnabled:false,depthCompare:"less-equal"}});
  const bind=device.createBindGroup({layout:pipeline.getBindGroupLayout(0),entries:[{binding:0,resource:{buffer:uniform}}]});
  let buffer, capacity=0;
  return {
    upload(frame,batches) {
      const first=batches[0].offset, last=batches.at(-1), floats=last.offset+last.instances*SPLAT_FLOATS-first;
      if (capacity<floats*4) {
        buffer?.destroy(); capacity=Math.max(65536,2**Math.ceil(Math.log2(floats*4)));
        buffer=device.createBuffer({size:capacity,usage:GPUBufferUsage.VERTEX|GPUBufferUsage.COPY_DST});
      }
      device.queue.writeBuffer(buffer,0,frame.buffer,frame.byteOffset+first*4,floats*4);
      for (const batch of batches) batch.byteOffset=(batch.offset-first)*4;
    },
    draw(pass,batch) {
      pass.setPipeline(pipeline); pass.setBindGroup(0,bind);
      pass.setVertexBuffer(0,buffer,batch.byteOffset,batch.instances*stride);
      pass.draw(4,batch.instances);
    },
    destroy() { buffer?.destroy(); }
  };
}

export function splatsWebGL(gl,program) {
  const shader=program(glVertex,glFragment), resolution=gl.getUniformLocation(shader,"resolution");
  const vao=gl.createVertexArray(), buffer=gl.createBuffer();
  gl.bindVertexArray(vao); gl.bindBuffer(gl.ARRAY_BUFFER,buffer);
  for (let i=0;i<sizes.length;i++) { gl.enableVertexAttribArray(i); gl.vertexAttribDivisor(i,1); }
  let capacity=0;
  return {
    upload(frame,batches) {
      const first=batches[0].offset, last=batches.at(-1), floats=last.offset+last.instances*SPLAT_FLOATS-first;
      gl.bindBuffer(gl.ARRAY_BUFFER,buffer);
      if (capacity<floats*4) { capacity=Math.max(65536,2**Math.ceil(Math.log2(floats*4))); gl.bufferData(gl.ARRAY_BUFFER,capacity,gl.DYNAMIC_DRAW); }
      gl.bufferSubData(gl.ARRAY_BUFFER,0,frame,first,floats);
      for (const batch of batches) batch.byteOffset=(batch.offset-first)*4;
    },
    draw(canvas,batch) {
      gl.useProgram(shader); gl.uniform2f(resolution,canvas.width,canvas.height);
      gl.depthMask(false); gl.bindVertexArray(vao); gl.bindBuffer(gl.ARRAY_BUFFER,buffer);
      for (let i=0;i<sizes.length;i++) gl.vertexAttribPointer(i,sizes[i],gl.FLOAT,false,stride,batch.byteOffset+offsets[i]);
      gl.drawArraysInstanced(gl.TRIANGLE_STRIP,0,4,batch.instances);
    }
  };
}
