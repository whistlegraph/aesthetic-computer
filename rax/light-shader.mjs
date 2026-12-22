// Add only light to the flat world colour. The mask is read-only so
// shadows, HUD occlusion, glass, focus and the second eye keep their depth.
export const lightVertexGL=`#version 300 es
precision highp float;
layout(location=0) in vec4 bounds;
layout(location=1) in vec4 start;
layout(location=2) in vec4 end;
layout(location=3) in vec4 ink;
uniform vec4 camera, cone;
uniform vec3 detail;
out vec2 tangentRay;
flat out vec4 a, b, tint;
void main() {
  vec2 corner=vec2(gl_VertexID & 1,gl_VertexID >> 1);
  tangentRay=mix(bounds.xy,bounds.zw,corner);
  gl_Position=vec4((tangentRay*camera.xy+camera.zw-detail.xy)*detail.z,0.,1.);
  tangentRay+=cone.zw-vec2(cone.x*cone.y,0.);
  a=start; a.x-=cone.x;
  b=end; b.x-=cone.x;
  tint=ink;
}`;

const vertexWGSL=`
// Same prefix as the world's Layer uniform.
struct Camera { zoom:f32, metal:f32, scale:vec2f, up:vec3f, shiftX:f32, lamp:vec3f, shiftY:f32, sky:vec4f, center:vec2f, pad:vec2f, cone:vec4f }
@group(0) @binding(0) var<uniform> camera: Camera;
@group(0) @binding(1) var worldMask: texture_2d<f32>;
struct Light {
  @builtin(position) point:vec4f,
  @location(0) tangentRay:vec2f,
  @location(1) @interpolate(flat) a:vec4f,
  @location(2) @interpolate(flat) b:vec4f,
  @location(3) @interpolate(flat) tint:vec4f,
}
@vertex fn vertex(@builtin(vertex_index) i:u32, @location(0) bounds:vec4f, @location(1) a:vec4f,
                  @location(2) b:vec4f, @location(3) tint:vec4f) -> Light {
  let corner=vec2f(f32(i & 1u),f32(i >> 1u));
  let p=mix(bounds.xy,bounds.zw,corner);
  let uv=p*camera.scale+vec2f(camera.shiftX,camera.shiftY);
  let offset=vec4f(camera.cone.x,0.,0.,0.);
  let ray=p+camera.cone.zw-vec2f(camera.cone.x*camera.cone.y,0.);
  return Light(vec4f((uv-camera.center)*camera.zoom,0.,1.),ray,a-offset,b-offset,tint);
}`;

// The radial cross-section of three box blurs has a closed form. Use
// nested widths for a narrow luminous core and a broad phosphor halo.
// No scene copies or full-screen neighbourhood reads.
function shader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec3', xy=wgsl?'let':'vec2';
  const box=wgsl?'fn glow(d:f32) -> f32':'float glow(float d)';
  const header=wgsl? vertexWGSL : `#version 300 es
precision highp float;
uniform highp sampler2D worldMask;
uniform vec4 cone;
in vec2 tangentRay;
flat in vec4 a,b,tint;
out vec4 color;`;
  const main=wgsl?`@fragment fn fragment(light:Light) -> @location(0) vec4f {
    let mask=textureLoad(worldMask,vec2i(light.point.xy),0);
    let a=light.a; let b=light.b; let tint=light.tint;
    let tangentRay=light.tangentRay;`:`void main() {
    vec4 mask=texelFetch(worldMask,ivec2(gl_FragCoord.xy),0);`;
  const body=`
  ${box} {
    ${f} x=3.*d;
    ${f} wide=max(0.,3.-x);
    ${f} core=max(0.,1.-x);
    return (wide*wide-3.*core*core)/6.;
  }
  ${main}
    if (mask.r>.5) { discard; }
    ${v} ray=normalize(vec3f(tangentRay,1.));
    ${v} axis=b.xyz-a.xyz;
    ${v} across=axis-ray*dot(axis,ray);
    ${f} t=clamp(-dot(a.xyz,across)/max(dot(across,across),1e-8),0.,1.);
    ${v} center=mix(a.xyz,b.xyz,t);
    ${f} radius=mix(a.w,b.w,t);
    ${f} along=dot(center,ray);
    ${v} delta=center-along*ray;
    ${f} d2=dot(delta,delta)/(radius*radius);

    // Intersect the ray with the volume, then integrate only as far as
    // the nearest surface. A rider can pass between a bulb and the eye.
    ${f} g=mask.g+mask.a/255.;
    ${f} range=${wgsl?'select(2.,20.,camera.cone.x!=0.)':'cone.x==0. ? 2. : 20.'};
    ${f} surface=1./max(range*g*g*ray.z,1e-6);
    if (tint.w>3.5 && tint.w<4.5) {
      // Point lights colour the actual surface, including behind the
      // source and when the camera is inside the light's radius.
      ${v} offset=ray*surface-center;
      ${f} q=dot(offset,offset)/(radius*radius);
      ${f} falloff=max(0.,1.-q);
      ${wgsl?'return':'color='} vec4f(tint.rgb*(falloff*falloff/(1.+12.*q)),0.);
      ${wgsl?'':'return;'}
    }
    if (d2>=1. || along<=0.) { discard; }
    if (tint.w>4.5) {
      // Integrate a spherical density (1-r²) up to the nearest surface.
      // Overlapping hot cores add smoothly without sorting the slices.
      ${f} chord=sqrt(1.-d2);
      ${f} cut=clamp((surface-along)/radius,-chord,chord);
      ${f} mass=(chord+cut)*(chord+cut)*(2.*chord-cut)/3.;
      ${wgsl?'return':'color='} vec4f(tint.rgb*mass,0.);
      ${wgsl?'':'return;'}
    }
    ${f} depthRadius=radius*mix(.12,1.,step(.5,tint.w)*step(tint.w,1.5));
    ${f} halfChord=max(.0001,depthRadius*sqrt(1.-d2));
    ${f} through=clamp(.5+.5*(surface-along)/halfChord,0.,1.);
    if (through<=0.) { discard; }
    ${f} d=sqrt(d2);
    ${wgsl?'var':'float'} energy=0.;
    if (tint.w<.5) {
      // At a bend the two half kernels meet instead of doubling the light.
      ${f} edge=min(t,1.-t)*length(axis)/radius;
      energy=(.48+.52*smoothstep(0.,.46,edge))*(glow(d)+.74*glow(d*2.7));
    } else if (tint.w<1.5) {
      energy=(.19+.72*glow(d*1.35)+.18*glow(d*3.))*sqrt(1.-d2)*(1.-.73*t);
    } else if (tint.w<2.5) {
      // The thin cross is fixed in the lens, not painted onto the object.
      ${xy} q=abs(center.xy-center.z*tangentRay)/radius;
      energy=.38*glow(d)+2.*glow(d*5.)+glow(q.y*36.)*glow(q.x)+.75*glow(q.x*47.)*glow(q.y*2.);
    } else {
      energy=glow(d)+glow(d*2.5);
    }
    ${wgsl?'return':'color='} vec4f(tint.rgb*(energy*through),0.);
  }`;
  return header+(wgsl ? body : body.replaceAll('vec4f','vec4').replaceAll('vec3f','vec3'));
}

export const lightFragmentGL=shader(false);
export const lightWGSL=shader(true);

// As on the ball, give this material its own repeat of the UV plane.
// The software lens reads the same lacquer texture without the reflections.
export const PAD_UV=-71.5;
export function padShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec3';
  const header=wgsl
    ? 'fn lacquerPad(ink:vec3f, uv:vec2f, normal:vec3f, eye:vec3f, lamp:vec3f, pixelSize:f32) -> vec3f'
    : 'vec3 lacquerPad(vec3 ink, vec2 uv, vec3 normal, vec3 eye, vec3 lamp, float pixelSize)';
  const body=` {
    ${wgsl?'let':'vec2'} p=2.*(uv-vec2f(${PAD_UV}));
    ${f} radius=length(p);
    ${v} n=normal/max(length(normal),1e-10);
    ${v} view=normalize(eye);
    ${v} ray=reflect(view,n);
    ${f} edge=1.-min(1.,abs(dot(n,view)));
    // Circular microgrooves fade before they alias at the far end of the spiral.
    ${f} fine=1.-smoothstep(.002,.01,pixelSize);
    ${f} ring=.5+.5*cos(308.*radius);
    ${f} stripe=abs(dot(p,vec2f(.43,.90))+.33*ray.x-.24*ray.y-.16);
    ${f} strip=(1.-smoothstep(.01,.16,stripe))+.75*(1.-smoothstep(.0,.025,abs(stripe-.21)));
    ${f} lampDot=max(0.,dot(ray,lamp));
    ${f} pearl=pow(lampDot,68.)+.32*pow(lampDot,12.);
    ${v} film=.54+.46*cos(vec3f(1.3,3.7,5.4)+vec3f(5.*radius+3.*ray.y-1.5*ray.x));
    ${f} sheen=.04+.06*ring*fine+.13*edge+.095*strip;
    return min(vec3f(1.),ink+film*sheen+vec3f(.60,.86,1.)*(.16*strip+.26*edge*edge)
      +vec3f(1.,.84,.73)*(.68*pearl));
  }`;
  return header+(wgsl?body:body.replaceAll('vec3f','vec3').replaceAll('vec2f','vec2'));
}
