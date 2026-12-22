import { sunglassShader } from './sunglass-lens.mjs';

const zero = [0,0,0,0];
// Reduced motion and zoom keep the glasses on a single stable view.
export function eyePasses(lens) {
  if (!lens?.firstPerson || lens.daylight || lens.blueprint || lens.readingDisplay) return null;
  return (!lens.still && lens.cones) || (lens.shades ? [zero] : null);
}

// The projected stream and resident meshes use the same off-axis transform.
// xy still refer to the cyclopean camera for UVs, lighting and portal tests.
export const eyeVertexGL = `
uniform vec4 cone;
vec2 projectEye(vec2 p, float invZ) {
  return p + scale*(vec2(cone.x*(cone.y-invZ),0.)-cone.zw);
}`;
export const eyeVertexWGSL = `
fn projectEye(p:vec2f, invZ:f32) -> vec2f {
  return p + layer.scale*(vec2f(layer.cone.x*(layer.cone.y-invZ),0.)-layer.cone.zw);
}`;

// Both eyes have already drawn the scene, with independent visibility.
// Match image points in the undistorted field, before the focus, water,
// motion and grain passes. All coordinates here are in the head's axes.
export function fusionParams(lens, crop, cones) {
  return [
    ...cones[0], ...(cones[1] || zero),
    lens.sx*lens.wide, lens.sy*lens.wide, crop || 1, 0,
    ...(crop && lens.detailCenter || [0,0]), 0, 0,
    ...(lens.shades?.tint || zero), ...(lens.shades?.fit || zero), ...(lens.shades?.wash || zero),
  ];
}

export function fusionShader(wgsl) {
  const f = wgsl ? 'let' : 'float', v = wgsl ? 'let' : 'vec2', rgba = wgsl ? 'let' : 'vec4';
  const v2 = wgsl ? 'vec2f' : 'vec2', v3 = wgsl ? 'vec3f' : 'vec3', v4 = wgsl ? 'vec4f' : 'vec4';
  const mut = type => wgsl ? 'var' : type;
  const tint = wgsl ? 'pair.shadeTint' : 'shadeTint';
  const sample = (name,uv) => wgsl ? `textureSampleLevel(${name},linear,${uv},0.)` : `texture(${name},${uv})`;
  const mask = (name,uv) => wgsl ? `textureSampleLevel(${name},nearest,${uv},0.)` : `texture(${name},${uv})`;
  const header = wgsl ? `
struct Pair { left:vec4f, right:vec4f, field:vec4f, crop:vec4f, shadeTint:vec4f, shadeFit:vec4f, shadeWash:vec4f }
@group(0) @binding(0) var<uniform> pair:Pair;
@group(0) @binding(1) var leftColor:texture_2d<f32>;
@group(0) @binding(2) var rightColor:texture_2d<f32>;
@group(0) @binding(3) var leftMask:texture_2d<f32>;
@group(0) @binding(4) var rightMask:texture_2d<f32>;
@group(0) @binding(5) var linear:sampler;
@group(0) @binding(6) var nearest:sampler;
@group(0) @binding(7) var shadeFace:texture_2d<f32>;
${sunglassShader(true)}
struct Corner { @builtin(position) pos:vec4f, @location(0) at:vec2f }
@vertex fn vertex(@builtin(vertex_index) i:u32) -> Corner {
  let at=vec2f(f32((i << 1u) & 2u), f32(i & 2u))*2.-1.;
  return Corner(vec4f(at,0.,1.),at);
}
struct Fused { @location(0) color:vec4f, @location(1) mask:vec4f }
fn depth(m:vec4f) -> f32 { let g=m.g+m.a/255.; return g*g; }
@fragment fn fragment(corner:Corner) -> Fused {
  let at=corner.at;
  let left=pair.left; let right=pair.right; let field=pair.field; let crop=pair.crop;
  let axis=vec2f(.5,-.5);` : `#version 300 es
precision highp float;
uniform highp sampler2D leftColor, rightColor, leftMask, rightMask;
uniform vec4 left, right, field, crop, shadeTint, shadeFit, shadeWash;
uniform highp sampler2D shadeFace;
${sunglassShader(false)}
in vec2 at;
layout(location=0) out vec4 color;
layout(location=1) out vec4 mask;
float depth(vec4 m) { float g=m.g+m.a/255.; return g*g; }
void main() {
  vec2 axis=vec2(.5);`;
  return header + `
  ${v} uv=at*axis+.5;
  ${v} ray=(at*field.z+crop.xy)/field.xy;
  ${v} scale=axis*field.xy/field.z;
  ${f} periphery=smoothstep(.12,.92,length(ray));
  // The paired masks reach all the way to the 5 cm near plane. Restore
  // the ordinary lens's 50 cm limit only after matching close surfaces.
  ${f} range=${wgsl ? 'select(2.,20.,left.x!=0.)' : 'left.x==0. ? 2. : 20.'};
  ${f} a=range*depth(${mask('leftMask','uv')});
  ${f} b=range*depth(${mask('rightMask','uv')});
  // Reproject to a common point on the nearer surface. Leave a little
  // separation on a close hand, with more room for drift at the temples.
  ${mut('float')} d=max(a,b);
  ${f} parallax=left.x*(left.y-d);
  ${f} keep=periphery*min(.56,.018/max(.0001,abs(parallax)))*smoothstep(.14,.95,abs(d-left.y));
  ${v} shift=${v2}(parallax*(1.-keep),0.);
  ${f} follow=1.-.91*periphery;
  ${mut(v2)} l=uv+(shift-left.zw*follow)*scale;
  ${mut(v2)} r=uv-(shift+right.zw*follow)*scale;
  ${mut(v3)} frameL=${v3}(0.);
  ${mut(v3)} frameR=${v3}(0.);
  if (${tint}.a>0.) {
    frameL=sunglassFrame(ray,-1.,left);
    frameR=sunglassFrame(ray, 1.,right);
    l+=ray*scale*refraction(frameL);
    r+=ray*scale*refraction(frameR);
  }
  ${mut(v4)} ml=${mask('leftMask','l')};
  ${mut(v4)} mr=${mask('rightMask','r')};
  // A foreground edge can cross one centre ray but miss both matched
  // rays. In that case try the background plane, then trust the eye
  // which can actually see the point. This avoids doubled silhouettes.
  ${f} tolerance=max(.06,.14*d);
  if (abs(a-b)>tolerance && max(depth(ml),depth(mr))*range<d-tolerance) {
    d=min(a,b);
    ${v} retry=${v2}(left.x*(left.y-d)*(1.-keep)-shift.x,0.)*scale;
    l+=retry;
    r-=retry;
    ml=${mask('leftMask','l')};
    mr=${mask('rightMask','r')};
  }
  // Each temple belongs to the eye on that side. Choose one intact
  // material and depth record. Interpolating flags invents false screens.
  ${f} missL=abs(range*depth(ml)-d);
  ${f} missR=abs(range*depth(mr)-d);
  ${f} confidence=smoothstep(.07,.35,abs(missL-missR)/max(.4,d));
  ${f} balance=mix(smoothstep(-1.25,1.25,ray.x),step(missR,missL),confidence);
  ${f} edgeL=max(abs(l.x-.5),abs(l.y-.5));
  ${f} edgeR=max(abs(r.x-.5),abs(r.y-.5));
  ${f} weight=clamp(balance+step(.5,edgeL)-step(.5,edgeR),0.,1.);
  ${mut(v4)} cl=${sample('leftColor','l')};
  ${mut(v4)} cr=${sample('rightColor','r')};
  if (${tint}.a>0.) {
    cl=${v4}(throughGlass(cl.rgb,frameL,-1.),cl.a);
    cr=${v4}(throughGlass(cr.rgb,frameR, 1.),cr.a);
  }
  ${rgba} image=mix(cl,cr,weight);
  ${mut(v4)} surface=${wgsl ? 'select(ml,mr,weight>.5)' : 'weight>.5 ? mr : ml'};
  if (left.x!=0.) {
    ${f} nv=min(1.,sqrt(10.*depth(surface)));
    surface.g=floor(nv*255.)/255.;
    surface.a=(nv-surface.g)*255.;
  }
  if (${tint}.a>0.) {
    // Nearby acetate should not carry the sky's atmospheric haze.
    ${f} cover=mix(rimCover(frameL.z),rimCover(frameR.z),weight)*${wgsl?'pair.':''}shadeFit.w;
    surface.g=max(surface.g,.88*cover);
  }
  ${wgsl ? 'return Fused(image,surface);' : 'color=image; mask=surface;'}
}`;
}
