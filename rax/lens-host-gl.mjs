import { returnShader, seaVertexShader, seaWireShader } from './sea-return.mjs';
import { GooPass, gooVertexGL, gooFragmentGL } from './goo.mjs';
import { lensScales } from './screen-lod.mjs';
import { rocketWaveShader } from './rocket-wave.mjs';
import { gradeShader } from './lens-grade.mjs';
import { eyePasses, fusionShader, fusionParams, eyeVertexGL } from './eye-fusion.mjs';
import { binocularShader } from './binocular.mjs';
import { blueprintInk, outlineShader } from './outline.mjs';
import { strokeVertexGL, strokeFragmentGL } from './hud-strokes.mjs';
// 🔭 The lens host again, for a card with no WebGPU (Xbox Edge, older phones).
// The same two passes as lens-host.mjs, in WebGL 2, from the same triangle
// stream: the world drawn flat and wide into a picture (with the screens'
// mask beside it, textures from one array, the sun's shadows counted in the
// stencil), then one triangle through the lens to the screen, then the HUD.
// Whatever lens-host.mjs learns to do, this learns too: view.mjs asks the
// same things of both and does not know which it has.
//
// What differs from the WebGPU one, and why the picture does not:
//   • a picture drawn into has its first row at the bottom here, so the lens
//     looks it up with y the other way (the pictures laid on shapes are sent
//     row for row as they are there, and need nothing);
//   • one blend serves both of a pass's pictures, so the mask is written
//     with a whole alpha and comes out as it is written;
//   • a pixel's place on the screen counts up from the bottom, and is turned
//     over for the grain and the lines, which are counted from the top.
import { DECK_MIRROR_LAYER, flagstoneLightShader, ballRubberShader } from './platform-material.mjs';
import { stoneShader, noStones, STONE_VECTORS } from './glow-stones.mjs';
import { bowlLightShader, unlit } from './bowl-light.mjs';
import { blackoutShader, darkOff, BEAM_SLOTS } from './blackout-light.mjs';
import { LIGHT_FLOATS } from './light-volume.mjs';
import { lightVertexGL, lightFragmentGL, padShader, PAD_UV } from './light-shader.mjs';
import { flagstoneGroundShader } from './flagstones.mjs';
import { groundScaleShader } from './bowl-surface.mjs';
import { BowlUploads, sprayShader, PAINT_VECTORS, bowlInkShader, glowShader, GLOW_SIZE } from './bowl-texture.mjs';
import { PAINT_SIZE, PAINT_TILE, BOWL_SIZE, BOWL_SPAN } from './bowl-paint.mjs';
import { OskiewarScene3D } from './engine/scene3d.mjs';
import { replayScene, uploadLensGeometry, TEXTURE_SIZE, TEXTURE_LAYERS } from './lens-host.mjs';
import { ResidentGL, RESIDENT_VERTEX_GL } from './resident.mjs';

import { reflectionSize } from './marble-mirror.mjs';
import { BOWL_COURT, marbleNormalShader } from './skate-bowl.mjs';
import { glassShader, FULL } from './glass.mjs';
import { oceanShader, dropletShader } from './bowl-ship.mjs';
import { GLASS_SURFACE, PORTAL_SURFACE, OCEAN_SURFACE, GLOSS_SURFACE, SCALE_SURFACE, FUR_SURFACE, finishShader } from './skin.mjs';
import { lifeShader } from './pool-shader.mjs';
import { furShader } from './fur-shader.mjs';
import { flowerShader } from './flower-shader.mjs';
import { BANK_LAYER } from './bank-reflection.mjs';
import { cloudShader } from './smoke.mjs';
import { LIT } from './lens-host.mjs'; // ☀️
const SHADOW_NEAR = 0.002; // (scene3d-webgpu.mjs: nearer than this is the HUD's, never darkened)

const WORLD_VERTEX = `#version 300 es
layout(location = 0) in vec3 position;
layout(location = 1) in vec3 color;
layout(location = 2) in vec4 tex;
${seaVertexShader(false)}
${eyeVertexGL}
uniform float zoom;
uniform vec2 detailCenter;
out vec3 vColor;
out vec4 vTex;
out vec2 vAt;
out vec3 vEdge;
out float vWave;
void main() {
  vec3 bent = bendSea(position.xy, tex);
  vWave = bent.z;
  gl_Position = vec4((projectEye(bent.xy, tex.z) - detailCenter) * zoom, position.z, 1.);
  if (position.z < -.5) gl_Position = vec4(2., 2., 2., 1.); // the HUD's: not in the world's picture
  vColor = color;
  vTex = tex;
  int corner = gl_VertexID % 3;
  vEdge = vec3(corner == 0, corner == 1, corner == 2);
  vAt = position.xy; // (the place in the whole picture, whichever of the two is being drawn)
}`;
// (The marks in a colour are lens-host.mjs's: red over 1.5 is seen through,
// green over 3.5 is a screen's pixel, blue over 7.5 wears a texture.)
const WORLD_FRAGMENT = `#version 300 es
precision highp float;
// The pigment grain hash needs 32-bit unsigned arithmetic.
precision highp int;
precision highp sampler2DArray;
in vec3 vColor;
in vec4 vTex;
in vec2 vAt;
in vec3 vEdge;
in float vWave;
uniform bool asleep, daylight, blueprint;
uniform float wire; // the wire's width in picture texels: one prompt pixel
uniform vec3 paperCorner;
uniform float seaBend;
uniform vec4 portalHead, portalFoot, portalMap, cone;
uniform int roof;
uniform bool mirrorReady;
uniform vec4 glassCrop; // 🪞 (glass.mjs glassCrop)
uniform sampler2D mirrorPicture;
uniform sampler2D portalPicture;
uniform highp sampler2D bowlPigment;
uniform highp sampler2D glowMap;
uniform float washMix, flakeTime;
uniform vec4 paintFx[${PAINT_VECTORS}];
uniform vec4 stones[${STONE_VECTORS}];
uniform sampler2D deckPigment;
uniform int stone;
uniform highp int flagstone;
uniform vec4 soft;
uniform vec4 deckRows[36];
uniform vec3 zenith;
uniform sampler2DArray pictures;
uniform vec2 scales[${TEXTURE_LAYERS}];
uniform float metal; // ✨ the texture layer that is metal this frame (-1: none), and what it shines by (lens-host.mjs Layer)
uniform vec2 scale, shift;
uniform vec3 up, east, lamp, seaEye;
uniform float midnight, gameLight, goalWave;
uniform vec4 ballLight, blackout[${BEAM_SLOTS}];
uniform vec4 sky;
layout(location = 0) out vec4 outColor;
layout(location = 1) out vec4 outScreen;
// ✨ Metal (lens-host.mjs metallic, line for line: the why is there). 2026-11-29.
// ☀️ A face lit by the sun and the sky as a real one is (lens-host.mjs, sunlit: line for line).
vec3 filmic(vec3 x) { return clamp(x * (2.51 * x + .03) / (x * (2.43 * x + .59) + .14), 0., 1.); }
vec4 sunlit(vec3 c, vec3 place, vec3 dx, vec3 dy, vec3 curve, bool soft) {
  vec3 n = normalize(cross(dx, dy) + vec3(0., 0., 1e-12));
  if (dot(n, place) > 0.) n = -n;
  n = normalize(mix(n, curve, smoothstep(.91, .97, dot(n, curve))));
  vec3 v = -normalize(place), l = normalize(lamp);
  vec3 matter = pow(clamp(c, 0., 1.), vec3(2.2));
  float power = sky.a, high = clamp(dot(l, up), 0., 1.);
  vec3 sun = mix(vec3(1., .62, .38), vec3(1., .96, .90), smoothstep(0., .45, high)) * power * power * 2.3 * smoothstep(-.02, .08, dot(l, up));
  float nl = max(dot(n, l), 0.), nv = max(dot(n, v), .001);
  vec3 h = normalize(l + v);
  float nh = max(dot(n, h), 0.), rough = .62, a2 = rough * rough * rough * rough;
  float spread = nh * nh * (a2 - 1.) + 1., k = (rough + 1.) * (rough + 1.) / 8.;
  float hidden = (nl / (nl * (1. - k) + k)) * (nv / (nv * (1. - k) + k));
  float mirror = .04 + .96 * pow(1. - max(dot(h, v), 0.), 5.);
  float glance = a2 / (3.14159265 * spread * spread) * hidden * mirror / (4. * nl * nv + .0001);
  vec3 direct = soft ? matter * sun * .6 : ((1. - mirror) * matter + vec3(glance) * 3.14159265) * sun * nl;
  vec3 above = max(pow(mix(sky.rgb, zenith, .5), vec3(2.2)) * (.55 + .45 * power), vec3(.20, .22, .27));
  vec3 below = vec3(.16, .15, .14) * (sun * high + above * .5);
  float edge = .04 + .96 * pow(1. - nv, 5.) * (1. - rough);
  vec3 r = reflect(-v, n);
  vec3 around = mix(below, above, smoothstep(-.25, .35, dot(r, up)));
  vec3 ambient = soft ? matter * mix(below, above, .62) : (1. - edge) * matter * mix(below, above, dot(n, up) * .5 + .5) + edge * around;
  vec3 whole = pow(filmic((direct + ambient) * .78), vec3(1. / 2.2)), shaded = pow(filmic(ambient * .78), vec3(1. / 2.2));
  vec3 grey = vec3(.2126, .7152, .0722);
  return vec4(whole, clamp(dot(shaded, grey) / max(dot(whole, grey), .0001), .02, 1.));
}
vec3 metallic(vec3 c, float grain, vec2 at, float near, vec2 slope) {
  vec2 p = (at - shift) / scale;
  vec2 g = slope * scale;
  vec3 face = -normalize(vec3(g, near - dot(p, g)) + vec3(0., 0., 1e-9));
  vec3 n = normalize(face + vec3(.1, .22, 0.) * (grain - .8));
  vec3 v = normalize(vec3(p, 1.));
  vec3 r = reflect(v, n);
  float band = floor(dot(r, up) * 4. + .5) / 4.;
  bool above = band > -.01;
  float power = sky.a;
  float e = above ? mix(1.3, 1., smoothstep(0., .75, band)) : mix(.55, .85, smoothstep(-1., 0., band));
  vec3 mirrored = above ? mix(sky.rgb * .5 + .5 * power, sky.rgb, smoothstep(0., .5, band)) : sky.rgb * mix(.08, .3, smoothstep(-1., 0., band));
  vec3 m = c * e + mirrored * .26;
  float s = max(dot(r, lamp), 0.);
  m += vec3(1., .97, .9) * power * (step(.9, s) * .16 + step(.97, s) * .24 + step(.995, s) * .4);
  float run = fract(dot(reflect(v, face), vec3(1.3, .9, .4)) * 1.5 + (p.x + p.y) * 1.25);
  m += (step(run, .02) * .35 + step(run, .06) * .12) * (.4 + .6 * power);
  m += sky.rgb * .3 * step(.72, 1. - max(dot(-v, face), 0.)); // (a face seen nearly edge on takes the sky)
  return clamp(m, vec3(0.), vec3(1.));
}
${flagstoneLightShader(false)}
${bowlLightShader(false)}
${blackoutShader(false)}
${padShader(false)}
${flagstoneGroundShader(false)}
${groundScaleShader(false)}
${ballRubberShader(false)}
${marbleNormalShader(false)}
${sprayShader(false)}
${finishShader(false)}
${flowerShader(false)}
${lifeShader(false)}
${furShader(false)}
${glassShader(false)}
${cloudShader(false)}
${oceanShader(false)}
${seaWireShader(false)}
${bowlInkShader(false)}
${glowShader(false)}
${stoneShader(false)}
void main() {
  float deposited = 0.;
  vec2 emission = vec2(0.);
  vec4 pane = vec4(0.);
  vec3 wireWidth = vec3(0.);
  if (seaBend > 0.) wireWidth = fwidth(vEdge);
  // A shallow lit lip on broad facets. Subpixel triangles keep their material.
  float bevel = 0.;
  vec3 curve = vec3(0.);
  if (asleep) {
    vec3 dx = dFdx(vEdge);
    vec3 dy = -dFdy(vEdge);
    vec3 width = max(abs(dx) + abs(dy), vec3(.0001));
    vec3 edge = vEdge / width;
    int i = edge.x <= min(edge.y, edge.z) ? 0 : edge.y < edge.z ? 1 : 2;
    float facing = (.45 * dx[i] + .55 * dy[i]) / width[i];
    bevel = facing * (1. - smoothstep(.12, 1.35, edge[i])) * smoothstep(4., 12., 1. / width[i]);
    if (vTex.w < -1.5) { bevel = 0.; } // Smooth material shares its normal across this edge.
  }
  vec3 c = vColor;
  float screen = 0.;
  vec2 slope = vec2(dFdx(vTex.z), dFdy(vTex.z)) / vec2(dFdx(vAt.x), dFdy(vAt.y)); // ✨ (taken outside the branches, as the lens's are)
  float invZ = max(vTex.z, 1e-6);
  vec3 eyePoint = vec3((vAt-shift)/scale,1.)/invZ;
  vec3 stoneDX = dFdx(eyePoint), stoneDY = dFdy(eyePoint);
  vec2 uvDX = dFdx(vTex.xy/invZ), uvDY = dFdy(vTex.xy/invZ);
  if (blueprint) {
    vec3 dx = dFdx(vEdge), dy = dFdy(vEdge);
    vec3 span = inversesqrt(max(dx*dx + dy*dy, vec3(1e-8)));
    vec3 edge = vEdge * span;
    float line = 1. - smoothstep(0., wire, min(edge.x, min(edge.y, edge.z)));
    float weight = smoothstep(2. * wire, 6. * wire, min(span.x, min(span.y, span.z)));
    float fade = .26 + .74 * smoothstep(.002, .09, vTex.z);
    // 🫧 Soft forms under the paper, not a net of wires (lens-host.mjs has the words).
    float turn = length(vec2(dFdx(vTex.z), dFdy(vTex.z))) * wire / max(vTex.z, 1e-6);
    float form = .04 + .26 * (1. - smoothstep(0., .012, turn));
    float ink = fade * (form + .1 * line * weight);
    vec2 ray = vAt / scale;
    float warp = mix(1., 2. / (1. + sqrt(1. + dot(ray,ray))), paperCorner.z);
    if (dot(vAt,paperCorner.xy) * warp < 1.) {
      outColor = vec4(mix(sky.rgb, vec3(${blueprintInk}), ink), 1.);
      outScreen = vec4(0.);
      return;
    }
  }
  if (c.g > 7.5) {
    c.g -= 8.;
    if (c.r >= 0. && c.r <= 1.5 && c.g < 3.5 && portalHead.w > 0.) {
      vec2 ray = vAt * portalMap.xy + portalMap.zw;
      vec2 axis = portalFoot.xy - portalHead.xy;
      float t = clamp(dot(ray-portalHead.xy,axis)/max(dot(axis,axis),1e-9),0.,1.);
      vec4 body = mix(portalHead,portalFoot,t);
      float radius = body.z * (1. + .35 * 4. * t * (1.-t));
      ivec2 cell = ivec2(floor(ray * 180.)) & ivec2(3);
      int rank = ((cell.x ^ cell.y) & 1)*8 + (cell.y & 1)*4 + (((cell.x ^ cell.y) >> 1) & 1)*2 + (cell.y >> 1);
      if (vTex.z > body.w && distance(ray,body.xy) < radius*(.91+.19*(float(rank)+.5)/16.)) discard;
    }
  }
  if (vTex.w == ${PORTAL_SURFACE}.) {
    vec3 farSide = textureLod(portalPicture, vTex.xy, 0.).rgb;
    outColor = vec4(mix(farSide, c, vTex.z), 1.);
    outScreen = vec4(.45,0.,.08,0.);
    return;
  }
  if (c.r < -8.) {
    outColor = cloudPixel(c.r, c.gb, gl_FragCoord.xy);
    if (outColor.a <= 0.) discard;
    float nv = sqrt(clamp(vTex.z * (cone.x==0. ? .5 : .05), 0., 1.)), hi = floor(nv * 255.) / 255.;
    outScreen = vec4(step(.06, outColor.r - outColor.b), hi, 0., (nv - hi) * 255.);
    return;
  }
  bool matchInk = c.b > 15.5;
  if (matchInk) c.b -= 16.;
  float pictureAlpha = 1.;
  bool textured = c.b > 7.5;
  if (textured) c.b -= 8.;
  float ring = 0.; // ✏️ (lens-host.mjs: a blue over 3.5, under the texture's 8, is a shape the lens rings)
  if (c.b > 3.5) { c.b -= 4.; ring = 1.; }
  float kept = 0.; // 🔭 (a blue over 1.5, under the ring's 4: a thing the scan leaves in its own colours)
  if (c.b > 1.5) { c.b -= 2.; kept = 1.; }
  if (c.g > 3.5) { c.g -= 4.; screen = 1.; }
  if (textured) {
    vec2 uv = vTex.xy / max(vTex.z, 1e-6);
    bool bowl=int(vTex.w+.5)==roof && uv.x>2.5;
    bool onStone=int(vTex.w+.5)==stone;
    bool walk=int(vTex.w+.5)==int(stones[0].x);
    int slab=clamp(int(floor(uv.x*.5)),0,8);
    vec2 paintUV=vec2(uv.x-2.*float(slab),uv.y);
    if(onStone){vec4 meters=deckRows[27+slab];uv=(meters.xz*paintUV+meters.yw)*.52;bevel=0.;}
    if(bowl) uv.x-=4.;
    int at = clamp(int(vTex.w + .5), 0, ${TEXTURE_LAYERS - 1});
    if (at == roof) bevel = 0.;
    // (0 … 1 is the picture once, edges included; past it, it repeats.)
    vec2 t = uv;
    if (any(lessThan(uv, vec2(-.001))) || any(greaterThan(uv, vec2(1.001)))) t = fract(uv);
    if (walk) { t = fract(uv*.5); bevel=0.; }
    t = clamp(t, vec2(0.), vec2(1.));
    vec4 texel = textureLod(pictures, vec3(t * scales[at], float(at)), 0.);
    bool ball = uv.x < -62. && uv.x > -65. && uv.y < -62. && uv.y > -65.;
    if (!ball && texel.a < .5) discard;
    if (c.r>1.5 && uv.x>=-96. && uv.x<=-93. && uv.y>=-96. && uv.y<=-93.) {
      // Raxball glass. Fade the individual diode gaps to their average
      // coverage before the pitch falls below one pixel.
      screen=1.; c=texel.rgb; pictureAlpha=.36;
      if (uv.x < -94.5) {
        vec2 pitch=vec2(160.,80.);
        float footprint=max(length(uvDX*pitch),length(uvDY*pitch));
        float led=1.-smoothstep(.31,.51,length(fract(t*pitch)-.5));
        float cover=mix(led,.62,smoothstep(.16,.68,footprint));
        pictureAlpha=.16+cover*(.49+.24*dot(c,vec3(.21,.72,.07)));
        c=min(vec3(1.),c*(1.06+.22*cover));
      }
      // Leave a clear sightline from the rail through the nearest pane.
      pictureAlpha*=1.-.91*smoothstep(.14,.33,invZ);
    } else if (ball) {
      float grain = rubber(uv,uvDX,uvDY,stoneDX,stoneDY,eyePoint,lamp);
      c = min(vec3(1.),c*mix(vec3(.18,.08,.30),texel.rgb,texel.a)*grain);
      bevel = 0.;
    } else {
      c *= daylight && screen < .5 ? (vec3(.70) + .48*texel.rgb - .31*dot(texel.rgb,vec3(.2126,.7152,.0722))) : texel.rgb;
    }
    if (!daylight && all(lessThan(abs(uv-vec2(${PAD_UV})),vec2(.501)))) {
      c=lacquerPad(c,uv,cross(stoneDX,stoneDY),eyePoint,lamp,max(length(uvDX),length(uvDY)));
      bevel=0.;
    }
    if (!daylight && at == flagstone) {
      float hu = textureLod(pictures,vec3(fract(uv+vec2(1./256.,0.))*scales[at],float(at)),0.).a-texel.a;
      float hv = textureLod(pictures,vec3(fract(uv+vec2(0.,1./256.))*scales[at],float(at)),0.).a-texel.a;
      vec2 relief = vec2(hu,hv)*6.4*(1.-smoothstep(.008,.035,max(length(uvDX),length(uvDY))));
      vec2 mapped = flagstoneGround(uv);
      curve = marbleNormal(mapped*groundScale(length(mapped))/15., vec3(0.), up, east);
      c *= flagstoneLight(stoneDX,stoneDY,eyePoint,vec2(dot(relief,uvDX),dot(relief,uvDY)),curve,up,lamp,sky.a,sky.rgb);
      bevel = 0.;
    }
    if (!daylight && at == roof && sky.a > 0.) {
      vec3 ray = normalize(vec3((vAt - shift) / scale, 1.));
      vec2 pos = (vAt - shift) / scale, grad = slope * scale;
      vec3 face = normalize(vec3(grad, vTex.z - dot(pos,grad)) + vec3(0.,0.,1e-9));
      vec2 surface = bowl ? uv * groundScale(length(uv)*15.) : uv;
      vec3 normal = marbleNormal(surface, face, up, east);
      vec3 reflected = reflect(ray, normal);
      float height = clamp(dot(reflected, up), 0., 1.);
      vec3 skyColor = mix(sky.rgb, zenith, smoothstep(.02, .85, height));
      float grazing = 1. - clamp(abs(dot(ray, normal)), 0., 1.);
      float fresnel = .11 + .48 * pow(grazing, 4.);
      float glint = pow(max(dot(reflected, lamp), 0.), 110.);
      vec3 lampColor = mix(vec3(.65,.76,1.), vec3(1.,.89,.67), step(.75,sky.a));
      float radius = length(surface)*15.;
      if (mirrorReady && bowl && radius > ${BOWL_COURT}) {
        vec4 hit=textureLod(pictures,vec3(clamp(surface*(15./28.)+.5,0.,1.),float(${BANK_LAYER})),0.);
        skyColor=mix(skyColor, hit.rgb,hit.a);
        fresnel=mix(fresnel,.54+.28*pow(grazing,3.),hit.a);
      } else if (mirrorReady) {
        vec3 v = reflect(reflected, up);
        vec2 p = v.xy / max(.001,v.z) * scale + shift;
        float coverage = smoothstep(0.,.075,1.-max(abs(p.x),abs(p.y))) * step(.001,v.z);
        vec3 scene = textureLod(mirrorPicture, clamp(p*.5+.5,0.,1.), 0.).rgb;
        skyColor = mix(skyColor,scene,coverage);
        fresnel = mix(fresnel,.54+.28*pow(grazing,3.),coverage);
      }
      c = mix(c, skyColor, fresnel) + lampColor * (.34 * sky.a * glint);
    }
    // ✨ (Not what is seen through or a screen's: their marks are in the colour and would be lost.)
    if (onStone) {
      int i=3*slab; vec3 p=vec3(paintUV,1.);
      float depth=dot(deckRows[i+2].xyz,p);
      vec3 ray=normalize(vec3((vAt-shift)/scale,1.));
      if (!daylight && depth>.05 && deckRows[i].w>.5) {
        vec2 ndc=vec2(dot(deckRows[i].xyz,p),dot(deckRows[i+1].xyz,p))/depth;
        float cover=smoothstep(0.,.08,1.-max(abs(ndc.x),abs(ndc.y)));
        vec2 q=clamp(ndc*.5+.5,vec2(.006),vec2(.994));
        float index=float(slab+${DECK_MIRROR_LAYER}),blur=.004+(1.-texel.g)*.006;
        vec3 scene=(textureLod(pictures,vec3(q+vec2(blur,0.),index),0.).rgb+
          textureLod(pictures,vec3(q-vec2(blur,0.),index),0.).rgb+
          textureLod(pictures,vec3(q+vec2(0.,blur),index),0.).rgb+
          textureLod(pictures,vec3(q-vec2(0.,blur),index),0.).rgb)*.25;
        float grazing=1.-abs(dot(ray,up));
        c=mix(c,scene,cover*(.10+.18*grazing*grazing));
      }
      float sun=pow(max(dot(reflect(ray,up),lamp),0.),24.);
      if (!daylight) c+=mix(vec3(.65,.76,1.),vec3(1.,.89,.67),step(.75,sky.a))*sky.a*sun*(.095+.045*texel.g);
      vec4 paint=textureLod(deckPigment,paintUV,0.);c=mix(c,paint.rgb,paint.a);
    }
    if (bowl || walk || at == flagstone) {
      vec2 mapped = bowl ? uv * 15. : flagstoneGround(uv);
      vec2 ground = mapped * groundScale(length(mapped));
      c = poolPatina(ground,c);
      vec2 coord = clamp(mapped/${BOWL_SPAN}+.5,.5/${BOWL_SIZE}.,1.-.5/${BOWL_SIZE}.) * vec2(1.,.5);
      vec4 paint = textureLod(bowlPigment,coord+vec2(0.,washMix == 1. ? .5 : 0.),0.);
      bool flakes = (int(round(paint.a*255.)) & 1)==1;
      if (washMix > 0. && washMix < 1. && paint.a > 0.) {
        paint = mix(paint,textureLod(bowlPigment,coord+vec2(0.,.5),0.),washMix);
      }
      if (flakes && paint.a > .01) {
        paint = vec4(lacquer(paint.rgb,mapped,eyePoint,cross(stoneDX,stoneDY),lamp,flakeTime),paint.a);
      }
      if (paintFx[0].y > .5 || paintFx[0].z < 1.) {
        paint = bowlInk(ground,dot(eyePoint,up),coord,paint);
        if (paintFx[0].z < 1.) { deposited = smoothstep(0.,.52,paint.a); }
      }
      emission = phosphor(coord,paint,washMix);
      if (walk) {
        pane=glowStone(ground,texel.rgb,1.4*max(length(uvDX),length(uvDY)));
        c=pane.rgb;
      }
      c=mix(c,paint.rgb,paint.a);
      if (walk) pane=vec4(c*(.24+1.24*texel.a),pane.w);
      else if (at==flagstone && stones[0].z>.5) pane=songPane(floor(uv.y/32.+.5),c);
    }
    if (!daylight && at == int(metal) && c.r < 1.5 && screen < .5) c = metallic(c, texel.g, vAt, vTex.z, slope);
  }
  bool worldLit = ${LIT} && !daylight;
  bool flower = flowerSurface(vTex.w) && c.r < 1.5;
  float flowerShade = 1.;
  if (flower) {
    vec4 bloom = flowerFinish(c, cross(stoneDX, stoneDY), eyePoint, lamp, vTex.w,
      vTex.xy/invZ, max(length(uvDX),length(uvDY)), up, sky, worldLit);
    c = bloom.rgb; flowerShade = bloom.a;
  } else if (vTex.w < ${FUR_SURFACE + .5} && c.r < 1.5) {
    // 🧶 A shell of fur: soft, and see-through where the hair thins (fur-shader.mjs).
    vec4 fur = furFinish(c, cross(stoneDX, stoneDY), eyePoint, lamp, vTex.w, vTex.xy/invZ, max(length(uvDX),length(uvDY)),
      fract(52.9829189 * fract(dot(gl_FragCoord.xy, vec2(.06711056, .00583715)))));
    if (fur.a <= 0.) { discard; }
    c = fur.rgb; pictureAlpha = fur.a;
  } else if (vTex.w < ${SCALE_SURFACE + .5} && c.r < 1.5) {
    c = lifeFinish(c, cross(stoneDX, stoneDY), eyePoint, lamp, vTex.w, vTex.xy/invZ, max(length(uvDX),length(uvDY)));
  } else if (vTex.w < ${GLOSS_SURFACE + .5} && c.r < 1.5) { c = objectFinish(c, cross(stoneDX, stoneDY), eyePoint, lamp, vTex.w); }
  // 🪞 The glass (glass.mjs): a mirror, read off the second drawing.
  if (abs(vTex.w - (${GLASS_SURFACE}.)) < .5) c = glassPixel(vTex.xy / invZ, eyePoint, stoneDX, stoneDY, uvDX, uvDY, scale, shift, lamp, sky, glassCrop);
  bool iced = abs(vTex.w - (${OCEAN_SURFACE}.)) < .5 && c.b < -3.5;
  if (abs(vTex.w - (${OCEAN_SURFACE}.)) < .5) { c = oceanPixel(vTex.xy / invZ, c, eyePoint, up, east, lamp, sky, zenith, seaEye, max(length(uvDX),length(uvDY))); }
  if (seaBend > 0.) {
    vec3 wire = seaWire(c, vEdge, wireWidth, vWave);
    if (vTex.w != ${OCEAN_SURFACE}. && c.r < 1.5) c = mix(wire,c,deposited);
  }
  // 🌫️ (How near, in two bytes: the root in the green and what the green could not hold in the fourth, so far off the air has no steps in it: lens-host.mjs.)
  float nv = sqrt(clamp(vTex.z * (cone.x==0. ? .5 : .05), 0., 1.)), hi = floor(nv * 255.) / 255.;
  outScreen = vec4(screen, hi, ring > .5 ? 1. : kept * .4, (nv - hi) * 255.); // 🌫️ (and beside it how near the surface is: lens-host.mjs)
  if (matchInk) outScreen.b = ring > .5 ? .82 : .64;
  outColor = vec4(c, pictureAlpha);
  if (c.r > 1.5) { float k = floor(c.r * .5 + .25); outColor = vec4(c.r - 2. * k, c.gb, k < 1.5 ? .42 : (k - 1.) / 8.); } // 🌫️ (a red of 4 and up says how much: lens-host.mjs)
  if (screen < .5 && outColor.a >= .99)
    outColor.rgb += bevel * (vec3(.12, .20, .23) + .14 * outColor.rgb);
  // ☀️ (lens-host.mjs: the face, lit; how much of it is not the sun's goes beside the screens' mark, under a half.)
  if (blackout[0].x > .5 && screen < .5) {
    outColor.rgb = pumpLight(outColor.rgb,eyePoint,cross(stoneDX,stoneDY),east,up,seaEye,blackout[0]);
    outScreen.r = .44;
  } else if (iced && screen < .5) { outScreen.r = .27;
  } else if (worldLit && screen < .5 && outColor.a >= .99 && invZ > .0008 && abs(vTex.w - (${GLASS_SURFACE}.)) > .5 && abs(vTex.w - (${OCEAN_SURFACE}.)) > .5) {
    if (flower) outScreen.r = flowerShade * .45;
    else {
      float worn = floor(vTex.w + .5);
      vec4 s = sunlit(outColor.rgb, eyePoint, stoneDX, stoneDY, curve, vTex.w < -1.5 || (textured && (worn == soft.x || worn == soft.y || worn == soft.z || worn == soft.w)));
      outColor.rgb = s.rgb; outScreen.r = s.a * .45;
    }
  }
  if (matchInk && ring > .5) {
    float hit = smoothstep(1.48,1.98,ballLight.w);
    outColor.rgb = mix(outColor.rgb*1.22+vec3(.03,.14,.115),vec3(.96,1.,.94),.87*hit);
  } else if (screen < .5 && (midnight > 0. || gameLight > 0.)) {
    vec3 p = seaEye + vec3(dot(eyePoint,east),dot(eyePoint,up),dot(eyePoint,cross(up,east)));
    float night = flower && worldLit ? .20*midnight : midnight;
    outColor.rgb = courtLight(outColor.rgb,p,textured && int(vTex.w+.5)==flagstone,night,gameLight,goalWave,ballLight);
  }
  if (pane.w > 0.) {
    outColor.rgb = mix(outColor.rgb,pane.rgb,pane.w);
    outScreen.r = mix(outScreen.r,.45,pane.w);
  } else if (stones[0].y > .5 && screen < .5 && outColor.a >= .99 && invZ > .0008) {
    vec3 p = seaEye + vec3(dot(eyePoint,east),dot(eyePoint,up),dot(eyePoint,cross(up,east)));
    vec3 light = underLight(p,cross(stoneDX,stoneDY),eyePoint,up);
    outColor.rgb += light*(1.-.68*outColor.rgb);
  }
  if (emission.x + emission.y > 0.) {
    outColor.rgb = afterglow(outColor.rgb,emission);
    outScreen.r = mix(outScreen.r,.45,emission.x);
  }
}`;
// 🌑 The shade: where the stencil's count is not zero, the picture's fourth number is put out.
const MARK_VERTEX = `#version 300 es
layout(location = 0) in vec3 position;
void main() { gl_Position = vec4(position, 1.); }`;
const MARK_FRAGMENT = `#version 300 es
precision highp float;
layout(location = 0) out vec4 outColor;
void main() { outColor = vec4(0.); }`;
const HUD_VERTEX = `#version 300 es
layout(location = 0) in vec3 position;
layout(location = 1) in vec3 color;
out vec3 vColor;
void main() {
  gl_Position = vec4(position.xy, position.z + 1., 1.);
  if (position.z >= -.5) gl_Position = vec4(2., 2., 2., 1.); // the world's: already on the screen
  vColor = color;
}`;
const HUD_FRAGMENT = `#version 300 es
precision highp float;
in vec3 vColor;
out vec4 outColor;
void main() { float mark=floor(vColor.r*.5+.25);
  float alpha=mark>=2.?(mark-1.)/8.:mark==1.?.58:1.;
  outColor=vec4(vColor.r-2.*mark,vColor.g>3.5?vColor.g-4.:vColor.g,vColor.b,alpha); }`;
const LENS_VERTEX = `#version 300 es
out vec2 at;
void main() {
  vec2 corner = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2)) * 2. - 1.;
  gl_Position = vec4(corner, 0., 1.);
  at = corner; // the screen, -1 to 1, y up
}`;
// (lens-host.mjs LENS, line for line; the names there are the names here.)
const LENS_FRAGMENT = `#version 300 es
precision highp float;
in vec2 at;
uniform vec2 detailCenter;
uniform float sx, sy, wide, lens, fovea, foveated, idle, dither, time, glaze, height, focus, dof, mist, scan, squint, filmGrain;
uniform float water;
uniform sampler2D undertow;
uniform vec4 crossing;
uniform vec2 spray, pulse;
uniform highp sampler2D filmMap;
uniform vec4 shadeFit;
${dropletShader(false)}
uniform vec4 poolEye, poolR, poolU, poolF, poolBounds;
uniform float bokeh; // 🎥 a film lens's own circle, in frame heights per dioptre (lens-host.mjs filmBlur)
uniform vec2 blur;
uniform float qualityLevel;
uniform bool daylight, darkOutline, blueprint, firstPerson;
uniform float flight; // 🌀 the warp, 0 to 1
uniform vec2 lost; // 📉 no word from the server: how far gone, and whether it may move
uniform vec4 screenBounds, glassBounds;
uniform vec3 radio;
uniform vec4 radioSource, radioProject;
uniform vec4 bang, warble[4], rocketWaves[2], skin, eyes;
uniform vec2 warbleBass;
uniform float hudPixel;
uniform float pivot, reach, unit, chroma; // 🎥 the body's distance (0: the eye's own), the smear's most in pixels; 🌈 one of the screen's pixels, and the lens's colour split (lens-host.mjs)
uniform vec3 slide; // 🎥 the eye's travel this frame: right, up, ahead
uniform float reading;
uniform vec4 ring; // ✏️ the line round a ringed shape: its colour, and how much of it (0: none)
uniform vec3 shade, haze;
uniform sampler2D picture;     // the whole picture, read as the screen wants it (smooth when it is drawn finer)
uniform sampler2D middle;      // its middle, larger
uniform sampler2D pictureLit;  // the same two, read one texel at a time for the shadows' mark
uniform sampler2D middleLit;
uniform sampler2D farMask;     // 📺 where the screens are
uniform sampler2D middleMask;
uniform sampler2D farAir, middleAir;
out vec4 outColor;
vec2 turned(vec2 p) { return vec2(p.x, 1. - p.y); } // a picture's first row is its bottom one here
float litAt(bool within, vec2 p) { return within ? textureLod(middleLit, turned(p), 0.).a : textureLod(pictureLit, turned(p), 0.).a; }
// 🌑 A shadow's edge eased over two picture texels, as on the card (lit in lens-host.mjs).
float lit(bool within, vec2 p) {
  float here = litAt(within, p);
  if (qualityLevel >= 2.) return here;
  vec2 px = 1. / vec2(within ? textureSize(middleLit, 0) : textureSize(pictureLit, 0));
  return (2. * here + litAt(within, p + px) + litAt(within, p - px) + litAt(within, p + vec2(px.x, -px.y)) + litAt(within, p + vec2(-px.x, px.y))) / 6.;
}
vec3 look(vec2 p, bool within) { return within ? textureLod(middle, turned(p), 0.).rgb : textureLod(picture, turned(p), 0.).rgb; }
float hudRing(vec2 ndc) {
  vec2 inner=(ndc-detailCenter)/max(.0001,fovea);
  bool within=fovea>0. && max(abs(inner.x),abs(inner.y))<.985;
  vec2 uv=(within?inner:ndc)*.5+.5;
  ivec2 size=within?textureSize(middleMask,0):textureSize(farMask,0);
  ivec2 cell=clamp(ivec2(uv*vec2(size)),ivec2(0),size-1);
  return within?texelFetch(middleMask,cell,0).b:texelFetch(farMask,cell,0).b;
}
vec4 maskAt(vec2 p, bool within) { return within ? textureLod(middleMask, turned(p), 0.) : textureLod(farMask, turned(p), 0.); }
float ringed(vec2 p, bool within) { return maskAt(p, within).b; }
float masked(vec2 p, bool within) { return maskAt(p, within).r; }
// ☀️ (lens-host.mjs: what a shadow leaves of a pixel; a lit face keeps the share that is not the sun's.)
vec3 shadeAt(vec2 p, bool within) {
  float kept = masked(p, within);
  return kept > .004 && kept < .5 ? vec3(clamp(kept / .45, 0., 1.)) : shade;
}
// 🌫️ The smear, the focus and the air (lens-host.mjs nearness, air and soft, line for line: the why is there). 2026-11-29.
float inverseZ(vec4 m) { float g = m.g + m.a / 255.; return 2. * g * g; }
float nearness(vec2 p, bool within) { return inverseZ(maskAt(p, within)); }
${gradeShader(false)}
${binocularShader(false)}
${rocketWaveShader(false)}
${outlineShader(false)}
${returnShader(false)}
float air(vec2 p, bool within) {
  vec4 m = within ? textureLod(middleAir, turned(p), 0.) : textureLod(farAir, turned(p), 0.);
  float g = m.g + m.a / 255.;
  float distanceToEye = .5 / max(g * g, .00001);
  return (1. - exp2(-max(distanceToEye - 25., 0.) / 160.)) * step(masked(p, within), .5) * mist;
}
// 🎥 A film lens (lens-host.mjs circle and filmBlur): the thin lens's own circle, and a gather as wide as the widest circle that reaches a pixel.
const float BOKEH_MOST = .07;
float circle(float d, float frame) { return min(BOKEH_MOST, abs(d - focus) * bokeh) * frame; }
vec2 inMiddle(vec2 at, bool within, out bool inside) {
  inside = within && all(greaterThanEqual(at, vec2(.001))) && all(lessThanEqual(at, vec2(.999)));
  return within && !inside ? .5 + (at - .5) * fovea + .5 * vec2(detailCenter.x, -detailCenter.y) : at;
}
vec3 filmBlur(vec2 p, vec2 px, bool within, float depth) {
  float frame = 1. / (px.y * (within ? fovea : 1.));
  float own = circle(depth, frame);
  float spin = fract(sin(dot(floor(p / px), vec2(12.9898, 78.233))) * 43758.5453) * 6.2831853;
  float reach = own;
  for (int i = 0; i < 12; i++) {
    float a = float(i) * .5235988 + spin, r = BOKEH_MOST * frame * (i % 2 == 1 ? .7 : .33);
    bool inside;
    vec2 probe = inMiddle(p + vec2(cos(a), sin(a)) * r * px, within, inside);
    float there = nearness(probe, inside);
    if (there > depth * 1.03 + .0001 && circle(there, frame) >= r * .9) reach = max(reach, circle(there, frame));
  }
  vec3 c0 = look(p, within);
  if (reach < .6) return c0;
  vec3 back = c0, front = vec3(0.);
  float nb = 1., nf = 0.;
  int taps = clamp(int(.07 * reach * reach) + 6, 8, qualityLevel >= 1. ? 48 : 128);
  for (int i = 0; i < taps; i++) {
    float t = (float(i) + .5) / float(taps), r = sqrt(t) * reach, a = float(i) * 2.399963 + spin;
    bool inside;
    vec2 at = inMiddle(p + vec2(cos(a), sin(a)) * r * px, within, inside);
    float there = nearness(at, inside);
    vec3 colour = look(at, inside);
    if (there > depth * 1.03 + .0001) { float w = clamp(circle(there, frame) - r + 1., 0., 1.); front += colour * w; nf += w; }
    else { float w = clamp(own - r + 1., 0., 1.); back += colour * w; nb += w; }
  }
  return mix(back / nb, front / max(nf, 1e-4), clamp(nf / float(taps), 0., 1.));
}
vec3 soft(vec2 p, vec2 px, bool within, float rim, vec2 glide, float glasses) {
  // Tighten the blend between enlarged world texels. The cubic stays
  // between its neighbors and uses the original single color sample.
  // Keep depth, the shutter and the HUD on their original coordinates.
  vec2 size = vec2(within ? textureSize(middle, 0) : textureSize(picture, 0));
  vec2 phase = fract(p * size - .5);
  vec2 weight = clamp((1. - px * size) * 1.6, 0., 1.);
  vec2 offset = (smoothstep(vec2(0.), vec2(1.), phase) - phase) * weight / size;
  if (reading > .5 && within) return look(p, true);
  vec3 c = look(p + offset, within);
  float n = 1.;
  vec4 surface = maskAt(p, within);
  float depth = inverseZ(surface);
  // 🎥 The turn and the travel, each thing by its own distance; the body and the hands carried (2026-12-03: lens-host.mjs soft).
  float carried = 1. - smoothstep(1., 1.6, depth);
  float held = pivot > 0. ? smoothstep(.1, .4, abs(1. - depth * pivot)) : 1.;
  vec2 turn = (blur + glide * depth) * carried * held * (within ? 1. / max(fovea, .0001) : 1.);
  float stroke = length(turn / max(px, vec2(.00001)));
  if (stroke > reach) turn *= reach / stroke;
  // The play lens measures blur in output pixels. Shorten its radius
  // on small grids, where a few pixels can cover an entire face.
  float rows = size.y / (within ? max(fovea, .0001) : (fovea > 0. ? .5 : 1.));
  float blurScale = mix(.55, 1., smoothstep(320., 720., rows));
  float gaze = max(sightline(rim), glasses*(.98-.42*smoothstep(.10,.50,abs(depth-focus))));
  float shutter = blurScale * (1. - .965*gaze);
  turn *= shutter;
  float travel = min(stroke, reach) * shutter;
  float off = max(0., abs(depth - focus) - .1 / max(1., dof));
  float fog = air(p, within) * step(1e-6, depth);
  if (bokeh > 0.) return mix(filmBlur(p, px, within, depth), haze, fog * mix(.85, .3, min(1., dof)));
  float blurred = fog * 1.5;
  float sharpness = off * 5. + smoothstep(.62, 1.3, rim) * 3.2 + foveated*1.75*smoothstep(.40,1.,rim);
  float coc = blurScale * min(5. + 3. * max(0., dof - 1.), (sharpness + blurred) * dof);
  float share = blurred / max(sharpness + blurred, 1e-4);
  bool eye = firstPerson && surface.r < .5;
  // Luminance-only unsharp mask inside the focus band. Roll off near hard
  // outlines and while the shutter is smearing the image.
  float acuity = min(1., dof) * (1. - smoothstep(.05, .40, coc)) * (1. - smoothstep(0., 2., travel));
  if (!eye && gaze < .001 && qualityLevel < 2. && acuity > .01 && fog < .3 && depth > .000001 && surface.r < .5) {
    vec2 tap = 1. / size;
    vec3 low = .25 * (look(p + vec2(tap.x, 0.), within) + look(p - vec2(tap.x, 0.), within)
      + look(p + vec2(0., tap.y), within) + look(p - vec2(0., tap.y), within));
    float high = dot(c / n - low, vec3(.2126, .7152, .0722));
    float gain = .68 * acuity * (1. - smoothstep(.09, .24, abs(high)));
    c += vec3(clamp(high, -.055, .055) * gain) * n;
  }
  float aperture = coc * (1. - smoothstep(.5, 4., travel));
  bool fine = travel <= .35 && aperture <= .4;
  if (eye) aperture = eyeAperture(aperture, travel, carried, rim, blurScale, depth);
  aperture *= 1. - .97*gaze;
  if (within && gaze > .001 && surface.r < .5 && qualityLevel < 2. && travel <= .35 && aperture <= .4) {
    c = resolveCore(p,px,size,c,gaze);
  }
  if (travel > .35 || aperture > .4) {
    int budget = eye ? 6 : (travel > .35 ? 8 : 12);
    int taps = fine ? 4 : max(4, budget - 2 * int(qualityLevel));
    for (int i = 0; i < taps; i++) {
      float t = (float(i) + .5) / float(taps);
      vec2 sampleAt = p + turn * t;
      if (aperture > .4) {
        if (eye) {
          sampleAt += lensTap(i, taps == 6) * aperture * px;
        } else {
          float a = float(i) * 2.399963;
          sampleAt += vec2(cos(a), sin(a)) * sqrt(t) * aperture * px;
        }
      }
      // Continue a trail across the high-resolution inset into the wide picture.
      bool useMiddle = within && all(greaterThanEqual(sampleAt, vec2(.001))) && all(lessThanEqual(sampleAt, vec2(.999)));
      if (within && !useMiddle) {
        sampleAt = .5 + (sampleAt - .5) * fovea + .5 * vec2(detailCenter.x, -detailCenter.y);
      }
      float w = travel > .35 ? 1. - .65 * t : 1.;
      if (share > 0. && aperture > .4) { w *= max(1. - share, air(sampleAt, useMiddle)); }
      if (pivot > 0. && travel > .35 && qualityLevel < 2.) {
        float there = nearness(sampleAt, useMiddle);
        if (there > depth * 1.15 && abs(1. - there * pivot) < .4) w *= .1;
      }
      c += look(sampleAt, useMiddle) * w;
      n += w;
    }
  }
  // 🌫️ (Far off the land goes into the air: in play a third of the way, as the focus wants; looking on, where there is no focus, most of the way, so a block two hundred metres off is a pale shape on the horizon and not a black hole in the sky. 2026-11-30, @jeffrey.)
  vec3 room = mix(c / n, haze, fog * mix(.85, .3, dof));
  if (eye && surface.b < .15 && depth > .0001) return roomAir(room, depth, haze, fog);
  return room;
}
float hash(vec2 p) {
  vec3 v = fract(vec3(p.xyx) * .1031);
  v += dot(v, v.yzx + 33.33);
  return fract((v.x + v.y) * v.z);
}
// Each angular lane holds a pin at a fixed transverse distance from the eye.
// Project its leading and trailing depth separately: the pin stretches as it passes.
vec3 hyperspace(vec2 ray, float clock, float strength) {
  float pixel = .0038;
  vec2 p = (floor(ray / pixel) + .5) * pixel;
  float radius = length(p);
  float angle = atan(p.y, p.x) / 6.2831853;
  float core = exp(-7. * radius);
  vec3 field = vec3(.013, .012, .048) + vec3(.14, .106, .22) * core;
  for (int i = 0; i < 6; i++) {
    float layer = float(i);
    float lanes = 103. + 12. * layer;
    float lane = fract(angle + .1381 * layer) * lanes;
    vec2 seed = vec2(floor(lane), layer + 1.);
    float h = hash(seed);
    float offset = hash(seed + vec2(37., 17.));
    float span = .036 + .64 * h * h;
    float z = 1. - 1.12 * fract(clock * .64 + offset);
    float head = span / max(z, .001);
    float tail = span / max(z + .035 + .047 * strength, .001);
    float width = .0015 + .0011 / (.23 + z);
    float side = abs(fract(lane) - (.16 + .68 * fract(h * 123.7))) * (6.2831853 / lanes) * radius;
    float coverage = 1. - smoothstep(width * .45, width + .001, side);
    float streak = smoothstep(tail - width, tail + width, radius) * (1. - smoothstep(head, head + width, radius));
    float tip = smoothstep(tail, head + width, radius);
    float warm = step(.82, fract(offset * 53.1));
    vec3 ink = mix(vec3(.28, .67, 1.), vec3(1., .47, .29), warm);
    vec3 light = mix(ink * .32, mix(ink, vec3(1., .97, .93), .80 * tip), tip);
    field += light * coverage * streak * smoothstep(0., .12, 1. - z) * (.38 + .75 * (1. - z));
  }
  return field;
}
vec3 glazed(vec2 p, vec2 px, bool within, vec2 pos, vec3 here) {
  float band = floor(pos.y / 3.);
  float slip = (hash(vec2(floor(time * 30.), band)) - .5) * .35 * px.x;
  vec2 a = p + vec2(slip, 0.);
  vec2 reach = vec2(.8 * px.x, 0.);
  vec3 smear = (2. * look(a, within) + look(a - reach, within) + look(a + reach, within)) * .25;
  vec2 bleed = vec2(.7 * px.x, 0.);
  vec3 c = mix(smear, vec3(look(a - bleed, within).r, smear.g, look(a + bleed, within).b), .65);
  c = mix(vec3(dot(c, vec3(.299, .587, .114))), c, 1.25);
  c = mix(c, c * c * (3. - 2. * c), .45);
  c *= 1. - .07 * step(.5, fract(pos.y / 3.));
  c += (hash(pos + fract(time * 7.) * 289.) - .5) * .05;
  return clamp(c, vec3(0.), vec3(1.));
}
vec3 spill(vec2 p, vec2 px, bool within) {
  vec3 sum = vec3(0.);
  for (int i = 0; i < 8; i++) {
    float angle = float(i) * .785398 + .3;
    vec2 d = vec2(cos(angle), sin(angle)) * px * (i % 2 == 1 ? 6. : 3.);
    float screen = step(.5, masked(p + d, within)); // (lens-host.mjs: under a half it is a lit face's own number)
    if (screen > 0.) { sum += look(p + d, within) * screen; }
  }
  return sum / 8.;
}
const int bayer[16] = int[16](0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5);
void main() {
  vec2 pos = vec2(gl_FragCoord.x, height - gl_FragCoord.y); // counted from the top, as the lines and the grain are
  // Where this pixel is, as a tangent off the middle of the lensed picture.
  // Invert the lens once per virtual pixel, even on a retina display.
  vec2 screen = at;
  if (blueprint) {
    vec2 grid = vec2(textureSize(picture, 0));
    screen = (floor((at + 1.) * .5 * grid) + .5) * 2. / grid - 1.;
  }
  vec2 q = screen / vec2(sx, sy);
  float r = length(q);
  // How far out the flat picture has the same thing: t, where r = t k(t).
  float t = r;
  if (lens > 0. && r > 0.) {
    int steps = blueprint && lens <= .85 ? 3 : 6;
    for (int n = 0; n < steps; n++) {
      float s = sqrt(1. + t * t);
      float k = 1. + (2. / (1. + s) - 1.) * lens;
      float dk = (-2. * t) / (s * (1. + s) * (1. + s)) * lens;
      t = t - (t * k - r) / (k + t * dk);
    }
  }
  vec2 straight = r > 0. ? q * (t / r) : q; // (the flat picture's place)
  // The texture's picture is the screen's flat one, at wide times the scale.
  vec2 ndc = straight * vec2(sx, sy) * wide;
  if (blueprint) {
    outColor = vec4(look(.5 + ndc*vec2(.5,-.5),false), 1.);
    return;
  }
  float glasses = shadeFit.w*(1.-smoothstep(.56,1.14,t));
  vec4 drops = vec4(0.);
  vec4 film = vec4(0.);
  if (spray.y > 0.) {
    vec2 aspect = vec2(sy/sx, 1.);
    film = textureLod(filmMap,at*vec2(.5,-.5)+vec2(.5),0.);
    drops = wetGlass(at,spray.xy,film.r);
    ndc += drops.xy * wide / aspect;
  }
  if (water > 0. && crossing.z == 0.) {
    ndc += water * vec2(.014 * sin(ndc.y * 13. + time * 2.1) + .005 * sin(ndc.x * 9. - time), .009 * cos(ndc.x * 11. + time * 1.9));
  }
  float poolMix = 0.;
  float poolGlint = 0.;
  if (poolEye.w > 0.) {
    vec3 ray = poolF.xyz + straight.x*poolR.xyz + straight.y*poolU.xyz;
    float hit = -poolEye.y / (abs(ray.y) > .00001 ? ray.y : .00001);
    vec2 atPlane = poolEye.xz + ray.xz*hit;
    if (hit > .02 && atPlane.x > poolBounds.x && atPlane.x < poolBounds.y && atPlane.y > poolBounds.z && atPlane.y < poolBounds.w) {
      vec2 sampleAt = clamp(ndc*vec2(.5,-.5)+.5,vec2(0.),vec2(1.));
      float depth = 1. / max(.001, nearness(sampleAt,false));
      if (depth > hit) {
        vec2 wave = vec2(sin(atPlane.x*3.4 + atPlane.y*1.3 + poolR.w*2.2), cos(atPlane.y*4.3-atPlane.x*1.7-poolR.w*1.7));
        float strength = min(1.,(depth-hit)*.8);
        vec2 bend = wave * (.022 / (1.+.08*hit)) * strength;
        vec2 nearby = clamp(sampleAt + bend*vec2(.5,-.5),vec2(0.),vec2(1.));
        if (1./max(.001,nearness(nearby,false)) > hit) { ndc += bend; }
        poolMix = (poolEye.y >= 0. ? .16 + .78*(1.-exp(-.15*(depth-hit))) : .12);
        vec3 normal = normalize(vec3(wave.x*.15,1.,wave.y*.12));
        vec3 light = normalize(vec3(-.38,.48,.78));
        float highlight = max(0.,dot(reflect(normalize(ray),normal),light));
        poolGlint = .42*pow(highlight,24.) + .17*pow(1.-abs(dot(normal,normalize(ray))),3.);
      }
    }
  }
  vec2 farAt = clamp(vec2(ndc.x * .5 + .5, .5 - ndc.y * .5), vec2(0.), vec2(1.));
  vec4 far = textureLod(picture, turned(farAt), 0.);
  // 👁️ Near the middle the sharp texture has it (a texel in from its edge, so none of its border is read).
  vec2 inner = (ndc - detailCenter) / max(fovea, .0001);
  vec2 sharpAt = clamp(vec2(inner.x * .5 + .5, .5 - inner.y * .5), vec2(0.), vec2(1.));
  vec4 sharp = textureLod(middle, turned(sharpAt), 0.);
  bool within = fovea > 0. && max(abs(inner.x), abs(inner.y)) < .985;
  vec2 farWidth = fwidth(farAt);
  float detail = 1.;
  // 👁️ (lens-host.mjs: the sharp middle let into the wide picture over its outer fifth.)
  if (fovea > 0. && reading < .5 && foveated < .5) detail = 1. - smoothstep(.8, .97, max(abs(inner.x), abs(inner.y)));
  if (within && foveated > .5) {
    detail = cropWeight(inner);
    within = detail > 0.;
  }
  if (reading > .5) {
    vec2 edge = min(ndc - glassBounds.xy, glassBounds.zw - ndc) / max(2. * farWidth, vec2(.000001));
    detail = smoothstep(0., 3., min(edge.x, edge.y)) * step(.5, masked(sharpAt, true));
    within = within && detail > 0.;
  }
  vec2 radioBend = vec2(0.);
  float radioStrength = 0.;
  float storm = clamp(radio.x * .8 + radio.y, 0., 1.);
  if (radioSource.w > 0.) {
    vec2 here = within ? sharpAt : farAt;
    float near = nearness(here, within);
    if (near > .00001 && masked(here, within) < .5) {
      vec2 ray = straight - radioProject.xy;
      vec3 surface = vec3(ray, 1.) / near;
      vec3 delta = surface - radioSource.xyz;
      float dist = length(delta);
      if (dist < radioSource.w && dist > .001) {
        float fade = 1. - smoothstep(0., radioSource.w, dist);
        if (radio.z > 0.) fade *= smoothstep(radio.z, radio.z + .5, dist);
        float phase = dist * 5.8 - radioProject.w * 6.;
        float travel = fade * (.115 * storm * (.85 * sin(phase) + .15 * radio.y * sin(phase * 2.)) + .078 * radioProject.z * cos(phase * .72));
        vec3 moved = surface + delta * (travel / dist);
        vec2 uv = (moved.xy / max(.1, moved.z) - ray) * vec2(sx, -sy) * .5 * wide;
        vec2 probe = here + uv / (within ? max(fovea,.0001) : 1.);
        float other = nearness(probe, within);
        if (other > .00001 && abs(1./other - surface.z) < max(.35, surface.z * .12) && masked(probe, within) < .5) {
          radioBend = uv / max(farWidth, vec2(.000001));
          radioStrength = fade * storm;
        }
      }
    }
  }
  vec2 bend = radioBend;
  float crest = 0.;
  if (rocketWaves[0].w > 0.) {
    vec2 here = within ? sharpAt : farAt;
    float invZ = nearness(here, within);
    if (invZ > .0001 && masked(here, within) < .5) {
      vec3 ray = vec3(straight - radioProject.xy, 1.);
      vec3 wave = rocketBend(rocketWaves[0], ray, 1. / invZ);
      if (rocketWaves[1].w > 0.) wave += rocketBend(rocketWaves[1], ray, 1. / invZ);
      vec2 offset = wave.xy * unit;
      vec2 probe = here + offset * farWidth / (within ? max(fovea,.0001) : 1.);
      float other = nearness(probe, within);
      if (other > .00001 && abs(1./other - 1./invZ) < max(.35, .12/invZ) && masked(probe, within) < .5) {
        bend += offset;
        crest = wave.z;
      }
    }
  }
  if (bang.w > 0.) {
    vec2 here = within ? sharpAt : farAt;
    float invZ = nearness(here, within);
    if (invZ > .0001 && masked(here, within) < .5) {
      vec2 ray = straight - radioProject.xy;
      vec3 surface = vec3(ray, 1.) / invZ;
      vec3 delta = surface - bang.xyz;
      float front = 1. - smoothstep(0., .30 + bang.w * .06, abs(length(delta) - bang.w));
      vec2 lateral = delta.xy - ray * delta.z;
      float push = front * (1. - bang.w / 5.) * min(1., 12. * invZ) * 9.;
      vec2 offset = vec2(lateral.x, -lateral.y) / max(.01, length(lateral)) * push * unit;
      vec2 probe = here + offset * farWidth / (within ? max(fovea,.0001) : 1.);
      float other = nearness(probe, within);
      if (other > .00001 && abs(1./other - surface.z) < max(.35, surface.z * .12) && masked(probe, within) < .5) {
        bend += offset;
      }
    }
  }
  for (int i = 0; i < 4; i++) {
    vec4 w = warble[i];
    if (w.w <= 0.) continue;
    vec2 delta = (at - w.xy) / vec2(sx, sy);
    float r = length(delta);
    if (r >= abs(w.z) || r < .00001) continue;
    float k = r / abs(w.z);
    float fade = (1. - k) * (1. - k);
    vec2 way = delta / r;
    if (w.z < 0.) {
      vec2 swirl = vec2(cos(time * 7.3 + float(i)), sin(time * 5.1 + float(i)));
      way = normalize(mix(swirl, way, smoothstep(0., .25, k)) + vec2(.0001));
    } else fade *= smoothstep(0., .12, k);
    float wave = .65 * sin(k * 19. - time * (8. + 6. * warbleBass.x) - float(i) * 1.9)
               + .35 * sin(k * 7. - time * 3.1 + warbleBass.y * 5.);
    bend += way * vec2(1., -1.) * w.w * fade * wave * (1. + 1.6 * warbleBass.x) * 6. * unit;
  }
  // 📉 No word from the server (2026-12-06, @jeffrey: "we should see visual spatial glitching on a post process shader using the depth of the scene / like pixels falling out / freaking out"): the picture breaks by its depth. Everything in one slab of distance goes together: the slab slides sideways for a beat, columns of it let go and fall, and blocks of it drop out to black or to the sky; some slabs are weaker than others, and more of each goes the longer the silence (lost.x, 0 to 1). lost.y is 0 where motion is to be reduced: then nothing moves, and only the blocks that are out are out.
  float lostOut = 0.;
  vec3 lostInk = vec3(0.);
  if (lost.x > 0.) {
    float s = lost.x, beat = floor(time * 9.) * lost.y;
    float slab = floor(log2(max(nearness(within ? sharpAt : farAt, within), .00002)) * 2.);
    float weak = hash(vec2(slab, 1.));
    vec2 cell = floor(pos / ((3. + 3. * floor(3. * hash(vec2(slab, 5.)))) * max(unit, 1.))); // (each slab in its own size of block: 3, 6 or 9 pixels)
    if (hash(vec2(slab, floor(beat / 2.) + 3.)) < s * .55) bend.x += (hash(vec2(slab + 7., beat)) - .5) * 70. * s * unit * lost.y;
    float column = hash(vec2(cell.x, slab + 11.));
    if (column < s * (.15 + .5 * weak) && lost.y > 0.) {
      float fall = fract(time * (.3 + 2.2 * column / max(s, .01)) + hash(vec2(cell.x, 9.)));
      bend.y -= fall * fall * 160. * s * unit;
      lostOut = fall * fall;
      lostInk = haze;
    }
    if (hash(cell + vec2(slab * 3.1, floor(beat / 3.))) < s * (.04 + .34 * weak)) {
      lostOut = 1.;
      lostInk = hash(cell.yx + slab) < .5 ? vec3(0.) : haze;
    }
  }
  vec2 farBent = farAt + bend * farWidth;
  vec2 sharpBent = sharpAt + bend * farWidth / max(fovea, .0001);
  float light = within ? mix(lit(false,farBent),lit(true,sharpBent),detail) : lit(false,farBent);
  // (Taken outside the branches: a slope asked for inside one is not promised to be right.)
  vec2 px0 = farWidth * (within ? 1. / max(fovea, .0001) : 1.);
  vec2 glide = qualityLevel < 2.5 ? vec2((straight.x * slide.z - slide.x) * sx, (slide.y - straight.y * slide.z) * sy) * .5 * wide : vec2(0.);
  vec3 rgb;
  float worldGrade = 0.;
  if (daylight) {
    vec2 p = within ? sharpBent : farBent;
    vec2 px = 1. / vec2(within ? textureSize(middle,0) : textureSize(picture,0));
    float d = nearness(p, within);
    float sides = max(outlinePair(p,vec2(px.x,0.),d,within), outlinePair(p,vec2(0.,px.y),d,within));
    float corners = outlinePair(p,px,d,within) + outlinePair(p,vec2(px.x,-px.y),d,within);
    float outerSides = max(outlinePair(p,vec2(2.*px.x,0.),d,within), outlinePair(p,vec2(0.,2.*px.y),d,within));
    float outerCorners = outlinePair(p,2.*px,d,within) + outlinePair(p,vec2(2.*px.x,-2.*px.y),d,within);
    float coverage = max(.64*sides + .18*corners, .49*outerSides + .15*outerCorners);
    vec3 base = look(p,within);
    float luma = dot(base,vec3(.2126,.7152,.0722));
    float illumination = dot(mix(shade,vec3(1.),light),vec3(.2126,.7152,.0722));
    float ramp = 5.*sqrt(clamp(luma*illumination,0.,1.));
    float value = (floor(ramp) + smoothstep(.38,.62,fract(ramp)))/5.;
    bool dark = darkOutline;
    rgb = vec3((dark ? .055 + .42 * value : .26 + .70 * value)) + (base - luma)*.80;
    rgb = mix(rgb,outlineInk(base,dark),coverage);
    if (masked(p, within) > .5) { rgb = base; }
  } else {
    rgb = soft(within ? sharpBent : farBent, px0, within, length(at), glide, glasses);
    if (within && detail < 1.) {
      // Both sides of the feather need the same haze and depth response.
      vec3 wideColor = soft(farBent, farWidth, false, length(at), glide, glasses);
      rgb = mix(wideColor, rgb, detail);
    }
    // 🌈 Red and blue apart: the wide lens's own toward the corners, and the radio's (lens-host.mjs).
    vec2 split = vec2(0.);
    float rim = length(at);
    if (chroma > 0. && qualityLevel < 2. && rim > .55) split = vec2(at.x, -at.y) * chroma * unit * smoothstep(.55, 1.45, rim);
    if (radioStrength > .02 && qualityLevel < 3.) split += radioBend * .38;
    if (dot(split, split) > .0625) {
      float strength = smoothstep(.0625, .36, dot(split, split));
      vec2 p = within ? sharpBent : farBent;
      if (masked(p, within) < .5) {
        vec2 d = split * px0;
        vec3 raw = look(p, within);
        rgb.r += (look(p + d, within).r - raw.r) * strength;
        rgb.b += (look(p - d, within).b - raw.b) * strength;
      }
    }
    if (glaze > 0.) {
      // 📺 The screens and the world, glazed apart.
      vec2 p = within ? sharpAt : farAt;
      vec2 px = farWidth * (within ? 1. / max(fovea, .0001) : 1.);
      vec2 pad = 16. * farWidth + 2. / vec2(textureSize(picture, 0));
      bool nearScreen = all(greaterThanEqual(ndc, screenBounds.xy - pad)) && all(lessThanEqual(ndc, screenBounds.zw + pad));
      float screen = nearScreen ? masked(p, within) : 0.;
      if (screen > .5) {
        rgb = mix(rgb, glazed(p, px, within, pos, rgb), glaze);
      } else {
        rgb = rgb * mix(shadeAt(within ? sharpBent : farBent, within), vec3(1.), light);
        rgb = mix(rgb, graded(rgb, at), glaze);
        worldGrade = glaze;
      }
      // The screens' light falls a little way out over what is round them.
      if (nearScreen && qualityLevel < 3.) rgb += spill(p, px, within) * .3 * glaze;
    } else {
      rgb *= mix(shadeAt(within ? sharpBent : farBent, within), vec3(1.), light);
    }
    if (idle > 0.) {
      vec2 p = within ? sharpAt : farAt;
      vec2 px = within ? 1. / vec2(textureSize(middle, 0)) : 1. / vec2(textureSize(picture, 0));
      vec3 neighbors = (look(p + vec2(px.x, 0.), within) + look(p - vec2(px.x, 0.), within)
        + look(p + vec2(0., px.y), within) + look(p - vec2(0., px.y), within)) * .25;
      vec3 detail = clamp((within ? sharp.rgb : far.rgb) - neighbors, vec3(-.1), vec3(.1));
      float edgeShade = 1. - .075 * smoothstep(.2, 1.3, length(at));
      rgb = mix(rgb, (rgb + .32 * detail) * edgeShade, idle);
    }
  }
  if (lostOut > 0.) rgb = mix(rgb, lostInk, lostOut);
  if (flight > 0.) {
    vec2 ray = at * vec2(sy / sx, 1.);
    rgb = mix(rgb, hyperspace(ray, time, flight), smoothstep(0., .92, flight));
  }
  // Quantize only mixed edge pixels. The ordered pattern stays on the paper grid.
  ivec2 cell = ivec2(pos) % 4;
  float threshold = (float(bayer[cell.y * 4 + cell.x]) + 0.5) / 16.;
  float slope = length(fwidth(rgb));
  float edge = clamp(slope * 6., 0., 1.);
  rgb *= 1. - .28*squint*smoothstep(.46,1.,abs(at.y));
  if (scan > 0.) {
    float value = dot(rgb, vec3(.2126, .7152, .0722));
    // 🔭 (Gentler, 2026-11-30, @jeffrey: "not be as aggressive": a little over half the camera's look, a lighter vignette and sweep; and things keep their own colours in it.)
    float vignette = 1. - .2 * smoothstep(.42, 1.34, length(at));
    float sweep = 1. - smoothstep(.0, .035, abs(at.y - (1. - 2. * fract(time * .48))));
    vec3 camera = mix(vec3(.025, .06, .10), vec3(.55, .90, .84), smoothstep(.035, .9, value));
    float thing = step(.2, ringed(within ? sharpAt : farAt, within));
    rgb = mix(rgb, camera * vignette + vec3(.17, .46, .36) * edge * .6 + vec3(.01, .06, .05) * sweep * .6, scan * .55 * (1. - thing));
  }
  rgb += vec3(.055,.19,.24) * crest;
  if (radioStrength > .02) {
    vec2 pixel = floor(pos);
    float beat = floor(time * 10.);
    float grain = hash(pixel + vec2(29., 13.) * beat);
    float row = hash(vec2(floor(pixel.y / 2.), beat));
    float amber = .035 * radioStrength * radio.x * step(.978 - .025 * radio.x, row);
    float blue = .05 * radioStrength * radio.y * step(.999 - .025 * radio.y, grain);
    rgb = mix(rgb, vec3(.96, .64, .29), amber);
    rgb = mix(rgb, vec3(.38, .79, .96), blue);
  }
  // 🎞️ Film grain over the world, not its screens (2026-12-03): a new speck every 24th of a second, strongest in the middle greys.
  if (filmGrain > 0. && masked(within ? sharpAt : farAt, within) < .5) {
    float tick = crossing.y * fract(floor(time * 24.) * .1307) * 512.;
    float speck = hash(floor(pos) + vec2(37., 17.) * tick) + hash(floor(pos) + vec2(11., 53.) * tick + .5) - 1.;
    float value = dot(rgb, vec3(.2126, .7152, .0722));
    rgb += speck * filmGrain * (1. - .8*sightline(length(at))) * max(0., 2.6 * value * (1. - value));
  }
  rgb=mix(rgb,floor(rgb*31.+threshold)/31.,edge*dither);
  vec2 maskNdc=ndc+bend*farWidth*vec2(2.,-2.);
  vec2 dx=dFdx(maskNdc),dy=dFdy(maskNdc);
  if (ring.a>0.) {
    float scale=max(hudPixel,1.);
    vec2 offset=(floor(gl_FragCoord.xy/scale)+.5)*scale-gl_FragCoord.xy;
    vec2 cell=maskNdc+dx*offset.x+dy*offset.y;
    if (hudRing(cell)<.5) {
      float neighbor=max(max(hudRing(cell+dx*scale),hudRing(cell-dx*scale)),
                         max(hudRing(cell+dy*scale),hudRing(cell-dy*scale)));
      vec3 ink = neighbor > .73 ? vec3(.34,1.,.87) : vec3(1.,.20,.52);
      rgb=mix(rgb,neighbor > .91 ? ring.rgb : ink,step(.5,neighbor)*ring.a);
    }
  }
  if (water > 0.) {
    float metres = 1. / max(.02, nearness(within ? sharpAt : farAt, within));
    rgb = mix(rgb, vec3(.013, .081, .12), water * (1. - exp(-.11 * metres)));
  }
  rgb = mix(rgb,vec3(.034,.29,.31),poolMix) + vec3(.76,.92,.79)*poolGlint;
  rgb = waterPigment(rgb,film)*(1.-drops.z) + vec3(.86,.96,1.)*drops.w;
  if (skin.a > 0. && straight.y < 0.) rgb = lowerFace(straight, rgb);
  // Dither gradients, leaving flat ink and solid black alone. Freeze
  // the subpixel pattern with the other eye motion in reduced motion.
  vec2 speckAt = floor(gl_FragCoord.xy) + vec2(5., 9.) * crossing.y * floor(fract(time) * 24.);
  rgb += smoothstep(.0001, .004, slope) * (hash(speckAt + vec2(7., 3.)) + hash(speckAt + vec2(19., 41.)) - 1.) / 255.;
  if (crossing.x != 0.) {
    float invZ = nearness(within ? sharpAt : farAt, within);
    if (crossing.x < 0.) { outColor = vec4(rgb, sqrt(.5*invZ)); return; }
    rgb = crossSea(screen, rgb, invZ, crossing.x, crossing.y);
  }
  if (crossing.w > 0.) { rgb = seaFlow(rgb, q, crossing.w); }
  if (pulse.x != 0. || pulse.y > 0.) { rgb = pulseGlass(rgb, screen, pulse); }
  if (worldGrade > 0. && dither == 0.) {
    rgb += vec3(worldGrade * printNoise(pos, slope));
  }
  outColor=vec4(rgb,1.);
}`;

const WORLD_NAMES = ['cone', 'blackout[0]', 'midnight', 'gameLight', 'goalWave', 'ballLight', 'paperCorner', 'seaBend', 'seaFront', 'blueprint', 'wire', 'zoom', 'detailCenter', 'portalHead', 'portalFoot', 'portalMap', 'pictures', 'scales', 'daylight', 'asleep', 'roof', 'mirrorReady', 'mirrorPicture', 'portalPicture','bowlPigment','glowMap','flakeTime','washMix','paintFx[0]','stones[0]','deckPigment','stone','flagstone','soft','glassCrop','deckRows[0]', 'zenith', 'metal', 'scale', 'shift', 'up', 'east', 'lamp', 'seaEye', 'sky'];
function program(gl, vertex, fragment, names) {
  const made = gl.createProgram();
  for (const [type, source] of [[gl.VERTEX_SHADER, vertex], [gl.FRAGMENT_SHADER, fragment]]) {
    const shader = gl.createShader(type);
    gl.shaderSource(shader, source);
    gl.compileShader(shader);
    if (!gl.getShaderParameter(shader, gl.COMPILE_STATUS)) throw new Error(`WebGL 2 shader: ${gl.getShaderInfoLog(shader)}`);
    gl.attachShader(made, shader);
    gl.deleteShader(shader);
  }
  gl.linkProgram(made);
  if (!gl.getProgramParameter(made, gl.LINK_STATUS)) throw new Error(`WebGL 2 program: ${gl.getProgramInfoLog(made)}`);
  return { made, at: Object.fromEntries(names.map((name) => [name, gl.getUniformLocation(made, name)])) };
}

export class LensScene3DGL {
  static async create(canvas, options = {}) {
    // (No antialias: the lens does its own. No alpha: the page behind never shows.)
    const gl = canvas.getContext('webgl2', { alpha: false, antialias: false, depth: true, stencil: false, powerPreference: 'high-performance', preserveDrawingBuffer: false })
      || canvas.getContext('webgl2', { antialias: false });
    if (!gl) throw new Error('WebGL 2 unavailable');
    return new LensScene3DGL(canvas, gl, options);
  }
  constructor(canvas, gl, options = {}) {
    this.canvas = canvas;
    this.gl = gl;
    this.indexedBlend = gl.getExtension('OES_draw_buffers_indexed');
    this.scene = new OskiewarScene3D(options);
    this.shadows = !!options.shadows;
    const stored = (key) => { try { return localStorage.getItem(key); } catch { return null; } };
    this.warbleSources = new Float32Array(16);
    this.glaze = stored('rax:glaze') === 'off' ? 0 : 1;
    this.max = gl.getParameter(gl.MAX_TEXTURE_SIZE);
    this.worldProgram = program(gl, WORLD_VERTEX, WORLD_FRAGMENT, WORLD_NAMES);
    // 🧱 The world's shapes that stay as they are, kept on the card (resident.mjs ResidentGL): left out with ?resident=0, or if their program will not build.
    try {
      if (!(globalThis.location && new URLSearchParams(location.search).get('resident') === '0')) {
        this.residentProgram = program(gl, RESIDENT_VERTEX_GL, WORLD_FRAGMENT, [...WORLD_NAMES, 'frame[0]', 'inst[0]', 'shapeData']);
        this.resident = new ResidentGL(gl, this.scene);
      }
    } catch (error) { console.warn('🧱 resident shapes off:', error?.message || error); this.residentProgram = this.resident = null; }
    this.markProgram = program(gl, MARK_VERTEX, MARK_FRAGMENT, []);
    this.fusionProgram = program(gl, LENS_VERTEX, fusionShader(false),
      ['leftColor','rightColor','leftMask','rightMask','left','right','field','crop','shadeFace','shadeTint','shadeFit','shadeWash']);
    this.strokeProgram = program(gl,strokeVertexGL,strokeFragmentGL,['farMask','middleMask','detailCenter','fovea']);
    this.lightProgram=program(gl,lightVertexGL,lightFragmentGL,['worldMask','camera','detail','cone']);
    this.lightFrame=gl.createFramebuffer();
    for (const [name,stride] of [['stroke',64],['light',4*LIGHT_FLOATS]]) {
      const buffer=this[name+'Buffer']=gl.createBuffer();
      const array=this[name+'Array']=gl.createVertexArray();
      gl.bindVertexArray(array); gl.bindBuffer(gl.ARRAY_BUFFER,buffer);
      for (let i=0;i<4;i++) {
        gl.enableVertexAttribArray(i); gl.vertexAttribPointer(i,4,gl.FLOAT,false,stride,i*16); gl.vertexAttribDivisor(i,1);
      }
    }
    gl.bindVertexArray(null);
    this.scene.hudGoo = new GooPass();
    this.gooProgram = program(gl, gooVertexGL, gooFragmentGL, ['field[0]', 'world']);
    this.hudProgram = program(gl, HUD_VERTEX, HUD_FRAGMENT, []);
    this.lensProgram = program(gl, LENS_VERTEX, LENS_FRAGMENT, ['firstPerson', 'skin', 'eyes', 'blueprint', 'daylight', 'darkOutline', 'lost', 'hudPixel', 'sx', 'sy', 'wide', 'lens', 'fovea', 'foveated', 'detailCenter', 'idle', 'dither', 'filmGrain', 'scan', 'squint', 'ring', 'screenBounds', 'glassBounds', 'reading', 'qualityLevel', 'flight', 'radio', 'radioSource', 'radioProject', 'bang', 'rocketWaves[0]', 'warble[0]', 'warbleBass', 'pivot', 'reach', 'unit', 'chroma', 'slide', 'time', 'glaze', 'height', 'shade',
      'blur', 'focus', 'dof', 'bokeh', 'water', 'undertow', 'crossing', 'spray', 'pulse', 'filmMap', 'shadeFit', 'poolEye', 'poolR', 'poolU', 'poolF', 'poolBounds', 'haze', 'mist', 'picture', 'middle', 'pictureLit', 'middleLit', 'farMask', 'middleMask', 'farAir', 'middleAir']);
    // The stream (place and colour) and, for the world's shapes, where each corner lies on its texture.
    this.scene.uvs = new Float32Array(this.scene.maxTriangles * 12);
    this.buffer = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, this.buffer);
    gl.bufferData(gl.ARRAY_BUFFER, this.scene.vertices.byteLength, gl.DYNAMIC_DRAW);
    this.uvBuffer = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, this.uvBuffer);
    gl.bufferData(gl.ARRAY_BUFFER, this.scene.uvs.byteLength, gl.DYNAMIC_DRAW);
    this.cover = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, this.cover);
    gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1, -1, SHADOW_NEAR, 3, -1, SHADOW_NEAR, -1, 3, SHADOW_NEAR]), gl.STATIC_DRAW);
    const stream = (withUvs) => {
      const vao = gl.createVertexArray();
      gl.bindVertexArray(vao);
      gl.bindBuffer(gl.ARRAY_BUFFER, this.buffer);
      gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 24, 0);
      gl.enableVertexAttribArray(1); gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 24, 12);
      if (withUvs) { gl.bindBuffer(gl.ARRAY_BUFFER, this.uvBuffer); gl.enableVertexAttribArray(2); gl.vertexAttribPointer(2, 4, gl.FLOAT, false, 16, 0); }
      return vao;
    };
    this.worldArray = stream(true);
    this.hudArray = stream(false);
    this.coverArray = gl.createVertexArray();
    gl.bindVertexArray(this.coverArray);
    gl.bindBuffer(gl.ARRAY_BUFFER, this.cover);
    gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 12, 0);
    this.noArray = gl.createVertexArray(); // (the lens's triangle is made from its corners' numbers)
    gl.bindVertexArray(null);
    // 🖼️ The pictures laid on shapes: one array of square layers.
    this.mirrorTexture = gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D,this.mirrorTexture);
    gl.texImage2D(gl.TEXTURE_2D,0,gl.RGBA8,1,1,0,gl.RGBA,gl.UNSIGNED_BYTE,null);
    gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_MIN_FILTER,gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_MAG_FILTER,gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_WRAP_S,gl.CLAMP_TO_EDGE);
    gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_WRAP_T,gl.CLAMP_TO_EDGE);
    this.pictures = gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D_ARRAY, this.pictures);
    gl.texStorage3D(gl.TEXTURE_2D_ARRAY, 1, gl.RGBA8, TEXTURE_SIZE, TEXTURE_SIZE, TEXTURE_LAYERS);
    gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MAG_FILTER, gl.NEAREST); // (pixels stay pixels up close)
    gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
    gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
    gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
    this.scaleData = new Float32Array(TEXTURE_LAYERS * 2).fill(1);
    this.scalesDirty = true;
    this.deckUploads=new BowlUploads();
    this.deckTexture=gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D,this.deckTexture);
    gl.texStorage2D(gl.TEXTURE_2D,1,gl.RGBA8,PAINT_SIZE,PAINT_SIZE);
    this.bowlUploads=new BowlUploads(true, () => {
      const frame = gl.createFramebuffer(), previous = gl.getParameter(gl.DRAW_FRAMEBUFFER_BINDING);
      gl.bindFramebuffer(gl.DRAW_FRAMEBUFFER, frame);
      gl.framebufferTexture2D(gl.DRAW_FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, this.bowlTexture, 0);
      gl.clearBufferfv(gl.COLOR, 0, new Float32Array(4));
      gl.framebufferTexture2D(gl.DRAW_FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, this.glowTexture, 0);
      gl.clearBufferfv(gl.COLOR, 0, new Float32Array(4));
      gl.bindFramebuffer(gl.DRAW_FRAMEBUFFER, previous);
      gl.deleteFramebuffer(frame);
    });
    this.bowlTexture=gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D,this.bowlTexture);
    gl.texStorage2D(gl.TEXTURE_2D,1,gl.RGBA8,BOWL_SIZE,2*BOWL_SIZE);
    this.glowTexture=gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D,this.glowTexture);
    gl.texStorage2D(gl.TEXTURE_2D,1,gl.R8,GLOW_SIZE,2*GLOW_SIZE);
    const sampler = (filter) => {
      const made = gl.createSampler();
      gl.samplerParameteri(made, gl.TEXTURE_MAG_FILTER, filter); gl.samplerParameteri(made, gl.TEXTURE_MIN_FILTER, filter);
      gl.samplerParameteri(made, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE); gl.samplerParameteri(made, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
      return made;
    };
    this.sampler = sampler(gl.NEAREST);
    this.smooth = sampler(gl.LINEAR); // for a picture drawn finer than it is shown (aa)
    // Two pictures of the world: the whole of it, and its middle larger.
    this.layers = [{}, {}];
    // 🧊 The card's side of a frame, as view.mjs asks it of the WebGPU one.
    this.fences = [];
    this.device = { queue: { onSubmittedWorkDone: () => this.settled() } };
    this.lost = (event) => { event.preventDefault(); this.resident?.forget(); options.onDeviceLost?.({ reason: 'unknown', message: 'WebGL 2 context lost' }); };
    canvas.addEventListener('webglcontextlost', this.lost);
  }
  // A promise kept when the card has finished all it has been handed so far.
  settled() {
    const { gl } = this;
    const sync = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0);
    gl.flush();
    return new Promise((resolve) => { this.fences.push({ sync, resolve }); this.watch(); });
  }
  watch() {
    if (this.watching) return;
    const { gl } = this;
    const look = () => {
      this.watching = null;
      this.fences = this.fences.filter(({ sync, resolve }) => {
        const state = gl.isContextLost() ? gl.ALREADY_SIGNALED : gl.clientWaitSync(sync, 0, 0);
        if (state === gl.TIMEOUT_EXPIRED) return true;
        gl.deleteSync(sync); resolve();
        return false;
      });
      if (this.fences.length) this.watching = setTimeout(look, 2);
    };
    this.watching = setTimeout(look, 0);
  }
  resize(width, height) {
    width = Math.min(this.max, Math.max(1, Math.round(width)));
    height = Math.min(this.max, Math.max(1, Math.round(height)));
    if (this.canvas.width === width && this.canvas.height === height) return;
    this.canvas.width = width;
    this.canvas.height = height;
  }
  beginFrame() { this.scene.beginFrame(); this.scene.hudGoo?.begin(); }
  triangle(...values) { return this.scene.triangle(...values); }
  releaseLayer(layer) {
    const {gl} = this;
    gl.deleteTexture(layer.picture || null);
    gl.deleteTexture(layer.mask || null);
    gl.deleteFramebuffer(layer.frame || null);
    if (layer.depth) gl.deleteRenderbuffer(layer.depth);
    if (layer.eyes) for (const eye of layer.eyes) this.releaseLayer(eye);
    layer.eyes = null;
  }
  // Draw the eyes in succession. Clearing the depth/stencil attachment
  // between them gives independent visibility without two more buffers.
  target(layer, w, h, depth) {
    const {gl} = this;
    layer.width = w; layer.height = h;
    const flat = () => {
      const made = gl.createTexture();
      gl.bindTexture(gl.TEXTURE_2D, made);
      gl.texStorage2D(gl.TEXTURE_2D, 1, gl.RGBA8, w, h);
      return made;
    };
    layer.picture = flat();
    layer.mask = flat();
    layer.frame = gl.createFramebuffer();
    gl.bindFramebuffer(gl.FRAMEBUFFER, layer.frame);
    gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, layer.picture, 0);
    gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT1, gl.TEXTURE_2D, layer.mask, 0);
    gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.DEPTH_STENCIL_ATTACHMENT, gl.RENDERBUFFER, depth);
    if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE && !gl.isContextLost()) throw new Error('WebGL 2 picture incomplete');
    return layer;
  }
  room(sizes, stereo) {
    const { gl } = this;
    this.layers.forEach((layer, n) => {
      const w = Math.min(this.max, Math.max(1, Math.round(this.canvas.width * sizes[n]))), h = Math.min(this.max, Math.max(1, Math.round(this.canvas.height * sizes[n])));
      if (!layer.frame || layer.width !== w || layer.height !== h) {
        this.releaseLayer(layer);
        layer.depth = gl.createRenderbuffer();
        gl.bindRenderbuffer(gl.RENDERBUFFER, layer.depth);
        gl.renderbufferStorage(gl.RENDERBUFFER, gl.DEPTH24_STENCIL8, w, h);
        this.target(layer, w, h, layer.depth);
      }
      if (stereo) layer.eyes ??= [0,1].map(() => this.target({}, w, h, layer.depth));
    });
  }
  fuse(layer, lens, crop, cones) {
    const {gl, fusionProgram:{made, at}} = this;
    const left=layer.eyes[0], right=cones[1] ? layer.eyes[1] : left;
    gl.bindFramebuffer(gl.FRAMEBUFFER, layer.frame);
    gl.drawBuffers([gl.COLOR_ATTACHMENT0, gl.COLOR_ATTACHMENT1]);
    gl.colorMask(true,true,true,true);
    gl.disable(gl.DEPTH_TEST);
    gl.disable(gl.STENCIL_TEST);
    gl.disable(gl.BLEND);
    gl.useProgram(made);
    const params = fusionParams(lens, crop, cones);
    gl.uniform4fv(at.left, params, 0, 4);
    gl.uniform4fv(at.right, params, 4, 4);
    gl.uniform4fv(at.field, params, 8, 4);
    gl.uniform4fv(at.crop, params, 12, 4);
    gl.uniform4fv(at.shadeTint, params, 16, 4);
    gl.uniform4fv(at.shadeFit, params, 20, 4);
    gl.uniform4fv(at.shadeWash, params, 24, 4);
    // Units 0 through 7 still hold the world's materials for the next crop.
    const bind = (location, unit, texture, sampler) => {
      gl.activeTexture(gl.TEXTURE0 + unit);
      gl.bindTexture(gl.TEXTURE_2D, texture);
      gl.bindSampler(unit, sampler);
      gl.uniform1i(location, unit);
    };
    bind(at.leftColor, 8, left.picture, this.smooth);
    bind(at.rightColor, 9, right.picture, this.smooth);
    bind(at.leftMask, 10, left.mask, this.sampler);
    bind(at.rightMask, 11, right.mask, this.sampler);
    bind(at.shadeFace, 12, this.shadeFace || left.picture, this.smooth);
    gl.bindVertexArray(this.noArray);
    gl.drawArrays(gl.TRIANGLES, 0, 3);
    gl.activeTexture(gl.TEXTURE0);
  }
  renderPrint(frame, width, height) {
    const {gl} = this;
    if (gl.isContextLost() || Math.max(width,height)>gl.getParameter(gl.MAX_TEXTURE_SIZE)) return null;
    const target = Object.create(this);
    target.canvas = {width,height};
    target.layers = [{},{}];
    target.undertow = target.filmMap = target.shadeFace = target.mapRaster = null;
    target.outputFrame = gl.createFramebuffer();
    target.isPrintTarget = true;
    const texture = gl.createTexture();
    try {
      if (!target.outputFrame || !texture) return null;
      gl.bindTexture(gl.TEXTURE_2D,texture);
      gl.texStorage2D(gl.TEXTURE_2D,1,gl.RGBA8,width,height);
      gl.bindFramebuffer(gl.FRAMEBUFFER,target.outputFrame);
      gl.framebufferTexture2D(gl.FRAMEBUFFER,gl.COLOR_ATTACHMENT0,gl.TEXTURE_2D,texture,0);
      if (gl.checkFramebufferStatus(gl.FRAMEBUFFER)!==gl.FRAMEBUFFER_COMPLETE) return null;
      if (target.present(frame)===false) return null;
      // The framebuffer starts at the lower left. Flip whole scanlines.
      const bytes = new Uint8Array(width*height*4), stride = width*4;
      gl.readPixels(0,0,width,height,gl.RGBA,gl.UNSIGNED_BYTE,bytes);
      const canvas = document.createElement('canvas');
      canvas.width = width;
      canvas.height = height;
      const ctx = canvas.getContext('2d',{alpha:false});
      const image = ctx.createImageData(width,height);
      for (let y=0;y<height;y++)
        image.data.set(bytes.subarray(y*stride,(y+1)*stride),(height-1-y)*stride);
      ctx.putImageData(image,0,0);
      return canvas;
    } finally {
      gl.bindFramebuffer(gl.FRAMEBUFFER,null);
      gl.deleteFramebuffer(target.outputFrame);
      gl.deleteTexture(texture);
      target.releaseLayers();
    }
  }
  replayTarget({mirror = false, portal = false} = {}) {
    const target = Object.create(this), { gl } = this;
    target.canvas = { width: TEXTURE_SIZE, height: TEXTURE_SIZE };
    target.scene = replayScene(this.scene, mirror);
    // Replay targets must not inherit the main camera's pending draws.
    target.resident = (mirror || portal) && this.residentProgram ? new ResidentGL(gl, target.scene) : null;
    target.layers = [{}, {}];
    target.undertow = target.filmMap = target.shadeFace = null;
    target.filmWidth = target.filmHeight = 0;
    target.outputFrame = gl.createFramebuffer();
    return {
      scene: target.scene, size: target.canvas, flipY: true,
      beginFrame() {
        target.scene.beginFrame();
        target.resident?.begin();
        return target.resident;
      },
      present: (frame, layer) => {
        gl.bindFramebuffer(gl.FRAMEBUFFER, target.outputFrame);
        if (mirror || portal) {
          const texture = portal ? (this.portalTexture ||= gl.createTexture()) : this.mirrorTexture;
          const [width,height] = reflectionSize(this.canvas.width,this.canvas.height,frame.tiles);
          if (width !== target.canvas.width || height !== target.canvas.height) {
            gl.bindTexture(gl.TEXTURE_2D,texture);
            gl.texImage2D(gl.TEXTURE_2D,0,gl.RGBA8,width,height,0,gl.RGBA,gl.UNSIGNED_BYTE,null);
            Object.assign(target.canvas,{width,height});
          }
          gl.framebufferTexture2D(gl.FRAMEBUFFER,gl.COLOR_ATTACHMENT0,gl.TEXTURE_2D,texture,0);
        } else gl.framebufferTextureLayer(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, this.pictures, 0, layer);
        target.scalesDirty = this.scalesDirty;
        target.present(frame);
      },
      destroy() { target.resident?.destroy(); target.releaseLayers(); gl.deleteFramebuffer(target.outputFrame); },
    };
  }
  // (lens-host.mjs `present`: the same asks, the same answers.)
  present({ lights = unlit, stones = noStones, volumes, strokes, portal, hudRuns, clear = [0, 0, 0, 1], shadow = null, lens = null, metal = null, roofLayer = -1, stoneLayer=-1, flagstoneLayer=-1, softLayers = null, deckRows=null, mirrorReady = false, glassCrop = FULL } = {}) {
    const { gl, scene } = this;
    if (gl.isContextLost()) return false;
    const l = lens || { sx: 1, sy: 1, wide: 1, lens: 0, over: 1, fovea: 0 };
    const {aa, fovea, core, sizes} = lensScales(l, this.canvas, this.mapRaster);
    const cones = !this.outputFrame && eyePasses(l);
    const shades = cones && l.shades;
    const face=shades?.picture;
    if (face && (face!==this.shadeImage || face.version!==this.shadeVersion)) {
      const {width,height,rgba}=face;
      gl.activeTexture(gl.TEXTURE10);
      if (!this.shadeFace) {
        this.shadeFace=gl.createTexture();
        gl.bindTexture(gl.TEXTURE_2D,this.shadeFace);
        gl.texStorage2D(gl.TEXTURE_2D,1,gl.RGBA8,width,height);
      } else gl.bindTexture(gl.TEXTURE_2D,this.shadeFace);
      gl.texSubImage2D(gl.TEXTURE_2D,0,0,0,width,height,gl.RGBA,gl.UNSIGNED_BYTE,rgba);
      this.shadeImage=face;
      this.shadeVersion=face.version;
    }
    this.room(sizes, cones);
    this.worldPixels = { far: [this.layers[0].width, this.layers[0].height], middle: [this.layers[1].width, this.layers[1].height], fovea, center: l.detailCenter || [0, 0] }; // 🪡 (lens-host.mjs)
    const cast = this.shadows && shadow?.count > 0 && shadow.first + shadow.count === scene.triangleCount ? shadow : null;
    const { worldCount, shadowFirst, hudFirst, hudCount } = uploadLensGeometry(scene, cast?.first ?? scene.triangleCount, hudRuns, !!this.outputFrame,
      (to, from, count, textured) => {
        gl.bindBuffer(gl.ARRAY_BUFFER, this.buffer);
        gl.bufferSubData(gl.ARRAY_BUFFER, to * 72, scene.vertices, from * 18, count * 18);
        if (textured) {
          gl.bindBuffer(gl.ARRAY_BUFFER, this.uvBuffer);
          gl.bufferSubData(gl.ARRAY_BUFFER, to * 48, scene.uvs, from * 12, count * 12);
        }
      });
    gl.disable(gl.CULL_FACE); gl.disable(gl.SCISSOR_TEST); gl.disable(gl.DITHER);
    // (The world's fragments are drawn by two programs, the page's stream and the kept shapes (resident.mjs), and each is told the same.)
    const residents = this.isPrintTarget ? this.resident?.count : this.residentProgram && !!this.resident?.flush();
    const sheet = residents ? this.resident.sheetStart(hudRuns) : null;
    const dress = (P) => {
      gl.activeTexture(gl.TEXTURE0);
      gl.bindSampler(0, null);
      gl.bindTexture(gl.TEXTURE_2D_ARRAY, this.pictures);
      gl.useProgram(P.made);
      gl.uniform1i(P.at.pictures, 0);
      gl.activeTexture(gl.TEXTURE1);
      gl.bindTexture(gl.TEXTURE_2D,this.mirrorTexture);
      gl.bindSampler(1,this.sampler);
      gl.uniform1i(P.at.mirrorPicture,1);
      gl.activeTexture(gl.TEXTURE2);
      gl.bindTexture(gl.TEXTURE_2D,this.bowlTexture);
      gl.bindSampler(2,this.sampler);
      gl.uniform1i(P.at.bowlPigment,2);
      gl.uniform1f(P.at.flakeTime,(l.time ?? performance.now()/1000) % 1000);
      gl.uniform1f(P.at.washMix,this.bowlUploads.washMix);
      gl.uniform4fv(P.at['paintFx[0]'],this.bowlUploads.uniforms);
      gl.uniform4fv(P.at['stones[0]'],stones);
      gl.activeTexture(gl.TEXTURE3);gl.bindTexture(gl.TEXTURE_2D,this.deckTexture);gl.bindSampler(3,this.sampler);
      gl.uniform1i(P.at.deckPigment,3);
      // Resident geometry uses 4. The lights reuse 5 between the two layers.
      gl.activeTexture(gl.TEXTURE6);gl.bindTexture(gl.TEXTURE_2D,this.glowTexture);gl.bindSampler(6,this.smooth);
      gl.uniform1i(P.at.glowMap,6);
      gl.activeTexture(gl.TEXTURE7);
      gl.bindTexture(gl.TEXTURE_2D,this.portalTexture || this.mirrorTexture);
      gl.bindSampler(7,this.sampler);
      gl.uniform1i(P.at.portalPicture,7);
      gl.uniform1i(P.at.stone,stoneLayer);
      gl.uniform1i(P.at.flagstone,flagstoneLayer);
      gl.uniform4fv(P.at.soft, softLayers || [-1, -1, -1, -1]); // 🧵 (the soft pictures' layers: sunlit)
      if((!l.blueprint || l.paperCorner) && deckRows && stoneLayer>=0)gl.uniform4fv(P.at['deckRows[0]'],deckRows);
      gl.activeTexture(gl.TEXTURE0);
      if (this.scalesDirty || P !== this.worldProgram) gl.uniform2fv(P.at.scales, this.scaleData); // (the kept shapes' program is told each frame it draws: it may not have drawn when they last changed)
      // ✨ What metal shines by (lens-host.mjs `present`: the same numbers).
      const m = lens && metal && (metal.seaEye || metal.layer >= 0 || roofLayer >= 0 || l.lit) ? metal : null, w = P.at;
      gl.uniform4fv(w.glassCrop, glassCrop);
      gl.uniform1f(w.seaBend, l.seaBend || 0);
      gl.uniform1f(w.seaFront, l.seaFront ?? 0);
      gl.uniform3fv(w.seaEye, m?.seaEye || [0,0,0]);
      gl.uniform4fv(w['blackout[0]'], l.blackout || darkOff);
      gl.uniform1f(w.midnight, lights[0]);
      gl.uniform1f(w.gameLight, lights[1]);
      gl.uniform1f(w.goalWave, lights[2]);
      gl.uniform4f(w.ballLight, lights[3], lights[4], lights[5], lights[6]);
      gl.uniform1i(w.mirrorReady, mirrorReady ? 1 : 0); gl.uniform1i(w.roof, roofLayer); gl.uniform3fv(w.zenith, m?.zenith || clear.slice(0, 3));
      if (portal) {
        gl.uniform4fv(w.portalHead,portal,0,4);
        gl.uniform4fv(w.portalFoot,portal,4,4);
        gl.uniform4fv(w.portalMap,portal,8,4);
      } else gl.uniform4f(w.portalHead,0,0,0,0);
      gl.uniform3fv(w.paperCorner, l.paperCorner || [0,0,0]);
      gl.uniform1i(w.blueprint, l.blueprint ? 1 : 0);
      gl.uniform1f(w.wire, Math.max(1, l.wire || 1));
      gl.uniform1i(w.daylight, l.daylight ? 1 : 0);
      gl.uniform1i(w.asleep, l.asleep ? 1 : 0);
      gl.uniform1f(w.metal, m ? m.layer : -1); gl.uniform2f(w.scale, l.sx * l.wide, l.sy * l.wide); gl.uniform2fv(w.shift, m?.shift || [0, 0]);
      gl.uniform3fv(w.east, m?.east || [-1,0,0]); gl.uniform3fv(w.up, m?.up || [0, 1, 0]); gl.uniform3fv(w.lamp, m?.lamp || [0, 1, 0]); gl.uniform4f(w.sky, clear[0], clear[1], clear[2], m?.power || 0);
    };
    if (residents) dress(this.residentProgram);
    dress(this.worldProgram);
    this.scalesDirty = false;
    if (strokes) this.frameGeometry = {world:worldCount, hud:hudCount, strokes:strokes.count, resident: residents ? this.resident.faces : 0};
    // 1. The world, flat and wide, with its shadows: once whole, once its middle.
    const zooms = [1, fovea ? 1 / fovea : 1];
    if (volumes?.count) {
      gl.bindBuffer(gl.ARRAY_BUFFER,this.lightBuffer);
      gl.bufferData(gl.ARRAY_BUFFER,volumes.data,gl.STREAM_DRAW,0,volumes.count*LIGHT_FLOATS);
    }
    const draw = (layer, n, cone) => {
      gl.bindFramebuffer(gl.FRAMEBUFFER, layer.frame);
      gl.viewport(0, 0, layer.width, layer.height);
      // The paper lens reads only the colour attachment.
      const mask = !l.blueprint || !!strokes;
      gl.drawBuffers([gl.COLOR_ATTACHMENT0, mask ? gl.COLOR_ATTACHMENT1 : gl.NONE]);
      gl.colorMask(true, true, true, true); gl.depthMask(true); gl.stencilMask(0xff);
      gl.clearBufferfv(gl.COLOR, 0, clear);
      if (mask) gl.clearBufferfv(gl.COLOR, 1, [0, 0, 0, 0]);
      gl.clearBufferfi(gl.DEPTH_STENCIL, 0, 1, 0);
      gl.enable(gl.DEPTH_TEST); gl.depthFunc(gl.LEQUAL); gl.disable(gl.STENCIL_TEST);
      if (l.blueprint) gl.disable(gl.BLEND);
      else { gl.enable(gl.BLEND); gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA); }
      // The second target holds packed depth and material bits. Its alpha is
      // the low depth byte and must never blend the mask with the last surface.
      this.indexedBlend?.disableiOES(gl.BLEND, 1);
      // 🧱 The kept shapes first, the page's after (lens-host.mjs: what is drawn over them, the see-through and the smoke, is still laid over what is there).
      if (residents) {
        gl.useProgram(this.residentProgram.made);
        gl.uniform4fv(this.residentProgram.at.cone, cone);
        gl.uniform1f(this.residentProgram.at.zoom, zooms[n]);
        gl.uniform2fv(this.residentProgram.at.detailCenter, n && l.detailCenter || [0, 0]);
        gl.bindVertexArray(this.noArray);
        this.resident.draw(this.residentProgram.at);
      }
      gl.useProgram(this.worldProgram.made);
      gl.uniform4fv(this.worldProgram.at.cone, cone);
      gl.uniform1f(this.worldProgram.at.zoom, zooms[n]);
      gl.uniform2fv(this.worldProgram.at.detailCenter, n && l.detailCenter || [0, 0]);
      gl.bindVertexArray(this.worldArray);
      const first = sheet ?? worldCount;
      if (first) gl.drawArrays(gl.TRIANGLES, 0, first * 3);
      if (sheet !== null) {
        gl.useProgram(this.residentProgram.made);
        gl.bindVertexArray(this.noArray);
        this.resident.draw(this.residentProgram.at, true);
        gl.useProgram(this.worldProgram.made);
        gl.bindVertexArray(this.worldArray);
        if (worldCount > sheet) gl.drawArrays(gl.TRIANGLES, sheet * 3, (worldCount - sheet) * 3);
      }
      if (cast) {
        // The shadows' solids: no colour, no depth written; a face behind the scene counts up or down by which way it faces.
        gl.disable(gl.BLEND);
        gl.colorMask(false, false, false, false); gl.depthMask(false); gl.depthFunc(gl.LESS);
        gl.enable(gl.STENCIL_TEST); gl.stencilFunc(gl.ALWAYS, 0, 0xff);
        gl.stencilOpSeparate(gl.FRONT, gl.KEEP, gl.DECR_WRAP, gl.KEEP);
        gl.stencilOpSeparate(gl.BACK, gl.KEEP, gl.INCR_WRAP, gl.KEEP);
        gl.drawArrays(gl.TRIANGLES, shadowFirst * 3, cast.count * 3);
        // The shade: one triangle over the picture, marking it wherever the count is not zero.
        gl.drawBuffers([gl.COLOR_ATTACHMENT0, gl.NONE]);
        gl.colorMask(false, false, false, true); gl.stencilMask(0);
        gl.stencilFunc(gl.NOTEQUAL, 0, 0xff); gl.stencilOp(gl.KEEP, gl.KEEP, gl.KEEP);
        gl.useProgram(this.markProgram.made);
        gl.bindVertexArray(this.coverArray);
        gl.drawArrays(gl.TRIANGLES, 0, 3);
        gl.disable(gl.STENCIL_TEST); gl.stencilMask(0xff);
      }
      if (volumes?.count) {
        // Bind only the colour target so the immutable mask can be sampled.
        const {made,at}=this.lightProgram;
        gl.bindFramebuffer(gl.FRAMEBUFFER,this.lightFrame);
        gl.framebufferTexture2D(gl.FRAMEBUFFER,gl.COLOR_ATTACHMENT0,gl.TEXTURE_2D,layer.picture,0);
        gl.disable(gl.DEPTH_TEST); gl.colorMask(true,true,true,false);
        gl.enable(gl.BLEND); gl.blendFunc(gl.ONE,gl.ONE);
        gl.useProgram(made);
        gl.activeTexture(gl.TEXTURE5); gl.bindTexture(gl.TEXTURE_2D,layer.mask);
        gl.bindSampler(5,this.sampler); gl.uniform1i(at.worldMask,5);
        gl.uniform4fv(at.cone,cone);
        gl.uniform4f(at.camera,l.sx*l.wide,l.sy*l.wide,...(metal?.shift || [0,0]));
        gl.uniform3f(at.detail,...(n && l.detailCenter || [0,0]),zooms[n]);
        gl.bindVertexArray(this.lightArray);
        gl.drawArraysInstanced(gl.TRIANGLE_STRIP,0,4,volumes.count);
        gl.bindTexture(gl.TEXTURE_2D,null); gl.bindSampler(5,null);
        gl.activeTexture(gl.TEXTURE0);
      }
    };
    for (let n=0; n<(fovea ? 2 : 1); n++) {
      const layer = this.layers[n];
      if (cones) {
        draw(layer.eyes[0], n, cones[0]);
        if (cones[1]) draw(layer.eyes[1], n, cones[1]);
        this.fuse(layer, l, n && fovea, cones);
      } else draw(layer, n, [0,0,0,0]);
    }
    // 2. Through the lens to the screen, then the HUD over it, straight.
    gl.bindFramebuffer(gl.FRAMEBUFFER, this.outputFrame || null);
    gl.viewport(0, 0, this.canvas.width, this.canvas.height);
    gl.colorMask(true, true, true, true); gl.depthMask(true);
    gl.clearColor(clear[0], clear[1], clear[2], 1); gl.clearDepth(1);
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
    gl.disable(gl.BLEND); gl.disable(gl.DEPTH_TEST);
    const u = this.lensProgram.at;
    gl.useProgram(this.lensProgram.made);
    gl.uniform1f(u.sx, l.sx); gl.uniform1f(u.sy, l.sy); gl.uniform1f(u.wide, l.wide); gl.uniform1f(u.lens, l.lens);
    gl.uniform2fv(u.detailCenter, l.detailCenter || [0, 0]);
    this.warbleSources.fill(0);
    for (let i = 0; i < Math.min(4, l.warble?.length || 0); i++) this.warbleSources.set(l.warble[i], 4 * i);
    gl.uniform4fv(u['warble[0]'], this.warbleSources);
    gl.uniform2f(u.warbleBass, l.warbleBass?.[0] || 0, l.warbleBass?.[1] || 0);
    gl.uniform4fv(u['rocketWaves[0]'], l.rocketWaves || [0,0,0,0,0,0,0,0]);
    gl.uniform4fv(u.bang, l.bang || [0, 0, 0, 0]);
    gl.uniform4fv(u.radioSource, l.radioSource || [0, 0, 0, 0]);
    gl.uniform4fv(u.radioProject, l.radioProject || [0, 0, 0, 0]);
    gl.uniform3f(u.radio, l.radio?.delay || 0, l.radio?.uneven || 0, l.radio?.innerRadius || 0);
    gl.uniform1f(u.pivot, l.pivot || 0); gl.uniform1f(u.reach, l.reach > 0 ? l.reach * this.canvas.width : 1e4); gl.uniform1f(u.unit, (l.unit || 1 / 320) * this.canvas.width);
    gl.uniform1f(u.chroma, l.chroma || 0); gl.uniform3fv(u.slide, l.slide || [0, 0, 0]);
    gl.uniform1i(u.darkOutline, l.darkOutline ? 1 : 0);
    gl.uniform1i(u.daylight, l.daylight ? 1 : 0);
    gl.uniform4fv(u.skin, l.binocular?.skin || [0,0,0,0]);
    gl.uniform4fv(u.eyes, l.binocular?.eyes || [0,0,0,0]);
    gl.uniform4fv(u.shadeFit,shades?.fit || [0,0,0,0]);
    gl.uniform1i(u.firstPerson, l.firstPerson && !this.outputFrame && !l.daylight && !l.blueprint && !l.readingDisplay && !l.bokeh ? 1 : 0);
    gl.uniform1i(u.blueprint, l.blueprint ? 1 : 0);
    gl.uniform1f(u.qualityLevel, l.qualityLevel || 0);
    for (const key of ['poolEye', 'poolBounds']) gl.uniform4fv(u[key], l[key] || [0,0,0,0]);
    for (const key of ['poolR', 'poolU', 'poolF']) gl.uniform4f(u[key], ...(l[key] || [0,0,0]), key === 'poolR' ? l.poolTime || 0 : 0);
    gl.uniform1f(u.water, l.water || 0);
    if (this.undertow && !l.crossing) {
      gl.deleteTexture(this.undertow);
      this.undertow = null;
    }
    gl.uniform4f(u.crossing, this.undertow ? l.crossing : 0, Number(!l.still), Number(!!l.calmSea), l.flow || 0);
    if (l.spray) {
      const {width,height,rgba} = l.spray;
      this.filmMap ||= gl.createTexture();
      gl.activeTexture(gl.TEXTURE9);
      gl.bindTexture(gl.TEXTURE_2D,this.filmMap);
      if (this.filmWidth!==width || this.filmHeight!==height) {
        gl.texImage2D(gl.TEXTURE_2D,0,gl.RGBA8,width,height,0,gl.RGBA,gl.UNSIGNED_BYTE,rgba);
        this.filmWidth=width;
        this.filmHeight=height;
      } else gl.texSubImage2D(gl.TEXTURE_2D,0,0,0,width,height,gl.RGBA,gl.UNSIGNED_BYTE,rgba);
      gl.uniform2f(u.spray,1/width,1/height);
    } else gl.uniform2f(u.spray,0,0);
    gl.uniform2f(u.pulse,l.pulse?.[0] || 0,l.pulse?.[1] || 0);
    gl.uniform2f(u.lost, l.lost?.[0] || 0, l.lost?.[1] || 0);
    gl.uniform1f(u.reading, l.readingDisplay ? 1 : 0);
    gl.uniform4fv(u.glassBounds, l.glassBounds || [-1, -1, 1, 1]);
    gl.uniform4fv(u.screenBounds, l.screenBounds || [-1, -1, 1, 1]);
    gl.uniform1f(u.foveated, Number(!!core));
    gl.uniform1f(u.fovea, fovea); gl.uniform1f(u.idle, l.idle || 0); gl.uniform1f(u.dither, l.dither || 0); gl.uniform1f(u.filmGrain, l.grain || 0); gl.uniform1f(u.scan, l.scan || 0); gl.uniform1f(u.squint, l.squint || 0); gl.uniform4f(u.ring, ...(l.ring || [0, 0, 0, 0])); gl.uniform1f(u.flight, l.flight || 0);
    gl.uniform1f(u.time, (l.time ?? performance.now() / 1000) % 1000); gl.uniform1f(u.glaze, l.glaze ?? this.glaze);
    gl.uniform1f(u.height, this.canvas.height);
    gl.uniform1f(u.hudPixel,this.canvas.width/(l.hudWidth || this.canvas.width));
    gl.uniform3fv(u.shade, shadow?.shade || [1, 1, 1]);
    gl.uniform2f(u.blur, l.blur?.[0] || 0, l.blur?.[1] || 0); gl.uniform1f(u.focus, l.focus > 0 ? 1 / l.focus : 0); gl.uniform1f(u.dof, l.dof || 0); gl.uniform1f(u.bokeh, l.bokeh || 0);
    gl.uniform3f(u.haze, clear[0], clear[1], clear[2]); gl.uniform1f(u.mist, l.mist ?? 1);
    const shown = aa > 1 || l.smooth ? this.smooth : this.sampler; // (🫧 and a world drawn coarser than the buffer, read between its pixels)
    [[u.picture, this.layers[0].picture, shown], [u.middle, this.layers[1].picture, (core || l.readingDisplay) ? this.smooth : shown], [u.pictureLit, this.layers[0].picture, this.sampler],
      [u.middleLit, this.layers[1].picture, this.sampler], [u.farMask, this.layers[0].mask, shown], [u.middleMask, this.layers[1].mask, shown],
      [u.farAir, this.layers[0].mask, this.smooth], [u.middleAir, this.layers[1].mask, this.smooth],
      [u.undertow, this.undertow || this.layers[0].picture, this.smooth],
      [u.filmMap, this.filmMap || this.layers[0].picture, this.smooth]].forEach(([at, texture, sampler], unit) => {
      gl.activeTexture(gl.TEXTURE0 + unit);
      gl.bindTexture(gl.TEXTURE_2D, texture);
      gl.bindSampler(unit, sampler);
      gl.uniform1i(at, unit);
    });
    gl.bindVertexArray(this.noArray);
    gl.drawArrays(gl.TRIANGLES, 0, 3);
    if (l.saveSea && !this.outputFrame && !this.undertow) {
      // The opaque canvas loses alpha. Capture the lens with depth in
      // a separate RGBA target before the HUD, as on WebGPU.
      this.undertow = gl.createTexture();
      gl.bindTexture(gl.TEXTURE_2D, this.undertow);
      gl.texStorage2D(gl.TEXTURE_2D, 1, gl.RGBA8, this.canvas.width, this.canvas.height);
      gl.bindTexture(gl.TEXTURE_2D, this.layers[0].picture);
      const target = gl.createFramebuffer();
      gl.bindFramebuffer(gl.FRAMEBUFFER, target);
      gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, this.undertow, 0);
      gl.uniform4f(u.crossing, -1, 0, Number(!!l.calmSea), 0);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
      gl.bindFramebuffer(gl.FRAMEBUFFER, null);
      gl.deleteFramebuffer(target);
    }
    if (strokes?.count && !this.outputFrame) {
      const {made,at}=this.strokeProgram;
      gl.useProgram(made);
      gl.uniform1i(at.farMask,4); gl.uniform1i(at.middleMask,5);
      gl.uniform1f(at.fovea,fovea); gl.uniform2fv(at.detailCenter,l.detailCenter || [0,0]);
      gl.bindSampler(4,this.sampler); gl.bindSampler(5,this.sampler);
      gl.bindVertexArray(this.strokeArray); gl.bindBuffer(gl.ARRAY_BUFFER,this.strokeBuffer);
      if (this.strokeCapacity !== strokes.data.length) {
        gl.bufferData(gl.ARRAY_BUFFER,strokes.data.byteLength,gl.DYNAMIC_DRAW);
        this.strokeCapacity=strokes.data.length;
      }
      gl.bufferSubData(gl.ARRAY_BUFFER,0,strokes.data,0,strokes.count*16);
      gl.drawArraysInstanced(gl.TRIANGLE_STRIP,0,4,strokes.count);
    }
    if (scene.hudGoo?.hudCount && !this.outputFrame) {
      // The lens left its wide picture on texture unit zero.
      gl.bindVertexArray(this.noArray);
      gl.enable(gl.BLEND);
      gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
      scene.hudGoo.encodeHudGL(gl, this.gooProgram);
      gl.disable(gl.BLEND);
    }
    for (let unit = 0; unit < 11; unit++) { gl.activeTexture(gl.TEXTURE0 + unit); gl.bindTexture(gl.TEXTURE_2D, null); gl.bindSampler(unit, null); }
    if (hudCount) {
      gl.enable(gl.DEPTH_TEST); gl.depthFunc(gl.LEQUAL);
      gl.enable(gl.BLEND); gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
      gl.useProgram(this.hudProgram.made);
      gl.bindVertexArray(this.hudArray);
      gl.drawArrays(gl.TRIANGLES, hudFirst * 3, hudCount * 3);
      gl.disable(gl.BLEND);
    }
    gl.bindVertexArray(null);
  }
  // 🖼️ Lay a picture on texture layer `layer` (lens-host.mjs `texture`): its first row is the layer's first row, as there.
  texture(layer, picture) {
    const { gl } = this;
    if (!(layer >= 0 && layer < TEXTURE_LAYERS) || !picture) return 0;
    const width = Math.min(TEXTURE_SIZE, picture.width | 0), height = Math.min(TEXTURE_SIZE, picture.height | 0);
    if (!width || !height) return 0;
    gl.activeTexture(gl.TEXTURE0);
    gl.bindTexture(gl.TEXTURE_2D_ARRAY, this.pictures);
    gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, false); gl.pixelStorei(gl.UNPACK_PREMULTIPLY_ALPHA_WEBGL, false);
    gl.pixelStorei(gl.UNPACK_ALIGNMENT, 1);
    if (picture.pixels) {
      const bytes = picture.pixels instanceof Uint8Array ? picture.pixels : new Uint8Array(picture.pixels.buffer, picture.pixels.byteOffset, picture.pixels.byteLength);
      gl.pixelStorei(gl.UNPACK_ROW_LENGTH, picture.width | 0);
      gl.texSubImage3D(gl.TEXTURE_2D_ARRAY, 0, 0, 0, layer, width, height, 1, gl.RGBA, gl.UNSIGNED_BYTE, bytes);
      gl.pixelStorei(gl.UNPACK_ROW_LENGTH, 0);
    } else {
      gl.texSubImage3D(gl.TEXTURE_2D_ARRAY, 0, 0, 0, layer, width, height, 1, gl.RGBA, gl.UNSIGNED_BYTE, picture);
    }
    const at = layer * 2;
    if (this.scaleData[at] !== width / TEXTURE_SIZE || this.scaleData[at + 1] !== height / TEXTURE_SIZE) {
      this.scaleData[at] = width / TEXTURE_SIZE; this.scaleData[at + 1] = height / TEXTURE_SIZE; this.scalesDirty = true;
    }
    return width * height * 4;
  }
  releaseLayers() {
    const { gl } = this;
    gl.deleteTexture(this.filmMap || null);
    gl.deleteTexture(this.shadeFace || null);
    gl.deleteTexture(this.undertow || null);
    for (const layer of this.layers) this.releaseLayer(layer);
  }
  setPlatformPaint(source) {
    const {gl}=this;
    this.deckUploads.update(source,(x,y,bytes)=>{
      gl.bindTexture(gl.TEXTURE_2D,this.deckTexture);
      gl.texSubImage2D(gl.TEXTURE_2D,0,x,y,PAINT_TILE,PAINT_TILE,gl.RGBA,gl.UNSIGNED_BYTE,bytes);
    });
  }
  setBowlPaint(source, drop, darkness) {
    const {gl}=this;
    this.bowlUploads.updateMetal(source,(x,y,bytes,width,height,glow)=>{
      gl.bindTexture(gl.TEXTURE_2D,this.bowlTexture);
      gl.texSubImage2D(gl.TEXTURE_2D,0,x,y,width,height,gl.RGBA,gl.UNSIGNED_BYTE,bytes);
      if (glow) {
        gl.bindTexture(gl.TEXTURE_2D,this.glowTexture);
        gl.texSubImage2D(gl.TEXTURE_2D,0,x/4,y/4,width/4,height/4,gl.RED,gl.UNSIGNED_BYTE,glow);
      }
    }, drop, darkness);
  }
  destroy() {
    const { gl } = this;
    this.resident?.destroy(); this.resident = null;
    gl.deleteTexture(this.deckTexture);
    gl.deleteTexture(this.bowlTexture);
    gl.deleteTexture(this.glowTexture);
    this.canvas.removeEventListener('webglcontextlost', this.lost);
    clearTimeout(this.watching);
    for (const { resolve } of this.fences) resolve();
    this.fences = [];
    this.releaseLayers();
    gl.deleteTexture(this.mirrorTexture);
    if (this.portalTexture) gl.deleteTexture(this.portalTexture);
    gl.deleteProgram(this.fusionProgram.made);
    gl.deleteProgram(this.gooProgram.made);
    gl.deleteFramebuffer(this.lightFrame);
    gl.deleteVertexArray(this.lightArray); gl.deleteProgram(this.lightProgram.made); gl.deleteBuffer(this.lightBuffer);
    gl.deleteVertexArray(this.strokeArray); gl.deleteProgram(this.strokeProgram.made); gl.deleteBuffer(this.strokeBuffer);
    gl.deleteTexture(this.pictures);
    for (const buffer of [this.buffer, this.uvBuffer, this.cover]) gl.deleteBuffer(buffer);
    gl.getExtension('WEBGL_lose_context')?.loseContext();
  }
}
