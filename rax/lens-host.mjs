import { returnShader, seaVertexShader, seaWireShader } from './sea-return.mjs';
import { lensScales } from './screen-lod.mjs';
import { rocketWaveShader } from './rocket-wave.mjs';
import { gradeShader } from './lens-grade.mjs';
import { eyePasses, fusionShader, fusionParams, eyeVertexWGSL } from './eye-fusion.mjs';
import { binocularShader } from './binocular.mjs';
import { blueprintInk, outlineShader } from './outline.mjs';
import { strokeWGSL } from './hud-strokes.mjs';
// 🔭 The lens, done to the finished picture on the card.
// The world is drawn flat (a pinhole's picture, wider than the screen) into
// a texture; then one triangle over the screen looks each pixel up in it
// through a wide lens (the stereographic one: a thing at angle a from the
// middle lies 2 tan(a/2) out, not tan(a)), so the middle is as it was, the
// edges are drawn in and nothing there is pulled long. Because the picture
// is whole before it is bent, things that lie on one another stay in order:
// no holes, no shadows out of place. The HUD is drawn after, straight.
//
// This is the shared host (xbox/live/scene3d-webgpu.mjs) with two passes in
// place of its one; that file is not touched. What is HUD is told by depth:
// the view writes its overlays a whole unit nearer than anything in the
// world (z below -0.5 in the stream; project.mjs `under`).
export { unlens, lensWide } from './planet.mjs';
import { DECK_COUNT, DECK_MIRROR_LAYER, flagstoneLightShader, ballRubberShader } from './platform-material.mjs';
import { stoneShader, noStones, STONE_VECTORS } from './glow-stones.mjs';
import { bowlLightShader, unlit } from './bowl-light.mjs';
import { blackoutShader, darkOff, BEAM_SLOTS } from './blackout-light.mjs';
import { LIGHT_FLOATS } from './light-volume.mjs';
import { lightWGSL, padShader, PAD_UV } from './light-shader.mjs';
import { flagstoneGroundShader } from './flagstones.mjs';
import { groundScaleShader } from './bowl-surface.mjs';
import { BowlUploads, sprayShader, PAINT_VECTORS, bowlInkShader, glowShader, GLOW_SIZE } from './bowl-texture.mjs';
import { PAINT_SIZE, PAINT_TILE, BOWL_SIZE, BOWL_SPAN } from './bowl-paint.mjs';
import { WebGPUOskiewarScene3D } from './engine/scene3d-webgpu.mjs';
import { portalSize, reflectionSize } from './marble-mirror.mjs';
import { BOWL_COURT, marbleNormalShader } from './skate-bowl.mjs';
import { GooPass, gooShader } from './goo.mjs';
import { SnowPass, snowShader } from './snow-sim.mjs';
import { glassShader, FULL } from './glass.mjs';
import { oceanShader, dropletShader } from './bowl-ship.mjs';
import { GLASS_SURFACE, PORTAL_SURFACE, OCEAN_SURFACE, GLOSS_SURFACE, SCALE_SURFACE, FUR_SURFACE, finishShader } from './skin.mjs';
import { lifeShader } from './pool-shader.mjs';
import { furShader } from './fur-shader.mjs';
import { flowerShader } from './flower-shader.mjs';
import { BANK_LAYER } from './bank-reflection.mjs';
import { Resident, RESIDENT_VERTEX } from './resident.mjs';
import { cloudShader } from './smoke.mjs';
// ☀️ Whether the world's faces are lit by the sun and the sky as real ones are (sunlit, below), which they are; ?lit=0 shows the light the painter gave them and nothing more. Read once, when the page loads: the shaders are built with it in them.
export const LIT = typeof location !== 'undefined' && new URLSearchParams(location.search).get('lit') !== '0';
const MASK = 'rgba8unorm'; // 📺 the screens' mask: 1 on a screen's pixel, 0 elsewhere; 🌫️ and beside it how near the pixel's surface is (the root of half of 1/z: 0 is far off, 1 half a metre)
// 🖼️ Textures: one array of square layers, each holding one picture (a
// painting, a KidLisp piece's frame) at up to TEXTURE_SIZE a side, from its
// top-left corner; `scale` says how much of the layer it fills, so a small
// picture is not stretched up to be stored. textures.mjs hands the layers out.
export const TEXTURE_SIZE = 256, TEXTURE_LAYERS = 64;

// (zoom: 1 for the whole picture; for the middle one, drawn larger, how many times.)
const world = `
// ✨ (After zoom, what metal shines by; see metallic. metal: the texture layer that is metal this frame, -1 for none. scale, shift: a place in the picture is a tangent off the eye's line times scale, plus shift. up, lamp: the world's up and the way to the sun or moon, as the eye has them (x right, y up, z ahead). sky: its colour, and in its fourth number how strong the lamp is.)
struct Layer { zoom: f32, metal: f32, scale: vec2f, up: vec3f, shiftX: f32, lamp: vec3f, shiftY: f32, sky: vec4f, detailCenter: vec2f, asleep: f32, roof: f32, cone: vec4f, zenith: vec4f, east: vec4f, portalHead: vec4f, portalFoot: vec4f, portalMap: vec4f, flagstone: f32, daylight: f32, blueprint: f32, seaBend: f32, glassCrop: vec4f, seaEye: vec4f, washMix: f32, paperLens: f32, paperEdge: vec2f, flakeTime: f32, midnight: f32, gameLight: f32, goalWave: f32, ballLight: vec4f, paintFx: array<vec4f,${PAINT_VECTORS}>, soft: vec4f, stones: array<vec4f,${STONE_VECTORS}>, blackout: array<vec4f,${BEAM_SLOTS}> }
@group(0) @binding(0) var<uniform> layer: Layer;
@group(0) @binding(1) var pixel: sampler;
@group(0) @binding(2) var pictures: texture_2d_array<f32>;
struct Scales { each: array<vec4f, ${TEXTURE_LAYERS}> }
@group(0) @binding(3) var<uniform> scales: Scales;
@group(0) @binding(4) var mirrorPicture: texture_2d<f32>;
@group(0) @binding(5) var bowlPigment: texture_2d<f32>;
@group(0) @binding(6) var deckPigment: texture_2d<f32>;
@group(0) @binding(7) var<uniform> deckRows: array<vec4f,36>;
@group(0) @binding(8) var glowMap: texture_2d<f32>;
@group(0) @binding(9) var glowFilter: sampler;
@group(0) @binding(10) var portalPicture: texture_2d<f32>;
struct Vertex { @builtin(position) position: vec4f, @location(0) color: vec3f, @location(1) tex: vec4f, @location(2) at: vec2f, @location(3) edge: vec3f, @location(4) wave: f32 }
${seaVertexShader(true)}
${eyeVertexWGSL}
@vertex fn vertex(@builtin(vertex_index) id: u32, @location(0) position: vec3f, @location(1) color: vec3f, @location(2) tex: vec4f) -> Vertex {
  var out: Vertex;
  let bent = bendSea(position.xy, tex);
  out.wave = bent.z;
  out.position = vec4f((projectEye(bent.xy, tex.z) - layer.detailCenter) * layer.zoom, position.z * .5 + .5, 1.);
  if (position.z < -.5) { out.position = vec4f(2., 2., 2., 1.); } // the HUD's: not in the world's picture
  out.color = color;
  out.tex = tex;
  let corner = id % 3u;
  out.edge = vec3f(select(0.,1.,corner == 0u), select(0.,1.,corner == 1u), select(0.,1.,corner == 2u));
  out.at = position.xy; // (the place in the whole picture, whichever of the two is being drawn)
  return out;
}
// ☀️ A face lit by the sun and the sky as a real one is (LIT, above), over the light its painter gave it. The colour
// that comes is taken as what the face is made of; the face's own normal is its plane's (the place's slopes across
// the picture, as metallic's is, below); the sun falls on it by the cosine and glances off it as off a rough thing
// that is not metal (GGX, a twenty-fifth mirrored face on, all of it edge on), the sky lights it from above and the
// lit ground from below, and what the mirror share takes the matte share does not get. All of it is worked in
// light's own measure and brought back to the screen's by a film curve. The fourth number is how much of the
// face's brightness is the sky's and the ground's alone: what is left of it in a shadow (the lens: shadeAt).
fn filmic(x: vec3f) -> vec3f { return clamp(x * (2.51 * x + .03) / (x * (2.43 * x + .59) + .14), vec3f(0.), vec3f(1.)); }
// (🧵 A soft face, cloth, flesh, bone or a smooth object, is shaded round by the page, corner by corner (view.mjs fleshShade), and its triangles' own flat faces would show through that as facets and a plastic gleam (2026-12-19, @jeffrey: "the characters look too plasticy / there is no more smooth shading on them"): it takes the sun and the sky evenly, matte, and keeps the page's roundness.)
// (curve: the bowl's own bend at a stone of its bank, or nothing: platform-material.mjs flagstoneLightShader.)
fn sunlit(c: vec3f, place: vec3f, dx: vec3f, dy: vec3f, curve: vec3f, soft: bool) -> vec4f {
  var n = normalize(cross(dx, dy) + vec3f(0., 0., 1e-12));
  if (dot(n, place) > 0.) { n = -n; }
  n = normalize(mix(n, curve, smoothstep(.91, .97, dot(n, curve))));
  let v = -normalize(place);
  let l = normalize(layer.lamp);
  let matter = pow(clamp(c, vec3f(0.), vec3f(1.)), vec3f(2.2));
  let power = layer.sky.a;
  let high = clamp(dot(l, layer.up), 0., 1.);
  let sun = mix(vec3f(1., .62, .38), vec3f(1., .96, .90), smoothstep(0., .45, high)) * power * power * 2.3 * smoothstep(-.02, .08, dot(l, layer.up));
  let nl = max(dot(n, l), 0.);
  let nv = max(dot(n, v), .001);
  let h = normalize(l + v);
  let nh = max(dot(n, h), 0.);
  let rough = .62;
  let a2 = rough * rough * rough * rough;
  let spread = nh * nh * (a2 - 1.) + 1.;
  let k = (rough + 1.) * (rough + 1.) / 8.;
  let hidden = (nl / (nl * (1. - k) + k)) * (nv / (nv * (1. - k) + k));
  let mirror = .04 + .96 * pow(1. - max(dot(h, v), 0.), 5.);
  let glance = a2 / (3.14159265 * spread * spread) * hidden * mirror / (4. * nl * nv + .0001);
  let direct = select(((1. - mirror) * matter + vec3f(glance) * 3.14159265) * sun * nl, matter * sun * .6, soft);
  // (The sky is never less than a dusk's worth: a night, or a room the sky's colour does not reach, is dim and not black.)
  let above = max(pow(mix(layer.sky.rgb, layer.zenith.rgb, .5), vec3f(2.2)) * (.55 + .45 * power), vec3f(.20, .22, .27));
  let below = vec3f(.16, .15, .14) * (sun * high + above * .5);
  let edge = .04 + .96 * pow(1. - nv, 5.) * (1. - rough);
  let r = reflect(-v, n);
  let around = mix(below, above, smoothstep(-.25, .35, dot(r, layer.up)));
  let ambient = select((1. - edge) * matter * mix(below, above, dot(n, layer.up) * .5 + .5) + edge * around, matter * mix(below, above, .62), soft);
  let whole = pow(filmic((direct + ambient) * .78), vec3f(1. / 2.2));
  let shaded = pow(filmic(ambient * .78), vec3f(1. / 2.2));
  let grey = vec3f(.2126, .7152, .0722);
  return vec4f(whole, clamp(dot(shaded, grey) / max(dot(whole, grey), .0001), .02, 1.));
}
// ✨ Metal (a gun: view.mjs MATERIAL.metal). 2026-11-29: it wore a brushed picture and nothing more, so it was grey card; now it shines.
// No normal comes with a triangle, and none is needed: across a flat face 1/z runs straight over the picture, so its slope there and its value here give the face's plane, and the plane's normal, exact, from numbers already at hand (slope is taken by the caller, outside any branch, as WGSL asks).
// What the face mirrors is not a picture of the world but three bands of it: dark ground, a bright line at the horizon, the sky's own colour above; the lamp is three hard rings, and one thin streak lies across the face where the mirrored ray and the place agree, so it slides as the gun bobs or turns. All of it is stepped, not smooth: this is painted metal, not chrome. The brushed picture's light and dark tilt the face a little, so the steps' edges are ragged along the brushing.
fn metallic(c: vec3f, grain: f32, at: vec2f, near: f32, slope: vec2f) -> vec3f {
  let p = (at - vec2f(layer.shiftX, layer.shiftY)) / layer.scale;
  let g = slope * layer.scale;
  let face = -normalize(vec3f(g, near - dot(p, g)) + vec3f(0., 0., 1e-9));
  let n = normalize(face + vec3f(.1, .22, 0.) * (grain - .8));
  let v = normalize(vec3f(p, 1.));
  let r = reflect(v, n);
  let band = floor(dot(r, layer.up) * 4. + .5) / 4.;
  let above = band > -.01;
  let sky = layer.sky.rgb;
  let power = layer.sky.a;
  // (What is mirrored is added, not only multiplied in: a gun is dark, and a dark thing times anything is still dark.)
  let e = select(mix(.55, .85, smoothstep(-1., 0., band)), mix(1.3, 1., smoothstep(0., .75, band)), above);
  let mirrored = select(sky * mix(.08, .3, smoothstep(-1., 0., band)), mix(sky * .5 + .5 * power, sky, smoothstep(0., .5, band)), above);
  var m = c * e + mirrored * .26;
  let s = max(dot(r, layer.lamp), 0.);
  m += vec3f(1., .97, .9) * power * (step(.9, s) * .16 + step(.97, s) * .24 + step(.995, s) * .4);
  // (The streak and the rim are the flat face's, so they are clean lines; only the bands and the rings are ragged.)
  let run = fract(dot(reflect(v, face), vec3f(1.3, .9, .4)) * 1.5 + (p.x + p.y) * 1.25);
  m += (step(run, .02) * .35 + step(run, .06) * .12) * (.4 + .6 * power);
  m += sky * .3 * step(.72, 1. - max(dot(-v, face), 0.)); // (a face seen nearly edge on takes the sky)
  return clamp(m, vec3f(0.), vec3f(1.));
}
// 🫧 A red over 1.5 marks a thing seen through (view.mjs adds 2 to it, and
// draws it after everything else in the world): it is laid a little under
// half over what is already there. 🌫️ And a red of 4 and up says how much
// (smoke: view.mjs): 2k is added for k of 2 to 9, and it is laid (k - 1)
// eighths over, so a thing may be anywhere from a breath to solid.
// 📺 A green over 3.5 marks a screen's pixel (project.mjs lifts it by 4): its
// colour goes to the picture and a 1 to the second picture, the screens' mask,
// so the lens can glaze screens and grade the rest of the world apart.
struct Painted { @location(0) color: vec4f, @location(1) screen: vec4f }
// 🖼️ A blue over 7.5 marks a textured shape (project.mjs lifts it by 8): the
// texture's pixel there, times the corner colours' blend (white shows it as
// it is). Its place came as u/z, v/z and 1/z, each run straight across the
// picture, so dividing gives it back true to the perspective. A clear pixel
// is not drawn at all, so a painting's empty parts are holes.
${flagstoneLightShader(true)}
${bowlLightShader(true)}
${blackoutShader(true)}
${padShader(true)}
${flagstoneGroundShader(true)}
${groundScaleShader(true)}
${ballRubberShader(true)}
${marbleNormalShader(true)}
${sprayShader(true)}
${finishShader(true)}
${flowerShader(true)}
${lifeShader(true)}
${furShader(true)}
fn throughPortal(at: vec2f, invZ: f32) -> bool {
  let ray = at * layer.portalMap.xy + layer.portalMap.zw;
  let axis = layer.portalFoot.xy - layer.portalHead.xy;
  let t = clamp(dot(ray-layer.portalHead.xy,axis)/max(dot(axis,axis),1e-9),0.,1.);
  let body = mix(layer.portalHead,layer.portalFoot,t);
  let radius = body.z * (1. + .35 * 4. * t * (1.-t));
  // A fixed grid in the undistorted view gives both foveal layers the same feather.
  let cell = vec2u(vec2i(floor(ray * 180.))) & vec2u(3u);
  let rank = ((cell.x ^ cell.y) & 1u)*8u + (cell.y & 1u)*4u + (((cell.x ^ cell.y) >> 1u) & 1u)*2u + (cell.y >> 1u);
  return invZ > body.w && distance(ray,body.xy) < radius*(.91+.19*(f32(rank)+.5)/16.);
}
${gooShader}
${snowShader}
${glassShader(true)}
${cloudShader(true)}
${oceanShader(true)}
${seaWireShader(true)}
${bowlInkShader(true)}
${glowShader(true)}
${stoneShader(true)}
// With no cutouts the card can reject hidden stone before running its shader.
override cutouts: bool = true;
@fragment fn fragment(in: Vertex) -> Painted {
  var deposited = 0.;
  var emission = vec2f(0.);
  var pane = vec4f(0.);
  var c = in.color;
  var out: Painted;
  out.screen = vec4f(0.);
  var wireWidth = vec3f(0.);
  if (layer.seaBend > 0.) { wireWidth = fwidth(in.edge); }
  let slope = vec2f(dpdx(in.tex.z), dpdy(in.tex.z)) / vec2f(dpdx(in.at.x), dpdy(in.at.y)); // ✨ (how 1/z runs across the picture: metallic's, taken here because a slope may not be asked for inside a branch)
  let invZ = max(in.tex.z, 1e-6);
  let eyePoint = vec3f((in.at-vec2f(layer.shiftX,layer.shiftY))/layer.scale,1.)/invZ;
  let stoneDX = dpdx(eyePoint); let stoneDY = dpdy(eyePoint);
  let uvDX = dpdx(in.tex.xy/invZ); let uvDY = dpdy(in.tex.xy/invZ);
  // A shallow lit lip on broad facets. Subpixel triangles keep their material.
  var bevel = 0.;
  var curve = vec3f(0.);
  if (layer.asleep > .5) {
    let dx = dpdx(in.edge);
    let dy = dpdy(in.edge);
    let width = max(abs(dx) + abs(dy), vec3f(.0001));
    let edge = in.edge / width;
    let i = select(select(2, 1, edge.y < edge.z), 0, edge.x <= min(edge.y, edge.z));
    let facing = (.45 * dx[i] + .55 * dy[i]) / width[i];
    bevel = facing * (1. - smoothstep(.12, 1.35, edge[i])) * smoothstep(4., 12., 1. / width[i]);
    if (in.tex.w < -1.5) { bevel = 0.; } // Smooth material shares its normal across this edge.
  }
  if (layer.blueprint > .5) {
    // Perpendicular distance keeps diagonals as thin as axial edges.
    // Two adjacent faces share a single pixel of coverage.
    let dx = dpdx(in.edge);
    let dy = dpdy(in.edge);
    let span = inverseSqrt(max(dx*dx + dy*dy, vec3f(1e-8)));
    let edge = in.edge * span;
    // layer.blueprint is the wire's width in picture texels: one prompt pixel, however finely the picture is drawn.
    let line = 1. - smoothstep(0., layer.blueprint, min(edge.x, min(edge.y, edge.z)));
    let weight = smoothstep(2. * layer.blueprint, 6. * layer.blueprint, min(span.x, min(span.y, span.z)));
    let fade = .26 + .74 * smoothstep(.002, .09, in.tex.z);
    // 🫧 Soft forms under the paper, not a net of wires: each face is filled, lighter where it faces the eye (its depth barely changes across a prompt pixel) and darker where it turns away, and its edges are only a faint seam.
    let turn = length(vec2f(dpdx(in.tex.z), dpdy(in.tex.z))) * layer.blueprint / max(in.tex.z, 1e-6);
    let form = .04 + .26 * (1. - smoothstep(0., .012, turn));
    let ink = fade * (form + .1 * line * weight);
    // Only the piece of the world under the lifted corner keeps its
    // materials. Apply the forward lens here so the crease stays straight.
    let ray = in.at / layer.scale;
    let warp = mix(1., 2. / (1. + sqrt(1. + dot(ray,ray))), layer.paperLens);
    if (dot(in.at,layer.paperEdge) * warp < 1.) {
      out.color = vec4f(mix(layer.sky.rgb, vec3f(${blueprintInk}), ink), 1.);
      return out;
    }
  }
  if (c.g > 7.5) {
    c.g -= 8.;
    if (c.r >= 0. && c.r <= 1.5 && c.g < 3.5 && layer.portalHead.w > 0.) {
      if (cutouts && throughPortal(in.at, in.tex.z)) { discard; }
    }
  }
  // The aperture writes normal world depth, but the eye focuses through
  // it. Its light came from the far side. Grade it once with this scene.
  if (in.tex.w == ${PORTAL_SURFACE}.) {
    let far = textureSampleLevel(portalPicture, pixel, in.tex.xy, 0.);
    out.color = vec4f(mix(far.rgb, c, in.tex.z), 1.);
    out.screen = vec4f(.45,0.,.08,0.);
    return out;
  }
  if (c.r < -8.) {
    out.color = cloudPixel(c.r, c.gb, in.position.xy);
    if (cutouts && out.color.a <= 0.) { discard; }
    // Fire emits through the haze. Cool smoke and spray still take the sky tint.
    out.screen.r = step(.06, out.color.r - out.color.b);
    let nv = sqrt(clamp(in.tex.z * select(.5,.05,layer.cone.x!=0.), 0., 1.));
    out.screen.g = floor(nv * 255.) / 255.;
    out.screen.a = (nv - out.screen.g) * 255.;
    return out;
  }
  let matchInk = c.b > 15.5;
  if (matchInk) { c.b -= 16.; }
  var pictureAlpha = 1.;
  let textured = c.b > 7.5;
  if (textured) { c.b -= 8.; }
  // ✏️ A blue over 3.5 (under the texture's 8) is a shape the lens rings: a 1 in the mask's third number, and round it the lens draws a line.
  if (c.b > 3.5) { c.b -= 4.; out.screen.b = 1.; }
  // 🔭 A blue over 1.5 (under the ring's 4): a thing the drone's scan leaves in its own colours: .4 in the mask's third number (1 is a ring).
  if (c.b > 1.5) { c.b -= 2.; if (out.screen.b < .5) { out.screen.b = .4; } }
  if (matchInk) { out.screen.b = select(.64,.82,out.screen.b > .5); }
  if (c.g > 3.5) { c.g -= 4.; out.screen.r = 1.; }
  if (textured) {
    var uv = in.tex.xy / max(in.tex.z, 1e-6);
    let at = i32(in.tex.w + .5);
    let bowl = at == i32(layer.roof) && uv.x > 2.5;
    let stone=at==i32(layer.east.w);
    let walk=at==i32(layer.stones[0].x);
    let slab=clamp(i32(floor(uv.x*.5)),0,8);
    let paintUV=vec2f(uv.x-2.*f32(slab),uv.y);
    if (stone) { let meters=deckRows[27+slab]; uv=(meters.xz*paintUV+meters.yw)*.52; bevel=0.; }
    if (bowl) { uv.x -= 4.; }
    if (at == i32(layer.roof)) { bevel = 0.; } // The flat roof has no crease at its triangle boundaries.
    let s = scales.each[clamp(at, 0, ${TEXTURE_LAYERS - 1})].xy;
    // (0 … 1 is the picture once, edges included; past it, it repeats.)
    var t = uv;
    if (any(uv < vec2f(-.001)) || any(uv > vec2f(1.001))) { t = fract(uv); }
    if (walk) { t = fract(uv*.5); bevel=0.; }
    t = clamp(t, vec2f(0.), vec2f(1.));
    let tex = textureSampleLevel(pictures, pixel, t * s, clamp(at, 0, ${TEXTURE_LAYERS - 1}), 0.);
    let ball = uv.x < -62. && uv.x > -65. && uv.y < -62. && uv.y > -65.;
    if (cutouts && !ball && tex.a < .5) { discard; }
    let flatMaterial = layer.daylight > .5 && out.screen.r < .5;
    if (c.r>1.5 && uv.x>=-96. && uv.x<=-93. && uv.y>=-96. && uv.y<=-93.) {
      // Keep in step with the glass and LED pitch in lens-host-gl.mjs.
      out.screen.r=1.; c=tex.rgb; pictureAlpha=.36;
      if (uv.x < -94.5) {
        let pitch=vec2f(160.,80.);
        let footprint=max(length(uvDX*pitch),length(uvDY*pitch));
        let led=1.-smoothstep(.31,.51,length(fract(t*pitch)-vec2f(.5)));
        let cover=mix(led,.62,smoothstep(.16,.68,footprint));
        pictureAlpha=.16+cover*(.49+.24*dot(c,vec3f(.21,.72,.07)));
        c=min(vec3f(1.),c*(1.06+.22*cover));
      }
      pictureAlpha*=1.-.91*smoothstep(.14,.33,invZ);
    } else if (ball) {
      let grain = rubber(uv,uvDX,uvDY,stoneDX,stoneDY,eyePoint,layer.lamp);
      c = min(vec3f(1.),c*mix(vec3f(.18,.08,.30),tex.rgb,tex.a)*grain);
      bevel = 0.;
    } else {
      c *= select(tex.rgb, (vec3f(.70) + .48*tex.rgb - .31*dot(tex.rgb,vec3f(.2126,.7152,.0722))), flatMaterial);
    }
    if (layer.daylight < .5 && all(abs(uv-vec2f(${PAD_UV}))<vec2f(.501))) {
      c=lacquerPad(c,uv,cross(stoneDX,stoneDY),eyePoint,layer.lamp,max(length(uvDX),length(uvDY)));
      bevel=0.;
    }
    if (layer.daylight < .5 && at == i32(layer.flagstone)) {
      let hu = textureSampleLevel(pictures,pixel,fract(uv+vec2f(1./256.,0.))*s,at,0.).a-tex.a;
      let hv = textureSampleLevel(pictures,pixel,fract(uv+vec2f(0.,1./256.))*s,at,0.).a-tex.a;
      let relief = vec2f(hu,hv)*6.4*(1.-smoothstep(.008,.035,max(length(uvDX),length(uvDY))));
      let mapped = flagstoneGround(uv);
      curve = marbleNormal(mapped*groundScale(length(mapped))/15., vec3f(0.), layer.up, layer.east.xyz);
      c *= flagstoneLight(stoneDX,stoneDY,eyePoint,vec2f(dot(relief,uvDX),dot(relief,uvDY)),curve,layer.up,layer.lamp,layer.sky.a,layer.sky.rgb);
      bevel = 0.;
    }
    if (layer.daylight < .5 && at == i32(layer.roof) && layer.sky.a > 0.) {
      let ray = normalize(vec3f((in.at - vec2f(layer.shiftX, layer.shiftY)) / layer.scale, 1.));
      let pos = (in.at - vec2f(layer.shiftX,layer.shiftY)) / layer.scale;
      let grad = slope * layer.scale;
      let face = normalize(vec3f(grad, in.tex.z - dot(pos, grad)) + vec3f(0.,0.,1e-9));
      var surface = uv;
      if (bowl) { surface *= groundScale(length(uv)*15.); }
      let normal = marbleNormal(surface, face, layer.up, layer.east.xyz);
      let reflected = reflect(ray, normal);
      let height = clamp(dot(reflected, layer.up), 0., 1.);
      let skyColor = mix(layer.sky.rgb, layer.zenith.rgb, smoothstep(.02, .85, height));
      let grazing = 1. - clamp(abs(dot(ray, normal)), 0., 1.);
      let fresnel = .11 + .48 * pow(grazing, 4.);
      let glint = pow(max(dot(reflected, layer.lamp), 0.), 110.);
      let lampColor = mix(vec3f(.65,.76,1.), vec3f(1.,.89,.67), step(.75,layer.sky.a));
      var environment = skyColor;
      var polish = fresnel;
      let radius = length(surface)*15.;
      if (layer.zenith.a > .5 && bowl && radius > ${BOWL_COURT}) {
        let hit=textureSampleLevel(pictures, pixel, clamp(surface*(15./28.)+.5,vec2f(0.),vec2f(1.)), ${BANK_LAYER}, 0.);
        environment=mix(skyColor,hit.rgb,hit.a);
        polish=mix(fresnel,.54+.28*pow(grazing,3.),hit.a);
      } else if (layer.zenith.a > .5) {
        let v = reflect(reflected, layer.up);
        let p = v.xy / max(.001,v.z) * layer.scale + vec2f(layer.shiftX,layer.shiftY);
        let coverage = smoothstep(0.,.075,1.-max(abs(p.x),abs(p.y))) * step(.001,v.z);
        let scene = textureSampleLevel(mirrorPicture, pixel, clamp(p*vec2f(.5,-.5)+.5, vec2f(0.), vec2f(1.)), 0.).rgb;
        environment = mix(skyColor, scene, coverage);
        polish = mix(fresnel, .54 + .28 * pow(grazing, 3.), coverage);
      }
      c = mix(c, environment, polish) + lampColor * (.34 * layer.sky.a * glint);
    }
    // ✨ (Not what is seen through or a screen's: their marks are in the colour and would be lost.)
    if (stone) {
      let i=3*slab;
      let p=vec3f(paintUV,1.);
      let depth=dot(deckRows[i+2].xyz,p);
      let ray=normalize(vec3f((in.at-vec2f(layer.shiftX,layer.shiftY))/layer.scale,1.));
      if (layer.daylight < .5 && depth>.05 && deckRows[i].w>.5) {
        let ndc=vec2f(dot(deckRows[i].xyz,p),dot(deckRows[i+1].xyz,p))/depth;
        let cover=smoothstep(0.,.08,1.-max(abs(ndc.x),abs(ndc.y)));
        let q=clamp(ndc*vec2f(.5,-.5)+.5,vec2f(.006),vec2f(.994));
        let index=slab+${DECK_MIRROR_LAYER};
        let blur=.004+(1.-tex.g)*.006;
        let scene=(textureSampleLevel(pictures,pixel,q+vec2f(blur,0.),index,0.).rgb+
          textureSampleLevel(pictures,pixel,q-vec2f(blur,0.),index,0.).rgb+
          textureSampleLevel(pictures,pixel,q+vec2f(0.,blur),index,0.).rgb+
          textureSampleLevel(pictures,pixel,q-vec2f(0.,blur),index,0.).rgb)*.25;
        let grazing=1.-abs(dot(ray,layer.up));
        c=mix(c,scene,cover*(.10+.18*grazing*grazing));
      }
      let sun=pow(max(dot(reflect(ray,layer.up),layer.lamp),0.),24.);
      if (layer.daylight < .5) { c+=mix(vec3f(.65,.76,1.),vec3f(1.,.89,.67),step(.75,layer.sky.a))*layer.sky.a*sun*(.095+.045*tex.g); }
      let paint=textureSampleLevel(deckPigment,pixel,paintUV,0.);
      c=mix(c,paint.rgb,paint.a);
    }
    if (bowl || walk || at == i32(layer.flagstone)) {
      let mapped = select(flagstoneGround(uv), uv * 15., bowl);
      let ground = mapped * groundScale(length(mapped));
      c = poolPatina(ground,c);
      let coord = clamp(mapped/${BOWL_SPAN}+.5,vec2f(.5/${BOWL_SIZE}.),vec2f(1.-.5/${BOWL_SIZE}.)) * vec2f(1.,.5);
      var paint = textureSampleLevel(bowlPigment,pixel,coord+vec2f(0.,select(0.,.5,layer.washMix == 1.)),0.);
      let flakes = (i32(round(paint.a*255.)) & 1)==1;
      if (layer.washMix > 0. && layer.washMix < 1. && paint.a > 0.) {
        paint = mix(paint,textureSampleLevel(bowlPigment,pixel,coord+vec2f(0.,.5),0.),layer.washMix);
      }
      if (flakes && paint.a > .01) {
        paint = vec4f(lacquer(paint.rgb,mapped,eyePoint,cross(stoneDX,stoneDY),layer.lamp,layer.flakeTime),paint.a);
      }
      if (layer.paintFx[0].y > .5 || layer.paintFx[0].z < 1.) {
        paint = bowlInk(ground,dot(eyePoint,layer.up),coord,paint);
        if (layer.paintFx[0].z < 1.) { deposited = smoothstep(0.,.52,paint.a); }
      }
      emission = phosphor(coord,paint,layer.washMix);
      if (walk) {
        pane=glowStone(ground,tex.rgb,1.4*max(length(uvDX),length(uvDY)));
        c=pane.rgb;
      }
      c=mix(c,paint.rgb,paint.a);
      if (walk) { pane=vec4f(c*(.24+1.24*tex.a),pane.w); }
      else if (at==i32(layer.flagstone) && layer.stones[0].z>.5) { pane=songPane(floor(uv.y/32.+.5),c); }
    }
    if (layer.daylight < .5 && at == i32(layer.metal) && c.r < 1.5 && out.screen.r < .5) { c = metallic(c, tex.g, in.at, in.tex.z, slope); }
    // Surface tags stay below both scan (.2) and outline (.5) thresholds.
    if (out.screen.b == 0.) {
      if (stone || walk || at == i32(layer.flagstone)) { out.screen.b = .04; }
      if (at == i32(layer.metal)) { out.screen.b = .08; }
    }
  }
  let worldLit = ${LIT} && layer.daylight < .5;
  let flower = flowerSurface(in.tex.w) && c.r < 1.5;
  var flowerShade = 1.;
  if (flower) {
    let bloom = flowerFinish(c, cross(stoneDX, stoneDY), eyePoint, layer.lamp, in.tex.w,
      in.tex.xy/invZ, max(length(uvDX),length(uvDY)), layer.up, layer.sky, worldLit);
    c = bloom.rgb; flowerShade = bloom.a;
  } else if (in.tex.w < ${FUR_SURFACE + .5} && c.r < 1.5) {
    // 🧶 A shell of fur: soft, and see-through where the hair thins (fur-shader.mjs).
    let fur = furFinish(c, cross(stoneDX, stoneDY), eyePoint, layer.lamp, in.tex.w, in.tex.xy/invZ, max(length(uvDX),length(uvDY)),
      fract(52.9829189 * fract(dot(in.position.xy, vec2f(.06711056, .00583715)))));
    if (cutouts && fur.a <= 0.) { discard; }
    c = fur.rgb; pictureAlpha = fur.a;
  } else if (in.tex.w < ${SCALE_SURFACE + .5} && c.r < 1.5) {
    c = lifeFinish(c, cross(stoneDX, stoneDY), eyePoint, layer.lamp, in.tex.w, in.tex.xy/invZ, max(length(uvDX),length(uvDY)));
  } else if (in.tex.w < ${GLOSS_SURFACE + .5} && c.r < 1.5) { c = objectFinish(c, cross(stoneDX, stoneDY), eyePoint, layer.lamp, in.tex.w); }
  // 🪞 The glass (glass.mjs): a mirror, read off the second drawing.
  if (abs(in.tex.w - (${GLASS_SURFACE}.)) < .5) { c = glassPixel(in.tex.xy / invZ, eyePoint, stoneDX, stoneDY, uvDX, uvDY, layer.scale, vec2f(layer.shiftX, layer.shiftY), layer.lamp, layer.sky, layer.glassCrop); }
  let iced = abs(in.tex.w - (${OCEAN_SURFACE}.)) < .5 && c.b < -3.5; // 🧊 (the holiday bowl's sea: bowl-ship.mjs)
  // The ocean shader also discards fragments where the foam breaks up.
  if (cutouts && abs(in.tex.w - (${OCEAN_SURFACE}.)) < .5) { c = oceanPixel(in.tex.xy / invZ, c, eyePoint, layer.up, layer.east.xyz, layer.lamp, layer.sky, layer.zenith.rgb, layer.seaEye.xyz, max(length(uvDX),length(uvDY))); }
  if (layer.seaBend > 0.) {
    let wire = seaWire(c, in.edge, wireWidth, in.wave);
    if (in.tex.w != ${OCEAN_SURFACE}. && c.r < 1.5) { c = mix(wire,c,deposited); }
  }
  if (out.screen.b == 0. && (in.tex.w == ${OCEAN_SURFACE}. || in.tex.w == ${GLASS_SURFACE}.)) { out.screen.b = .08; }
  // 🌫️ How near, in two bytes: the root in the green and the rest of it in the fourth. In one byte the far land came in steps, and the air drew them as stripes (2026-11-30).
  let nv = sqrt(clamp(in.tex.z * select(.5,.05,layer.cone.x!=0.), 0., 1.));
  out.screen.g = floor(nv * 255.) / 255.;
  out.screen.a = (nv - out.screen.g) * 255.;
  out.color = vec4f(c, pictureAlpha);
  if (c.r > 1.5) { let k = floor(c.r * .5 + .25); out.color = vec4f(c.r - 2. * k, c.gb, select((k - 1.) / 8., .42, k < 1.5)); }
  if (out.screen.r < .5 && out.color.a >= .99) {
    out.color = vec4f(out.color.rgb + bevel * (vec3f(.12, .20, .23) + .14 * out.color.rgb), out.color.a);
  }
  if (iced && out.screen.r < .5) { out.screen.r = .27; }
  // ☀️ The face, lit (sunlit, above): not the sky's own dome, a screen, a thing seen through, the glass or the sea, which are light or carry their own. How much of it is not the sun's goes beside the screens' mark, under a half, where the lens's shadow reads it. The court's own lights (below) fall on it after.
  if (layer.blackout[0].x > .5 && out.screen.r < .5) {
    let dark = pumpLight(out.color.rgb,eyePoint,cross(stoneDX,stoneDY),layer.east.xyz,layer.up,layer.seaEye.xyz,layer.blackout[0]);
    out.color = vec4f(dark,out.color.a);
    out.screen.r = .44;
  } else if (worldLit && out.screen.r < .5 && out.color.a >= .99 && invZ > .0008 && abs(in.tex.w - (${GLASS_SURFACE}.)) > .5 && abs(in.tex.w - (${OCEAN_SURFACE}.)) > .5) {
    if (flower) { out.screen.r = flowerShade * .45; }
    else {
      let worn = floor(in.tex.w + .5);
      let s = sunlit(out.color.rgb, eyePoint, stoneDX, stoneDY, curve, in.tex.w < -1.5 || (textured && (worn == layer.soft.x || worn == layer.soft.y || worn == layer.soft.z || worn == layer.soft.w)));
      out.color = vec4f(s.rgb, out.color.a); out.screen.r = s.a * .45;
    }
  }
  if (matchInk && out.screen.b > .73) {
    // Keep the painting clear of its own light. Flash on impact.
    let hit = smoothstep(1.48,1.98,layer.ballLight.w);
    out.color = vec4f(mix(out.color.rgb*1.22+vec3f(.03,.14,.115),vec3f(.96,1.,.94),.87*hit),out.color.a);
  } else if (out.screen.r < .5 && (layer.midnight > 0. || layer.gameLight > 0.)) {
    let p = layer.seaEye.xyz + vec3f(dot(eyePoint,layer.east.xyz),dot(eyePoint,layer.up),dot(eyePoint,cross(layer.up,layer.east.xyz)));
    let stone = textured && i32(in.tex.w + .5) == i32(layer.flagstone);
    // The dome already colours the ink. Let just a little of the court's blue through.
    let night = select(layer.midnight, .20*layer.midnight, flower && worldLit);
    out.color = vec4f(courtLight(out.color.rgb,p,stone,night,layer.gameLight,layer.goalWave,layer.ballLight),out.color.a);
  }
  if (pane.w > 0.) {
    out.color = vec4f(mix(out.color.rgb,pane.rgb,pane.w),out.color.a);
    out.screen.r = mix(out.screen.r,.45,pane.w);
  } else if (layer.stones[0].y > .5 && out.screen.r < .5 && out.color.a >= .99 && invZ > .0008) {
    let p = layer.seaEye.xyz + vec3f(dot(eyePoint,layer.east.xyz),dot(eyePoint,layer.up),dot(eyePoint,cross(layer.up,layer.east.xyz)));
    let light = underLight(p,cross(stoneDX,stoneDY),eyePoint,layer.up);
    out.color = vec4f(out.color.rgb + light*(1.-.68*out.color.rgb),out.color.a);
  }
  if (emission.x + emission.y > 0.) {
    out.color = vec4f(afterglow(out.color.rgb,emission),out.color.a);
    out.screen.r = mix(out.screen.r,.45,emission.x);
  }
  return out;
}
// 🌑 Where a shadow falls the picture's fourth number is put out (it is 1 everywhere else); the lens darkens by it.
// The stencil cover belongs to the whole attachment. Never project
// it from a pupil using a world triangle's UV buffer.
@vertex fn cover(@location(0) p:vec3f) -> @builtin(position) vec4f {
  return vec4f(p.xy, p.z*.5+.5, 1.);
}
@fragment fn shaded() -> Painted { var out: Painted; out.color = vec4f(0.); out.screen = vec4f(0.); return out; }`;
const hud = `
struct Vertex { @builtin(position) position: vec4f, @location(0) color: vec3f }
@vertex fn vertex(@location(0) position: vec3f, @location(1) color: vec3f) -> Vertex {
  var out: Vertex;
  out.position = vec4f(position.xy, (position.z + 1.) * .5 + .5, 1.);
  if (position.z >= -.5) { out.position = vec4f(2., 2., 2., 1.); } // the world's: already on the screen
  out.color = color;
  return out;
}
@fragment fn fragment(in: Vertex) -> @location(0) vec4f { let mark=floor(in.color.r*.5+.25);
  let alpha=select(select(1.,.58,mark==1.),(mark-1.)/8.,mark>=2.);
  return vec4f(in.color.r-2.*mark, select(in.color.g, in.color.g - 4., in.color.g > 3.5), in.color.b, alpha); }`;
// sx, sy: what one unit of tangent is on the screen (the lens's zoom in them);
// wide: how much wider the texture's picture is than the screen's would be flat;
// lens: 0 (none) to 1 (all of it); fovea: how much of the wide picture, from
// its middle out, the sharp texture holds (0: there is none).
// Coordinates and widths are in the 320 × 200 reference view. Depth is
// internal to the eye. The world depth buffer only affects visibility.
const FLOW_DT = 1/120, DRAG = .5;
const LENS_BYTES = 592, MAX_POINTS = 12, STRAND_FLOATS = (2+MAX_POINTS)*4;
const FLOATERS = [
  // opacity, depth, depth change end to end, flexibility, [x,y,radius]...
  [.86,.24,.16,.84,[[39,53,.55],[42,55,1],[43,59,1.4],[42,62,1.2],[39,63,1.1],
    [38,61,.95],[40,59,1.15],[45,60,1.4],[49,64,1],[50,68,.8],[53,70,.5]]],
  [.65,.56,-.26,.72,[[242,154,.7],[246,151,1.3],[248,147,1.5],[247,144,1.1],[247,140,.6]]],
  [.62,.40,0,.66,[[202,27,1.75]]],
  [.37,.66,0,.72,[[205,23,.85]]],
  [.65,.78,-.33,.88,[[263,49,.65],[267,49,1.4],[271,52,2.1],[272,56,2.35],[275,60,1.4],[280,61,.6]]],
  [.48,.63,.1,.72,[[81,160,2.35],[83,158,1.75]]],
  [.35,.55,0,.70,[[78,165,1.2]]],
  [.38,.30,0,.70,[[28,111,1.55]]],
];

function makeStrand([opacity,depth,tilt,flex,points]) {
  const nodes = points.map(([x,y,r],i) => {
    const z = depth + tilt*(i/Math.max(1,points.length-1)-.5);
    const prev = points[i-1], length = prev ? Math.hypot(x-prev[0],y-prev[1]) : 0;
    const fast = 1-Math.exp(-FLOW_DT/(.055+.245*z*(1-.66*DRAG)));
    const slow = 1-Math.exp(-FLOW_DT/(.47+.39*z-.24*DRAG));
    const gain = (.73+.63*z)*(1.20-.51*DRAG);
    const sink = (4.2+4.8*z)*(1.18-.55*DRAG);
    return {x,y,r,z,ox:x,oy:y,length,fast,slow,gain,sink,ux:0,uy:0,vx:0,vy:0};
  });
  const mx = nodes.reduce((a,p)=>a+p.x,0)/nodes.length;
  const my = nodes.reduce((a,p)=>a+p.y,0)/nodes.length;
  const relax = 1-Math.exp(-FLOW_DT*(.26+.42*DRAG-.11*depth));
  const stiffness = 1-Math.exp(-FLOW_DT*(6+9*DRAG)/flex);
  return {nodes,mx,my,relax,stiffness,depth,opacity};
}

function flowStep(strand,dx,dy,energy) {
  const {nodes,mx,my,relax,stiffness} = strand;
  const dt = FLOW_DT;
  // The immediate current follows the turn. The slower return flow persists
  // through reversals. Variation through depth shears the ends of a strand.
  let cx = 0, cy = 0;
  for (const p of nodes) {
    p.ux += p.fast*(dx/dt-p.ux);
    p.uy += p.fast*(dy/dt-p.uy);
    p.vx += p.slow*(p.ux-p.vx);
    p.vy += p.slow*(p.uy-p.vy);
    const u = .25*dx/dt + 1.02*p.ux - .85*p.vx;
    const v = .25*dy/dt + 1.02*p.uy - .85*p.vy;
    const omega = (u*(p.y-100)-v*(p.x-160))*.022;
    p.x += dt*(82*p.gain*u - omega*(p.y-my) + .08*p.gain*(p.x-160)*v);
    p.y += dt*(69*p.gain*v + omega*(p.x-mx) + energy*p.sink + .10*p.gain*(p.y-100)*u);
    cx += p.x;
    cy += p.y;
  }
  cx /= nodes.length;
  cy /= nodes.length;
  // Translate the whole strand at the travel limit on sustained turns.
  const backX = Math.min(30,Math.max(-30,(cx-mx)*(1-relax))) - (cx-mx);
  const backY = Math.min(24,Math.max(-24,(cy-my)*(1-relax))) - (cy-my);
  if (nodes.length === 1) {
    nodes[0].x += backX;
    nodes[0].y += backY;
    return;
  }
  // Fit a soft rotation to the original loop, then constrain lengths
  // independently so the thread can bend without stretching.
  let dot = 0, cross = 0;
  for (const p of nodes) {
    const rx = p.ox-mx, ry = p.oy-my;
    dot += rx*(p.x-cx) + ry*(p.y-cy);
    cross += rx*(p.y-cy) - ry*(p.x-cx);
  }
  const spin = Math.atan2(cross,dot)*Math.exp(-dt*(.92+.8*DRAG));
  const c = Math.cos(spin), s = Math.sin(spin);
  for (const p of nodes) {
    const x = p.ox-mx, y = p.oy-my;
    p.x += (cx+c*x-s*y-p.x)*stiffness + backX;
    p.y += (cy+s*x+c*y-p.y)*stiffness + backY;
  }
  for (let pass=0;pass<5;pass++) for (let j=1;j<nodes.length;j++) {
    const i = pass%2 ? nodes.length-j : j;
    const a = nodes[i-1], b = nodes[i], x = b.x-a.x, y = b.y-a.y;
    const scale = .49*(1-b.length/Math.max(.001,Math.hypot(x,y)));
    a.x += x*scale; a.y += y*scale;
    b.x -= x*scale; b.y -= y*scale;
  }
}

// Keep the fluid on a fixed clock. At high refresh rates save turn deltas
// until the next step. Discard momentum on cuts and under reduced motion.
export class FloaterDrift {
  strands = FLOATERS.map(makeStrand);
  data = new Float32Array(FLOATERS.length*STRAND_FLOATS);
  energy = 0;
  carry = 0;
  dx = 0;
  dy = 0;

  step(lens) {
    const now = lens.time ?? performance.now()/1000;
    const dt = now-this.time;
    this.time = now;
    if (lens.still || !(dt >= 0 && dt < .25)) {
      if (this.moving) {
        for (const {nodes} of this.strands) for (const p of nodes) {
          p.x = p.ox; p.y = p.oy;
          p.ux = p.uy = p.vx = p.vy = 0;
        }
      }
      this.moving = false;
      this.energy = this.carry = this.dx = this.dy = 0;
    } else {
      this.carry += dt;
      this.dx += lens.turnX || 0;
      this.dy += lens.turnY || 0;
      const count = Math.floor((this.carry+1e-6)/FLOW_DT);
      if (count) {
        this.carry -= count*FLOW_DT;
        const turn = Math.hypot(this.dx,this.dy);
        const scale = 1/Math.max(count,turn/.035);
        const dx = this.dx*scale, dy = this.dy*scale;
        if (turn) this.moving = true;
        for (let i=0;this.moving && i<count;i++) {
          this.energy = Math.min(1.45,this.energy*Math.exp(-FLOW_DT*.94)+Math.hypot(dx,dy)*6.8);
          for (const strand of this.strands) flowStep(strand,dx,dy,this.energy);
        }
        this.dx = this.dy = 0;
      }
    }

    const beat = lens.still ? 0 : lens.floaterPulse || 0;
    for (let k=0;k<this.strands.length;k++) {
      const {nodes,opacity,depth} = this.strands[k];
      const base = k*STRAND_FLOATS;
      const pulse = (1.2-2*depth)*beat;
      let left=Infinity, top=Infinity, right=-Infinity, bottom=-Infinity;
      for (let i=0;i<nodes.length;i++) {
        const p = nodes[i], j = base+8+4*i, y = p.y+pulse;
        this.data[j] = p.x; this.data[j+1] = y;
        this.data[j+2] = p.r; this.data[j+3] = p.z;
        left = Math.min(left,p.x-4*p.r); top = Math.min(top,y-4*p.r);
        right = Math.max(right,p.x+4*p.r); bottom = Math.max(bottom,y+4*p.r);
      }
      this.data[base] = left; this.data[base+1] = top;
      this.data[base+2] = right; this.data[base+3] = bottom;
      this.data[base+4] = nodes.length; this.data[base+5] = opacity;
    }
    return this.data;
  }
}

const LENS = `
struct Floater { bounds: vec4f, info: vec4f, points: array<vec4f,${MAX_POINTS}> }
struct Lens { sx: f32, sy: f32, wide: f32, lens: f32, fovea: f32, idle: f32, dither: f32, time: f32, shade: vec3f, glaze: f32, blur: vec2f, focus: f32, dof: f32, haze: vec3f, mist: f32, detailCenter: vec2f, scan: f32, reading: f32, ring: vec4f, flight: f32, qualityLevel: f32, radio: vec2f, screenBounds: vec4f, glassBounds: vec4f, grain: f32, pivot: f32, reach: f32, unit: f32, slide: vec3f, chroma: f32, bang: vec4f, radioSource: vec4f, radioProject: vec4f, warble: array<vec4f, 4>, warbleBass: vec4f, lamp: vec4f, lampColor: vec4f, hudPixel: f32, bokeh: f32, lost: vec2f, daylight: f32, darkOutline: f32, squint: f32, water: f32, poolEye: vec4f, poolR: vec4f, poolU: vec3f, blueprint: f32, poolF: vec3f, radioInner: f32, poolBounds: vec4f, spray: vec2f, worldGlass: f32, firstPerson: f32, crossing: vec4f, pulse: vec2f, sun: f32, foveated: f32, rocketWaves: array<vec4f, 2>, skin: vec4f, eyes: vec4f, shadeFit: vec4f, fibres: array<Floater,${FLOATERS.length}> }
@group(0) @binding(0) var picture: texture_2d<f32>;
@group(0) @binding(1) var nearest: sampler;
@group(0) @binding(2) var<uniform> u: Lens;
@group(0) @binding(3) var middle: texture_2d<f32>;
@group(0) @binding(4) var shadowPoint: sampler;
@group(0) @binding(5) var farMask: texture_2d<f32>;
@group(0) @binding(6) var middleMask: texture_2d<f32>;
@group(0) @binding(7) var atmosphere: sampler;
@group(0) @binding(8) var undertow: texture_2d<f32>;
@group(0) @binding(9) var filmMap: texture_2d<f32>;
fn filament(q:vec2f,k:u32)->f32 {
  let box=u.fibres[k].bounds;
  if(any(q<box.xy)||any(q>box.zw)){return 0.;}
  let info=u.fibres[k].info;
  var a=u.fibres[k].points[0];
  var closest=length(q-a.xy)/a.z;
  var depth=a.w;
  for(var j=1u;j<u32(info.x);j++){
    let b=u.fibres[k].points[j];
    let e=b.xy-a.xy;
    let t=clamp(dot(q-a.xy,e)/max(.001,dot(e,e)),0.,1.);
    let p=mix(a,b,t);
    let d=length(q-p.xy)/p.z;
    if(d<closest){closest=d;depth=p.w;}
    a=b;
  }
  let d=closest;
  // Softer rims for filaments farther from the retina.
  let haze=depth;
  let band=(d-1.)/(1.+.41*haze);
  let center=.48*exp(-2.*d*d)*(1.-.58*haze);
  let halo=.21*exp(-2.*(d-2.1)*(d-2.1))*(1.-.6*haze);
  let shade=exp(-1.85*band*band);
  return .98*info.y*(center+halo-shade)*(1.-.36*haze);
}
// 🌑 A shadow's edge is eased over two picture texels: the stencil's own texel twice and its four diagonal neighbours once (2026-12-20, @jeffrey: "soften the shadow edge in our stenciled / global shadows"). Each is still one whole texel, so supersampled colours do not smear it further. The two slowest quality levels read the one texel.
fn lit(t: texture_2d<f32>, at: vec2f) -> f32 {
  let here = textureSampleLevel(t, shadowPoint, at, 0.).a;
  if (u.qualityLevel >= 2.) { return here; }
  let px = 1. / vec2f(textureDimensions(t));
  return (2. * here + textureSampleLevel(t, shadowPoint, at + px, 0.).a + textureSampleLevel(t, shadowPoint, at - px, 0.).a
    + textureSampleLevel(t, shadowPoint, at + vec2f(px.x, -px.y), 0.).a + textureSampleLevel(t, shadowPoint, at + vec2f(-px.x, px.y), 0.).a) / 6.;
}
fn look(at: vec2f, within: bool) -> vec3f {
  if (within) { return textureSampleLevel(middle, nearest, at, 0.).rgb; }
  return textureSampleLevel(picture, nearest, at, 0.).rgb;
}
// Linear colour only. Depth, screen masks and HUD coordinates stay discrete.
fn glassLook(p: vec2f, within: bool) -> vec3f {
  if (within) { return textureSampleLevel(middle, atmosphere, p, 0.).rgb; }
  return textureSampleLevel(picture, atmosphere, p, 0.).rgb;
}
fn maskAt(at: vec2f, within: bool, filtering: sampler) -> vec4f {
  if (within) { return textureSampleLevel(middleMask, filtering, at, 0.); }
  return textureSampleLevel(farMask, filtering, at, 0.);
}
fn hudRing(ndc:vec2f)->f32 {
  let inner=(ndc-u.detailCenter)/max(.0001,u.fovea);
  let within=u.fovea>0. && max(abs(inner.x),abs(inner.y))<.985;
  let uv=select(ndc,inner,within)*vec2f(.5,-.5)+.5;
  return maskAt(uv,within,shadowPoint).b;
}
fn ringed(at: vec2f, within: bool) -> f32 { return maskAt(at, within, nearest).b; }
fn masked(at: vec2f, within: bool) -> f32 { return maskAt(at, within, nearest).r; }
// ☀️ What a shadow leaves of a pixel. A lit face wrote how much of its brightness is the sky's and the ground's (the world's sunlit: beside the screens' mark, under a half), and keeps that much: the shadow takes the sun's share and no more. Anything else is darkened by the one shade, as it was.
fn shadeAt(at: vec2f, within: bool) -> vec3f {
  let kept = masked(at, within);
  return select(u.shade, vec3f(clamp(kept / .45, 0., 1.)), kept > .004 && kept < .5);
}
// 🌫️ What the eye has of a pixel: smeared along the way the camera turned this frame (u.blur, in the far picture's measure), and out of focus by how far its surface is from the one the eye is on (u.focus is 1 over that distance; u.dof how much of it there is). Nearness is beside the screens' mask.
fn inverseZ(m: vec4f) -> f32 {
  let g = m.g + m.a / 255.;
  return 2. * g * g;
}
fn nearness(at: vec2f, within: bool) -> f32 { return inverseZ(maskAt(at, within, nearest)); }
// 🌫️ How much air is between the eye and a pixel's surface: none nearer than some forty metres, all of it by a kilometre, read straight off the stored root (whose steps are finest far off, where this is wanted). The cleared sky is all air. A screen has none, so it reads at any distance. (2026-11-29, @jeffrey: "i think distant elements could have some depth of field smoothing / atmospheric smoothing too")
${outlineShader(true)}
${returnShader(true)}
fn air(at: vec2f, within: bool) -> f32 {
  let m = maskAt(at, within, atmosphere);
  let g = m.g + m.a / 255.;
  let distance = .5 / max(g * g, .00001);
  return (1. - exp2(-max(distance - 25., 0.) / 160.)) * step(masked(at, within), .5) * u.mist;
}
// 🎥 A film lens (u.bokeh > 0: a film shot's focal length and f-number, view.mjs): the thin lens's own circle,
// f²/N × |1/z − 1/s| over a 24 mm gate, as a radius in frame heights per dioptre. 85 mm at f/1.4 on a face at
// 1.8 m spreads the yard behind it over a sixth of the frame; the play lens's own blur stops at a few pixels.
// How wide a surface at nearness d spreads, in output pixels, never past BOKEH_MOST of the frame.
const BOKEH_MOST = .07;
fn circle(d: f32, frame: f32) -> f32 { return min(BOKEH_MOST, abs(d - u.focus) * u.bokeh) * frame; }
// Each pixel gathers a disc as wide as the widest circle that reaches it, turned by a per-pixel spin so few taps
// read as grain, not as copies. What lies behind the pixel's surface counts where the pixel's own circle reaches
// (a face in focus leaves no halo in the melted yard behind it); what lies nearer counts where its own circle
// reaches here, and is laid over the rest by how much of the disc it covers (a blurred head nearer than the
// focus spreads soft over the sharp friend behind it, not cut out).
fn filmBlur(at: vec2f, px: vec2f, within: bool, depth: f32) -> vec3f {
  let frame = 1. / (px.y * select(1., u.fovea, within));
  let own = circle(depth, frame);
  let spin = fract(sin(dot(floor(at / px), vec2f(12.9898, 78.233))) * 43758.5453) * 6.2831853;
  // Look round for a nearer thing whose blur reaches this far.
  var reach = own;
  for (var i = 0; i < 12; i++) {
    let a = f32(i) * .5235988 + spin;
    let r = BOKEH_MOST * frame * select(.33, .7, i % 2 == 1);
    var probe = at + vec2f(cos(a), sin(a)) * r * px;
    let inside = within && all(probe >= vec2f(.001)) && all(probe <= vec2f(.999));
    if (within && !inside) { probe = .5 + (probe - .5) * u.fovea + .5 * vec2f(u.detailCenter.x, -u.detailCenter.y); }
    let there = nearness(probe, inside);
    if (there > depth * 1.03 + .0001 && circle(there, frame) >= r * .9) { reach = max(reach, circle(there, frame)); }
  }
  let c0 = look(at, within);
  if (reach < .6) { return c0; }
  var back = c0; var nb = 1.; var front = vec3f(0.); var nf = 0.;
  let taps = clamp(i32(.07 * reach * reach) + 6, 8, select(128, 48, u.qualityLevel >= 1.));
  for (var i = 0; i < taps; i++) {
    let t = (f32(i) + .5) / f32(taps);
    let r = sqrt(t) * reach;
    let a = f32(i) * 2.399963 + spin;
    var sampleAt = at + vec2f(cos(a), sin(a)) * r * px;
    let inside = within && all(sampleAt >= vec2f(.001)) && all(sampleAt <= vec2f(.999));
    if (within && !inside) { sampleAt = .5 + (sampleAt - .5) * u.fovea + .5 * vec2f(u.detailCenter.x, -u.detailCenter.y); }
    let there = nearness(sampleAt, inside);
    let colour = look(sampleAt, inside);
    if (there > depth * 1.03 + .0001) {
      let w = clamp(circle(there, frame) - r + 1., 0., 1.);
      front += colour * w; nf += w;
    } else {
      let w = clamp(own - r + 1., 0., 1.);
      back += colour * w; nb += w;
    }
  }
  return mix(back / nb, front / max(nf, 1e-4), clamp(nf / f32(taps), 0., 1.));
}
// 🎥 glide: how the eye's own travel moves what is here, for each unit of nearness (the fragment's, from u.slide).
fn soft(at: vec2f, px: vec2f, within: bool, rim: f32, glide: vec2f, glasses: f32) -> vec3f {
  // Tighten the blend between enlarged world texels. The cubic stays
  // between its neighbors and uses the original single color sample.
  // Keep depth, the shutter and the HUD on their original coordinates.
  let size = vec2f(select(textureDimensions(picture), textureDimensions(middle), within));
  let phase = fract(at * size - .5);
  let weight = clamp((1. - px * size) * 1.6, vec2f(0.), vec2f(1.));
  let offset = (smoothstep(vec2f(0.), vec2f(1.), phase) - phase) * weight / size;
  var c: vec3f;
  // Resolve only the screen colour with linear filtering. Its depth and
  // silhouette still use the same samples as the room.
  if (u.reading > .5 && within) { return glassLook(at, true); }
  if (u.worldGlass > .5 || (within && u.foveated > .5)) { c = glassLook(at, within); }
  else { c = look(at + offset, within); }
  var n = 1.;
  // (What is near the thing looked at is as sharp as it is: only past a band round the focus does a thing begin to soften. And the picture softens toward its edges whatever is there, as an eye's does. 2026-11-28: it had no band and everything but the one distance was soft.)
  let surface = maskAt(at, within, nearest);
  let depth = inverseZ(surface);
  let gaze = max(sightline(rim), glasses*(.98-.42*smoothstep(.10,.50,abs(depth-u.focus))));
  // 🎥 The smear is the turn and the travel both, each thing by its own distance (2026-12-03, @jeffrey: "especially in 3rd person id say motion blur is less convincing"): a far thing moves on the screen by the turn alone, a near one by the travel too, so a camera swung round the body (u.pivot metres off) leaves the body still and streaks what is past it. What stands at the body's distance goes with it (the body, and a run's own motion, are carried), and what is nearer than a metre or so is the hands, carried with the eye, so they are not smeared by the turn either. The whole is held to u.reach pixels of the screen, however far in the lens is.
  let carried = 1. - smoothstep(1., 1.6, depth);
  let held = select(1., smoothstep(.1, .4, abs(1. - depth * u.pivot)), u.pivot > 0.);
  var turn = (u.blur + glide * depth) * carried * held * select(1., 1. / max(u.fovea, .0001), within);
  let stroke = length(turn / max(px, vec2f(.00001)));
  if (stroke > u.reach) { turn *= u.reach / stroke; }
  // The play lens measures blur in output pixels. Shorten its radius
  // on small grids, where a few pixels can cover an entire face.
  let rows = size.y / select(select(1., .5, u.fovea > 0.), max(u.fovea, .0001), within);
  let blurScale = mix(.55, 1., smoothstep(320., 720., rows));
  let shutter = blurScale * (1. - .965*gaze);
  turn *= shutter;
  let travel = min(stroke, u.reach) * shutter;
  let off = max(0., abs(depth - u.focus) - .1 / max(1., u.dof));
  // 🌫️ (Far off, whatever the focus, the air softens a thing by up to a pixel and a half: in 1/z everything past the focus lies together, so the focus alone left the far world as hard as the near.)
  // (The cleared sky, and what is past the stored root's reach (the moon, the stars), is neither softened nor coloured itself: so it is not spread over what stands before it, a thing's own edge is softened into the sky from the thing's side, and the moon keeps its white.)
  let mist = air(at, within) * step(1e-6, depth);
  if (u.bokeh > 0.) { return mix(filmBlur(at, px, within, depth), u.haze, mist * mix(.85, .3, min(1., u.dof))); }
  let blurred = mist * 1.5;
  let peripheral = smoothstep(.42, 1.24, rim);
  let core = 1. - smoothstep(.17, .62, rim);
  let edgeBlur = select(smoothstep(.62, 1.3, rim) * 3.2, peripheral * (3.6 + 1.6 * smoothstep(.015, .36, off)), u.worldGlass > .5) + u.foveated*1.1*smoothstep(.40,1.,rim);
  let sharp = off * 5. * select(1., 1. - .86 * core, u.worldGlass > .5) + edgeBlur;
  let coc = blurScale * min(5. + 3. * max(0., u.dof - 1.), (sharp + blurred) * u.dof); // (it was at most three pixels and four times the difference; but nobody ever saw either: see below)
  // 🌫️ (Where the air is all of the softening, a look that lands on something nearer counts for nothing, so a far thing never takes a near one's edge: the hands and the near world keep their outlines against the distance.)
  let share = blurred / max(sharp + blurred, 1e-4);
  let acuity = min(1., u.dof) * (1. - smoothstep(.05, .40, coc)) * (1. - smoothstep(0., 2., travel));
  // Trade the sharpening taps for a small, tilted footprint. A stair step
  // has contrast on both axes. Give it more coverage than a straight edge.
  // The wider defocus and shutter kernels below already cover their edges.
  var aperture = coc * (1. - smoothstep(.5, 4., travel));
  let eye = u.firstPerson > .5 && surface.r < .5;
  let fine = travel <= .35 && aperture <= .4;
  if (eye) { aperture = eyeAperture(aperture, travel, carried, rim, blurScale, depth); }
  aperture *= 1. - .97*gaze;
  if (within && gaze > .001 && surface.r < .5 && u.qualityLevel < 2. && travel <= .35 && aperture <= .4) {
    c = resolveCore(at,px,size,c,gaze);
  } else if (u.worldGlass > .5) {
    if (u.qualityLevel < 2. && travel <= .35 && aperture <= .4) {
      let radius = (.68 + .42 * peripheral) / size;
      let dx = radius * vec2f(1., -.23);
      let dy = radius * vec2f(.23, 1.);
      let l = glassLook(at - dx, within);
      let r = glassLook(at + dx, within);
      let b = glassLook(at + dy, within);
      let t = glassLook(at - dy, within);
      let bend = min(abs(l - c) + abs(r - c), abs(t - c) + abs(b - c));
      let corner = smoothstep(.06, .32, max(bend.r, max(bend.g, bend.b)));
      let avg = .25 * (l+r+b+t);
      // Restore central contrast with the same four taps. Clamp to the
      // neighbourhood so fine lines stay crisp without light halos.
      let detail = dot(c-avg, vec3f(.2126,.7152,.0722));
      let lo = min(min(l,r),min(t,b));
      let hi = max(max(l,r),max(t,b));
      let sharpC = clamp(c + vec3f(clamp(detail*.75,-.085,.085)), min(lo,c), max(hi,c));
      let softC = mix(c,avg,.11 + .33 * corner + .32 * peripheral);
      c = mix(softC,sharpC,core);
    }
  } else if (u.qualityLevel < 2. && acuity > .01 && mist < .3 && depth > .000001 && masked(at, within) < .5) {
    let tap = 1. / size;
    let low = .25 * (look(at + vec2f(tap.x, 0.), within) + look(at - vec2f(tap.x, 0.), within)
      + look(at + vec2f(0., tap.y), within) + look(at - vec2f(0., tap.y), within));
    let high = dot(c / n - low, vec3f(.2126, .7152, .0722));
    let gain = .68 * acuity * (1. - smoothstep(.09, .24, abs(high)));
    c += vec3f(clamp(high, -.055, .055) * gain) * n;
  }
  if (travel > .35 || aperture > .4) {
    let budget = select(12, 8, travel > .35);
    // The in-focus footprint already used four samples. Keep that budget.
    let taps = select(max(4, select(budget, 6, u.worldGlass > .5) - 2 * i32(u.qualityLevel)), 4, fine);
    for (var i = 0; i < taps; i++) {
      let t = (f32(i) + .5) / f32(taps);
      var sampleAt = at + turn * t;
      if (aperture > .4) {
        if (u.worldGlass > .5) {
          sampleAt += lensTap(i, eye && taps == 6) * aperture * px;
        } else {
          let a = f32(i) * 2.399963;
          sampleAt += vec2f(cos(a), sin(a)) * sqrt(t) * aperture * px;
        }
      }
      // Continue a trail across the high-resolution inset into the wide picture.
      let useMiddle = within && all(sampleAt >= vec2f(.001)) && all(sampleAt <= vec2f(.999));
      if (within && !useMiddle) {
        sampleAt = .5 + (sampleAt - .5) * u.fovea + .5 * vec2f(u.detailCenter.x, -u.detailCenter.y);
      }
      var w = 1. - select(0., .65 * t, travel > .35);
      if (share > 0. && aperture > .4) { w *= max(1. - share, air(sampleAt, useMiddle)); }
      // 🎥 (A trail across the body, nearer than what streaks behind it, does not take the body's colour: the background streaks, the body keeps its edge.)
      if (u.pivot > 0. && travel > .35 && u.qualityLevel < 2.) {
        let there = nearness(sampleAt, useMiddle);
        if (there > depth * 1.15 && abs(1. - there * u.pivot) < .4) { w *= .1; }
      }
      if (u.worldGlass > .5) { c += glassLook(sampleAt, useMiddle) * w; }
      else { c += look(sampleAt, useMiddle) * w; }
      n += w;
    }
  }
  // 🌫️ …and lays a little of the sky's own colour over it, so how far off a thing is reads from its colour too.
  // 🌫️ (lens-host-gl.mjs: in play a third of the way; looking on, most of the way.)
  let room = mix(c / n, u.haze, mist * mix(.85, .3, u.dof));
  if (eye && surface.b < .15 && depth > .0001) { return roomAir(room, depth, u.haze, mist); }
  return room;
}
fn hash(p: vec2f) -> f32 {
  var v = fract(vec3f(p.xyx) * .1031);
  v += dot(v, v.yzx + 33.33);
  return fract((v.x + v.y) * v.z);
}
// Each angular lane holds a pin at a fixed transverse distance from the eye.
// Project its leading and trailing depth separately: the pin stretches as it passes.
fn hyperspace(ray: vec2f, time: f32, strength: f32) -> vec3f {
  let pixel = .0038;
  let p = (floor(ray / pixel) + .5) * pixel;
  let radius = length(p);
  let angle = atan2(p.y, p.x) / 6.2831853;
  let core = exp(-7. * radius);
  var field = vec3f(.013, .012, .048) + vec3f(.14, .106, .22) * core;
  for (var i = 0; i < 6; i++) {
    let layer = f32(i);
    let lanes = 103. + 12. * layer;
    let lane = fract(angle + .1381 * layer) * lanes;
    let seed = vec2f(floor(lane), layer + 1.);
    let h = hash(seed);
    let offset = hash(seed + vec2f(37., 17.));
    let span = .036 + .64 * h * h;
    let z = 1. - 1.12 * fract(time * .64 + offset);
    let head = span / max(z, .001);
    let tail = span / max(z + .035 + .047 * strength, .001);
    let width = .0015 + .0011 / (.23 + z);
    let side = abs(fract(lane) - (.16 + .68 * fract(h * 123.7))) * (6.2831853 / lanes) * radius;
    let coverage = 1. - smoothstep(width * .45, width + .001, side);
    let streak = smoothstep(tail - width, tail + width, radius) * (1. - smoothstep(head, head + width, radius));
    let tip = smoothstep(tail, head + width, radius);
    let warm = step(.82, fract(offset * 53.1));
    let ink = mix(vec3f(.28, .67, 1.), vec3f(1., .47, .29), warm);
    let light = mix(ink * .32, mix(ink, vec3f(1., .97, .93), .80 * tip), tip);
    field += light * coverage * streak * smoothstep(0., .12, 1. - z) * (.38 + .75 * (1. - z));
  }
  return field;
}
// 📺 A screen, glazed as the Prompt's paper is (lib/glazes/prompt/prompt.wgsl),
// in the picture's own space: each band of rows slips a little in time
// (tracking), the colour smears sideways and red and blue part (bleed), the
// tones are pushed and filled (contrast, colour), every third row is a touch
// darker (the lines) and there is a fine moving grain.
fn glazed(at: vec2f, px: vec2f, within: bool, pos: vec2f, here: vec3f) -> vec3f {
  let band = floor(pos.y / 3.);
  let slip = (hash(vec2f(floor(u.time * 30.), band)) - .5) * .35 * px.x;
  let a = at + vec2f(slip, 0.);
  let reach = vec2f(.8 * px.x, 0.);
  let smear = (2. * look(a, within) + look(a - reach, within) + look(a + reach, within)) * .25;
  let bleed = vec2f(.7 * px.x, 0.);
  var c = mix(smear, vec3f(look(a - bleed, within).r, smear.g, look(a + bleed, within).b), .65);
  c = mix(vec3f(dot(c, vec3f(.299, .587, .114))), c, 1.25);
  c = mix(c, c * c * (3. - 2. * c), .45);
  c *= 1. - .07 * step(.5, fract(pos.y / 3.));
  c += (hash(pos + fract(u.time * 7.) * 289.) - .5) * .05;
  return clamp(c, vec3f(0.), vec3f(1.));
}
// The glow off the screens: the mean of what eight looks, three and six
// pixels out, find on a screen.
fn spill(at: vec2f, px: vec2f, within: bool) -> vec3f {
  var sum = vec3f(0.);
  for (var i = 0; i < 8; i++) {
    let angle = f32(i) * .785398 + .3;
    let d = vec2f(cos(angle), sin(angle)) * px * select(3., 6., i % 2 == 1);
    let screen = step(.5, masked(at + d, within)); // (under a half it is a lit face's own number, not a screen: shadeAt)
    if (screen > 0.) { sum += look(at + d, within) * screen; }
  }
  return sum / 8.;
}
${gradeShader(true)}
${binocularShader(true)}
${rocketWaveShader(true)}
${dropletShader(true)}
struct Out { @builtin(position) position: vec4f, @location(0) at: vec2f, @location(1) @interpolate(flat) capture: u32 }
@vertex fn vertex(@builtin(vertex_index) i: u32, @builtin(instance_index) capture: u32) -> Out {
  var out: Out;
  let corner = vec2f(f32((i << 1u) & 2u), f32(i & 2u)) * 2. - 1.;
  out.position = vec4f(corner, 0., 1.);
  out.capture = capture;
  out.at = corner; // the screen, -1 to 1, y up
  return out;
}
@fragment fn fragment(in: Out) -> @location(0) vec4f {
  // Where this pixel is, as a tangent off the middle of the lensed picture.
  // Invert the lens once per virtual pixel, even on a retina display.
  var screen = in.at;
  if (u.blueprint > .5) {
    let grid = vec2f(textureDimensions(picture));
    screen = (floor((in.at + 1.) * .5 * grid) + .5) * 2. / grid - 1.;
  }
  let q = screen / vec2f(u.sx, u.sy);
  let r = length(q);
  // How far out the flat picture has the same thing: t, where r = t k(t).
  var t = r;
  if (u.lens > 0. && r > 0.) {
    // Three Newton steps resolve the standard paper lens to subpixel
    // precision. Keep all six for stronger distortion and normal play.
    let steps = select(6, 3, u.blueprint > .5 && u.lens <= .85);
    for (var n = 0; n < steps; n++) {
      let s = sqrt(1. + t * t);
      let k = 1. + (2. / (1. + s) - 1.) * u.lens;
      let dk = (-2. * t) / (s * (1. + s) * (1. + s)) * u.lens;
      t = t - (t * k - r) / (k + t * dk);
    }
  }
  let flat = select(q, q * (t / r), r > 0.);
  // The texture's picture is the screen's flat one, at u.wide times the scale.
  var ndc = flat * vec2f(u.sx, u.sy) * u.wide;
  if (u.blueprint > .5) {
    return vec4f(look(.5 + ndc*vec2f(.5,-.5), false), 1.);
  }
  let glasses = u.shadeFit.w*(1.-smoothstep(.56,1.14,t));
  var drops = vec4f(0.);
  var film = vec4f(0.);
  if (u.spray.y > 0.) {
    let aspect = vec2f(u.sy/u.sx, 1.);
    film = textureSampleLevel(filmMap,atmosphere,in.at*vec2f(.5,-.5)+vec2f(.5),0.);
    drops = wetGlass(in.at,u.spray.xy,film.r);
    ndc += drops.xy * u.wide / aspect;
  }
  if (u.water > 0. && u.crossing.z == 0.) {
    ndc += u.water * vec2f(.014 * sin(ndc.y * 13. + u.time * 2.1) + .005 * sin(ndc.x * 9. - u.time), .009 * cos(ndc.x * 11. + u.time * 1.9));
  }
  var poolMix = 0.;
  var poolGlint = 0.;
  if (u.poolEye.w > 0.) {
    let ray = u.poolF.xyz + flat.x*u.poolR.xyz + flat.y*u.poolU.xyz;
    let hit = -u.poolEye.y / select(.00001, ray.y, abs(ray.y) > .00001);
    let atPlane = u.poolEye.xz + ray.xz*hit;
    if (hit > .02 && atPlane.x > u.poolBounds.x && atPlane.x < u.poolBounds.y && atPlane.y > u.poolBounds.z && atPlane.y < u.poolBounds.w) {
      let sampleAt = clamp(ndc*vec2f(.5,-.5)+.5,vec2f(0.),vec2f(1.));
      let depth = 1. / max(.001, nearness(sampleAt,false));
      if (depth > hit) {
        var wave = vec2f(sin(atPlane.x*3.4 + atPlane.y*1.3 + u.poolR.w*2.2), cos(atPlane.y*4.3-atPlane.x*1.7-u.poolR.w*1.7));
        let strength = min(1.,(depth-hit)*.8);
        let bend = wave * (.022 / (1.+.08*hit)) * strength;
        let nearby = clamp(sampleAt + bend*vec2f(.5,-.5),vec2f(0.),vec2f(1.));
        if (1./max(.001,nearness(nearby,false)) > hit) { ndc += bend; }
        poolMix = select(.12, .16 + .78*(1.-exp(-.15*(depth-hit))), u.poolEye.y >= 0.);
        let normal = normalize(vec3f(wave.x*.15,1.,wave.y*.12));
        let light = normalize(vec3f(-.38,.48,.78));
        let highlight = max(0.,dot(reflect(normalize(ray),normal),light));
        poolGlint = .42*pow(highlight,24.) + .17*pow(1.-abs(dot(normal,normalize(ray))),3.);
      }
    }
  }
  let farAt = clamp(vec2f(ndc.x * .5 + .5, .5 - ndc.y * .5), vec2f(0.), vec2f(1.));
  let far = textureSampleLevel(picture, nearest, farAt, 0.);
  // 👁️ Near the middle the sharp texture has it (a texel in from its edge, so none of its border is read).
  let inner = (ndc - u.detailCenter) / max(u.fovea, .0001);
  let sharpAt = clamp(vec2f(inner.x * .5 + .5, .5 - inner.y * .5), vec2f(0.), vec2f(1.));
  let sharp = textureSampleLevel(middle, nearest, sharpAt, 0.);
  var within = u.fovea > 0. && max(abs(inner.x), abs(inner.y)) < .985;
  let farWidth = fwidth(farAt);
  var detail = 1.;
  // 👁️ The sharp middle is let into the wide picture over the outer fifth of it, not cut in at its edge: where the two met the grain of the picture changed along a line. (The foveated look has its own weight, next.)
  if (u.fovea > 0. && u.reading < .5 && u.foveated < .5) { detail = 1. - smoothstep(.8, .97, max(abs(inner.x), abs(inner.y))); }
  if (within && u.foveated > .5) {
    detail = cropWeight(inner);
    within = detail > 0.;
  }
  if (u.reading > .5) {
    let edge = min(ndc - u.glassBounds.xy, u.glassBounds.zw - ndc) / max(2. * farWidth, vec2f(.000001));
    detail = smoothstep(0., 3., min(edge.x, edge.y)) * step(.5, masked(sharpAt, true));
    within = within && detail > 0.;
  }
  // Displace the visible surface along the pressure wave in metres, then project it again.
  var radioBend = vec2f(0.);
  var radioStrength = 0.;
  let storm = clamp(u.radio.x * .8 + u.radio.y, 0., 1.);
  if (u.radioSource.w > 0.) {
    let here = select(farAt, sharpAt, within);
    let near = nearness(here, within);
    if (near > .00001 && masked(here, within) < .5) {
      let ray = flat - u.radioProject.xy;
      let surface = vec3f(ray, 1.) / near;
      let delta = surface - u.radioSource.xyz;
      let dist = length(delta);
      if (dist < u.radioSource.w && dist > .001) {
        var fade = 1. - smoothstep(0., u.radioSource.w, dist);
        if (u.radioInner > 0.) { fade *= smoothstep(u.radioInner, u.radioInner + .5, dist); }
        let phase = dist * 5.8 - u.radioProject.w * 6.;
        let travel = fade * (.115 * storm * (.85 * sin(phase) + .15 * u.radio.y * sin(phase * 2.)) + .078 * u.radioProject.z * cos(phase * .72));
        let moved = surface + delta * (travel / dist);
        let uv = (moved.xy / max(.1, moved.z) - ray) * vec2f(u.sx, -u.sy) * .5 * u.wide;
        let probe = here + uv / select(1., max(u.fovea,.0001), within);
        let other = nearness(probe, within);
        if (other > .00001 && abs(1./other - surface.z) < max(.35, surface.z * .12) && masked(probe, within) < .5) {
          radioBend = uv / max(farWidth, vec2f(.000001));
          radioStrength = fade * storm;
        }
      }
    }
  }
  var bend = radioBend;
  var crest = 0.;
  if (u.rocketWaves[0].w > 0.) {
    let here = select(farAt, sharpAt, within);
    let invZ = nearness(here, within);
    if (invZ > .0001 && masked(here, within) < .5) {
      let ray = vec3f(flat - u.radioProject.xy, 1.);
      var wave = rocketBend(u.rocketWaves[0], ray, 1. / invZ);
      if (u.rocketWaves[1].w > 0.) { wave += rocketBend(u.rocketWaves[1], ray, 1. / invZ); }
      let offset = wave.xy * u.unit;
      let probe = here + offset * farWidth / select(1., max(u.fovea,.0001), within);
      let other = nearness(probe, within);
      if (other > .00001 && abs(1./other - 1./invZ) < max(.35, .12/invZ) && masked(probe, within) < .5) {
        bend += offset;
        crest = wave.z;
      }
    }
  }
  if (u.bang.w > 0.) {
    let here = select(farAt, sharpAt, within);
    let invZ = nearness(here, within);
    if (invZ > .0001 && masked(here, within) < .5) {
      let ray = flat - u.radioProject.xy;
      let surface = vec3f(ray, 1.) / invZ;
      let delta = surface - u.bang.xyz;
      let front = 1. - smoothstep(0., .30 + u.bang.w * .06, abs(length(delta) - u.bang.w));
      let lateral = delta.xy - ray * delta.z;
      let push = front * (1. - u.bang.w / 5.) * min(1., 12. * invZ) * 9.;
      let offset = vec2f(lateral.x, -lateral.y) / max(.01, length(lateral)) * push * u.unit;
      let probe = here + offset * farWidth / select(1., max(u.fovea,.0001), within);
      let other = nearness(probe, within);
      if (other > .00001 && abs(1./other - surface.z) < max(.35, surface.z * .12) && masked(probe, within) < .5) {
        bend += offset;
      }
    }
  }
  // 🌊 Headphones played loud push the air about their cups, as a speaker does (phones.mjs, 2026-12-04, @jeffrey: "the spatial warble / displacement, like the speaker stereo makes … even in first person on left and right of my view … i should feel it with the music mediating it, so it's like a visualizer"): rings running out from each source (u.warble: its place on the screen, its reach in the eye's measure, its push), quicker and harder on the bass.
  for (var i = 0u; i < 4u; i++) {
    let w = u.warble[i];
    if (w.w <= 0.) { continue; }
    let d = (in.at - w.xy) / vec2f(u.sx, u.sy);
    let r = length(d);
    // (A reach given below zero is solid: no still middle, so what is at the source itself (the watch's screen) warbles with the air round it; there the push swirls, having no way out to point along.)
    let solid = w.z < 0.;
    let reach = abs(w.z);
    if (r >= reach || r < 1e-5) { continue; }
    let k = r / reach;
    let fade = (1. - k) * (1. - k) * select(smoothstep(0., .12, k), 1., solid);
    let wave = .65 * sin(k * 19. - u.time * (8. + 6. * u.warbleBass.x) - f32(i) * 1.9) + .35 * sin(k * 7. - u.time * 3.1 + u.warbleBass.y * 5.);
    let swirl = vec2f(cos(u.time * 7.3 + f32(i)), sin(u.time * 5.1 + f32(i)));
    let way = select(d / r, normalize(d / r * smoothstep(0., .25, k) + swirl * (1. - smoothstep(0., .25, k)) + vec2f(1e-4)), solid);
    bend += way * vec2f(1., -1.) * w.w * fade * wave * (1. + 1.6 * u.warbleBass.x) * 6. * u.unit;
  }
  // 📉 No word from the server (2026-12-06, @jeffrey: "we should see visual spatial glitching on a post process shader using the depth of the scene / like pixels falling out / freaking out"): the picture breaks by its depth. Everything in one slab of distance goes together: the slab slides sideways for a beat, columns of it let go and fall, and blocks of it drop out to black or to the sky; some slabs are weaker than others, and more of each goes the longer the silence (lost.x, 0 to 1). lost.y is 0 where motion is to be reduced: then nothing moves, and only the blocks that are out are out.
  var lostOut = 0.;
  var lostInk = vec3f(0.);
  if (u.lost.x > 0.) {
    let s = u.lost.x;
    let beat = floor(u.time * 9.) * u.lost.y;
    let slab = floor(log2(max(nearness(select(farAt, sharpAt, within), within), .00002)) * 2.);
    let weak = hash(vec2f(slab, 1.));
    let cell = floor(in.position.xy / ((3. + 3. * floor(3. * hash(vec2f(slab, 5.)))) * max(u.unit, 1.))); // (each slab in its own size of block: 3, 6 or 9 pixels)
    if (hash(vec2f(slab, floor(beat / 2.) + 3.)) < s * .55) { bend.x += (hash(vec2f(slab + 7., beat)) - .5) * 70. * s * u.unit * u.lost.y; }
    let column = hash(vec2f(cell.x, slab + 11.));
    if (column < s * (.15 + .5 * weak) && u.lost.y > 0.) {
      let fall = fract(u.time * (.3 + 2.2 * column / max(s, .01)) + hash(vec2f(cell.x, 9.)));
      bend.y -= fall * fall * 160. * s * u.unit;
      lostOut = fall * fall;
      lostInk = u.haze;
    }
    if (hash(cell + vec2f(slab * 3.1, floor(beat / 3.))) < s * (.04 + .34 * weak)) {
      lostOut = 1.;
      lostInk = select(u.haze, vec3f(0.), hash(cell.yx + slab) < .5);
    }
  }
  let farBent = farAt + bend * farWidth;
  let sharpBent = sharpAt + bend * farWidth / max(u.fovea, .0001);
  let light = mix(lit(picture, farBent), lit(middle, sharpBent), select(0., detail, within));
  // (One screen pixel in the measure of whichever picture this pixel is read from.)
  let px0 = fwidth(farAt) * select(1., 1. / max(u.fovea, .0001), within);
  // 🎥 What the eye's travel this frame (u.slide: right, up and ahead, in metres) does to a thing here one metre off: the sideways part moves it against the travel, the ahead part out from the middle. Not on the weakest card.
  let glide = select(vec2f(0.), vec2f((flat.x * u.slide.z - u.slide.x) * u.sx, (u.slide.y - flat.y * u.slide.z) * u.sy) * .5 * u.wide, u.qualityLevel < 2.5);
  var rgb: vec3f;
  var worldGrade = 0.;
  if (u.daylight > .5) {
    let p = select(farBent, sharpBent, within);
    let px = 1. / vec2f(select(textureDimensions(picture),textureDimensions(middle),within));
    let d = nearness(p, within);
    let sides = max(outlinePair(p,vec2f(px.x,0.),d,within), outlinePair(p,vec2f(0.,px.y),d,within));
    let corners = outlinePair(p,px,d,within) + outlinePair(p,vec2f(px.x,-px.y),d,within);
    let outerSides = max(outlinePair(p,vec2f(2.*px.x,0.),d,within), outlinePair(p,vec2f(0.,2.*px.y),d,within));
    let outerCorners = outlinePair(p,2.*px,d,within) + outlinePair(p,vec2f(2.*px.x,-2.*px.y),d,within);
    let coverage = max(.64*sides + .18*corners, .49*outerSides + .15*outerCorners);
    let base = look(p,within);
    let luma = dot(base,vec3f(.2126,.7152,.0722));
    let illumination = dot(mix(u.shade,vec3f(1.),light),vec3f(.2126,.7152,.0722));
    let ramp = 5.*sqrt(clamp(luma*illumination,0.,1.));
    let value = (floor(ramp) + smoothstep(.38,.62,fract(ramp)))/5.;
    let dark = u.darkOutline > .5;
    rgb = vec3f(select(.26 + .70 * value, .055 + .42 * value, dark)) + (base - luma)*.80;
    rgb = mix(rgb,outlineInk(base,dark),coverage);
    if (masked(p, within) > .5) { rgb = base; }
  } else {
    rgb = soft(select(farBent, sharpBent, within), px0, within, length(in.at), glide, glasses);
    if (within && detail < 1.) {
      // Both sides of the feather need the same haze and depth response.
      let wideColor = soft(farBent, farWidth, false, length(in.at), glide, glasses);
      rgb = mix(wideColor, rgb, detail);
    }
    // 💡 A lamp (u.lamp: where it is in the eye's own metres, how far it reaches; u.lampColor: its colour and strength): each visible surface lit by how near it is, so it falls on the floor and on whoever walks under it, every frame (2026-12-05, @jeffrey: "can we add dynamic light / a spot light or lamp light on the disk?").
    if (u.lamp.w > 0.) {
      let lampHere = select(farBent, sharpBent, within);
      let lampNear = nearness(lampHere, within);
      if (lampNear > .00001 && masked(lampHere, within) < .5) {
        let surface = vec3f(flat - u.radioProject.xy, 1.) / lampNear;
        let k = clamp(1. - length(surface - u.lamp.xyz) / u.lamp.w, 0., 1.);
        rgb += (rgb * .85 + .06) * u.lampColor.rgb * (k * k) * u.lampColor.w;
      }
    }
    // 🌈 Red and blue apart. A wide lens's own (u.chroma, in the screen's pixels at the corners): nothing in the middle half, so the middle and what is read there stay sharp, growing out to the corners. And the radio's: along the boil, and a little sideways, more the worse the link. Read from the colours as drawn, so the shading and the grade still fall on them.
    var split = vec2f(0.);
    let rim = length(in.at);
    if (u.chroma > 0. && u.qualityLevel < 2. && rim > .55) { split = vec2f(in.at.x, -in.at.y) * u.chroma * u.unit * smoothstep(.55, 1.45, rim); }
    if (radioStrength > .02 && u.qualityLevel < 3.) { split += radioBend * .38; }
    if (dot(split, split) > .0625) {
      let strength = smoothstep(.0625, .36, dot(split, split));
      let p = select(farBent, sharpBent, within);
      if (masked(p, within) < .5) {
        if (u.worldGlass > .5) {
          // Off-axis through thick glass, the colour planes separate most
          // on distant silhouettes. Keep the green plane on the sight line.
          let depth = nearness(p, within);
          let d = split * px0 * (1. + 1.4 * (1. - smoothstep(.035, .42, depth)));
          // Ease in from the quarter-pixel cutoff to avoid a ring on open sky.
          let amount = .46 * strength;
          rgb.r = mix(rgb.r, glassLook(p + d, within).r, amount);
          rgb.b = mix(rgb.b, glassLook(p - d, within).b, amount);
        } else {
          let d = split * px0;
          let raw = look(p, within);
          rgb.r += (look(p + d, within).r - raw.r) * strength;
          rgb.b += (look(p - d, within).b - raw.b) * strength;
        }
      }
    }
    if (u.glaze > 0.) {
      // 📺 The screens and the world, glazed apart (glazed() and graded() below).
      let at = select(farAt, sharpAt, within);
      // One screen pixel, in the picture's measure: taken from the far picture's place, which runs on smoothly where the middle's begins (the middle is 1 / fovea times larger).
      let px = fwidth(farAt) * select(1., 1. / max(u.fovea, .0001), within);
      let pad = 16. * fwidth(farAt) + 2. / vec2f(textureDimensions(picture));
      let nearScreen = all(ndc >= u.screenBounds.xy - pad) && all(ndc <= u.screenBounds.zw + pad);
      var screen = 0.;
      if (nearScreen) { screen = masked(at, within); }
      if (screen > .5) {
        rgb = mix(rgb, glazed(at, px, within, in.position.xy, rgb), u.glaze);
      } else {
        rgb = rgb * mix(shadeAt(select(farBent, sharpBent, within), within), vec3f(1.), light);
        rgb = mix(rgb, graded(rgb, in.at), u.glaze);
        worldGrade = u.glaze;
      }
      // The screens' light falls a little way out over what is round them.
      if (nearScreen && u.qualityLevel < 3.) { rgb += spill(at, px, within) * .3 * u.glaze; }
    } else {
      rgb *= mix(shadeAt(select(farBent, sharpBent, within), within), vec3f(1.), light);
    }
    if (u.idle > 0.) {
      let at = select(farAt, sharpAt, within);
      let px = select(1. / vec2f(textureDimensions(picture)), 1. / vec2f(textureDimensions(middle)), within);
      let neighbors = (look(at + vec2f(px.x, 0.), within) + look(at - vec2f(px.x, 0.), within)
        + look(at + vec2f(0., px.y), within) + look(at - vec2f(0., px.y), within)) * .25;
      let detail = clamp(select(far, sharp, within).rgb - neighbors, vec3f(-.1), vec3f(.1));
      let edgeShade = 1. - .075 * smoothstep(.2, 1.3, length(in.at));
      rgb = mix(rgb, (rgb + .32 * detail) * edgeShade, u.idle);
    }
  }
  if (lostOut > 0.) { rgb = mix(rgb, lostInk, lostOut); }
  if (u.flight > 0.) {
    let ray = in.at * vec2f(u.sy / u.sx, 1.);
    rgb = mix(rgb, hyperspace(ray, u.time, u.flight), smoothstep(0., .92, u.flight));
  }
  // Quantize only mixed edge pixels. The ordered pattern stays on the paper grid.
  let cell = vec2u(in.position.xy) % 4u;
  let bayer = array<u32,16>(0,8,2,10,12,4,14,6,3,11,1,9,15,7,13,5);
  let threshold = (f32(bayer[cell.y*4u+cell.x]) + 0.5) / 16.;
  let slope = length(fwidth(rgb));
  let edge = clamp(slope * 6., 0., 1.);
  rgb *= 1. - .28*u.squint*smoothstep(.46,1.,abs(in.at.y));
  if (u.scan > 0.) {
    let value = dot(rgb, vec3f(.2126, .7152, .0722));
    // 🔭 (lens-host-gl.mjs: gentler, and things keep their own colours.)
    let vignette = 1. - .2 * smoothstep(.42, 1.34, length(in.at));
    let sweep = 1. - smoothstep(.0, .035, abs(in.at.y - (1. - 2. * fract(u.time * .48))));
    let camera = mix(vec3f(.025, .06, .10), vec3f(.55, .90, .84), smoothstep(.035, .9, value));
    let thing = step(.2, ringed(select(farAt, sharpAt, within), within));
    rgb = mix(rgb, camera * vignette + vec3f(.17, .46, .36) * edge * .6 + vec3f(.01, .06, .05) * sweep * .6, u.scan * .55 * (1. - thing));
  }
  rgb += vec3f(.055,.19,.24) * crest;
  if (radioStrength > .02) {
    let pixel = floor(in.position.xy);
    let beat = floor(u.time * 10.);
    let grain = hash(pixel + vec2f(29., 13.) * beat);
    let row = hash(vec2f(floor(pixel.y / 2.), beat));
    let amber = .035 * radioStrength * u.radio.x * step(.978 - .025 * u.radio.x, row);
    let blue = .05 * radioStrength * u.radio.y * step(.999 - .025 * u.radio.y, grain);
    rgb = mix(rgb, vec3f(.96, .64, .29), amber);
    rgb = mix(rgb, vec3f(.38, .79, .96), blue);
  }
  // Luminous, distant surfaces reveal the strands. Drift belongs to
  // the eye, so the threads slide across the scene and fade out centrally.
  if (u.grain > 0.) {
    let filmMask = maskAt(select(farAt, sharpAt, within), within, nearest);
    let value = dot(rgb, vec3f(.2126, .7152, .0722));
    if (u.worldGlass > .5) {
      let rim = smoothstep(.36,.75,length(in.at));
      if (rim > 0. && filmMask.r < .5) {
        let uv = in.at*vec2f(.5,-.5)+.5;
        var fleck = 0.;
        for (var k=0u;k<${FLOATERS.length}u;k++) {
          fleck += filament(uv*vec2f(320.,200.),k);
        }
        let surface = select(select(1.,.68,abs(filmMask.b-.04)<.008),1.14,abs(filmMask.b-.08)<.008);
        let light = smoothstep(.12,.89,value)*(.70+.30*u.sun);
        let far = 1.-.65*smoothstep(.08,.52,filmMask.g);
        rgb += fleck * u.grain * 2.45 * rim * light * far * surface;
      }
    } else if (filmMask.r < .5) {
      let tick = u.crossing.y * fract(floor(u.time * 24.) * .1307) * 512.;
      let speck = hash(floor(in.position.xy) + vec2f(37., 17.) * tick) + hash(floor(in.position.xy) + vec2f(11., 53.) * tick + .5) - 1.;
      rgb += speck * u.grain * (1. - .8*sightline(length(in.at))) * max(0., 2.6 * value * (1. - value));
    }
  }
  rgb=mix(rgb,floor(rgb*31.+threshold)/31.,edge*u.dither);
  let maskNdc=ndc+bend*farWidth*vec2f(2.,-2.);
  let dx=dpdx(maskNdc); let dy=dpdy(maskNdc);
  if (u.ring.a>0.) {
    let scale=max(u.hudPixel,1.);
    let offset=(floor(in.position.xy/scale)+.5)*scale-in.position.xy;
    let cell=maskNdc+dx*offset.x+dy*offset.y;
    if (hudRing(cell)<.5) {
      let neighbor=max(max(hudRing(cell+dx*scale),hudRing(cell-dx*scale)),
                       max(hudRing(cell+dy*scale),hudRing(cell-dy*scale)));
      let ink = select(vec3f(1.,.20,.52),vec3f(.34,1.,.87),neighbor > .73);
      rgb=mix(rgb,select(ink,u.ring.rgb,neighbor>.91),step(.5,neighbor)*u.ring.a);
    }
  }
  if (u.water > 0.) {
    let metres = 1. / max(.02, nearness(select(farAt, sharpAt, within), within));
    rgb = mix(rgb, vec3f(.013, .081, .12), u.water * (1. - exp(-.11 * metres)));
  }
  rgb = mix(rgb,vec3f(.034,.29,.31),poolMix) + vec3f(.76,.92,.79)*poolGlint;
  rgb = waterPigment(rgb,film)*(1.-drops.z) + vec3f(.86,.96,1.)*drops.w;
  if (u.skin.a > 0. && flat.y < 0.) { rgb = lowerFace(flat, rgb); }
  // Dither gradients, leaving flat ink and solid black alone. Freeze
  // the subpixel pattern with the other eye motion in reduced motion.
  let speckAt = floor(in.position.xy) + vec2f(5., 9.) * u.crossing.y * floor(fract(u.time) * 24.);
  rgb += smoothstep(.0001, .004, slope) * (hash(speckAt + vec2f(7., 3.)) + hash(speckAt + vec2f(19., 41.)) - 1.) / 255.;
  if (in.capture == 1u || u.crossing.x > 0.) {
    let invZ = nearness(select(farAt, sharpAt, within), within);
    if (in.capture == 1u) { return vec4f(rgb, sqrt(.5*invZ)); }
    rgb = crossSea(screen, rgb, invZ, u.crossing.x, u.crossing.y);
  }
  if (u.crossing.w > 0.) { rgb = seaFlow(rgb, q, u.crossing.w); }
  if (u.pulse.x != 0. || u.pulse.y > 0.) { rgb = pulseGlass(rgb, screen, u.pulse); }
  if (worldGrade > 0. && u.dither == 0.) {
    rgb += vec3f(worldGrade * printNoise(in.position.xy, slope));
  }
  return vec4f(rgb,1.);
}`;

// The flat picture's scale beside the screen's: under 1 (wider) so the
// screen's corners find their places in it. sx, sy are the screen's.
export { FrameQuality } from './screen-lod.mjs';

// Pack the world, its shadow volumes, then the straight HUD into disjoint
// vertex-buffer ranges. Upload each contiguous source run directly and keep
// its draw order. Only the world and shadows need texture coordinates.
// 🌊 Up to four warbling sources, [x, y, reach, push] each, as the lens takes them (zero: none).
const warbleData = (list) => { const out = new Array(16).fill(0); (list || []).slice(0, 4).forEach((w, i) => { for (let k = 0; k < 4; k++) out[i * 4 + k] = w[k] || 0; }); return out; };
export function uploadLensGeometry(scene, drawn, hudRuns, worldOnly, upload) {
  const total = scene.triangleCount;
  if (!hudRuns) {
    // Raw scene callers rely on the shaders to classify each vertex by depth.
    if (total) upload(0, 0, total, true);
    return { worldCount: drawn, shadowFirst: drawn, hudFirst: 0, hudCount: worldOnly ? 0 : drawn };
  }
  let hudCount = 0;
  for (let i = 0; i < hudRuns.length; i += 2) hudCount += hudRuns[i + 1] - hudRuns[i];
  const worldCount = drawn - hudCount, hudFirst = total - hudCount;
  let from = 0, worldAt = 0, hudAt = hudFirst;
  for (let i = 0; i < hudRuns.length; i += 2) {
    const first = hudRuns[i], end = hudRuns[i + 1];
    if (first > from) upload(worldAt, from, first - from, true);
    if (!worldOnly) upload(hudAt, first, end - first, false);
    worldAt += first - from;
    hudAt += end - first;
    from = end;
  }
  if (total > from) upload(worldAt, from, total - from, true);
  return { worldCount, shadowFirst: worldCount, hudFirst, hudCount: worldOnly ? 0 : hudCount };
}

export function replayScene(main, mirror = false) {
  // The bank sees the whole bowl, including the swimmers and the water
  // drawn last. Its geometry must fit the same upload buffers as the eye.
  const maxTriangles = mirror ? main.maxTriangles : Math.min(32768, main.maxTriangles);
  const scene = new main.constructor({ maxTriangles });
  scene.uvs = new Float32Array(scene.maxTriangles * 12);
  return scene;
}

// 🚦 A window coming up says so to the others of this browser, and they hold their drawing until it has its device (2026-12-05, sixteen windows of one app on one machine: four came up and twelve never did. Windows drawing as fast as they can keep the browser's one graphics process so busy that a new window's ask for an adapter is never answered, and the game waits on it for good; with the running windows held still, all sixteen came up). A window holds for six seconds at the most of any stretch, so one that never comes up cannot stop the rest.
const startChannel = typeof BroadcastChannel === 'function' ? new BroadcastChannel('rax-gpu-start') : null;
const giveWay = { until: 0, spent: 0, heard: 0, skipped: 0 };
startChannel?.addEventListener('message', ({ data }) => {
  const now = performance.now();
  if (data === 'started') { giveWay.until = 0; return; }
  if (data !== 'starting') return;
  giveWay.spent = Math.max(0, giveWay.spent - (now - giveWay.heard) / 2); // (what it has held comes back at half the clock's rate)
  giveWay.heard = now;
  if (giveWay.spent < 6000) giveWay.until = now + 600;
});
const givingWay = () => {
  const now = performance.now();
  if (now >= giveWay.until) { giveWay.skipped = 0; return false; }
  if (giveWay.skipped) giveWay.spent += Math.min(100, now - giveWay.skipped);
  giveWay.skipped = now;
  return true;
};

// Both resident pipelines use the same bind groups, even when a single
// mesh changes from solid stone to an alpha-tested material halfway through.
function residentLayout(device) {
  const vertex = GPUShaderStage.VERTEX, fragment = GPUShaderStage.FRAGMENT;
  const group = entries => device.createBindGroupLayout({ entries });
  const uniform = (binding, visibility) => ({ binding, visibility, buffer: { type: 'uniform' } });
  const storage = binding => ({ binding, visibility: vertex, buffer: { type: 'read-only-storage' } });
  return device.createPipelineLayout({ bindGroupLayouts: [
    group([
      uniform(0, vertex | fragment), uniform(3, fragment), uniform(7, fragment),
      ...[1, 9].map(binding => ({ binding, visibility: fragment, sampler: {} })),
      { binding: 2, visibility: fragment, texture: { viewDimension: '2d-array' } },
      ...[4, 5, 6, 8, 10].map(binding => ({ binding, visibility: fragment, texture: {} })),
    ]),
    group([uniform(0, vertex), storage(1)]),
    group([storage(0)]),
  ] });
}

export class LensScene3D extends WebGPUOskiewarScene3D {
  static async create(canvas, options = {}) {
    const say = () => startChannel?.postMessage('starting'), saying = startChannel ? setInterval(say, 300) : 0;
    say();
    let device;
    try {
      const adapter = await navigator.gpu?.requestAdapter({ powerPreference: 'high-performance' });
      if (!adapter) throw new Error('WebGPU adapter unavailable');
      // 🐢 A software adapter (SwiftShader) draws the world on the CPU: under
      // the prompt on jastow it took nine cores and the prompt to 4 fps
      // (2026-12-08). WebGL 2 on the real GPU is far cheaper (view.mjs).
      const info = adapter.info || {};
      if (info.isFallbackAdapter || adapter.isFallbackAdapter || /swiftshader/i.test(`${info.vendor} ${info.architecture} ${info.device} ${info.description}`)) {
        throw new Error(`WebGPU adapter is software (${info.vendor || '?'} ${info.architecture || ''})`.trim());
      }
      // (The card's own clock, where it has one: what the snow costs, snow-sim.mjs.)
      device = await adapter.requestDevice(adapter.features?.has('timestamp-query') ? { requiredFeatures: ['timestamp-query'] } : {});
      const host = new LensScene3D(canvas, device, options);
      await host.ready;
      return host;
    } catch (error) {
      device?.destroy();
      throw error;
    } finally {
      clearInterval(saying);
      startChannel?.postMessage('started');
    }
  }
  constructor(canvas, device, options = {}) {
    super(canvas, device, options);
    // Split cameras share the switch. Every camera resolves its world before drawing its HUD.
    this.optics = { worldGlass: true };
    // 📺 `localStorage["rax:glaze"] = "off"` shows the screens and the world unglazed.
    const stored = (key) => { try { return localStorage.getItem(key); } catch { return null; } };
    this.glaze = stored('rax:glaze') === 'off' ? 0 : 1;
    const format = navigator.gpu.getPreferredCanvasFormat();
    this.format = format;
    const buffers = [{ arrayStride: 24, attributes: [{ shaderLocation: 0, offset: 0, format: 'float32x3' }, { shaderLocation: 1, offset: 12, format: 'float32x3' }] }];
    // 🖼️ The world's shapes take a second stream: where each corner lies on its texture (project.mjs emit).
    const worldBuffers = [...buffers, { arrayStride: 16, attributes: [{ shaderLocation: 2, offset: 0, format: 'float32x4' }] }];
    this.scene.uvs = new Float32Array(this.scene.maxTriangles * 12);
    this.uvBuffer = device.createBuffer({ size: this.scene.uvs.byteLength, usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST });
    this.pixel = device.createSampler({ magFilter: 'nearest', minFilter: 'linear', addressModeU: 'clamp-to-edge', addressModeV: 'clamp-to-edge' }); // (pixels stay pixels up close)
    const primitive = { topology: 'triangle-list', cullMode: 'none' };
    const depth = { format: this.depthFormat, depthWriteEnabled: true, depthCompare: 'less-equal' };
    const worldModule = device.createShaderModule({ code: world }), hudModule = device.createShaderModule({ code: hud }), lensModule = device.createShaderModule({ code: LENS + strokeWGSL });
    const fragment = GPUShaderStage.FRAGMENT;
    const lensBindings = device.createBindGroupLayout({entries:[
      ...[0,3,5,6,8,9].map(binding=>({binding,visibility:fragment,texture:{}})),
      ...[1,4,7].map(binding=>({binding,visibility:fragment,sampler:{}})),
      {binding:2,visibility:fragment,buffer:{type:'uniform'}},
    ]});
    const lensLayout = device.createPipelineLayout({bindGroupLayouts:[lensBindings]});
    const lensPipeline = target => ({
      layout: lensLayout, vertex: { module: lensModule, entryPoint: 'vertex' }, fragment: { module: lensModule, entryPoint: 'fragment', targets: [{ format: target }] },
      primitive, depthStencil: { format: this.depthFormat, depthWriteEnabled: false, depthCompare: 'always' },
    });
    const fusion = device.createShaderModule({code:fusionShader(true)});
    const made = [
      device.createRenderPipelineAsync({ layout:'auto', primitive, vertex:{module:fusion,entryPoint:'vertex'},
        fragment:{module:fusion,entryPoint:'fragment',targets:[{format},{format:MASK}]} }),
      device.createRenderPipelineAsync({ layout: 'auto', vertex: { module: worldModule, entryPoint: 'vertex', buffers: worldBuffers }, fragment: { module: worldModule, entryPoint: 'fragment', targets: [{ format, blend: { color: { srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha', operation: 'add' }, alpha: { srcFactor: 'one', dstFactor: 'one-minus-src-alpha', operation: 'add' } } }, { format: MASK }] }, primitive, depthStencil: depth }),
      device.createRenderPipelineAsync({ layout: 'auto', vertex: { module: hudModule, entryPoint: 'vertex', buffers }, fragment: { module: hudModule, entryPoint: 'fragment', targets: [{ format, blend: { color: { srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha' }, alpha: { srcFactor: 'one', dstFactor: 'one-minus-src-alpha' } } }] }, primitive, depthStencil: depth }),
      device.createRenderPipelineAsync(lensPipeline(format)),
      device.createRenderPipelineAsync({ layout: 'auto', vertex: { module: worldModule, entryPoint: 'gooVertex' },
        fragment: { module: worldModule, entryPoint: 'gooFragment', targets: [{ format }, { format: MASK }] },
        primitive, depthStencil: depth }),
      device.createRenderPipelineAsync({ layout: 'auto', vertex: { module: worldModule, entryPoint: 'gooVertex' },
        fragment: { module: worldModule, entryPoint: 'gooHudFragment', targets: [{ format, blend: {
          color: { srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha' },
          alpha: { srcFactor: 'one', dstFactor: 'one-minus-src-alpha' },
        } }] }, primitive, depthStencil: { ...depth, depthWriteEnabled: false, depthCompare: 'always' } }),
      // 🫧 (What is behind a bubble keeps its place in the mask, the shade and the depth.)
      device.createRenderPipelineAsync({ layout: 'auto', vertex: { module: worldModule, entryPoint: 'bubbleVertex' },
        fragment: { module: worldModule, entryPoint: 'bubbleFragment', targets: [{ format, writeMask: GPUColorWrite.RED | GPUColorWrite.GREEN | GPUColorWrite.BLUE, blend: {
          color: { srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha' }, alpha: { srcFactor: 'zero', dstFactor: 'one' },
        } }, { format: MASK, writeMask: 0 }] }, primitive, depthStencil: { ...depth, depthWriteEnabled: false } }),
    ];
    if (this.shadows) {
      // The shadows' solids, counted as the shared host counts them, drawn at each picture's own size.
      const count = (depthFailOp) => ({ compare: 'always', failOp: 'keep', passOp: 'keep', depthFailOp });
      made.push(device.createRenderPipelineAsync({
        layout: 'auto', vertex: { module: worldModule, entryPoint: 'vertex', buffers: worldBuffers }, fragment: { module: worldModule, entryPoint: 'fragment', targets: [{ format, writeMask: 0 }, { format: MASK, writeMask: 0 }] }, primitive,
        depthStencil: { format: this.depthFormat, depthWriteEnabled: false, depthCompare: 'less', stencilFront: count('decrement-wrap'), stencilBack: count('increment-wrap') },
      }));
      // The shade: one triangle over the picture, marking it wherever the count is not zero.
      const inside = { compare: 'not-equal', failOp: 'keep', passOp: 'keep', depthFailOp: 'keep' };
      made.push(device.createRenderPipelineAsync({
        layout: 'auto', vertex: { module: worldModule, entryPoint: 'cover', buffers }, fragment: { module: worldModule, entryPoint: 'shaded', targets: [{ format, writeMask: GPUColorWrite.ALPHA }, { format: MASK, writeMask: 0 }] }, primitive,
        depthStencil: { format: this.depthFormat, depthWriteEnabled: false, depthCompare: 'less', stencilFront: inside, stencilBack: inside, stencilWriteMask: 0 },
      }));
    }
    // ❄️ Made when the first snowball is.
    this.snowPipe = kind => device.createRenderPipelineAsync({ layout: 'auto', vertex: { module: worldModule, entryPoint: kind + 'Vertex',
      ...(kind === 'shell' && { buffers: [{ arrayStride: 24, attributes: [0, 1].map(n => ({ shaderLocation: n, offset: n * 12, format: 'float32x3' })) }] }),
      ...(kind === 'puff' && { buffers: [{ arrayStride: 32, stepMode: 'instance', attributes: [0, 1].map(n => ({ shaderLocation: n, offset: n * 16, format: 'float32x4' })) }] }) },
      fragment: { module: worldModule, entryPoint: kind + 'Fragment', targets: [{ format }, { format: MASK }] }, primitive, depthStencil: depth });
    this.uniform = device.createBuffer({ size: LENS_BYTES + FLOATERS.length*STRAND_FLOATS*4, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
    this.sampler = device.createSampler({ magFilter: 'nearest', minFilter: 'nearest' });
    this.smooth = device.createSampler({ magFilter: 'linear', minFilter: 'linear' }); // for a picture drawn finer than it is shown (aa)
    const light=device.createShaderModule({code:lightWGSL});
    const volumes=device.createRenderPipelineAsync({
      layout:'auto', primitive:{topology:'triangle-strip'},
      vertex:{module:light,entryPoint:'vertex',buffers:[{arrayStride:LIGHT_FLOATS*4,stepMode:'instance',
        attributes:[0,1,2,3].map(i=>({shaderLocation:i,offset:i*16,format:'float32x4'}))}]},
      fragment:{module:light,entryPoint:'fragment',targets:[{format,
        blend:{color:{srcFactor:'one',dstFactor:'one'},alpha:{srcFactor:'zero',dstFactor:'one'}}}]},
    });
    this.ready = Promise.all([this.ready, volumes, ...made]).then(([, lightPipe, fusionPipe, worldPipe, hudPipe, lensPipe, gooPipe, gooHudPipe, bubblePipe, solidPipe, markPipe]) => {
      this.fusionPipe = fusionPipe;
      this.lightPipe=lightPipe;
      this.gooPipe = gooPipe; this.gooHudPipe = gooHudPipe; this.bubblePipe = bubblePipe;
      this.worldPipe = worldPipe; this.hudPipe = hudPipe; this.lensPipe = lensPipe; this.solidPipe = solidPipe || null; this.markPipe = markPipe || null;
      this.strokePipe = device.createRenderPipeline({
        layout: lensLayout,
        vertex: { module:lensModule, entryPoint:'strokeVertex', buffers:[{arrayStride:64,stepMode:'instance',
          attributes:[0,1,2,3].map(i=>({shaderLocation:i,offset:i*16,format:'float32x4'}))}] },
        fragment: {module:lensModule,entryPoint:'strokeFragment',targets:[{format}]},
        primitive:{topology:'triangle-strip'}, depthStencil:{format:this.depthFormat,depthCompare:'always',depthWriteEnabled:false},
      });
      this.replayPipeline = () => format === 'rgba8unorm' ? lensPipe : device.createRenderPipeline(lensPipeline('rgba8unorm'));
      this.allocateCamera();
      // 🧱 The resident shapes (resident.mjs): the world's own fragments, fed by corners the card works out. Built after the rest, and left out if it will not build: the page draws everything then, as before.
      if (globalThis.location && new URLSearchParams(location.search).get('resident') === '0') return;
      const residentModule = device.createShaderModule({ code: world + RESIDENT_VERTEX });
      const layout = residentLayout(device);
      const residentPipeline = cutouts => device.createRenderPipelineAsync({
        layout, vertex: { module: residentModule, entryPoint: 'residentVertex' },
        fragment: { module: residentModule, entryPoint: 'fragment', constants: { cutouts },
          targets: [{ format, blend: { color: { srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha', operation: 'add' },
            alpha: { srcFactor: 'one', dstFactor: 'one-minus-src-alpha', operation: 'add' } } }, { format: MASK }] },
        primitive, depthStencil: depth,
      });
      this.residentReady = residentPipeline(1)
        .then((pipe) => {
          this.attachResident(pipe);
          residentPipeline(0).then(solid => { this.coveredPipe = solid; },
            error => console.warn('Covered surfaces use the regular shader:', error?.message || error));
          return pipe;
        }, (error) => console.warn('🧱 resident shapes off:', error?.message || error));
    });
  }
  beginFrame() {
    super.beginFrame();
    this.scene.goo?.begin();
    this.scene.snow?.begin();
  }
  allocateCamera() {
    const { device } = this;
    this.pictures = device.createTexture({ size: [TEXTURE_SIZE, TEXTURE_SIZE, TEXTURE_LAYERS], format: 'rgba8unorm',
      usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST | GPUTextureUsage.RENDER_ATTACHMENT });
    this.bowlUploads=new BowlUploads(true, () => {
      const encoder = device.createCommandEncoder();
      encoder.beginRenderPass({colorAttachments:[{view:this.bowlView, loadOp:'clear', storeOp:'store', clearValue:[0,0,0,0]}]}).end();
      encoder.beginRenderPass({colorAttachments:[{view:this.glowView, loadOp:'clear', storeOp:'store', clearValue:[0,0,0,0]}]}).end();
      device.queue.submit([encoder.finish()]);
    });
    this.bowlTexture=device.createTexture({size:[BOWL_SIZE,2*BOWL_SIZE],format:'rgba8unorm',usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST|GPUTextureUsage.RENDER_ATTACHMENT});
    this.bowlView=this.bowlTexture.createView();
    this.glowTexture=device.createTexture({size:[GLOW_SIZE,2*GLOW_SIZE],format:'r8unorm',usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST|GPUTextureUsage.RENDER_ATTACHMENT});
    this.glowView=this.glowTexture.createView();
    this.deckUploads=new BowlUploads();
    this.deckTexture=device.createTexture({size:[PAINT_SIZE,PAINT_SIZE],format:'rgba8unorm',usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST});
    this.deckPaintView=this.deckTexture.createView();
    this.deckBuffer=device.createBuffer({size:DECK_COUNT*64,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
    this.picturesView = this.pictures.createView({ dimension: '2d-array' });
    this.noMirror = this.pictures.createView({dimension:'2d',baseArrayLayer:0,arrayLayerCount:1});
    this.scaleData = new Float32Array(TEXTURE_LAYERS * 4).fill(1);
    this.coveredLayers = new Uint8Array(TEXTURE_LAYERS);
    this.scaleBuffer = device.createBuffer({ size: this.scaleData.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
    this.scalesDirty = true;
    this.allocateLayers();
  }
  allocateLayers() {
    const { device } = this;
    // Two pictures of the world: the whole of it, and its middle larger.
    this.undertow = null;
    this.drift = new FloaterDrift();
    const camera = () => ({zoom: device.createBuffer({
      size: 288 + (PAINT_VECTORS+STONE_VECTORS+BEAM_SLOTS)*16,
      usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
    })});
    this.layers = [camera(), camera()];
    this.cameras = [...this.layers, camera(), camera()];
    if (!this.isReplayTarget || this.isFilmTarget) this.scene.goo = new GooPass(device, this.gooPipe, this.cameras, this.gooHudPipe, this.bubblePipe);
    if (this.snowPipe && !this.isReplayTarget && !this.isPrintTarget) this.scene.snow = new SnowPass(device, this.snowPipe, this.cameras, this.smooth);
    this.bindWorldLayers();
  }
  attachResident(pipe) {
    this.residentPipe = pipe;
    this.resident = new Resident(this.device, this.scene);
    this.resident.coveredLayers = this.coveredLayers;
    this.resident.useLayouts(pipe.getBindGroupLayout(1), pipe.getBindGroupLayout(2));
    this.bindWorldLayers();
  }
  bindWorldLayers() {
    const {device,worldPipe,solidPipe} = this;
    const mirror = !this.isReplayTarget && this.mirrorView || this.noMirror;
    for (const layer of this.cameras) {
      const pictured = [{binding:7,resource:{buffer:this.deckBuffer}},{binding:6,resource:this.deckPaintView},{binding:5,resource:this.bowlView},{binding:4,resource:mirror}, { binding: 1, resource: this.pixel }, { binding: 2, resource: this.picturesView }, { binding: 3, resource: { buffer: this.scaleBuffer } }];
      pictured.push({binding:8,resource:this.glowView},{binding:9,resource:this.smooth});
      pictured.push({binding:10,resource:!this.isReplayTarget && this.portalView || this.noMirror});
      layer.world = device.createBindGroup({ layout: worldPipe.getBindGroupLayout(0), entries: [{ binding: 0, resource: { buffer: layer.zoom } }, ...pictured] });
      layer.solid = solidPipe ? device.createBindGroup({ layout: solidPipe.getBindGroupLayout(0), entries: [{ binding: 0, resource: { buffer: layer.zoom } }, ...pictured] }) : null;
      layer.resident = this.resident ? device.createBindGroup({ layout: this.residentPipe.getBindGroupLayout(0), entries: [{ binding: 0, resource: { buffer: layer.zoom } }, ...pictured] }) : null;
    }
  }
  toggleWorldGlass() {
    this.optics.worldGlass = !this.optics.worldGlass;
    return this.optics.worldGlass;
  }
  secondCamera(canvas) {
    // Each player allocates texture IDs independently. Geometry uploads share the
    // device queue and finish submitting before the other view begins its frame.
    const camera = Object.create(LensScene3D.prototype);
    for (const key of ['device', 'format', 'depthFormat', 'shadows', 'glaze', 'optics', 'worldPipe', 'hudPipe',
      'lensPipe', 'fusionPipe', 'lightPipe', 'gooPipe', 'gooHudPipe', 'bubblePipe', 'strokePipe', 'replayPipeline', 'solidPipe', 'markPipe', 'pixel', 'sampler', 'smooth', 'buffer', 'uvBuffer', 'uniform', 'cover'])
      camera[key] = this[key];
    camera.canvas = canvas;
    camera.scene = new this.scene.constructor({ maxTriangles: this.scene.maxTriangles });
    camera.scene.uvs = new Float32Array(this.scene.uvs.length);
    camera.allocateCamera();
    // 🧱 Every view of a split keeps its still shapes on the card, as the first does (2026-12-06: measured on jastow with four views, the first spent 0.2 ms a frame on the world and each of the others 1.5, turning the same arena in the page). Each camera has its own keeper, for its own scene and its own page's shapes; the pipeline is the first view's.
    this.residentReady?.then((pipe) => {
      if (!pipe || camera.released) return;
      camera.attachResident(pipe);
    });
    return camera;
  }
  // The live pass has submitted, so this seat's geometry, textures and
  // resident instances are still current. Give the still its own camera
  // attachments. It never reads the screen or the FF1 compositor.
  renderPrint(frame, width, height) {
    const {device,format} = this;
    if (Math.max(width,height)>device.limits.maxTextureDimension2D) return null;
    const target = Object.create(this);
    target.canvas = document.createElement('canvas');
    target.scene = Object.create(this.scene);
    target.bind = target.depth = target.filmMap = target.shadeFace = target.mapRaster = null;
    target.isPrintTarget = true;
    target.allocateLayers();
    try {
      if (this.scene.goo?.count) {
        target.scene.goo.count = this.scene.goo.count;
        target.scene.goo.bubbles = this.scene.goo.bubbles;
        target.scene.goo.data.set(this.scene.goo.data);
      }
      target.resize(width,height);
      const context = target.canvas.getContext('webgpu');
      context.configure({device,format,alphaMode:'opaque'});
      target.outputView = context.getCurrentTexture().createView();
      LensScene3D.prototype.present.call(target,frame);
      return target.canvas;
    } finally {
      target.depth?.destroy();
      target.releaseLayers();
    }
  }
  replayTarget({mirror = false, portal = false} = {}) {
    // Share material textures, pipelines and upload buffers. Each pass submits
    // before the main view writes its geometry, including in split screen.
    const target = Object.create(this);
    target.isReplayTarget = true;
    target.isFilmTarget = !mirror && !portal; // (A tape has its own gore, drawn as one skin as the eye's is.)
    // The mirror has a different camera and submits before the eye. Never
    // flush the eye's pending instances into it or into a wrist recording.
    target.resident = null;
    target.filmMap = target.shadeFace = null;
    target.canvas = { width: TEXTURE_SIZE, height: TEXTURE_SIZE };
    target.scene = replayScene(this.scene, mirror);
    target.lensPipe = this.replayPipeline();
    const views = [];
    target.bind = target.depth = null;
    target.allocateLayers();
    return {
      scene: target.scene,
      size: target.canvas,
      beginFrame() {
        target.scene.beginFrame();
        // The pipeline may finish compiling after the first reflection.
        if ((mirror || portal) && target.residentPipe && !target.resident) target.attachResident(target.residentPipe);
        target.resident?.begin();
        return target.resident;
      },
      present: (frame, layer) => {
        if (mirror || portal) {
          const texture = portal ? 'portalTexture' : 'mirrorTexture';
          const view = portal ? 'portalView' : 'mirrorView';
          const [width,height] = portal
            ? portalSize(this.canvas.width,this.canvas.height,frame.portalSpan,this[texture])
            : reflectionSize(this.canvas.width,this.canvas.height,frame.tiles);
          if (!this[texture] || width !== target.canvas.width || height !== target.canvas.height) {
            this[texture]?.destroy();
            this[texture] = this.device.createTexture({size:[width,height],format:'rgba8unorm',
              usage:GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING});
            this[view] = this[texture].createView();
            this.bindWorldLayers();
            target.resize(width,height);
          }
          target.outputView = this[view];
        } else target.outputView = views[layer] ??= this.pictures.createView({ dimension: '2d', baseArrayLayer: layer, arrayLayerCount: 1 });
        target.scalesDirty = this.scalesDirty;
        LensScene3D.prototype.present.call(target, { ...frame, worldOnly: true });
      },
      destroy() { target.resident?.destroy(); target.depth?.destroy(); target.releaseLayers(); },
    };
  }
  // The textures the world is drawn into, each with its own depth: made again when a size changes.
  releasePictures(layer) {
    layer.picture?.destroy();
    layer.mask?.destroy();
    layer.depth?.destroy();
    if (layer.eyes) {
      for (const eye of layer.eyes) this.releasePictures(eye);
      layer.pair.destroy();
      layer.eyes = layer.fusion = null;
    }
  }
  target(layer, size) {
    const attachment = format => this.device.createTexture({size, format,
      usage:GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING});
    layer.picture = attachment(this.format);
    layer.view = layer.picture.createView();
    layer.mask = attachment(MASK);
    layer.maskView = layer.mask.createView();
    layer.light = null;
    return layer;
  }
  room(sizes, smooth, stereo) {
    const {device} = this;
    const max = device.limits.maxTextureDimension2D;
    let changed = false;
    this.layers.forEach((layer, n) => {
      const w = Math.min(max, Math.max(1, Math.round(this.canvas.width * sizes[n]))), h = Math.min(max, Math.max(1, Math.round(this.canvas.height * sizes[n])));
      if (layer.picture?.width !== w || layer.picture.height !== h) {
        changed = true;
        this.releasePictures(layer);
        this.target(layer, [w,h]);
        layer.depth = device.createTexture({size:[w,h], format:this.depthFormat, usage:GPUTextureUsage.RENDER_ATTACHMENT});
        layer.depthView = layer.depth.createView();
      }
      if (stereo && !layer.eyes) {
        layer.eyes = [0,1].map(() => this.target({}, [w,h]));
        layer.pair = device.createBuffer({size:112, usage:GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
      }
      if (stereo && (!layer.fusion || layer.face !== this.shadeFace || layer.mono !== (stereo.length === 1))) {
        layer.face = this.shadeFace;
        layer.mono = stereo.length === 1;
        const left = layer.eyes[0], right = layer.mono ? left : layer.eyes[1];
        layer.fusion = device.createBindGroup({layout:this.fusionPipe.getBindGroupLayout(0), entries:[
          {binding:0,resource:{buffer:layer.pair}},
          {binding:1,resource:left.view}, {binding:2,resource:right.view},
          {binding:3,resource:left.maskView}, {binding:4,resource:right.maskView},
          {binding:5,resource:this.smooth}, {binding:6,resource:this.sampler},
          {binding:7,resource:this.shadeFace?.createView() || left.view},
        ]});
      }
    });
    if (changed || !this.bind || this.bindSmooth !== smooth || this.boundSea !== this.undertow) {
      this.bind = this.device.createBindGroup({ layout: this.lensPipe.getBindGroupLayout(0), entries: [
        { binding: 0, resource: this.layers[0].view }, { binding: 1, resource: smooth ? this.smooth : this.sampler }, { binding: 2, resource: { buffer: this.uniform } }, { binding: 3, resource: this.layers[1].view }, { binding: 4, resource: this.sampler },
        { binding: 5, resource: this.layers[0].maskView }, { binding: 6, resource: this.layers[1].maskView }, { binding: 7, resource: this.smooth },
        { binding: 8, resource: this.undertow?.view || this.layers[0].view },
        { binding: 9, resource: this.filmMap?.createView() || this.layers[0].view }] });
    }
    this.boundSea = this.undertow;
    this.bindSmooth = smooth;
  }
  // lens: { sx, sy, wide, lens, over, fovea } (project.mjs has the first four).
  // over: texture pixels to a screen pixel where the picture is sharpest.
  // 👁️ fovea (0 to 1; 0: none): the share of the wide picture, from its middle
  // out, that is drawn at that sharpness; the rest is drawn at half of it.
  // The lens draws the picture's edges in, so they were being drawn finer
  // than they are ever shown: this spends the pixels where they are seen.
  // ✨ metal: { layer, up, lamp, power, shift } (view.mjs `shineOf`), or null when nothing metal is drawn or there is no lens to say the picture's scale.
  present({ lights = unlit, stones = noStones, volumes, strokes, portal, hudRuns, worldOnly = false, clear = [0, 0, 0, 1], shadow = null, lens = null, metal = null, roofLayer = -1, stoneLayer=-1, flagstoneLayer=-1, softLayers = null, deckRows=null, mirrorReady = false, glassCrop = FULL } = {}) {
    const { device, scene } = this;
    if (!this.outputView && givingWay()) return; // 🚦 (another window of this browser is coming up: the picture stands as it is)
    if (!this.depth) this.resize(this.canvas.width, this.canvas.height);
    const l = lens || { sx: 1, sy: 1, wide: 1, lens: 0, over: 1, fovea: 0 };
    // 🪶 aa (1, 2 or 3): the world is drawn that many times finer each way than it is shown and each screen pixel takes the mean of what falls in it, so edges are soft where they were stepped (full-screen anti-aliasing, by supersampling).
    const {aa, fovea, core, sizes} = lensScales(l, this.canvas, this.mapRaster);
    const glass = this.optics.worldGlass && !this.isReplayTarget && !l.daylight && !l.blueprint && !l.readingDisplay && !l.bokeh;
    if (this.undertow && !l.crossing) {
      this.undertow.texture.destroy();
      this.undertow = this.bind = null;
    }
    if (l.spray) {
      const {width,height,rgba} = l.spray;
      if (this.filmMap?.width!==width || this.filmMap.height!==height) {
        this.filmMap?.destroy();
        this.filmMap = device.createTexture({size:[width,height],format:'rgba8unorm',
          usage:GPUTextureUsage.COPY_DST|GPUTextureUsage.TEXTURE_BINDING});
        this.bind = null;
      }
      device.queue.writeTexture({texture:this.filmMap},rgba,{bytesPerRow:width*4},[width,height]);
    }
    const cones = !worldOnly && eyePasses(l);
    const shades = cones && l.shades;
    const face = shades?.picture;
    if (face && (face !== this.shadeImage || face.version !== this.shadeVersion)) {
      const {width,height,rgba} = face;
      if (!this.shadeFace) {
        this.shadeFace = device.createTexture({size:[width,height],format:'rgba8unorm',
          usage:GPUTextureUsage.COPY_DST|GPUTextureUsage.TEXTURE_BINDING});
        this.bind = null;
      }
      device.queue.writeTexture({texture:this.shadeFace},rgba,{bytesPerRow:width*4},[width,height]);
      this.shadeImage=face;
      this.shadeVersion=face.version;
    }
    this.room(sizes, aa > 1 || !!l.smooth, cones);
    this.worldPixels = { far: [this.layers[0].picture.width, this.layers[0].picture.height], middle: [this.layers[1].picture.width, this.layers[1].picture.height], fovea, center: l.detailCenter || [0, 0] }; // 🪡 (what the world was drawn at: view.mjs widens slivers to its pixels)
    const cast = this.shadows && shadow?.count > 0 && shadow.first + shadow.count === scene.triangleCount ? shadow : null;
    const { worldCount, shadowFirst, hudFirst, hudCount } = uploadLensGeometry(scene, cast?.first ?? scene.triangleCount, hudRuns, worldOnly,
      (to, from, count, textured) => {
        device.queue.writeBuffer(this.buffer, to * 72, scene.vertices, from * 18, count * 18);
        if (textured) device.queue.writeBuffer(this.uvBuffer, to * 48, scene.uvs, from * 12, count * 12);
      });
    if (strokes) this.frameGeometry = {world:worldCount, hud:hudCount, strokes:strokes.count};
    if (this.scalesDirty) { device.queue.writeBuffer(this.scaleBuffer, 0, this.scaleData); this.scalesDirty = false; }
    device.queue.writeBuffer(this.uniform, 0, new Float32Array([l.sx, l.sy, l.wide, l.lens, fovea, l.idle || 0, l.dither || 0, (l.time ?? performance.now() / 1000) % 1000, ...(shadow?.shade || [1, 1, 1]), l.glaze ?? this.glaze, l.blur?.[0] || 0, l.blur?.[1] || 0, l.focus > 0 ? 1 / l.focus : 0, l.dof || 0, clear[0], clear[1], clear[2], l.mist ?? 1, ...(l.detailCenter || [0, 0]), l.scan || 0, Number(!!l.readingDisplay), ...(l.ring || [0, 0, 0, 0]), l.flight || 0, l.qualityLevel || 0, l.radio?.delay || 0, l.radio?.uneven || 0, ...(l.screenBounds || [-1, -1, 1, 1]), ...(l.glassBounds || [-1, -1, 1, 1]), l.grain || 0,
      l.pivot || 0, l.reach > 0 ? l.reach * this.canvas.width : 1e4, (l.unit || 1 / 320) * this.canvas.width, ...(l.slide || [0, 0, 0]), l.chroma || 0, ...(l.bang || [0, 0, 0, 0]),
      ...(l.radioSource || [0, 0, 0, 0]), ...(l.radioProject || [0, 0, 0, 0]), ...warbleData(l.warble), ...(l.warbleBass || [0, 0, 0, 0]), ...(l.lamp || [0, 0, 0, 0]), ...(l.lampColor || [0, 0, 0, 0]), this.canvas.width / (l.hudWidth || this.canvas.width), l.bokeh || 0, l.lost?.[0] || 0, l.lost?.[1] || 0, Number(!!l.daylight), Number(!!l.darkOutline), l.squint || 0, l.water || 0, ...(l.poolEye || [0,0,0,0]), ...(l.poolR || [0,0,0]), l.poolTime || 0, ...(l.poolU || [0,0,0]), Number(!!l.blueprint), ...(l.poolF || [0,0,0]), l.radio?.innerRadius || 0, ...(l.poolBounds || [0,0,0,0]), l.spray ? 1/l.spray.width : 0, l.spray ? 1/l.spray.height : 0, Number(glass), Number(glass && !!l.firstPerson), this.undertow ? l.crossing : 0, Number(!l.still), Number(!!l.calmSea), l.flow || 0,
      l.pulse?.[0] || 0, l.pulse?.[1] || 0, l.floaterSun ?? .5, Number(!!core), ...(l.rocketWaves || [0,0,0,0,0,0,0,0]),
      ...(l.binocular?.skin || [0,0,0,0]), ...(l.binocular?.eyes || [0,0,0,0]),
      ...(shades?.fit || [0,0,0,0])])); // 📉 (lost: no word from the server; 🎥 bokeh sits in what was the struct's own gap before it)
    if (glass && l.grain > 0) device.queue.writeBuffer(this.uniform,LENS_BYTES,this.drift.step(l));
    if ((!l.blueprint || l.paperCorner) && deckRows && stoneLayer>=0) device.queue.writeBuffer(this.deckBuffer,0,deckRows);
    const m = lens && metal && (metal.seaEye || metal.layer >= 0 || roofLayer >= 0) ? metal : null;
    const flakeTime = (l.time ?? performance.now()/1000) % 1000;
    const shine = [m ? m.layer : -1, l.sx * l.wide, l.sy * l.wide, ...(m?.up || [0, 1, 0]), m?.shift[0] || 0, ...(m?.lamp || [0, 1, 0]), m?.shift[1] || 0, clear[0], clear[1], clear[2], m?.power || 0];
    const packet = (zoom, center, paper) => new Float32Array([zoom, ...shine, ...center, Number(!!l.asleep), roofLayer, 0,0,0,0,
      ...(m?.zenith || clear.slice(0,3)), Number(mirrorReady), ...(m?.east || [-1,0,0]), stoneLayer,
      ...(portal || [0,0,0,0,0,0,0,0,0,0,0,0]), flagstoneLayer, Number(!!l.daylight),
      l.blueprint ? Math.max(1,l.wire || 1) : 0, l.seaBend || 0, ...glassCrop,
      ...(m?.seaEye || [0,0,0]), l.seaFront ?? 0, this.bowlUploads.washMix,
      paper?.[2] || 0, paper?.[0] || 0, paper?.[1] || 0, flakeTime, ...lights, ...this.bowlUploads.uniforms]);
    const packets = [packet(1, [0,0], l.paperCorner)];
    if (fovea) packets.push(packet(1/fovea, l.detailCenter || [0,0]));
    const sun = LIT && lens && metal && !m && new Float32Array([...metal.up, metal.shift?.[0] || 0,
      ...metal.lamp, metal.shift?.[1] || 0, clear[0], clear[1], clear[2], metal.power || 0]);
    const soft = LIT && new Float32Array(softLayers || [-1,-1,-1,-1]);
    const stencil = this.shadows ? { stencilClearValue: 0, stencilLoadOp: 'clear', stencilStoreOp: 'discard' } : {};
    scene.goo?.upload();
    scene.snow?.upload();
    if (volumes?.count) {
      this.lightBuffer ??= device.createBuffer({size:volumes.data.byteLength,usage:GPUBufferUsage.VERTEX|GPUBufferUsage.COPY_DST});
      device.queue.writeBuffer(this.lightBuffer,0,volumes.data,0,volumes.count*LIGHT_FLOATS);
    }
    const residents = this.isPrintTarget ? this.resident?.count : (!worldOnly || this.isReplayTarget) && !!this.resident?.flush();
    const sheet = residents ? this.resident.sheetStart(hudRuns) : null;
    const encoder = device.createCommandEncoder();
    if (!this.isReplayTarget && !this.isPrintTarget) scene.snow?.compute(encoder); // ❄️
    // 1. The world, flat and wide, with its shadows: once whole, once its middle.
    const draw = (layer, target, n, cone) => {
      const buffer = layer.zoom;
      packets[n].set(cone, 20);
      device.queue.writeBuffer(buffer, 0, packets[n]);
      if (sun) device.queue.writeBuffer(buffer, 16, sun);
      if (soft) device.queue.writeBuffer(buffer, 272 + PAINT_VECTORS*16, soft);
      device.queue.writeBuffer(buffer, 288 + PAINT_VECTORS*16, stones);
      if (l.blackout || layer.hasBeam) {
        device.queue.writeBuffer(buffer, 288 + (PAINT_VECTORS+STONE_VECTORS)*16, l.blackout || darkOff);
        layer.hasBeam=!!l.blackout;
      }

      const timestampWrites = n || worldOnly ? undefined : scene.snow?.clock('world');
      const pass = encoder.beginRenderPass({ ...(timestampWrites && { timestampWrites }),
        colorAttachments: [{ view: target.view, clearValue: clear, loadOp: 'clear', storeOp: 'store' }, { view: target.maskView, clearValue: [0, 0, 0, 0], loadOp: 'clear', storeOp: l.blueprint && !strokes ? 'discard' : 'store' }],
        depthStencilAttachment: { view: this.layers[n].depthView, depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'discard', ...stencil },
      });
      // 🧱 (The resident shapes first, the page's after: what is drawn over them, the see-through and the smoke, is still laid over what is there.)
      if (residents && layer.resident) {
        pass.setPipeline(this.residentPipe);
        pass.setBindGroup(0, layer.resident);
        this.resident.encode(pass, false, this.residentPipe, !portal && this.coveredPipe);
      }
      scene.goo?.encode(pass, layer);
      scene.snow?.encode(pass, layer);
      if (worldCount) {
        pass.setPipeline(this.worldPipe); pass.setBindGroup(0, layer.world);
        pass.setVertexBuffer(0, this.buffer); pass.setVertexBuffer(1, this.uvBuffer);
        const first = sheet ?? worldCount;
        if (first) pass.draw(first * 3);
      }
      if (sheet !== null) {
        pass.setPipeline(this.residentPipe); pass.setBindGroup(0, layer.resident);
        this.resident.encode(pass, true);
        if (worldCount > sheet) {
          pass.setPipeline(this.worldPipe); pass.setBindGroup(0, layer.world);
          pass.draw((worldCount - sheet) * 3, 1, sheet * 3);
        }
      }
      scene.goo?.encodeBubbles(pass, layer);
      if (cast && this.solidPipe && this.markPipe) {
        pass.setPipeline(this.solidPipe); pass.setBindGroup(0, layer.solid); pass.setVertexBuffer(0, this.buffer); pass.setVertexBuffer(1, this.uvBuffer); pass.setStencilReference(0); pass.draw(cast.count * 3, 1, shadowFirst * 3);
        pass.setPipeline(this.markPipe); pass.setVertexBuffer(0, this.cover); pass.setStencilReference(0); pass.draw(3);
      }
      pass.end();
      if (volumes?.count) {
        target.light ??= device.createBindGroup({layout:this.lightPipe.getBindGroupLayout(0),entries:[
          {binding:0,resource:{buffer:layer.zoom}},{binding:1,resource:target.maskView}]});
        const glow=encoder.beginRenderPass({colorAttachments:[{view:target.view,loadOp:'load',storeOp:'store'}]});
        glow.setPipeline(this.lightPipe);
        glow.setBindGroup(0,target.light);
        glow.setVertexBuffer(0,this.lightBuffer);
        glow.draw(4,volumes.count);
        glow.end();
      }
    };
    for (let n=0; n<packets.length; n++) {
      const layer = this.layers[n];
      if (cones) {
        draw(layer, layer.eyes[0], n, cones[0]);
        if (cones[1]) draw(this.cameras[n+2], layer.eyes[1], n, cones[1]);
        device.queue.writeBuffer(layer.pair, 0, new Float32Array(fusionParams(l,n && fovea,cones)));
        const fuse = encoder.beginRenderPass({colorAttachments:[
          {view:layer.view,loadOp:'clear',storeOp:'store'},
          {view:layer.maskView,loadOp:'clear',storeOp:'store'},
        ]});
        fuse.setPipeline(this.fusionPipe);
        fuse.setBindGroup(0,layer.fusion);
        fuse.draw(3);
        fuse.end();
      } else draw(layer, layer, n, [0,0,0,0]);
    }
    // Save one lensed frame before drawing any HUD. Only the crossing
    // allocates a texture. Bind it for reading on the following frame.
    if (l.saveSea && !worldOnly && !this.undertow) {
      const texture = device.createTexture({ size:[this.canvas.width, this.canvas.height], format:this.format,
        usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING });
      const view = texture.createView();
      const copy = encoder.beginRenderPass({
        colorAttachments: [{view, clearValue:clear, loadOp:'clear', storeOp:'store'}],
        depthStencilAttachment: {view:this.depthView, depthClearValue:1, depthLoadOp:'clear', depthStoreOp:'discard', ...stencil},
      });
      copy.setPipeline(this.lensPipe); copy.setBindGroup(0, this.bind); copy.draw(3, 1, 0, 1); copy.end();
      this.undertow = {texture,view};
    }
    // 2. Through the lens to the screen, then the HUD over it, straight.
    let pass = encoder.beginRenderPass({
      colorAttachments: [{ view: this.outputView ?? this.context.getCurrentTexture().createView(), clearValue: clear, loadOp: 'clear', storeOp: 'store' }],
      depthStencilAttachment: { view: this.depthView, depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'discard', ...stencil },
    });
    pass.setPipeline(this.lensPipe); pass.setBindGroup(0, this.bind); pass.draw(3);
    if (this.splitHudView && !worldOnly && !this.isReplayTarget) {
      pass.end();
      pass = encoder.beginRenderPass({
        colorAttachments: [{ view: this.splitHudView, clearValue: [0,0,0,0], loadOp: 'clear', storeOp: 'store' }],
        depthStencilAttachment: { view: this.depthView, depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'discard', ...stencil },
      });
    }
    if (strokes?.count && !worldOnly) {
      if (!this.strokeBuffer || this.strokeBuffer.size < strokes.data.byteLength) {
        this.strokeBuffer?.destroy();
        this.strokeBuffer=device.createBuffer({size:strokes.data.byteLength,usage:GPUBufferUsage.COPY_DST|GPUBufferUsage.VERTEX});
      }
      device.queue.writeBuffer(this.strokeBuffer,0,strokes.data,0,strokes.count*16);
      pass.setPipeline(this.strokePipe); pass.setBindGroup(0,this.bind);
      pass.setVertexBuffer(0,this.strokeBuffer); pass.draw(4,strokes.count);
    }
    if (!worldOnly) scene.goo?.encodeHud(pass);
    if (hudCount) { pass.setPipeline(this.hudPipe); pass.setVertexBuffer(0, this.buffer); pass.draw(hudCount * 3, 1, hudFirst * 3); }
    pass.end();
    const timed = !worldOnly && scene.snow?.resolve(encoder);
    device.queue.submit([encoder.finish()]);
    if (timed) scene.snow.read(timed);
  }
  // 🖼️ Lay a picture on texture layer `layer`: { width, height, pixels }
  // (RGBA bytes, as a KidLisp buffer is), or anything the browser can copy
  // from (an ImageBitmap, a canvas, an image). Larger than TEXTURE_SIZE: the
  // caller shrinks it first (textures.mjs). Back comes the bytes sent.
  texture(layer, picture, still = false) {
    if (!(layer >= 0 && layer < TEXTURE_LAYERS) || !picture) return 0;
    const width = Math.min(TEXTURE_SIZE, picture.width | 0), height = Math.min(TEXTURE_SIZE, picture.height | 0);
    if (!width || !height) return 0;
    if (picture.pixels) {
      this.device.queue.writeTexture({ texture: this.pictures, origin: [0, 0, layer] }, picture.pixels,
        { bytesPerRow: picture.width * 4, rowsPerImage: picture.height }, [width, height, 1]);
    } else {
      this.device.queue.copyExternalImageToTexture({ source: picture }, { texture: this.pictures, origin: [0, 0, layer] }, [width, height]);
    }
    this.textureScale(layer, width, height);
    // A partial layer can sample outside the upload at the UV boundary.
    // Only inspect still pictures. Moving pictures keep their alpha test.
    if (still && picture.pixels && width === TEXTURE_SIZE && height === TEXTURE_SIZE && width === picture.width) {
      const end = width * height * 4;
      let i = 3;
      for (; i < end && picture.pixels[i] >= 128; i += 4) {}
      this.coveredLayers[layer] = i >= end;
    }
    return width * height * 4;
  }
  // Direct texture renders and uploaded pictures share the same UV scale.
  textureScale(layer, width, height) {
    this.coveredLayers[layer] = 0;
    const at = layer * 4;
    if (this.scaleData[at] !== width / TEXTURE_SIZE || this.scaleData[at + 1] !== height / TEXTURE_SIZE) {
      this.scaleData[at] = width / TEXTURE_SIZE; this.scaleData[at + 1] = height / TEXTURE_SIZE; this.scalesDirty = true;
    }
  }
  setPlatformPaint(source) {
    this.deckUploads.update(source,(x,y,bytes)=>this.device.queue.writeTexture({texture:this.deckTexture,origin:[x,y]},bytes,{bytesPerRow:PAINT_TILE*4},[PAINT_TILE,PAINT_TILE]));
  }
  setBowlPaint(source, drop, darkness) {
    this.bowlUploads.updateMetal(source,(x,y,bytes,width,height,glow) => {
      this.device.queue.writeTexture({texture:this.bowlTexture,origin:[x,y]},bytes,{bytesPerRow:width*4},[width,height]);
      if (glow) this.device.queue.writeTexture({texture:this.glowTexture,origin:[x/4,y/4]},glow,{bytesPerRow:width/4},[width/4,height/4]);
    }, drop, darkness);
  }
  releaseCamera() {
    this.lightBuffer?.destroy();
    this.strokeBuffer?.destroy();
    this.deckTexture.destroy();this.deckBuffer.destroy();
    this.bowlTexture.destroy();
    this.glowTexture.destroy();
    this.mirrorTexture?.destroy();
    this.portalTexture?.destroy();
    this.pictures.destroy();
    this.scaleBuffer.destroy();
    this.releaseLayers();
  }
  releaseLayers() {
    this.scene.goo?.buffer.destroy();
    this.scene.snow?.destroy();
    this.filmMap?.destroy();
    this.shadeFace?.destroy();
    this.undertow?.texture.destroy();
    for (const layer of this.layers) this.releasePictures(layer);
    for (const camera of this.cameras) camera.zoom.destroy();
  }
  destroy() {
    this.releaseCamera();
    this.uvBuffer.destroy();
    this.uniform.destroy();
    super.destroy();
  }
}

// One FF1 swapchain. Each game session submits its camera and HUD to a texture.
const splitShader = `
@group(0) @binding(0) var leftEye: texture_2d<f32>;
@group(0) @binding(1) var rightEye: texture_2d<f32>;
@group(0) @binding(2) var pixel: sampler;
struct Layout { screen: vec4f, state: vec4f, more: vec4f }
@group(0) @binding(3) var<uniform> splitInfo: Layout;
@group(0) @binding(4) var thirdEye: texture_2d<f32>;
@group(0) @binding(5) var firstHud: texture_2d<f32>;
@group(0) @binding(6) var secondHud: texture_2d<f32>;
@group(0) @binding(7) var thirdHud: texture_2d<f32>;
@group(0) @binding(8) var fourthEye: texture_2d<f32>;
@group(0) @binding(9) var fourthHud: texture_2d<f32>;
@vertex fn vertex(@builtin(vertex_index) i: u32) -> @builtin(position) vec4f {
  return vec4f(f32((i << 1u) & 2u) * 2. - 1., f32(i & 2u) * 2. - 1., 0., 1.);
}
@fragment fn fragment(@builtin(position) p: vec4f) -> @location(0) vec4f {
  let size = splitInfo.screen.xy;
  let uv = p.xy / size;
  let seam = splitInfo.screen.z;
  let count = splitInfo.screen.w;
  let phase = splitInfo.state.x;
  // 🪡 The seam between views is a few of the picture's own pixels, dithered (2026-12-06, @jeffrey: "more subtle / tinier and dithered … cuter … just a few pixels wide not this big shmear"). It was a soft blend 4% of the screen to each side. Now each pixel is wholly one view or the other, chosen against a four-by-four pattern across a band five pixels wide, and the band wanders a pixel or two as it goes.
  let band = 2.5 / size.x;
  let bandY = 2.5 / size.y;
  let sway = (1.2 * sin(uv.y * 9. + phase) + .6 * sin(uv.y * 23. - phase * .7)) / size.x;
  let grain = dither(p.xy);
  let columns = count > 1.;
  let rightWidth = 1. - seam;
  let w1 = select(1., seam, columns);
  let h1 = select(1., .5, count == 4.);
  let h2 = select(1., .5, count >= 3.);
  var world = picture(leftEye, uv, vec2f(0.), vec2f(w1, h1), splitInfo.state.y);
  var hud = picture(firstHud, uv, vec2f(0.), vec2f(w1, h1), splitInfo.state.y);
  // (Four: the fourth view is the quarter under the first, run into it across the same soft seam the right column has.)
  if (count == 4. && uv.y > .5 - bandY * 2. && uv.x < seam + band * 2.) {
    let origin4 = vec2f(0., .5);
    let extent4 = vec2f(w1, .5);
    let low = picture(fourthEye, uv, origin4, extent4, splitInfo.more.x);
    let flow4 = 1.2 * sin(uv.x * 14. - phase) / size.y; // (the same wander as the right column's seam, so the line across the middle is one line)
    if (smoothstep(.5-bandY+flow4, .5+bandY+flow4, uv.y) > grain) { world = low; }
    if (uv.x < seam && uv.y >= .5) { hud = picture(fourthHud, uv, origin4, extent4, splitInfo.more.x); }
  }
  if (columns && uv.x >= seam - band * 2.) {
    let origin2 = vec2f(seam, 0.);
    let extent = vec2f(rightWidth, h2);
    var right = picture(rightEye, uv, origin2, extent, splitInfo.state.z);
    if (uv.x >= seam) { hud = picture(secondHud, uv, origin2, extent, splitInfo.state.z); }
    if (count >= 3. && uv.y > .5 - bandY * 2.) {
      let origin3 = vec2f(seam, .5);
      let bottom = picture(thirdEye, uv, origin3, extent, splitInfo.state.w);
      let flow = 1.2 * sin(uv.x * 14. - phase) / size.y;
      if (smoothstep(.5-bandY+flow, .5+bandY+flow, uv.y) > grain) { right = bottom; }
      if (uv.x >= seam && uv.y >= .5) { hud = picture(thirdHud, uv, origin3, extent, splitInfo.state.w); }
    }
    if (smoothstep(seam-band+sway, seam+band+sway, uv.x) > grain) { world = right; }
  }
  return vec4f(world.rgb * (1. - hud.a) + hud.rgb, 1.);
}
// (An ordered four-by-four threshold, a sixteenth to fifteen sixteenths, by the pixel.)
fn dither(at: vec2f) -> f32 {
  var pattern = array<f32, 16>(0., 8., 2., 10., 12., 4., 14., 6., 3., 11., 1., 9., 15., 7., 13., 5.);
  return (pattern[(u32(at.y) & 3u) * 4u + (u32(at.x) & 3u)] + .5) / 16.;
}
fn picture(img: texture_2d<f32>, uv: vec2f, origin: vec2f, extent: vec2f, ready: f32) -> vec4f {
  if (ready == 0.) { return vec4f(0.); }
  let src = vec2f(textureDimensions(img));
  let dst = extent * splitInfo.screen.xy;
  let aspect = (dst.x / dst.y) / (src.x / src.y);
  let fit = vec2f(min(1., aspect), min(1., 1. / aspect));
  let local = ((uv-origin)/extent - .5) * fit + .5;
  return textureSampleLevel(img, pixel, clamp(local, vec2f(0.), vec2f(1.)), 0.);
}`;

export async function createSplitDisplay(layout, options) {
  const surface = document.createElement('canvas');
  surface.dataset.raxDisplay = '';
  surface.setAttribute('aria-hidden', 'true');
  const renderer = await LensScene3D.create(surface, options);
  const { device, format, context } = renderer;
  const module = device.createShaderModule({ code: splitShader });
  let pipe;
  try {
    pipe = await device.createRenderPipelineAsync({ layout: 'auto',
      vertex: { module, entryPoint: 'vertex' },
      fragment: { module, entryPoint: 'fragment', targets: [{ format }] } });
  } catch (error) { renderer.destroy(); throw error; }
  layout.before(surface);
  const uniform = device.createBuffer({ size: 48, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
  const cameras = [null, null, null, null];
  let last = 0, group, bound = [];

  const reducedMotion = matchMedia('(prefers-reduced-motion: reduce)');
  function compose(now) {
    const slots = window.raxLocalSlots?.length ? window.raxLocalSlots : [0];
    const views = slots.map(id => cameras[id]);
    const ready = views.find(camera => camera?.image);
    if (!ready) return;
    last = now;
    const raster = views.find(camera => camera?.mapRaster)?.mapRaster;
    const height = raster?.displayH ?? Math.max(1, ...views.map((camera,i) => (camera?.image?.height || 0) * (views.length === 4 || (views.length === 3 && i > 0) ? 2 : 1)));
    const width = raster?.displayW ?? Math.max(1, Math.round(height * surface.clientWidth / Math.max(1, surface.clientHeight)));
    if (surface.width !== width || surface.height !== height) { surface.width = width; surface.height = height; }
    composite(context,views,ready,width,height,now);
  }
  function composite(target,views,ready,width,height,now) {
    const textures = [0,1,2,3].map(i => views[i]?.image ? views[i] : ready);
    const bindings = [...textures.map(t => t.image), ...textures.map(t => t.hud)];
    if (bindings.some((tex,i) => tex !== bound[i])) {
      const units = [0,1,4,8,5,6,7,9];
      group = device.createBindGroup({ layout: pipe.getBindGroupLayout(0), entries: [
        ...bindings.map((tex,i) => ({ binding: units[i], resource: tex.createView() })),
        { binding: 2, resource: renderer.sampler }, { binding: 3, resource: { buffer: uniform } }] });
      bound = bindings;
    }
    device.queue.writeBuffer(uniform, 0, new Float32Array([width, height, .5, views.length,
      reducedMotion.matches ? 0 : (now / 1600) % (20 * Math.PI), ...[0,1,2].map(i => Number(!!views[i]?.image)), Number(!!views[3]?.image), 0, 0, 0]));
    const encoder = device.createCommandEncoder();
    const pass = encoder.beginRenderPass({ colorAttachments: [{ view: target.getCurrentTexture().createView(),
      loadOp: 'clear', clearValue: [0, 0, 0, 1], storeOp: 'store' }] });
    pass.setPipeline(pipe); pass.setBindGroup(0, group); pass.draw(3); pass.end();
    device.queue.submit([encoder.finish()]);
  }

  function attach(canvas, index, onDeviceLost) {
    const host = index ? renderer.secondCamera(canvas) : renderer;
    host.canvas = canvas;
    const camera = { image: null };
    cameras[index] = camera;
    const present = host.present.bind(host);
    host.present = (frame) => {
      if (cameras[index] !== camera) return;
      const { width, height } = canvas;
      camera.mapRaster = host.mapRaster;
      if (!camera.image || camera.image.width !== width || camera.image.height !== height) {
        camera.image?.destroy();
        camera.image = device.createTexture({ format, size: [width, height],
          usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING });
        camera.hud?.destroy();
        camera.hud = device.createTexture({format, size:[width,height],
          usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING});
        host.splitHudView = camera.hud.createView();
        host.outputView = camera.image.createView();
      }
      present(frame);
      const now = performance.now();
      // (The last view drawn here puts the screen together. A view in a process of its own is not drawn here: pair-desk.mjs `apart`.)
      const here = (window.raxLocalSlots || [0]).filter(id => cameras[id]);
      if (index === (here.at(-1) ?? 0) || now - last > 24) compose(now);
    };
    if (index) {
      const release = () => {
        if (cameras[index] !== camera) return;
        cameras[index] = null;
        camera.image?.destroy(); camera.hud?.destroy(); host.depth?.destroy(); host.released = true; host.resident?.destroy(); host.resident = null; host.releaseCamera();
        compose(performance.now());
      };
      device.lost.then(info => { if (cameras[index] === camera && info.reason !== 'destroyed') onDeviceLost?.(); });
      host.destroy = release;
      canvas.ownerDocument.defaultView.addEventListener('pagehide', release, { once: true });
    }
    return host;
  }
  return { attach };
}
