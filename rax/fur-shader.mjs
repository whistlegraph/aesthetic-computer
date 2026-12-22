// 🧶 The fur pigment (fur.mjs draws the shells; skin.mjs FUR_SURFACE tags
// them), shared by the two hosts as the pool wildlife's is (pool-shader.mjs).
// 2026-12-22, @jeffrey: "it doesnt look airy and soft … it still looks hard …
// we need better alpha fuzz shader".
//
// A shell is not cut into hairs: it is see-through, and less of it is there
// the further off the skin it is. Close by, each tuft is a soft dot that
// narrows as it rises and ends at its own length. From further off, where a
// tuft is under a pixel, the shell is the even haze those tufts add up to.
// So the outline is a few pixels of thinning colour and never a hard edge.
// The colour is dark down in the coat and pale at the tips, and light comes
// through the fuzz where the body turns away from the eye.
//
// uv counts tufts across the body at rest; the answer is colour and cover
// (no cover: the card does not draw the pixel).
import { FUR_SURFACE, FUR_SHELLS } from './skin.mjs';

export function furShader(wgsl) {
  const vec = wgsl ? 'let' : 'vec3', vec2 = wgsl ? 'let' : 'vec2', scalar = wgsl ? 'let' : 'float';
  const body = `
  // How far off the skin this shell is: just over it … the tips.
  ${scalar} h = (${FUR_SURFACE + 1}. - tag) / ${FUR_SHELLS}.;
  ${vec} n = normal / max(length(normal), 1e-12);
  ${vec} v = normalize(eye);
  ${scalar} facing = dot(n, v);
  ${scalar} rim = 1. - clamp(abs(facing), 0., 1.);
  // One tuft a cell: where it stands, how tall it grows.
  ${vec2} cell = floor(uv);
  ${scalar} seed = fract(sin(dot(cell, vec2f(127.1, 311.7))) * 43758.5453);
  ${scalar} second = fract(seed * 61.37 + .29);
  ${scalar} third = fract(seed * 17.91 + .61);
  ${scalar} tall = .4 + .6 * seed;
  ${scalar} rise = clamp(h / tall, 0., 1.);
  ${scalar} wide = .48 - .38 * rise;
  ${vec2} stand = vec2f(.5) + (vec2f(second, third) - vec2f(.5)) * (1.8 * (.5 - wide));
  ${scalar} tuft = (1. - smoothstep(wide * .35, wide, length(fract(uv) - stand))) * (1. - smoothstep(tall - .14, tall, h));
  // Down in the coat the tufts run together. (under: how much of a low shell is hair whatever the tuft.)
  ${scalar} under = .85 * (1. - h) * (1. - h);
  ${scalar} close = under + (1. - under) * tuft;
  // What the tufts of this shell add up to, for when one is under a pixel.
  ${scalar} haze = .04 + .9 * pow(1. - h, 1.4);
  ${scalar} fine = 1. - smoothstep(.25, .9, footprint);
  ${scalar} cover = .94 * mix(haze, close, .66 * fine);
  ${vec} pale = vec3f(1., .96, .88);
  ${vec} hair = raw * ((.74 + .36 * h) * (1. + (.16 * second - .08) * fine));
  ${vec} tip = mix(hair, pale, .3 * h * h);
  // (The facet's normal, turned to the eye: enough to say which side the light is on.)
  ${scalar} toward = .5 + .5 * dot(n * (-sign(facing)), light);
  ${scalar} glow = rim * rim * (.18 + .5 * h) * (.4 + .6 * toward);
  // A shell writes its depth however thin it is, and the shadows are cast on that depth: thin fur on the side away
  // from the light would shade the floor seen through it. So that side is drawn only where it is thick, and the lit
  // side thins away, its faintest hair at some pixels and not at others (grain: 0 … 1, a pixel's own).
  ${scalar} lit = smoothstep(.4, .62, toward);
  ${scalar} least = mix(mix(.42, .1, lit), mix(.5, .4, lit), grain);
  return vec4f(clamp(tip * (.9 + .16 * toward) + pale * (.5 * glow), vec3f(0.), vec3f(1.)), cover * step(least, cover));
}`;
  if (wgsl) return 'fn furFinish(raw: vec3f, normal: vec3f, eye: vec3f, light: vec3f, tag: f32, uv: vec2f, footprint: f32, grain: f32) -> vec4f {' + body;
  return 'vec4 furFinish(vec3 raw, vec3 normal, vec3 eye, vec3 light, float tag, vec2 uv, float footprint, float grain) {' +
    body.replaceAll('vec4f', 'vec4').replaceAll('vec3f', 'vec3').replaceAll('vec2f', 'vec2');
}
