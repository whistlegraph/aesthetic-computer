// 🐟 The pool wildlife's skins (pool-life.mjs): five procedural pigments the
// two hosts share, as the flowers' are (flower-shader.mjs). The mesh carries
// its light, laid on smoothly corner by corner, so a body is shaded here
// from its own coordinates and the facet's normal gives only the rim and
// the sun's glint. Fine structure fades below a pixel.
//
// uv, in the animal's rest pose (program metres):
//   scales, hide   x along the body, nose forward; y from the back (0) to the belly (1)
//   shell, jelly   x, z seen from above
//   fin            x along the fin, y across it
import { SCALE_SURFACE, HIDE_SURFACE, SHELL_SURFACE, JELLY_SURFACE } from './skin.mjs';

export function lifeShader(wgsl) {
  const vec = wgsl ? 'let' : 'vec3', vec2 = wgsl ? 'let' : 'vec2', scalar = wgsl ? 'let' : 'float';
  const body = `
  // (The room's haze and the water pale everything in the pool, so the pigment starts deeper than the program's ink.)
  ${vec} ink = clamp(mix(vec3f(dot(raw, vec3f(.3, .59, .11))), raw, 1.45), vec3f(0.), vec3f(1.));
  ${vec} n = normal / max(length(normal), 1e-12);
  ${vec} v = normalize(eye);
  ${vec} r = reflect(v, n);
  ${scalar} front = clamp(abs(dot(n, v)), 0., 1.);
  ${scalar} rim = (1. - front) * (1. - front);
  // (The facet's own normal: a glint is one facet wide, so it is kept faint and the wet stripe does the shining.)
  ${scalar} glint = .4 * pow(max(0., dot(r, light)), 24.);
  ${scalar} fine = 1. - smoothstep(.008, .04, footprint);
  ${scalar} coarse = 1. - smoothstep(.03, .14, footprint);
  ${vec} sky = vec3f(.45, .76, 1.);
  ${vec} white = vec3f(1., .98, .93);
  ${vec} film = .5 + .5 * cos(vec3f(.4, 2.5, 4.6) + vec3f(6. * front + 5. * uv.x + 3. * uv.y));
  // A wet stripe of light along the top of a body, from its own coordinates: it does not break on the facets.
  ${scalar} back = 1. - uv.y;
  ${scalar} wet = pow(max(0., 1. - 2.3 * uv.y), 3.);
  if (tag > ${SCALE_SURFACE - .5}) {
    // Rows of overlapping scales, each row half a scale on from the last.
    ${scalar} row = uv.y * 8.;
    ${scalar} odd = step(.5, fract(floor(row) * .5));
    ${vec2} cell = vec2f(fract(uv.x * 22. + .5 * odd), fract(row));
    ${scalar} lap = smoothstep(.3, .52, length((cell - vec2f(.5, .4)) * vec2f(1., .85)));
    ${scalar} boss = 1. - smoothstep(0., .34, length(cell - vec2f(.5, .58)));
    ${scalar} line = 1. - smoothstep(0., .035, abs(uv.y - .5));
    ${vec} pale = ink * .6 + vec3f(.4, .37, .3);
    ${vec} skin = mix(ink * (1.04 - .2 * back * back), pale, .55 * smoothstep(.6, .95, uv.y));
    ${vec} lit = skin * (1. - fine * (.42 * lap + .14 * line)) + skin * (.22 * boss * fine);
    return clamp(mix(lit, lit * (.5 + 1.05 * film), .26) + sky * (.2 * rim) + white * (.5 * glint + .2 * wet),
      vec3f(0.), vec3f(1.));
  }
  if (tag > ${HIDE_SURFACE - .5}) {
    // Smooth hide: dark along the back, pale below, and the water's light dappled across it.
    ${scalar} net = (.5 + .5 * cos(uv.x * 17. + 2.2 * sin(uv.y * 9. + uv.x * 5.))) *
      (.5 + .5 * cos(uv.y * 13. + 1.7 * sin(uv.x * 11.)));
    ${scalar} dapple = smoothstep(.45, .9, net) * coarse * back;
    ${vec} skin = mix(ink * (1.02 - .3 * back * back), ink * .5 + vec3f(.4, .43, .44), .7 * smoothstep(.5, .86, uv.y));
    return clamp(skin * (1. + .34 * dapple) + sky * (.2 * rim) + white * (.62 * glint + .1 * wet),
      vec3f(0.), vec3f(1.));
  }
  if (tag > ${SHELL_SURFACE - .5}) {
    // Scutes: staggered plates with dark seams and the rings they grew by.
    ${vec2} p = uv * 5.2;
    ${scalar} shift = .5 * step(.5, fract(floor(p.y) * .5));
    ${vec2} plate = abs(vec2f(fract(p.x + shift), fract(p.y)) - vec2f(.5));
    ${scalar} edge = max(plate.x, plate.y);
    ${scalar} seam = smoothstep(.36, .48, edge);
    ${scalar} rings = .5 + .5 * cos(edge * 44.);
    ${vec} horn = ink * (1. - coarse * (.5 * seam + .13 * rings * (1. - seam))) +
      vec3f(.2, .15, .03) * (coarse * (1. - smoothstep(0., .3, edge)));
    return clamp(horn + sky * (.22 * rim) + white * (.5 * glint), vec3f(0.), vec3f(1.));
  }
  if (tag > ${JELLY_SURFACE - .5}) {
    // A bell lit from inside: veins out from the crown, and its edge the brightest.
    ${scalar} far = length(uv);
    ${vec2} d = uv / max(far, 1e-4);
    ${vec2} two = vec2f(d.x * d.x - d.y * d.y, 2. * d.x * d.y);
    ${vec2} four = vec2f(two.x * two.x - two.y * two.y, 2. * two.x * two.y);
    ${scalar} spokes = .5 + .5 * (four.x * four.x - four.y * four.y);
    ${scalar} veins = spokes * spokes * spokes * smoothstep(.04, .2, far) * coarse;
    ${scalar} bands = (.5 + .5 * cos(far * 36.)) * coarse;
    return clamp(ink * (.7 + .6 * veins) + film * (.14 + .2 * rim) + vec3f(1., .9, 1.) * (.42 * rim + .14 * bands + .3 * glint),
      vec3f(0.), vec3f(1.));
  }
  // A fin: fine rays along it, and the light coming through its thin edge.
  ${scalar} rays = (.5 + .5 * cos(uv.y * 400.)) * fine;
  return clamp(ink * (.84 + .3 * rays) + ink * (.2 * rim) + film * (.1 + .12 * rim) + sky * (.24 * rim) + white * (.3 * glint),
    vec3f(0.), vec3f(1.));
}`;
  if (wgsl) return 'fn lifeFinish(raw: vec3f, normal: vec3f, eye: vec3f, light: vec3f, tag: f32, uv: vec2f, footprint: f32) -> vec3f {' + body;
  return 'vec3 lifeFinish(vec3 raw, vec3 normal, vec3 eye, vec3 light, float tag, vec2 uv, float footprint) {' +
    body.replaceAll('vec3f', 'vec3').replaceAll('vec2f', 'vec2');
}
