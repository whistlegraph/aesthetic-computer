import { keyOf } from './texture-keys.mjs';
// 🖼️ Skins: which triangles of a model wear a texture, and where on it each
// corner lies. Seven numbers a triangle: the texture's key (texture-keys.mjs
// `keyOf`; -1 for none) and u, v for each corner (0 … 1 across the texture,
// v down). Kept beside the model (paint.mjs makes them, project.mjs reads
// them), so the model itself stays eighteen numbers a triangle.
const SKINS = new WeakMap();
export const SKIN_FLOATS = 7;
export const SMOOTH_SURFACE = -2; // Untextured, smoothly lit geometry has no facet bevel.
export const GLOSS_SURFACE = -5, IRIDESCENT_SURFACE = -6;
export const STEEL_SURFACE = -5.25; // 🔪 Polished steel: it shows a sky, a snowfield and two strip lights that are not there, as a gun in an old shooter does.
// Procedural pigments have UVs in the drawing's bind pose. Keep them
// below the object finishes so they never consume a texture layer.
export const PETAL_SURFACE=-7, STEM_SURFACE=-8, EYE_SURFACE=-9, FACE_SURFACE=-10;
export const FLOWER_GLOW_SURFACE=-17; // Fire seeds and the brief white flash on a hit.
export const FLOWER_INK_SURFACE=-18; // Plain garden and detached strokes.
export const isFlowerSurface = tag => (tag<=PETAL_SURFACE && tag>=FACE_SURFACE) ||
  tag===FLOWER_GLOW_SURFACE || tag===FLOWER_INK_SURFACE;
// 🐟 The pool wildlife's skins (pool-shader.mjs), below the flowers': scales, hide, a shell's plates, a jellyfish's bell, a fin.
export const SCALE_SURFACE=-11, HIDE_SURFACE=-12, SHELL_SURFACE=-13, JELLY_SURFACE=-14, FIN_SURFACE=-15;
export const isLifeSurface = tag => tag<=SCALE_SURFACE && tag>=FIN_SURFACE;
// 🧶 Fur (fur.mjs, fur-shader.mjs), below the portal's -19: one shell of soft hair. The tag is how far off the skin
// the shell is, FUR_SURFACE the lowest of FUR_SHELLS. Its u, v count tufts across the body at rest.
export const FUR_SURFACE=-20, FUR_SHELLS=8;
export const isFurSurface = tag => tag<=FUR_SURFACE && tag>FUR_SURFACE-FUR_SHELLS;
// A pigment is drawn from the UVs its triangles carry, with no picture.
export const isPigmentSurface = tag => isFlowerSurface(tag) || isLifeSurface(tag) || isFurSurface(tag);
export const isObjectSurface = tag => tag === SMOOTH_SURFACE || tag === GLOSS_SURFACE || tag === STEEL_SURFACE || tag === IRIDESCENT_SURFACE || isPigmentSurface(tag);
export const finishTag = name => name === 'gloss' ? GLOSS_SURFACE : name === 'iridescent' ? IRIDESCENT_SURFACE : name === 'steel' ? STEEL_SURFACE : name === 'emissive' ? SMOOTH_SURFACE : -1;
export const OCEAN_SURFACE = -4; // Deck slopes, white water and a travelling ripple field.
export const GLASS_SURFACE = -3; // 🪞 The glass (glass.mjs): untextured, its u, v the metres across the pane, and the card's shader makes it a mirror.
export const PORTAL_SURFACE = -19; // A second view of the world, already lit. UVs are linear in screen space.
export const skinOf = (made) => SKINS.get(made) || null;
export const setSkin = (made, skin) => SKINS.set(made, skin);

// 🧵 A material over a whole model: every triangle wears `texture`, laid flat on whichever way the triangle faces most, `tile` metres of the model to one width of the picture. The two halves of a box's face lie on the same patch (they share the face's own bounds), and each face takes a patch of its own somewhere in the picture, so no two faces show the same square of it. (A picture is not repeated past its edge: a face larger than a tile takes the whole picture, stretched.)
export function wearAll(made, texture, tile = 0.5) {
  const tris = Math.floor(made.length / 18), skin = new Float32Array(tris * SKIN_FLOATS);
  for (let t = 0; t < tris; t++) {
    const o = t * 18, p = [0, 1, 2].map((k) => [made[o + k * 6], made[o + k * 6 + 1], made[o + k * 6 + 2]]);
    const e1 = p[1].map((v, i) => v - p[0][i]), e2 = p[2].map((v, i) => v - p[0][i]);
    const n = [Math.abs(e1[1] * e2[2] - e1[2] * e2[1]), Math.abs(e1[2] * e2[0] - e1[0] * e2[2]), Math.abs(e1[0] * e2[1] - e1[1] * e2[0])];
    const axis = n[0] >= n[1] && n[0] >= n[2] ? 0 : n[1] >= n[2] ? 1 : 2, [ua, va] = axis === 0 ? [2, 1] : axis === 1 ? [0, 2] : [0, 1];
    const lo = [Math.min(p[0][ua], p[1][ua], p[2][ua]), Math.min(p[0][va], p[1][va], p[2][va])];
    const span = Math.max(Math.max(p[0][ua], p[1][ua], p[2][ua]) - lo[0], Math.max(p[0][va], p[1][va], p[2][va]) - lo[1], 1e-6);
    const part = Math.min(1, span / tile), room = 1 - part;
    const h = (a, b) => { const s = Math.sin(a * 127.1 + b * 311.7 + axis * 74.7) * 43758.5453; return s - Math.floor(s); };
    const ou = h(lo[0], lo[1]) * room, ov = h(lo[1] + 3.1, lo[0] + 1.7) * room;
    skin[t * SKIN_FLOATS] = texture;
    for (let k = 0; k < 3; k++) {
      skin[t * SKIN_FLOATS + 1 + k * 2] = ou + Math.min(part, ((p[k][ua] - lo[0]) / span) * part);
      skin[t * SKIN_FLOATS + 2 + k * 2] = ov + Math.min(part, (1 - (p[k][va] - lo[1]) / span) * part);
    }
  }
  SKINS.set(made, skin);
  return made;
}


// The source compiler records a surface per retained primitive. UVs stay in
// the rest pose when the part rotates or moves.
export function objectSkin(frame) {
  if (!frame.materials?.size) return null;
  const skin = new Float32Array(frame.vertices.length / 18 * SKIN_FLOATS).fill(-1);
  for (const [part, name] of frame.materials) {
    const [start, end] = frame.ranges[part], offset = start / 18 * SKIN_FLOATS;
    const tag = finishTag(name);
    if (isObjectSurface(tag)) {
      for (let i = offset; i < end / 18 * SKIN_FLOATS; i += SKIN_FLOATS) skin[i] = tag;
    } else if (name === 'metal') {
      const mesh = frame.vertices.subarray(start, end);
      skin.set(skinOf(wearAll(mesh, keyOf('fn:metal:64'), .3)), offset);
    } else if (name[0] === '$') {
      // 🐅 A running piece (object-language.mjs `wrapsOf`): `:skin` has it painted over the ink, with no holes.
      const key = keyOf(name + ':skin'), uv = frame.wraps?.get(part);
      if (uv && !(skin.living ||= []).includes(key)) skin.living.push(key); // (for the view to say how far off they are seen: textures.mjs `hint`)
      if (uv) for (let i = offset, o = 0; o < uv.length; i += SKIN_FLOATS, o += 6) {
        skin[i] = key;
        skin.set(uv.subarray(o, o + 6), i + 1);
      }
    } else if (end - start === 36) {
      const key = keyOf(name);
      skin.set([key, 0, 0, 1, 0, 1, 1, key, 0, 0, 1, 1, 0, 1], offset);
    }
  }
  return skin;
}

// The two hosts use the same view-space highlights. The mesh supplies its
// face normal via screen derivatives, a field supplies its analytic gradient.
export function finishShader(wgsl) {
  const vec = wgsl ? 'let' : 'vec3', scalar = wgsl ? 'let' : 'float';
  const body = `
  ${vec} n = normal / max(length(normal), 1e-12);
  ${vec} v = normalize(eye);
  ${vec} r = reflect(v, n);
  ${scalar} edge = 1. - clamp(abs(dot(n, v)), 0., 1.);
  ${scalar} key = max(0., dot(r, normalize(vec3f(-.46, .68, -.65))));
  ${scalar} sun = max(0., dot(r, light));
  if (tag < ${STEEL_SURFACE + .1} && tag > ${STEEL_SURFACE - .1}) {
    // What it reflects, by where the reflection goes: bright overhead, dark at the horizon, pale snow under it,
    // and across that two long lights whose edges are sharp. Turned in the hand, they run along the slide.
    ${scalar} high = r.y + .22 * r.x;
    ${vec} sky = mix(vec3f(.60, .70, .82), vec3f(.20, .28, .42), smoothstep(.05, .85, high));
    ${vec} snow = mix(vec3f(.07, .08, .11), vec3f(.52, .55, .60), smoothstep(.06, .75, -high));
    ${scalar} strips = smoothstep(.30, .34, high) * (1. - smoothstep(.47, .52, high)) + .55 * smoothstep(.62, .65, high) * (1. - smoothstep(.69, .73, high));
    ${vec} seen = mix(snow, sky, smoothstep(-.05, .03, high)) + vec3f(1., .97, .92) * strips * .95;
    ${scalar} glance = pow(edge, 4.);
    ${vec} steel = seen * mix(ink * 1.45, vec3f(1.), .12 + .7 * glance) + ink * .16;
    return clamp(steel + vec3f(1., .97, .9) * (1.1 * pow(sun, 90.) + .22 * pow(sun, 10.) + .5 * pow(key, 60.)), vec3f(0.), vec3f(1.));
  }
  ${scalar} shine = .65 * pow(key, 34.) + .27 * pow(key, 7.) + .45 * pow(sun, 48.);
  ${wgsl ? 'var' : 'vec3'} base = ink;
  if (tag < ${IRIDESCENT_SURFACE + .5}) {
    ${vec} film = .5 + .5 * cos(vec3f(.4, 2.5, 4.6) + vec3f(edge * 10. + r.y * 1.8));
    base = mix(ink, .18 + .82 * film, .38 + .34 * edge);
  }
  return clamp(base + vec3f(.45, .76, 1.) * (.52 * edge * edge) +
               vec3f(1., .98, .93) * shine, vec3f(0.), vec3f(1.));
}`;
  if (wgsl) return 'fn objectFinish(ink: vec3f, normal: vec3f, eye: vec3f, light: vec3f, tag: f32) -> vec3f {' + body;
  return 'vec3 objectFinish(vec3 ink, vec3 normal, vec3 eye, vec3 light, float tag) {' +
    body.replaceAll('vec3f', 'vec3');
}
