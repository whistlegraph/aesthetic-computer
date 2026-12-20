// Only the eyes use texture coordinates. The painted ribbons are matte on
// both sides, with shading from their folds and the lights in the bowl.
import { PETAL_SURFACE, STEM_SURFACE, EYE_SURFACE, FACE_SURFACE,
  FLOWER_GLOW_SURFACE, FLOWER_INK_SURFACE } from './skin.mjs';

export function flowerShader(wgsl) {
  const vec=wgsl ? 'let' : 'vec3', scalar=wgsl ? 'let' : 'float', mutable=wgsl ? 'var' : 'vec3';
  const surface=wgsl ? 'fn flowerSurface(tag: f32) -> bool' : 'bool flowerSurface(float tag)';
  const tone=wgsl ? 'fn flowerTone(rgb: vec3f) -> vec3f' : 'vec3 flowerTone(vec3 rgb)';
  const finish=wgsl
    ? 'fn flowerFinish(ink: vec3f, normal: vec3f, eye: vec3f, light: vec3f, tag: f32, uv: vec2f, footprint: f32, up: vec3f, sky: vec4f, world: bool) -> vec4f'
    : 'vec4 flowerFinish(vec3 ink, vec3 normal, vec3 eye, vec3 light, float tag, vec2 uv, float footprint, vec3 up, vec4 sky, bool world)';
  const body=`
${surface} {
  return (tag < ${PETAL_SURFACE+.5} && tag > ${FACE_SURFACE-.5}) ||
    (tag < ${FLOWER_GLOW_SURFACE+.5} && tag > ${FLOWER_INK_SURFACE-.5});
}
// Roll off bright channels together to keep the hue of the original ink.
${tone} {
  ${scalar} peak = max(max(rgb.r,rgb.g),rgb.b);
  ${scalar} excess = max(0.,peak-.78);
  return rgb*(1.-excess*excess/((.22+excess)*max(peak,.001)));
}
${finish} {
  if (abs(tag - (${FLOWER_GLOW_SURFACE}.)) < .5) { return vec4f(ink,1.); }
  ${vec} n = normal / max(length(normal), 1e-12);
  ${vec} v = normalize(eye);
  ${vec} keyLight = normalize(vec3f(-.41,.64,-.65));
  ${scalar} front = clamp(abs(dot(n,v)), 0., 1.);
  ${scalar} dye = smoothstep(.16,.77,ink.r+ink.g+ink.b);
  ${mutable} paint = ink;
  ${mutable} shine = vec3f(0.);
  if (abs(tag - (${FLOWER_INK_SURFACE}.)) < .5) {
    if (!world) { return vec4f(ink,1.); }
    paint = ink*(.68+.16*front);
  } else if (abs(tag - (${EYE_SURFACE}.)) < .5) {
    ${scalar} gloss = pow(max(0.,dot(reflect(v,n),keyLight)),24.);
    ${scalar} wet = distance(uv,vec2f(.68,.76)+.14*v.xy);
    ${scalar} spark = 1.-smoothstep(.04,.17+.25*min(.5,footprint),wet);
    ${scalar} lid = 1.-smoothstep(.37,.73,distance(uv,vec2f(.5)));
    paint = ink*(.89+.34*lid);
    shine = vec3f(.84,1.,1.)*(spark+.38*gloss);
  } else {
    paint = ink*(.88+.19*front);
  }
  if (!world) { return vec4f(clamp(paint+shine,vec3f(0.),vec3f(1.)),1.); }

  // The dome lights both sides of a Wand ribbon. Keep its coloured pulse,
  // the mouth and the catchlights when the sun is behind another stroke.
  ${vec} face = n * (1.-2.*step(0.,dot(n,v)));
  ${scalar} above = .5+.5*dot(face,up);
  ${scalar} facing = max(0.,dot(face,keyLight));
  ${vec} fill = vec3f(.60,.60,.67) + .27*facing + above*(vec3f(.20)+.14*sky.rgb);
  // Dark loops pick up a cool reflection. Leave the teeth and pupils alone.
  if (tag > ${STEM_SURFACE-.5}) {
    shine += (1.-dye)*(.24+.76*facing)*vec3f(.37,.57,.75);
  }
  ${vec} ambient = paint*fill + shine*.8;
  ${scalar} sun = sky.a*sky.a*smoothstep(-.02,.08,dot(light,up));
  ${scalar} nl = dot(face,light);
  ${scalar} through = .14+.48*step(${PETAL_SURFACE-.5},tag);
  ${vec} direct = paint*(sun*.32*max(nl,-nl*through));

  // The shadow mask stores the share left in shade, measured on screen.
  ${vec} whole = flowerTone(ambient+direct);
  ${vec} grey = vec3f(.2126,.7152,.0722);
  ${scalar} kept = (dot(flowerTone(ambient),grey)+.0001)/(dot(whole,grey)+.0001);
  return vec4f(whole,min(kept,1.));
}`;
  return wgsl ? body : body.replaceAll('vec4f','vec4').replaceAll('vec3f','vec3').replaceAll('vec2f','vec2');
}
