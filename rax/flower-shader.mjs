// The two hosts share a single procedural texture. Derivatives come from
// the main fragment stage, outside material branches. Fade fine structure
// below a pixel to prevent glitter along the thin edges of the drawing.
import { PETAL_SURFACE, STEM_SURFACE, EYE_SURFACE } from './skin.mjs';

export function flowerShader(wgsl) {
  const vec=wgsl ? 'let' : 'vec3', scalar=wgsl ? 'let' : 'float';
  const body=`
  ${vec} n = normal / max(length(normal), 1e-12);
  ${vec} v = normalize(eye);
  ${vec} r = reflect(v, n);
  ${scalar} front = clamp(abs(dot(n,v)), 0., 1.);
  ${scalar} key = max(0., dot(r, normalize(vec3f(-.41,.64,-.65))));
  ${scalar} gloss = pow(key,24.) + .32*pow(max(0.,dot(r,light)),32.);
  ${scalar} rim = (1.-front)*(1.-front);
  ${scalar} dye = smoothstep(.16,.77,ink.r+ink.g+ink.b);
  ${scalar} detail = 1. - smoothstep(.028,.135,footprint);
  ${vec} pearl = .56 + .44*cos(vec3f(.3,2.5,4.7) + vec3f(7.*front+1.5*r.y));
  if (abs(tag - (${EYE_SURFACE}.)) < .5) {
    ${scalar} wet = distance(uv,vec2f(.68,.76)+.14*v.xy);
    ${scalar} spark = 1.-smoothstep(.04,.17+.25*min(.5,footprint),wet);
    ${scalar} lid = 1.-smoothstep(.37,.73,distance(uv,vec2f(.5)));
    return clamp(ink*(.89+.34*lid)+vec3f(.84,1.,1.)*(spark+.38*gloss+.065*rim),vec3f(0.),vec3f(1.));
  }
  ${scalar} u = uv.x;
  ${scalar} w = uv.y;
  ${scalar} rib = u*1.7+.32*sin(w*2.85+u);
  ${scalar} flank = abs(fract(rib)-.5);
  ${scalar} vein = 1.-smoothstep(.025,.094,flank);
  ${scalar} branch = 1.-smoothstep(.012,.102,abs(fract(w*3.7-.83*flank+rib*.1)-.5));
  ${scalar} comb = .5+.5*cos(12.56637*rib+1.3*sin(7.*w));
  ${scalar} fleck = max(0.,cos(18.*u+sin(9.*w))*cos(21.*w+sin(7.*u)));
  ${scalar} grain = .6*vein+.28*branch+.2*comb;
  ${scalar} lit = .89+.21*front+.16*abs(dot(n,light));
  if (tag > ${PETAL_SURFACE-.5}) {
    return clamp(ink*(lit+(.46*grain-.19)*detail) +
      dye*(pearl*(.37*rim+.26*grain*detail)+vec3f(.69*gloss+.085*detail*fleck)),
      vec3f(0.),vec3f(1.));
  }
  if (tag > ${STEM_SURFACE-.5}) {
    return clamp(ink*(lit+detail*(.24*comb-.17)) +
      dye*(vec3f(.68,1.,.64)*(.13*rim+.13*detail*vein)+vec3f(.23*gloss)),vec3f(0.),vec3f(1.));
  }
  return clamp(ink*(lit+.045-.18*detail*fleck*fleck) +
    dye*(pearl*(.23*rim+.09*detail*fleck)+vec3f(.4*gloss)),vec3f(0.),vec3f(1.));
}`;
  if (wgsl) return 'fn flowerFinish(ink: vec3f, normal: vec3f, eye: vec3f, light: vec3f, tag: f32, uv: vec2f, footprint: f32) -> vec3f {' + body;
  return 'vec3 flowerFinish(vec3 ink, vec3 normal, vec3 eye, vec3 light, float tag, vec2 uv, float footprint) {' +
    body.replaceAll('vec3f','vec3').replaceAll('vec2f','vec2');
}
