// A direction field on the unit sphere: a bed colour and one broad, soft
// ribbon across it. No marching and no sky texture; the quiet is the point,
// so the solids in front of it keep their silhouettes.
const field = `
  float lane = ray.y + 0.31*ray.x - 0.12*ray.z;
  float ribbon = exp(-4.0*lane*lane);
  float warm = smoothstep(-0.70,0.80,ray.z-0.52*ray.x);
  vec3 bed = vec3(0.016,0.027,0.063);
  vec3 gas = mix(vec3(0.085,0.062,0.180),vec3(0.035,0.130,0.175),warm);
  if (palette < -1.5) {
    bed = vec3(0.890,0.910,0.890);
    gas = mix(vec3(0.800,0.740,0.760),vec3(0.690,0.800,0.810),warm);
  } else if (palette >= 0.0) {
    bed = mix(vec3(0.030,0.042,0.082),vec3(0.088,0.040,0.076),palette);
    gas = mix(vec3(0.060,0.210,0.240),vec3(0.320,0.140,0.190),0.27*warm+0.73*palette);
  }
  return mix(bed,gas,0.62*ribbon);
`;

// The field uses identical arithmetic on both APIs.
const wgField=field.replace(/\b(float|vec[23]) (\w+) =/g,"var $2: $1 =")
  .replace(/\bfloat\b/g,"f32").replace(/\bvec([23])\b/g,"vec$1f");
export const skyWGSL = `fn skyField(ray:vec3f, palette:f32, phase:f32, pixel:f32)->vec3f { ${wgField} }`;
export const skyGLSL = `vec3 skyField(vec3 ray,float palette,float phase,float pixel) { ${field} }`;
