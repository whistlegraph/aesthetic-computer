// Indexed by the material's dominant RGB channels. Neutral surfaces use cobalt.
const colors = (hex) => hex.map(c => [c >> 16, (c >> 8) & 255, c & 255]);
export const lightInks = colors([0x183ca3,0xb01431,0x007145,0x976000,0x2437ad,0x8c168e,0x006e82]);
export const darkInks = colors([0x74a7ff,0xff6276,0x41ec85,0xffd541,0x7d91ff,0xff71ef,0x48e8fa]);

export function inkIndex(r, g, b) {
  const high = Math.max(r,g,b), low = Math.min(r,g,b);
  if (high-low < 20) return 0;
  const mid = (high+low)*.5;
  return Number(r>mid) + 2*Number(g>mid) + 4*Number(b>mid);
}

// Only the near surface owns a silhouette. Opposite taps cancel the slope of a
// continuous plane. Diagonal taps give staircase corners fractional coverage.
export function outlineShader(wgsl) {
  const v = wgsl ? 'vec3f' : 'vec3';
  const palette = inks => inks.map(rgb => v+'('+rgb.map(c=>(c/255).toFixed(4)).join(',')+')').join(', ');
  return wgsl ? `
fn outlineInk(base:vec3f, dark:bool) -> vec3f {
  let hi=max(base.r,max(base.g,base.b)); let lo=min(base.r,min(base.g,base.b));
  let mid=(hi+lo)*.5;
  let index=select(0u,u32(base.r>mid)+2u*u32(base.g>mid)+4u*u32(base.b>mid),hi-lo>=20./255.);
  let day=array<vec3f,7>(${palette(lightInks)});
  let night=array<vec3f,7>(${palette(darkInks)});
  return select(day[index],night[index],dark);
}
fn outlinePair(p:vec2f, stepUV:vec2f, d:f32, within:bool) -> f32 {
  let pair=nearness(p-stepUV,within)+nearness(p+stepUV,within);
  return smoothstep(.055,.24,(2.*d-pair)/max(d,.0001));
}` : `
vec3 outlineInk(vec3 base, bool dark) {
  float hi=max(base.r,max(base.g,base.b)), lo=min(base.r,min(base.g,base.b)), mid=(hi+lo)*.5;
  int index=hi-lo<20./255. ? 0 : int(base.r>mid)+2*int(base.g>mid)+4*int(base.b>mid);
  const vec3 day[7]=vec3[7](${palette(lightInks)});
  const vec3 night[7]=vec3[7](${palette(darkInks)});
  return dark ? night[index] : day[index];
}
float outlinePair(vec2 p, vec2 stepUV, float d, bool within) {
  float pair=nearness(p-stepUV,within)+nearness(p+stepUV,within);
  return smoothstep(.055,.24,(2.*d-pair)/max(d,.0001));
}`;
}
