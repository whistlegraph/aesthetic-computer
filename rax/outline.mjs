// Indexed by the material's dominant RGB channels. Neutral surfaces use cobalt.
const colors = (hex) => hex.map(c => [c >> 16, (c >> 8) & 255, c & 255]);
export const lightInks = colors([0x183ca3,0xb01431,0x007145,0x976000,0x2437ad,0x8c168e,0x006e82]);
export const darkInks = colors([0x74a7ff,0xff6276,0x41ec85,0xffd541,0x7d91ff,0xff71ef,0x48e8fa]);
// Peak wire colour under Prompt, in the same 0–1 range as the clear colour.
export const blueprintInk = [.16, .41, .57];

export function inkIndex(r, g, b) {
  const high = Math.max(r,g,b), low = Math.min(r,g,b);
  if (high-low < 20) return 0;
  const mid = (high+low)*.5;
  return Number(r>mid) + 2*Number(g>mid) + 4*Number(b>mid);
}

// Preserve coverage and screen flags stored alongside per-vertex ink.
export function monotoneLayers(scene, runs, strokes) {
  const v = scene.vertices;
  function shade(first, end) {
    for (let i = first * 18; i < end * 18; i += 6) {
      if (!runs && v[i + 2] >= -.5) continue;
      const rMark = 2 * Math.floor(v[i + 3] * .5 + .25);
      const gMark = 4 * Math.floor(v[i + 4] * .25 + .125);
      const r = v[i + 3] - rMark, g = v[i + 4] - gMark, b = v[i + 5];
      const value = .55 * Math.max(r, g, b) + .45 * (.2126*r + .7152*g + .0722*b);
      const ink = value < .22 ? 0 : value < .4 ? .24 : value < .63 ? .56 : value < .83 ? .83 : 1;
      v[i + 3] = rMark + ink;
      v[i + 4] = gMark + ink;
      v[i + 5] = ink;
    }
  }
  if (runs) for (let i = 0; i < runs.length; i += 2) shade(runs[i], runs[i+1]);
  else shade(0, scene.triangleCount);
  if (strokes) for (let i = 12; i < strokes.count * 16; i += 16) {
    const data = strokes.data, ink = Math.max(data[i], data[i+1], data[i+2]);
    data[i] = data[i+1] = data[i+2] = ink;
  }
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
