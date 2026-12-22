// The scene already contains display RGB. Bend it gently between black
// and white, keeping a positive slope at both ends. The tint fades out
// with the curve, so a black surface stays black and a white light stays white.
export function gradeShader(wgsl) {
  const rgb = wgsl ? 'vec3f' : 'vec3';
  const vec = wgsl ? 'vec2f' : 'vec2';
  const uniform = wgsl ? 'u.' : '';
  const scalar = wgsl ? 'let' : 'float', triple = wgsl ? 'let' : 'vec3';
  const tap = (brush, iris) => wgsl
    ? `select(vec2f(${brush}), vec2f(${iris}), roundIris)`
    : `(roundIris ? vec2(${iris}) : vec2(${brush}))`;
  return `
${wgsl ? 'fn graded(c: vec3f, p: vec2f) -> vec3f' : 'vec3 graded(vec3 c, vec2 p)'} {
  ${scalar} y = dot(c, ${rgb}(.299, .587, .114));
  ${triple} x = clamp(mix(${rgb}(y), c, .90), ${rgb}(0.), ${rgb}(1.));
  ${triple} tint = mix(${rgb}(-.04, -.01, .05), ${rgb}(.05, 0., -.05), smoothstep(.15, .85, y));
  ${triple} g = x + x * (${rgb}(1.) - x) * (.80 * x - ${rgb}(.30) + tint);
  ${scalar} r = length(p * ${vec}(.9, 1.));
  return g * (1. - .22 * smoothstep(.55, 1.45, r));
}
// An ellipse in the flat picture. Fade out before the crop's four edges,
// with no change in density at its corners. The screen reader owns its
// own rectangular crop and never takes this path.
${wgsl ? 'fn cropWeight(inner: vec2f) -> f32' : 'float cropWeight(vec2 inner)'} {
  return 1. - smoothstep(.70, .98, length(inner));
}
${wgsl ? 'fn sightline(rim: f32) -> f32' : 'float sightline(float rim)'} {
  return ${uniform}foveated * (1. - smoothstep(.19, .56, rim));
}
// Use a screen-pixel footprint even for a supersampled crop. Limit the
// luma correction to the colours present, preserving flat inks and the
// exact boundary between a bright sky and a dark silhouette.
${wgsl ? 'fn resolveCore(p: vec2f, px: vec2f, size: vec2f, c: vec3f, amount: f32) -> vec3f'
       : 'vec3 resolveCore(vec2 p, vec2 px, vec2 size, vec3 c, float amount)'} {
  ${wgsl ? 'let' : vec} d = max(.89 / size, .70 * px);
  ${wgsl ? 'let' : vec} dx = ${vec}(d.x, -.16*d.y);
  ${wgsl ? 'let' : vec} dy = ${vec}(.16*d.x, d.y);
  ${triple} a = ${wgsl ? 'glassLook' : 'look'}(p-dx,true);
  ${triple} b = ${wgsl ? 'glassLook' : 'look'}(p+dx,true);
  ${triple} e = ${wgsl ? 'glassLook' : 'look'}(p-dy,true);
  ${triple} f = ${wgsl ? 'glassLook' : 'look'}(p+dy,true);
  ${triple} mean = .25 * (a+b+e+f);
  ${scalar} detail = dot(c-mean, ${rgb}(.2126,.7152,.0722));
  ${triple} lo = min(c,min(min(a,b),min(e,f)));
  ${triple} hi = max(c,max(max(a,b),max(e,f)));
  ${scalar} gain = 1.18 + .46*${uniform}shadeFit.w;
  ${triple} sharp = clamp(c + ${rgb}(clamp(gain*detail,-.105,.105)),lo,hi);
  return mix(c, sharp, amount);
}
// The hand travels with the eye. Limit its defocus and cover the
// other side of a moving silhouette. Relax that coverage on a still
// sightline. Keep stars small at rest, then let the shutter take over.
${wgsl ? 'fn eyeAperture(radius: f32, travel: f32, carried: f32, rim: f32, scale: f32, invZ: f32) -> f32'
       : 'float eyeAperture(float radius, float travel, float carried, float rim, float scale, float invZ)'} {
  ${scalar} rimBlur = smoothstep(.42, 1.24, rim) * scale;
  ${scalar} center = (1. - smoothstep(.17, .62, rim)) * (1. - smoothstep(.05, .5, travel));
  ${scalar} coverage = (1.2 + 2.55 * rimBlur - .55 * center) * ${uniform}dof
    * (1. - smoothstep(.5, 4., travel)) * (1. - step(2., ${uniform}qualityLevel));
  ${scalar} aperture = mix(min(radius, 1.45 + 2.9 * rimBlur), max(radius, coverage), carried);
  if (invZ < .0001) { return mix(min(aperture, 1.2), aperture, smoothstep(0., .18, travel)); }
  return aperture;
}
// Opposite pairs keep the footprint centered at either sample budget.
// A regular hexagon gives both diagonals the same coverage during a pan.
${wgsl ? 'fn lensTap(i: i32, roundIris: bool) -> vec2f' : 'vec2 lensTap(int i, bool roundIris)'} {
  ${scalar} dir = ${wgsl ? 'select(1., -1., (i & 1) == 1)' : '(i & 1) == 1 ? -1. : 1.'};
  if (i < 2) { return dir * ${tap('.48,.26', '.69,.4')}; }
  if (i < 4) { return dir * ${tap('.24,-.68', '0.,.8')}; }
  return dir * ${tap('.89,-.35', '-.69,.4')};
}
// The long-range fog starts at 25 m. Separate midtones across a room
// before that, tapering off as the outdoor fog takes over.
${wgsl ? 'fn roomAir(c: vec3f, invZ: f32, sky: vec3f, fog: f32) -> vec3f' : 'vec3 roomAir(vec3 c, float invZ, vec3 sky, float fog)'} {
  ${scalar} distanceWeight = smoothstep(3.5, 22., 1. / max(invZ, .0001)) * (1. - smoothstep(0., .8, fog));
  ${scalar} y = dot(c, ${rgb}(.2126, .7152, .0722));
  ${scalar} mids = smoothstep(.035, .19, y) * (1. - smoothstep(.46, .85, y));
  ${triple} veil = mix(${rgb}(.34, .39, .47), sky, .2);
  return mix(c, veil, .23 * distanceWeight * mids * ${uniform}mist * ${uniform}glaze);
}
// Round fractional levels in smooth areas with one fixed threshold for all
// channels. No time dependence, extra texture, or noise in the HUD pass.
${wgsl ? 'fn printNoise(pixel: vec2f, slope: f32) -> f32' : 'float printNoise(vec2 pixel, float slope)'} {
  ${scalar} phase = dot(floor(pixel), ${vec}(.06711056, .00583715));
  return (fract(52.982 * fract(phase)) - .5) * (1. - smoothstep(.003, .027, slope)) / 255.;
}`;
}

// Software replays store bytes. The caller computes luma, warmth and
// falloff once per pixel, so this path does not allocate inside the loop.
export function gradeChannel(value, luma, tint) {
  const x = (.1 * luma + .9 * value) / 255;
  return 255 * (x + x * (1 - x) * (.80 * x - .30 + tint));
}
