// Head and eyes share the pitch. The last part of a downward look is
// mostly eye rotation, bringing the bridge of the nose into both views.
const DEG = Math.PI / 180;
export const headNod = pitch => Math.max(-.45, Math.min(.85, -(pitch || 0) * .6 * DEG));

// Metres from the centre to one eye and from eye level down to the nose.
const halfGap = .032, drop = .112;
const smooth = (a, b, x) => {
  const t = Math.max(0, Math.min(1, (x-a)/(b-a)));
  return t*t*(3-2*t);
};

export function binocularView(pitch, zoom, focus, color, still) {
  const amount = smooth(28, 68, -pitch) * (1 - smooth(1, 1.1, zoom));
  if (!amount) return null;
  const angle = -Math.max(-85, pitch)*DEG - headNod(pitch);
  const invFocus = 1 / Math.max(.8, focus);
  return {
    skin: [...color, amount],
    eyes: [Math.sin(angle), Math.cos(angle), invFocus, still ? 0 : halfGap*amount],
    converge: Math.round(3 * amount * smooth(40, 83, -pitch)),
  };
}

// Horizontal displacement in the flat view. The two sight lines meet
// at the focus distance. Suppress disparity around the aim point.
export function eyeSpread(eyes, invZ, radius) {
  const gap = eyes[3] * Math.max(0, invZ - eyes[2]);
  return gap * smooth(.8, 1.55, invZ) * smooth(.20, .65, radius);
}

// Rotate the undistorted sight ray back into the head and intersect the
// plane one nose-height below the eyes. x and z are in units of that drop.
// Optical depth to the plane is drop/down. Translate each eye's soft
// silhouette by its disparity at that depth and taper it into the cheek.
// Each eye contributes half the coverage where the silhouettes overlap.
export function faceSample({eyes, skin}, rayX, rayY, out) {
  const down = eyes[0] - eyes[1]*rayY;
  if (down <= 0) return 0;
  const z = (eyes[1] + eyes[0]*rayY) / down;
  if (z >= .7) return 0;
  const x = Math.abs(rayX) / down;
  if (x > .6 && z >= .32 - .57*x*x) return 0; // beyond both cheeks and nose
  const offset = halfGap/drop - halfGap*eyes[2]/down + .32*(z-.50);
  const side = (x - offset)/.178;
  const other = (x + offset)/.178;
  const along = Math.max(0, z-.27)/.315;
  const a = 1 - smooth(.68, 1.32, Math.sqrt(side*side + along*along));
  const b = 1 - smooth(.68, 1.32, Math.sqrt(other*other + along*along));
  const nose = .5*(a+b);
  const cheek = smooth(-.10, .13, .218 - .57*x*x - z);
  const alpha = skin[3] * (nose + (1-nose)*cheek);
  if (!alpha) return 0;
  const ridge = (1-smooth(.02, .85, Math.abs(side+.16)))*smooth(.14,.41,z);
  const fold = z - .078 - .31*x*x;
  const shade = (1-smooth(.008,.16,Math.abs(fold)))*(1-smooth(.06,.5,Math.abs(x-.19)));
  const light = .32 + .48*smooth(-.4, .24, z-.35*x*x) + .31*ridge - .22*shade;
  for (let c=0; c<3; c++) out[c] = skin[c]*light + .18*ridge;
  return alpha;
}

// Both GPU hosts already invert the wide lens. Use that same ray before
// water, motion and the foveal crop change the world sample coordinates.
export function binocularShader(wgsl) {
  const f = wgsl ? 'let' : 'float', rgb = wgsl ? 'vec3f' : 'vec3';
  const u = wgsl ? 'u.' : '';
  return `
${wgsl ? 'fn lowerFace(ray: vec2f, world: vec3f) -> vec3f' : 'vec3 lowerFace(vec2 ray, vec3 world)'} {
  ${f} down = ${u}eyes.x - ${u}eyes.y * ray.y;
  if (down <= 0.) { return world; }
  ${f} z = (${u}eyes.y + ${u}eyes.x * ray.y) / down;
  if (z >= .7) { return world; }
  ${f} x = abs(ray.x) / down;
  ${f} offset = ${halfGap/drop} - ${halfGap}*${u}eyes.z/down + .32*(z-.50);
  ${f} side = (x - offset)/.178;
  ${f} other = (x + offset)/.178;
  ${f} along = max(0., z-.27)/.315;
  ${f} a = 1.-smoothstep(.68, 1.32, sqrt(side*side + along*along));
  ${f} b = 1.-smoothstep(.68, 1.32, sqrt(other*other + along*along));
  ${f} nose = .5*(a+b);
  ${f} cheek = smoothstep(-.10, .13, .218 - .57*x*x - z);
  ${f} ridge = (1.-smoothstep(.02, .85, abs(side+.16)))*smoothstep(.14,.41,z);
  ${f} fold = z - .078 - .31*x*x;
  ${f} shade = (1.-smoothstep(.008,.16,abs(fold)))*(1.-smoothstep(.06,.5,abs(x-.19)));
  ${f} light = .32 + .48*smoothstep(-.4, .24, z-.35*x*x) + .31*ridge - .22*shade;
  return mix(world, ${u}skin.rgb * light + ${rgb}(.18*ridge), ${u}skin.a * mix(nose, 1., cheek));
}
// Split the paired aperture taps in the wide texture's coordinates.
// The sightline and everything at or beyond the focal plane stay fused.
${wgsl ? 'fn eyeSpread(invZ: f32, radius: f32) -> f32' : 'float eyeSpread(float invZ, float radius)'} {
  ${f} gap = ${u}eyes.w * max(0., invZ - ${u}eyes.z);
  return .5 * ${u}sx * ${u}wide * gap * smoothstep(.8, 1.55, invZ) * smoothstep(.20, .65, radius);
}`;
}
