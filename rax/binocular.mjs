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

// Off-axis pinholes. In head space the centre ray of each cone starts at
// (x,0,0) and travels along (-x/focus + yaw, pitch, 1). Parallel image
// planes keep a level horizon and zero disparity on the plane of fixation.
// Translate vertices *before* rasterization, including corners clipped at
// the near plane. Each depth test can reveal something hidden to the other.
export function eyeCones(focus, strength = 1, left = [0,0], right = [0,0]) {
  const inv = 1 / Math.max(.8, focus);
  return [[-halfGap*strength, inv, left[0]*strength, left[1]*strength],
          [ halfGap*strength, inv, right[0]*strength, right[1]*strength]];
}

export class EyeMotion {
  left = [0,0];
  right = [0,0];
  // Track the actual camera pose so steps, roll and travelling platforms
  // work with a mouse, a touch screen or a controller. Never feed these
  // small rotations back into the action ray or the next camera pose.
  step(key, dt, {eye, forward, right, up}, zoom, focus, still) {
    const strength = 1 - smooth(1, 1.1, zoom);
    if (!key || still || !strength) {
      this.key = null;
      return null;
    }
    const last = this.pose;
    const dx = eye.x-last?.x, dy = eye.y-last?.y, dz = eye.z-last?.z;
    const along = a => dx*a[0] + dy*a[1] + dz*a[2];
    const turn = a => last.f[0]*a[0] + last.f[1]*a[1] + last.f[2]*a[2];
    if (key !== this.key || !last || dt >= .15 || turn(forward) < .8 ||
        dx*dx+dy*dy+dz*dz > 4) {
      this.left.fill(0);
      this.right.fill(0);
    } else if (dt > 0) {
      // Give the right eye a longer response time. A turn favours the
      // leading eye. Forward motion asks the two to turn inward.
      const x = (turn(right) - .20*along(right)) / dt;
      const y = (turn(up) - .24*along(up)) / dt;
      const approach = along(forward)/dt;
      const lead = Math.tanh(x*.75);
      const follow = (gaze, side, time) => {
        const ease = 1 - Math.exp(-dt/(time + side*.014*lead));
        const yaw = .022*Math.tanh(x*.49) - side*.006*Math.tanh(approach*.27);
        const pitch = .014*Math.tanh(y*.58);
        gaze[0] += (yaw-gaze[0])*ease;
        gaze[1] += (pitch-gaze[1])*ease;
      };
      follow(this.left, -1, .043);
      follow(this.right, 1, .096);
    }
    this.key = key;
    this.pose = {x:eye.x, y:eye.y, z:eye.z, f:[...forward]};
    return eyeCones(focus, strength, this.left, this.right);
  }
}

export function binocularView(pitch, zoom, focus, color) {
  const amount = smooth(28, 68, -pitch) * (1 - smooth(1, 1.1, zoom));
  if (!amount) return null;
  const angle = -Math.max(-85, pitch)*DEG - headNod(pitch);
  const invFocus = 1 / Math.max(.8, focus);
  return {
    skin: [...color, amount],
    eyes: [Math.sin(angle), Math.cos(angle), invFocus, 0],
    converge: Math.round(3 * amount * smooth(40, 83, -pitch)),
  };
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
}`;
}
