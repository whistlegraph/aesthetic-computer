import { ballOf } from './planet.mjs';
import { skinOf, setSkin, SKIN_FLOATS } from './skin.mjs';
import { platformPaintPoint } from './stage-furniture.mjs';

export const DECK_COUNT = 9;
// The final two material layers belong to the death tape and its timecode.
export const DECK_MIRROR_LAYER = 53;
export const deckIndex = (b) => (b.wavePlatform === 'deck' ? 0 : 1 + Number(b.wavePlatform.slice(5)));
export function platformUV(b, x, z) {
  const p = platformPaintPoint(b, x, z);
  return [p.x / 28 + 0.5, p.z / 28 + 0.5];
}
// Store projected X, Y and depth as linear functions of persistent slab UV.
// The fragment shader can reproject an older capture while the player moves.
export function reflectionRows(b, camera, target, index = deckIndex(b)) {
  const uv = platformUV(b, b.xMin, b.zMin),
    opposite = platformUV(b, b.xMax, b.zMax);
  const p = [b.xMin - camera.eye.x, b.yMax - camera.eye.y, b.zMin - camera.eye.z];
  const dx = (b.xMax - b.xMin) / (opposite[0] - uv[0]),
    dz = (b.zMax - b.zMin) / (opposite[1] - uv[1]);
  for (let r = 0; r < 3; r++) {
    const axis = [camera.right, camera.up, camera.forward][r],
      s = [camera.sx, camera.sy, 1][r];
    const shift = [camera.shiftX || 0, camera.shiftY || 0, 0][r];
    const a = axis.map((v, i) => s * v + shift * camera.forward[i]),
      off = index * 12 + r * 4;
    target[off] = a[0] * dx;
    target[off + 1] = a[2] * dz;
    target[off + 2] = a[0] * p[0] + a[1] * p[1] + a[2] * p[2] - target[off] * uv[0] - target[off + 1] * uv[1];
    target[off + 3] = 1;
  }
}
export function nextDeckReflection(boards, projector, stamps, now) {
  const e = projector.eye;
  let best = null,
    score = -Infinity;
  for (const b of boards) {
    if (e.y <= b.yMax + 0.025) continue;
    const cx = (b.xMin + b.xMax) / 2,
      cz = (b.zMin + b.zMax) / 2;
    const dx = Math.max(b.xMin - e.x, 0, e.x - b.xMax),
      dz = Math.max(b.zMin - e.z, 0, e.z - b.zMax);
    if (Math.hypot(dx, dz, e.y - b.yMax) > 64) continue;
    if (
      (dx || dz) &&
      ![
        [cx, cz],
        [b.xMin, b.zMin],
        [b.xMin, b.zMax],
        [b.xMax, b.zMin],
        [b.xMax, b.zMax],
      ].some(([x, z]) => {
        const p = projector.project(x, b.yMax, z);
        return p && Math.abs(p.x) < 1.18 && Math.abs(p.y) < 1.18;
      })
    )
      continue;
    const rank = (now - (stamps[deckIndex(b)] ?? -10000)) / (1 + Math.hypot(dx, dz) * 0.06);
    if (rank > score) {
      best = b;
      score = rank;
    }
  }
  return best;
}
// Surface gradient of the height map in eye space. The frame comes from the
// projected stone itself, so rotated UV islands and steep banks light correctly.
// `curve`: the way the bowl's own curve faces there (skate-bowl.mjs marbleNormal). A face that lies along the
// curve takes it, so the bank is lit as one smooth bend across its triangles (2026-12-24, @jeffrey: "can we add
// smooth shading to the bowl too"); a worn arris, the coping and the loose stones lean off it and keep their own.
export function flagstoneLightShader(wgsl) {
  const v = wgsl ? 'vec3f' : 'vec3', f = wgsl ? 'let' : 'float', local = wgsl ? 'let' : v;
  const signature = wgsl
    ? 'fn flagstoneLight(dx: vec3f, dy: vec3f, eye: vec3f, dh: vec2f, curve: vec3f, up: vec3f, lamp: vec3f, power: f32, horizon: vec3f) -> vec3f'
    : 'vec3 flagstoneLight(vec3 dx, vec3 dy, vec3 eye, vec2 dh, vec3 curve, vec3 up, vec3 lamp, float power, vec3 horizon)';
  return signature + ` {
    ${local} area = cross(dx,dy);
    ${f} lengthArea = max(length(area), 1e-9);
    ${local} face = area / lengthArea;
    ${local} plane = -sign(dot(face,eye)) * face;
    ${local} outward = normalize(mix(plane, curve, smoothstep(.91,.97,dot(plane,curve))));
    ${local} gradient = (cross(dy,face)*dh.x + cross(face,dx)*dh.y)/lengthArea;
    ${local} normal = normalize(outward - gradient/max(1.,length(gradient)*1.6));
    ${f} sky = .5 + .5*dot(normal,up);
    ${f} direct = max(0.,dot(normal,lamp))*power;
    return mix(${v}(1.),horizon,.22) * (.58 + .26*sky + .43*direct);
  }`;
}
export function stoneTexture(pixels, w, h) {
  basaltPixels(pixels, w, h, false);
}
export function flagstoneTexture(pixels, w, h) {
  basaltPixels(pixels, w, h, true);
  // Store mineral height above the alpha cutoff. The lens resolves its slope
  // in screen space, including each stone's rotation and the incline beneath it.
  for (let y=0; y<h; y++) for (let x=0; x<w; x++) {
    const u = 2*Math.PI*x/w, v = 2*Math.PI*y/h, i = 4*(y*w+x);
    const ridge = Math.sin(3*u+2*v+.8*Math.sin(v)) * Math.cos(2*v-u);
    pixels[i+3] = Math.max(132, Math.min(255, 185 + 32*ridge + .8*(pixels[i+1]-212)));
  }
}
flagstoneTexture.still = true;

// The outside wall and soffit are simple faces. Bake the joints into a
// periodic tile so they can share the stone finish without more arena geometry.
export function masonryTexture(pixels, w, h) {
  basaltPixels(pixels,w,h,true);
  const count = 5, seeds = [];
  const noise = n => { const f = Math.sin(n*127.1+.8)*43758.5453; return f-Math.floor(f); };
  for (let i=0;i<count*count;i++) seeds.push({
    x:.13+.74*noise(i*3), y:.13+.74*noise(i*3+1), shade:.76+.23*noise(i*3+2)
  });
  for (let y=0;y<h;y++) for (let x=0;x<w;x++) {
    const u=x*count/w, v=y*count/h, cx=Math.floor(u), cy=Math.floor(v);
    let near=Infinity, next=Infinity, shade=1;
    for(let j=cy-1;j<=cy+1;j++) for(let i=cx-1;i<=cx+1;i++) {
      const seed=seeds[(i+count)%count+count*((j+count)%count)];
      const d=(u-i-seed.x)**2+(v-j-seed.y)**2;
      if (d<near) {next=near; near=d; shade=seed.shade;}
      else if (d<next) next=d;
    }
    const edge=Math.min(1,(Math.sqrt(next)-Math.sqrt(near))*20);
    const light=shade*(.59+.41*edge), at=4*(y*w+x);
    for(let k=0;k<3;k++) pixels[at+k]*=light;
  }
}
masonryTexture.still = true;

function basaltPixels(pixels, w, h, flagstone) {
  // A repeating, honed basalt tile with fine aggregate and broken mineral seams.
  const wave = (x, y) => Math.sin(2 * Math.PI * x) * Math.cos(2 * Math.PI * y);
  const noise = (x, y) => {
    const n = Math.imul(x + 417, 374761393) ^ Math.imul(y + 129, 668265263);
    return (Math.imul(n ^ (n >>> 13), 1274126177) >>> 0) / 4294967296;
  };
  for (let y = 0; y < h; y++)
    for (let x = 0; x < w; x++) {
      const u = x / w,
        v = y / h,
        grain = noise(x, y),
        coal = wave(2 * u + wave(u, v) * 0.16, v) + 0.38 * wave(4 * u, 3 * v);
      const vein = Math.max(
        0,
        1 -
          Math.abs(Math.sin(2 * Math.PI * (2 * u + v + 0.23 * wave(u, v) + 0.045 * wave(4 * u, 2 * v)))) * 18,
      );
      const flake = grain > 0.965 ? 24 : grain < 0.085 ? -15 : 0;
      const gray = 79 + coal * 12 + grain * 14 + flake + vein * 24,
        i = 4 * (x + y * w);
      // The bowl mesh supplies the individual stones' albedo. Modulate it with
      // iron-dark grains, pale inclusions and the cut through the mineral bands.
      if (flagstone) {
        const value = 212 + (gray - 87) * 1.15;
        pixels[i] = value + coal * 3;
        pixels[i + 1] = value;
        pixels[i + 2] = value - coal * 4;
      } else {
        pixels[i] = gray * 0.91;
        pixels[i + 1] = gray * 0.98;
        pixels[i + 2] = gray * 1.05;
      }
      pixels[i + 3] = 255;
    }
}
stoneTexture.still = true;

// Clip geometry that crosses the mirror. Positions remain model-local; colours
// and UVs interpolate on the edge just as they do at the camera near plane.
export function aboveDeck(mesh, floor, y, pitch = 0, scale = 1, roll = 0) {
  return acrossPlane(mesh, 0, 1, 0, floor, 0, y, 0, 0, pitch, scale, roll);
}
// 🪞 The same about any plane, n · p = offset in the room's metres (n of
// length one): what of the mesh, posed as Projector.draw poses it, lies on
// the side n points to. (The glass stands up: glass.mjs.)
export function acrossPlane(mesh, nx, ny, nz, offset, x = 0, y = 0, z = 0, yaw = 0, pitch = 0, scale = 1, roll = 0) {
  const bound = ballOf(mesh),
    cy = Math.cos(yaw), sy = Math.sin(yaw), cp = Math.cos(pitch), sp = Math.sin(pitch), cr = Math.cos(roll), sr = Math.sin(roll);
  // (n's row of the model's turn, as Projector.draw makes a camera axis's)
  const across = nx * cy - nz * sy, ahead = nx * sy + nz * cy, up = ny * cp + ahead * sp;
  const a = (across * cr + up * sr) * scale,
    b = (up * cr - across * sr) * scale,
    c = (ahead * cp - ny * sp) * scale,
    at = nx * x + ny * y + nz * z - offset;
  const h = (px, py, pz) => at + a * px + b * py + c * pz,
    mid = h(bound.x, bound.y, bound.z),
    r = bound.r * Math.abs(scale);
  if (mid + r <= 0) return null;
  if (mid - r >= 0) return mesh;
  // A rotating strip can have thousands of faces and only a handful
  // across the cut. Count first so both output buffers fit exactly, then
  // copy uncut runs without materializing corners or UVs in JS arrays.
  const faces = mesh.length / 18, kind = new Uint8Array(faces);
  let count = 0;
  for (let t = 0, i = 0; t < faces; t++, i += 18) {
    const d0 = h(mesh[i], mesh[i + 1], mesh[i + 2]);
    const d1 = h(mesh[i + 6], mesh[i + 7], mesh[i + 8]);
    const d2 = h(mesh[i + 12], mesh[i + 13], mesh[i + 14]);
    if (d0 <= 0 && d1 <= 0 && d2 <= 0) continue;
    if (d0 >= 0 && d1 >= 0 && d2 >= 0) {
      kind[t] = 1;
      count++;
    } else {
      kind[t] = 2;
      // Clipping one positive corner yields a triangle, two yield a quad.
      count += (d0 > 0) + (d1 > 0) + (d2 > 0);
    }
  }
  if (!count) return null;
  const skin = skinOf(mesh), clipped = new Float32Array(count * 18);
  const uv = skin && new Float32Array(count * SKIN_FLOATS);
  const range = (source, from, to) => source.subarray ? source.subarray(from, to) : source.slice(from, to);
  let written = 0;
  for (let t = 0; t < faces; t++) {
    if (!kind[t]) continue;
    const i = t * 18, k = t * SKIN_FLOATS;
    if (kind[t] === 1) {
      const first = t;
      while (kind[t + 1] === 1) t++;
      clipped.set(range(mesh, i, (t + 1) * 18), written * 18);
      if (skin) uv.set(range(skin, k, (t + 1) * SKIN_FLOATS), written * SKIN_FLOATS);
      written += t + 1 - first;
      continue;
    }
    const d = [0, 6, 12].map((j) => h(mesh[i + j], mesh[i + j + 1], mesh[i + j + 2]));
    const row = (j) => [
      mesh[i + 6 * j],
      mesh[i + 6 * j + 1],
      mesh[i + 6 * j + 2],
      mesh[i + 6 * j + 3],
      mesh[i + 6 * j + 4],
      mesh[i + 6 * j + 5],
      skin?.[k + 1 + 2 * j] || 0,
      skin?.[k + 2 + 2 * j] || 0,
    ];
    const polygon = [];
    for (let j = 0; j < 3; j++) {
      const prev = (j + 2) % 3;
      if (d[j] > 0 !== d[prev] > 0) {
        const t = d[prev] / (d[prev] - d[j]),
          start = row(prev),
          end = row(j);
        polygon.push(start.map((v, i) => v + (end[i] - v) * t));
      }
      if (d[j] > 0) polygon.push(row(j));
    }
    for (let j = 1; j < polygon.length - 1; j++) {
      let at = written * 18, st = written * SKIN_FLOATS;
      if (skin) uv[st++] = skin[k];
      for (const v of [polygon[0], polygon[j], polygon[j + 1]]) {
        for (let n = 0; n < 6; n++) clipped[at++] = v[n];
        if (skin) { uv[st++] = v[6]; uv[st++] = v[7]; }
      }
      written++;
    }
  }
  if (skin) setSkin(clipped, uv);
  return clipped;
}

// Grain uses metres in the room. The pigment atlas can stretch with a tread
// while the stone grain keeps its physical size.
export function stoneCoordinates(b, rows) {
  const u = platformUV(b, b.xMin, b.zMin),
    v = platformUV(b, b.xMax, b.zMax);
  const dx = (b.xMax - b.xMin) / (v[0] - u[0]),
    dz = (b.zMax - b.zMin) / (v[1] - u[1]),
    i = 12 * DECK_COUNT + 4 * deckIndex(b);
  rows[i] = dx;
  rows[i + 1] = b.xMin - u[0] * dx;
  rows[i + 2] = dz;
  rows[i + 3] = b.zMin - u[1] * dz;
}

// A staggered field of rounded rubber studs. Differentiate the height in
// material space and transform that slope to the eye using screen derivatives.
// Both backends skip the relief when a stud covers less than two pixels.
export function ballRubberShader(wgsl) {
  const v = wgsl ? 'vec3f':'vec3', p = wgsl ? 'vec2f':'vec2';
  const f = wgsl ? 'let':'float', v2 = wgsl ? 'let':p, v3 = wgsl ? 'let':v;
  const signature = wgsl
    ? 'fn rubber(uv:vec2f, ux:vec2f, uy:vec2f, dx:vec3f, dy:vec3f, eye:vec3f, sun:vec3f) -> f32'
    : 'float rubber(vec2 uv, vec2 ux, vec2 uy, vec3 dx, vec3 dy, vec3 eye, vec3 sun)';
  return signature + ` {
    ${f} footprint = 30.*max(length(ux),length(uy));
    if (footprint >= .50) { return 1.; }
    ${v2} grid = uv*30.;
    ${v2} q = fract(grid + ${p}(fract(floor(grid.y)*.5),0.)) - ${p}(.5);
    ${v2} slope = -.65*q*max(0.,1.-5.*dot(q,q));
    ${v3} area = cross(dx,dy);
    ${f} mag = max(length(area),1e-10);
    ${v3} axis = area/mag;
    ${v3} n = -sign(dot(axis,eye))*axis;
    ${v3} grad = (cross(dy,axis)*dot(slope,ux)+cross(axis,dx)*dot(slope,uy))/mag;
    ${v3} b = normalize(n-grad/max(1.,length(grad)*2.));
    ${f} sheen = max(0.,dot(reflect(normalize(eye),b),sun));
    ${f} relief = .65*dot(b-n,sun) + .19*pow(sheen,16.);
    return 1.+relief*(1.-smoothstep(.22,.50,footprint));
  }`;
}
