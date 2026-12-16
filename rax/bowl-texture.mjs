import { PAINT_SIZE, PAINT_TILE, BOWL_SIZE, paintSlot } from './bowl-paint.mjs';
import { RAINBOW, RAINBOW_CAN, SPRAY_INK, sprayColors, sprayInk } from './skate-bowl.mjs';

const finishes = new Set([...sprayColors, SPRAY_INK]);
for (let i=0;i<RAINBOW.length*10;i++) finishes.add(sprayInk(RAINBOW_CAN,i));
export const isSprayInk = rgb => finishes.has(rgb);

// The saved atlas contains only RGBA. Mark matching pigment in the low
// opacity bit of the nearest-sampled GPU copy, once per dirty tile.
export function flakeTile(bytes, out = new Uint8Array(bytes.length)) {
  out.set(bytes);
  for (let k=3;k<bytes.length;k+=4) {
    if (!bytes[k]) continue;
    const rgb=bytes[k-3]<<16 | bytes[k-2]<<8 | bytes[k-1];
    out[k]=(bytes[k]&254) | Number(isSprayInk(rgb));
  }
  return out;
}

// Flakes stay fixed in the pigment. Their reflections travel as the viewer
// turns, and a few larger facets catch the light in four-point flashes.
export function sprayShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec2', v3=wgsl?'let':'vec3';
  const vec=wgsl?'vec2f':'vec2', rgb=wgsl?'vec3f':'vec3';
  const head=wgsl
    ? 'fn lacquer(ink: vec3f, ground: vec2f, eye: vec3f, normal: vec3f, light: vec3f, seconds: f32) -> vec3f'
    : 'vec3 lacquer(vec3 ink, vec2 ground, vec3 eye, vec3 normal, vec3 light, float seconds)';
  return head+` {
    ${v3} ray = normalize(eye);
    ${v3} n = normalize(normal);
    ${v3} bounce = reflect(ray,n);
    ${f} rim = 1. - abs(dot(n,ray));
    ${f} spec = pow(max(0.,dot(bounce,light)),18.);
    ${f} sweep = dot(ground,${vec}(4.1,6.7)) + 5.*dot(bounce,light);
    ${f} band = .5 + .5*sin(sweep + .65*sin(ground.x*9.));
    ${v} grain = floor(ground*112.);
    ${f} dust = fract(52.982*fract(dot(grain,${vec}(.06711,.00584))));
    ${v} cell = ground*6.;
    ${f} seed = fract(52.982*fract(dot(floor(cell),${vec}(.06711,.00584))));
    ${v} p = abs(fract(cell)-${vec}(.29+.42*seed,.27+.46*fract(seed*43.)));
    ${f} star = 1.-smoothstep(.035,.145,min(p.x,p.y)+.39*max(p.x,p.y));
    ${f} pulse = smoothstep(.68,.995,sin(seconds*4.1+seed*44.+dot(bounce,light)*5.));
    ${f} flash = star*pulse + .32*step(.94,dust)*pulse;
    ${f} shade = .62+.31*band+.23*dust+.25*rim;
    ${v3} shine = ${rgb}(.08,.11,.14)*rim + ${rgb}(1.,.94,.82)*(.32*spec+.16*band*band*band);
    return min(${rgb}(1.),ink*shade+shine+${rgb}(1.,1.,.95)*flash);
  }`;
}

// Fade during the two seconds the incoming breaker fills the bowl.
export function washWeight(source, now = performance.now()) {
  if (!source?.fade) return 0;
  const t = Math.max(0, Math.min(1, (now-source.fade.start)/2000));
  if (t === 1) source.fade = null;
  return 1 - t*t*(3-2*t);
}

const JOIN_TILES = 256;

// One transparent atlas per viewing camera. A full state replacement may
// delete tiles, including when a spectator walks to another room.
export class BowlUploads {
  constructor(walkway = false, scrub = null) {
    this.scrub = scrub;
    this.walkway = walkway;
  }
  // Both GPU hosts consume the upload immediately and can reuse one tile.
  updateMetal(source, write) {
    this.scratch ??= new Uint8Array(this.clear.length);
    this.update(source,(x,y,bytes)=>write(x,y,flakeTile(bytes,this.scratch)));
  }
  source = null;
  generation = -1;
  seen = new Map();
  clear = new Uint8Array(PAINT_TILE * PAINT_TILE * 4);
  washMix = 0;
  upper = false;
  update(source, write, now) {
    // Only the shader weight changes between frames, not the atlas.
    const weight = washWeight(source, now);
    const start = source?.fade && this.fade !== source.fade;
    this.fade = source?.fade;
    const replace = source !== this.source;
    // The old image is already resident. Switch which half holds the new
    // colour and reuse the old half as the start of the fade.
    if (replace) this.upper = false;
    else if (start && this.walkway) this.upper = !this.upper;
    this.washMix = this.upper ? 1 - weight : weight;
    if (!start && source === this.source && source?.generation === this.generation) return;
    const progressive = this.walkway && !this.fade && (!replace || !this.seen.size);
    const size = this.walkway ? BOWL_SIZE : PAINT_SIZE;
    const across = size / PAINT_TILE;
    const tile = (id, bytes, offset = 0) => {
      const slot = this.walkway ? paintSlot(id) : id;
      write((slot % across) * PAINT_TILE, Math.floor(slot / across) * PAINT_TILE + offset, bytes);
    };
    if (this.scrub && !source?.tiles.size && this.seen.size > JOIN_TILES) {
      // A complete scrub needs both halves blank, including on the next wave.
      this.scrub();
      this.seen.clear();
      this.upper = this.washed = false;
      this.washMix = 0;
    } else if (replace || source?.epoch !== this.epoch) {
      for (const id of this.seen.keys()) if (!source?.tiles.has(id)) {
        tile(id, this.clear);
        if (this.walkway && this.washed) tile(id, this.clear, size);
        this.seen.delete(id);
      }
      if (replace) this.seen.clear();
    }
    let added = 0;
    for (const [id, entry] of source?.tiles || []) {
      const last = this.seen.get(id);
      // Pace only new tiles in a bulk restore. Edits to visible tiles and
      // local predictions (negative revisions) still arrive immediately.
      if (progressive && !last && entry.rev > 0 && ++added > JOIN_TILES) continue;
      const changed = !last || last.rev !== entry.rev || last.bytes !== entry.bytes;
      if (!changed && !start) continue;
      if (changed || this.walkway) tile(id, entry.bytes, this.upper ? size : 0);
      if (this.fade) {
        this.washed = true;
        const before = source.beforeWash(id,entry.bytes);
        if (!this.walkway || !start || last?.bytes !== before || (changed && before === entry.bytes))
          tile(id, before, this.upper ? 0 : size);
      }
      this.seen.set(id, {rev:entry.rev, bytes:entry.bytes});
    }
    this.source = source;
    this.epoch = source?.epoch;
    this.generation = added > JOIN_TILES ? -1 : source?.generation;
  }
}
