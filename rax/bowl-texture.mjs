import { PAINT_SIZE, PAINT_TILE, PAINT_PAD, PAINT_HALF, PAINT_SCALE, BOWL_SIZE, BOWL_SPAN, paintSlot, settledAlpha } from './bowl-paint.mjs';
import { PAGE_COUNT, PAGE_GRID, PAGE_PAD, PAGE_SIDE, pageEdge, pageOf, pageTiles } from './bowl-stream.mjs';
import { groundScale, paintScale } from './bowl-surface.mjs';
import { originalSamples } from './bowl-samples.mjs';
import { WALK } from './bowl-walk.mjs';
import { inkGrain, inkImpact } from './bowl-drop.mjs';
import { bowlHeight, bowlRings, BOWL_LIP, GLOW_INK, RAINBOW, RAINBOW_CAN, SPRAY_INK, sprayColors, sprayInk } from './skate-bowl.mjs';

const finishes = new Set([...sprayColors, SPRAY_INK]);
for (let i=0;i<RAINBOW.length*10;i++) finishes.add(sprayInk(RAINBOW_CAN,i));
// Most of a full atlas is faded pigment. Rule out impossible colours by
// the first twelve RGB bits before testing the exact finish.
const prefixes = new Uint8Array(4096);
for (const rgb of finishes) prefixes[rgb>>>12] = 1;
export const isSprayInk = rgb => !!prefixes[rgb>>>12] && finishes.has(rgb);

export const GLOW_SIZE = BOWL_SIZE / 4;

// The saved atlas contains only RGBA. Mark metallic pigment in the low
// opacity bit of the nearest-sampled GPU copy, once per dirty tile.
export function flakeTile(bytes, out = new Uint8Array(bytes.length), glow, width) {
  if (out !== bytes) out.set(bytes);
  glow?.fill(0);
  for (let k=3;k<bytes.length;k+=4) {
    if (!bytes[k]) continue;
    const rgb=bytes[k-3]<<16 | bytes[k-2]<<8 | bytes[k-1];
    // One byte of light per 4x4 block. Sixteen four-bit contributions
    // never overflow. Every upload starts and ends on whole blocks.
    if (glow && rgb === GLOW_INK) {
      const p=k>>2;
      glow[((p/width)>>2)*(width>>2)+((p%width)>>2)] += bytes[k]>>4;
    }
    out[k]=(bytes[k]&254) | Number(isSprayInk(rgb));
  }
  return out;
}

// Keep each grain sharp, but scatter its light over the stone in surface
// coordinates. Four bilinear taps cross tile seams and follow the banks.
// Both halves travel with the corresponding pigment through a wave.
export function glowShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec2', c=wgsl?'let':'vec3';
  const sample=wgsl?'textureSampleLevel(glowMap,glowFilter,':'textureLod(glowMap,';
  const fx=wgsl?'layer.paintFx':'paintFx';
  const swatch=[GLOW_INK>>16,GLOW_INK>>8&255,GLOW_INK&255].map(x=>x+'.').join(',');
  // Gecko's WebGPU compiler rejects the negated swizzles below when this
  // fixed texel offset is a WGSL let. Keep all four taps compile-time constant.
  const code=`
  ${wgsl?'fn scatter(uv: vec2f) -> f32':'float scatter(vec2 uv)'} {
    ${wgsl?'const':v} d=vec2f(.72/${GLOW_SIZE}.,.72/${GLOW_SIZE*2}.);
    return .25*(${sample}uv+d,0.).r + ${sample}uv-d,0.).r +
      ${sample}uv+vec2f(d.x,-d.y),0.).r + ${sample}uv+vec2f(-d.x,d.y),0.).r);
  }
  ${wgsl?'fn phosphor(coord: vec2f, paint: vec4f, wash: f32) -> vec2f':
    'vec2 phosphor(vec2 coord, vec4 paint, float wash)'} {
    ${f} night=${fx}[1].z;
    if (night<=0.) { return vec2f(0.); }
    ${v} cell=floor(coord*vec2f(${BOWL_SIZE}.,${2*BOWL_SIZE}.));
    ${c} delta=paint.rgb*255.-vec3f(${swatch});
    ${f} core=(1.-step(.25,dot(delta,delta)))*paint.a*(.82+.18*inkGrain(cell));
    ${v} upper=coord+vec2f(0.,.5);
    ${wgsl?'var':'float'} halo=0.;
    if (wash<1.) { halo=scatter(coord)*(1.-wash); }
    if (wash>0.) { halo+=scatter(upper)*wash; }
    if (${fx}[0].y>.5) { halo*=inkDetail(cell,inkGrain(cell)); }
    halo*=smoothstep(.80,.98,${fx}[0].z);
    return vec2f(core,sqrt(halo))*night;
  }
  ${wgsl?'fn afterglow(lit: vec3f, light: vec2f) -> vec3f':'vec3 afterglow(vec3 lit, vec2 light)'} {
    ${c} mint=mix(vec3f(.07,1.,.36),vec3f(.83,1.,.89),light.x*light.x);
    ${c} grain=mix(lit,mint,min(1.,light.x*1.35));
    return grain+vec3f(.025,.68,.32)*light.y*(1.-.75*light.x);
  }`;
  return wgsl ? code : code.replaceAll('vec2f','vec2').replaceAll('vec3f','vec3');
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

// Two control vectors, followed by a float for each 6x6 region. No
// textures need rewriting as a drop, regional fade or wave advances.
export const PAINT_VECTORS = 2 + Math.ceil(PAGE_COUNT / 4);
const sharpenMs = 380;
export function paintUniforms(out, source, drop, now = performance.now()) {
  out[0] = washWeight(source, now);
  if (source?.detail && now - source.detail.finished >= sharpenMs) source.detail = null;
  out[1] = Number(!!source?.detail);
  out[2] = drop?.progress ?? 1;
  out[3] = drop?.eyeY ?? 0;
  out[4] = drop?.x ?? 0;
  out[5] = drop?.z ?? 0;
  out[7] = Number(!!drop?.clear);
  if (source?.detail) {
    const {arrived} = source.detail;
    for (let i = 0; i < arrived.length; i++)
      out[8+i] = Math.min(1, Math.max(0, (now-arrived[i])/sharpenMs));
  }
}

function previousBytes(source, id, bytes) {
  const entry = source.detail.tiles.get(id);
  return entry?.after === bytes ? entry.before : bytes;
}

// Both GPU passes use the same atlas coordinates, even at different
// resolutions. The seed is fixed to the stone so the grains don't swim
// when the player turns. The canvas path below uses the same clock.
export function bowlInkShader(wgsl) {
  const f = wgsl ? 'let' : 'float', i = wgsl ? 'let' : 'int', u = wgsl ? 'let' : 'uint';
  const v2 = wgsl ? 'vec2f' : 'vec2', v3 = wgsl ? 'vec3f' : 'vec3', v4 = wgsl ? 'vec4f' : 'vec4';
  const vec = wgsl ? 'let' : v2, int = wgsl ? 'i32' : 'int', uint = wgsl ? 'u32' : 'uint';
  const table = wgsl ? 'layer.paintFx' : 'paintFx';
  const sample = wgsl ? 'textureSampleLevel(bowlPigment,pixel,' : 'textureLod(bowlPigment,';
  return `
  ${wgsl ? 'fn inkGrain(p: vec2f) -> f32' : 'float inkGrain(vec2 p)'} {
    ${u} a = (${uint}(p.x) * 73856093u) ^ (${uint}(p.y) * 19349663u);
    ${u} b = (a ^ (a >> 15u)) * 2246822507u;
    return ${wgsl ? 'f32' : 'float'}((b ^ (b >> 13u)) & 65535u) / 65535.;
  }
  ${wgsl ? 'fn inkRegion(n: i32) -> f32' : 'float inkRegion(int n)'} {
    ${i} k = clamp(n,0,${PAGE_COUNT-1});
    return ${table}[2+k/4][k%4];
  }
  ${wgsl ? 'fn inkDetail(cell: vec2f, seed: f32) -> f32' : 'float inkDetail(vec2 cell, float seed)'} {
    ${vec} grid = clamp((cell + ${PAGE_PAD*PAINT_TILE+.5}) / ${PAGE_SIDE*PAINT_TILE}., ${v2}(.5), ${v2}(${PAGE_GRID-.5}));
    ${i} n = ${int}(grid.x) + ${int}(grid.y)*${PAGE_GRID};
    ${vec} d = fract(grid) - .5;
    // Ease into a neighbour that is still soft instead of showing a
    // rectangular boundary while the next region is on the wire.
    ${i} x = ${int}(sign(d.x));
    ${i} y = ${int}(sign(d.y))*${PAGE_GRID};
    ${vec} gap = ${v2}(.5) - abs(d);
    ${f} across = max(inkRegion(n+x), smoothstep(0.,.27,gap.x));
    ${f} down = max(inkRegion(n+y), smoothstep(0.,.27,gap.y));
    ${f} corner = max(inkRegion(n+x+y), smoothstep(0.,.27,length(gap)));
    return smoothstep(.28*seed,.72+.28*seed,min(inkRegion(n),min(across*down,corner)));
  }
  ${wgsl ? 'fn bowlInk(ground: vec2f, relativeY: f32, coord: vec2f, pigment: vec4f) -> vec4f' : 'vec4 bowlInk(vec2 ground, float relativeY, vec2 coord, vec4 pigment)'} {
    ${wgsl ? 'var' : v4} ink = pigment;
    ${wgsl ? 'let' : v4} fx = ${table}[0];
    ${vec} cell = floor(coord * ${v2}(${BOWL_SIZE}.,${BOWL_SIZE*2}.));
    if (fx.y > .5) {
      ${f} amount = inkDetail(cell,inkGrain(cell));
      ink = mix(${sample}coord+${v2}(0.,.5),0.),ink,amount);
    }
    if (fx.z < 1. && ink.a > 0.) {
      ${vec} landing = ${table}[1].xy;
      ${f} seed = inkGrain(cell);
      ${f} cluster = inkGrain(floor(cell/8.));
      ${f} reach = min(1.,length(ground-landing)/(${WALK.outer}+length(landing)));
      ${f} height = clamp((fx.w+relativeY)/${WALK.y},0.,1.);
      ${f} age = fx.z - (.842 - .645*reach - .084*height + .15*(seed-.5) + .055*(cluster-.5));
      if (${table}[1].w > .5) {
        ${f} edge = 1.-smoothstep(.012,.104,age);
        ${wgsl ? 'let' : v3} prism = ${v3}(.54)+.46*cos(${v3}(.4,2.5,4.6)+${v3}(49.*age+2.*cluster));
        return ${v4}(mix(ink.rgb,prism,edge),mix(ink.a,1.,edge)*smoothstep(0.,.015,age));
      }
      ${f} wet = (1.-smoothstep(.003,.067,age)) * (.55+.45*seed);
      ${wgsl ? 'let' : v3} flash = mix(${v3}(.08,.94,1.),${v3}(1.,.14,.68),smoothstep(.31,.69,cluster));
      return ${v4}(mix(ink.rgb,flash,wet*.79),min(1.,ink.a*(1.+2.1*wet))*smoothstep(0.,.014,age));
    }
    return ink;
  }`;
}

function smooth(t) {
  return t <= 0 ? 0 : t >= 1 ? 1 : t*t*(3-2*t);
}

const pageWidth = PAGE_SIDE * PAINT_TILE;
function edgeWeight(gap, fx, n) {
  return Math.max(fx[8+Math.min(PAGE_COUNT-1, Math.max(0,n))], smooth(gap/.27));
}
const pageOffset = at => Math.min(PAGE_GRID-.5,Math.max(.5,(at+.5+PAGE_PAD*PAINT_TILE)/pageWidth)) % 1 - .5;

// The software rasterizer calls this only while the pigment is moving.
// Reuse one sample per camera even when the marble fills the entire screen.
export function canvasInk(out, fx, source, id, x, y, bytes, k) {
  const cx = x + PAINT_PAD, cy = y + PAINT_PAD;
  const seed = inkGrain(cx, cy);
  let mix = 0, old = bytes;
  if (fx[1]) {
    const tile = source.detail.tiles.get(id);
    if (tile?.after === bytes) {
      const n = pageOf(id);
      const dx = pageOffset(cx), dy = pageOffset(cy), ix = Math.sign(dx), iy = Math.sign(dy)*PAGE_GRID;
      const gx = .5-Math.abs(dx), gy = .5-Math.abs(dy);
      const edges = edgeWeight(gx,fx,n+ix)*edgeWeight(gy,fx,n+iy);
      const t = Math.min(fx[8+n], edges, edgeWeight(Math.hypot(gx,gy),fx,n+ix+iy));
      mix = 1-smooth((t-.28*seed)/.72);
      old = tile.before;
    }
  } else if (fx[0]) {
    const wash = source.fade.tiles.get(id), aged = wash?.after;
    if (aged && (aged === bytes || (aged[k] === bytes[k] && aged[k+1] === bytes[k+1] &&
        aged[k+2] === bytes[k+2] && aged[k+3] === bytes[k+3]))) {
      mix = fx[0];
      old = wash.before;
    }
  }
  for (let c = 0; c < 4; c++) out[c] = bytes[k+c] + (old[k+c]-bytes[k+c])*mix;
  if (fx[2] >= 1 || !out[3]) return;
  const mx = (cx+.5-BOWL_SIZE/2)*BOWL_SPAN/BOWL_SIZE, mz = (cy+.5-BOWL_SIZE/2)*BOWL_SPAN/BOWL_SIZE;
  const inv = groundScale(Math.hypot(mx,mz)), wx = mx*inv, wz = mz*inv;
  const height = Math.hypot(wx,wz) > PAINT_HALF ? WALK.y : bowlHeight(wx,wz,PAINT_HALF);
  const cluster = inkGrain(cx>>3,cy>>3);
  const age = fx[2] - inkImpact(wx,wz,height,seed,cluster,fx[4],fx[5]);
  if (fx[7]) {
    const edge = 1-smooth((age-.012)/.092);
    for (let c=0;c<3;c++) out[c] += (255*(.54+.46*Math.cos(.4+2.1*c+49*age+2*cluster))-out[c])*edge;
    out[3] = (out[3]+(255-out[3])*edge)*smooth(age/.015);
    return;
  }
  const wet = (1-smooth((age-.003)/.064)) * (.55+.45*seed);
  const tint = smooth((cluster-.31)/.38);
  out[0] += (255*(.08+.92*tint)-out[0])*wet*.79;
  out[1] += (255*(.94-.80*tint)-out[1])*wet*.79;
  out[2] += (255*(1-.32*tint)-out[2])*wet*.79;
  out[3] = Math.min(255,out[3]*(1+2.1*wet))*smooth(age/.014);
}

// Fade during the two seconds the incoming breaker fills the bowl.
export function washWeight(source, now = performance.now()) {
  if (!source?.fade) return 0;
  const t = Math.max(0, Math.min(1, (now-source.fade.start)/2000));
  if (t === 1) source.fade = null;
  return 1 - t*t*(3-2*t);
}

const JOIN_TILES = 256, BULK_TILES = 128;

// Near the lip, one old spray dot could fill six new pixels in a row.
// Break up those runs in the display copy only. Exchange pairs of spare
// samples, never their original centres, so every colour and opacity is
// conserved. The pattern stays fixed in the stone as the camera moves.
const surfaceColumns = BOWL_SIZE/PAINT_TILE, pixels = PAINT_TILE**2;
const tileRadius = PAINT_TILE*Math.SQRT1_2;
const radius = r => r*paintScale(r)*PAINT_SCALE;
const steep = radius(bowlRings(PAINT_HALF).at(-5)), lip = radius(BOWL_LIP);
const offsets = [[-1,-2],[0,-2],[1,-2],[2,-1],[2,0],[2,1],[1,2],[0,2],
  [-1,2],[-2,1],[-2,0],[-2,-1],[-1,-1],[1,0],[1,1],[-1,0]].map(([x,y])=>x+y*PAINT_TILE);
const parents = new Int32Array(pixels), centres = new Int32Array(pixels);
const anchor = new Uint16Array(pixels), spare = new Uint8Array(pixels);

function spreadCopies(id, bytes, left, top, until) {
  // New or empty tiles usually have no settled pigment. Avoid building
  // an address lookup for those, especially on a cache-only join.
  let first=3;
  while (first<bytes.length && (bytes[first]<64 || bytes[first]>95)) first+=4;
  if (first>=bytes.length) return;
  const ink = new Uint32Array(bytes.buffer,bytes.byteOffset,pixels);
  if (!originalSamples(id,parents,false,until)) return false;
  originalSamples(id,centres,true);
  for (let i=0; i<pixels; i++) if (centres[i]>=0) anchor[centres[i]&1023]=i;
  spare.fill(0);
  for (let i=first>>2; i<pixels; i++) {
    if (centres[i]>=0) continue;
    const q2 = (left+(i&31)+.5)**2 + (top+(i>>5)+.5)**2;
    if (q2<steep**2 || q2>lip**2) continue;
    const ref=parents[i], n=anchor[ref&1023];
    // Require the same colour as its own centre and the old pixel's
    // settled opacity. A breaker may have aged one of the two samples
    // to its new pore. A fresh stroke or a partial footprint stays put.
    if (centres[n]!==ref || bytes[4*i]!==bytes[4*n] ||
        bytes[4*i+1]!==bytes[4*n+1] || bytes[4*i+2]!==bytes[4*n+2]) continue;
    const old=settledAlpha(ref>>10,ref&1023), a=bytes[i*4+3], b=bytes[n*4+3];
    if ((a===old && b===old) ||
        (a===old && b<old && b===settledAlpha(id,n) && a!==settledAlpha(id,i)) ||
        (b===old && a<old && a===settledAlpha(id,i) && b!==settledAlpha(id,n))) spare[i]=1;
  }
  let out;
  for (let i=0; i<pixels; i++) {
    if (!spare[i]) continue;
    let h=Math.imul(i,73856093)^Math.imul(id,19349663);
    h=Math.imul(h^(h>>>15),0x85ebca6b);
    for (let k=0; k<16; k++) {
      const j=i+offsets[(h+k*5)&15];
      if (!spare[j] || Math.abs((i&31)-(j&31))>2 || parents[i]===parents[j]) continue;
      out ??= ink.slice();
      out[i]=ink[j]; out[j]=ink[i];
      spare[i]=spare[j]=0;
      break;
    }
  }
  return out && new Uint8Array(out.buffer);
}

// Draw the exact painting first. Refine a few already visible tiles per
// frame after the entry, page and wave transitions. No cache or socket
// ever reads these display bytes.
export class BankGrain {
  prepared = [];
  advance(source, show) {
    if (this.source!==source || this.epoch!==source?.epoch) {
      this.prepared.length=0;
      this.source=source;
      this.epoch=source?.epoch;
      this.generation=this.scan=this.resume=null;
    }
    if (!source || source.loading || source.fade || source.detail) return;
    if (this.generation!==source.generation) {
      this.generation=source.generation;
      this.scan=source.tiles.entries();
      this.resume=null;
    }
    if (!this.scan) return;
    const until=performance.now()+1;
    for (let n=0; n<12;) {
      const next=this.resume || this.scan.next();
      this.resume=null;
      if (next.done) { this.scan=null; break; }
      const [id,tile]=next.value, slot=paintSlot(id);
      const x=slot%surfaceColumns*PAINT_TILE, y=Math.floor(slot/surfaceColumns)*PAINT_TILE;
      const left=x-BOWL_SIZE/2, top=y-BOWL_SIZE/2;
      const r2=(left+PAINT_TILE/2)**2+(top+PAINT_TILE/2)**2;
      if (r2<(steep-tileRadius)**2 || r2>(lip+tileRadius)**2 || tile.rev<=0) continue;
      const prior=this.prepared[id];
      if (prior?.bytes===tile.bytes && prior.rev===tile.rev) continue;
      const visible=spreadCopies(id,tile.bytes,left,top,until);
      if (visible===false) { this.resume=next; break; }
      this.prepared[id]={rev:tile.rev,bytes:tile.bytes,visible:show ? null : visible};
      if (visible) show?.(x,y,visible);
      n++;
      if (performance.now()>=until) break;
    }
  }
  read(id,tile) {
    const entry=this.prepared[id];
    return entry?.visible && entry.bytes===tile.bytes && entry.rev===tile.rev ? entry.visible : tile.bytes;
  }
}

// One transparent atlas per viewing camera. A full state replacement may
// delete tiles, including when a spectator walks to another room.
export class BowlUploads {
  constructor(walkway = false, scrub = null) {
    this.scrub = scrub;
    this.walkway = walkway;
  }
  // Mark paint finishes only in the GPU copy. Tile bytes belong to the
  // shared painting, but an assembled rectangle is already a private copy.
  updateMetal(source, write, drop, darkness = 0) {
    this.scratch ??= new Uint8Array(this.clear.length);
    const settled = this.source===source && this.generation===source?.generation;
    if (!source || source!==this.source) this.grain=null;
    let prepared, glow;
    const upload = (x,y,bytes,w,h=w) => {
      const tile = bytes.length === this.scratch.length;
      if (!tile) this.grain=null;
      if (tile || bytes !== prepared) {
        glow = tile ? (this.glowTile ??= new Uint8Array(PAINT_TILE*PAINT_TILE/16)) : new Uint8Array(w*h/16);
        prepared = flakeTile(bytes,tile ? this.scratch : bytes,glow,w);
        this.glowing ||= glow.some(Boolean);
      }
      write(x,y,prepared,w,h,this.glowing ? glow : null);
    };
    this.update(source, upload, undefined, drop);
    if (this.walkway && source && settled && (!drop || drop.progress>=1)) {
      this.grain ??= new BankGrain();
      this.grain.advance(source,(x,y,bytes)=>upload(x,y+(this.upper ? BOWL_SIZE : 0),bytes,PAINT_TILE));
    }
    if (!source?.tiles.size) this.glowing = false;
    this.uniforms[6] = this.glowing ? darkness : 0;
  }
  source = null;
  generation = -1;
  seen = new Map();
  clear = new Uint8Array(PAINT_TILE * PAINT_TILE * 4);
  washMix = 0;
  upper = false;
  uniforms = new Float32Array(PAINT_VECTORS*4);
  update(source, write, now, drop) {
    // Only the shader weight changes between frames, not the atlas.
    paintUniforms(this.uniforms,source,drop,now);
    const weight = this.uniforms[0];
    const detail = this.walkway && source?.detail;
    const preview = detail && detail !== this.detail;
    this.detail = detail;
    const start = source?.fade && this.fade !== source.fade;
    this.fade = source?.fade;
    const replace = source !== this.source;
    // The old image is already resident. Switch which half holds the new
    // colour and reuse the old half as the start of the fade.
    if (replace || preview) this.upper = false;
    else if (start && this.walkway) this.upper = !this.upper;
    this.washMix = this.upper ? 1 - weight : weight;
    if (!start && !preview && !replace && source?.generation === this.generation) return;
    const progressive = this.walkway && !this.fade && !detail && (!replace || !this.seen.size);
    const size = this.walkway ? BOWL_SIZE : PAINT_SIZE;
    const across = size / PAINT_TILE;
    const tile = (id, bytes, offset = 0) => {
      const slot = this.walkway ? paintSlot(id) : id;
      write((slot % across) * PAINT_TILE, Math.floor(slot / across) * PAINT_TILE + offset, bytes, PAINT_TILE);
    };
    if (this.scrub && !source?.tiles.size && this.seen.size > BULK_TILES) {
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
    // Both halves start with the preview. A late first draw may already
    // include exact regions, so recover their soft pixels for the back layer.
    // On a wave the previous layer is still resident. Upload just the
    // washed side, then repair any edits that missed the preceding frame.
    const restored = source?.regions && source.tiles.size - this.seen.size > BULK_TILES;
    const full = this.walkway && (replace || preview || start || restored) && source?.tiles.size > BULK_TILES;
    if (full) {
      const atlas = bowlAtlas(source);
      write(0,this.upper ? size : 0,atlas,size);
      if (detail) write(0,size,detail.tiles.size ? bowlAtlas(source,true) : atlas,size);
    }
    if (detail) this.washed = true;
    let added = 0, regionsToWrite;
    for (const [id, entry] of source?.tiles || []) {
      const last = this.seen.get(id);
      // Pace only new tiles in a bulk restore. Edits to visible tiles and
      // local predictions (negative revisions) still arrive immediately.
      if (!full && progressive && !last && entry.rev > 0 && ++added > JOIN_TILES) continue;
      const changed = !last || last.rev !== entry.rev || last.bytes !== entry.bytes;
      if (!changed && !start && !preview) continue;
      if (changed && this.grain) this.grain.prepared[id]=null;
      // A sharpening page needs one rectangular write. A new mark or
      // prediction must appear immediately in both copies of the texture.
      if (!full) {
        if (detail && !preview && last?.rev === 0 && detail.tiles.get(id)?.after === entry.bytes) {
          (regionsToWrite ??= new Set()).add(pageOf(id));
        } else {
          tile(id, entry.bytes, this.upper ? size : 0);
          if (detail) tile(id, previousBytes(source,id,entry.bytes),size);
        }
      }
      if (this.fade) {
        this.washed = true;
        const before = source.beforeWash(id,entry.bytes);
        if (!this.walkway || !start || last?.bytes !== before || (changed && before === entry.bytes))
          tile(id, before, this.upper ? 0 : size);
      }
      this.seen.set(id, {rev:entry.rev, bytes:entry.bytes});
    }
    if (regionsToWrite) for (const index of regionsToWrite) {
      const area = regions[index];
      write(area.x,area.y,bowlAtlas(source,false,area),area.width,area.height);
    }
    this.source = source;
    this.epoch = source?.epoch;
    this.generation = added > JOIN_TILES ? -1 : source?.generation;
  }
}

// The outer rows and columns include the extra surface around the rim.
const regions = pageTiles.map((ids, index) => {
  const col = index % PAGE_GRID, row = Math.floor(index/PAGE_GRID);
  const x = pageEdge(col), y = pageEdge(row);
  return {ids, x, y, width:pageEdge(col+1)-x, height:pageEdge(row+1)-y};
});

export function bowlAtlas(source, before = false, area = {}) {
  const {x = 0, y = 0, width = BOWL_SIZE, height = BOWL_SIZE, ids} = area;
  const atlas = new Uint32Array(width * height);
  const across = BOWL_SIZE / PAINT_TILE;
  for (const id of ids || source?.tiles.keys() || []) {
    const entry = source.tiles.get(id);
    if (!entry) continue;
    const slot = paintSlot(id);
    const bytes = before ? previousBytes(source, id, entry.bytes) : entry.bytes;
    const pixels = new Uint32Array(bytes.buffer, bytes.byteOffset, PAINT_TILE * PAINT_TILE);
    let dst = (Math.floor(slot / across)*PAINT_TILE - y) * width + slot%across*PAINT_TILE - x;
    for (let i = 0; i < pixels.length; i += PAINT_TILE, dst += width)
      for (let col = 0; col < PAINT_TILE; col++) atlas[dst + col] = pixels[i + col];
  }
  return new Uint8Array(atlas.buffer);
}
