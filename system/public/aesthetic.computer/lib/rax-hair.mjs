// Handles select a cut. The visible hair follows spring guides pinned to the scalp.
export const JEFFREY_HAIR = { H: 0x4a2b19, h: 0x7d4c2b, l: 0xa8733f };

// The login canvas and raX use the same position/RGB triangle buffer.
// Only solid hair is needed here, without the game's textures and HUD.
function model(build) {
  const data = [];
  const vertex = ([x,y,z], ink) => data.push(x,y,z, (ink>>16 & 255)/255, (ink>>8 & 255)/255, (ink & 255)/255);
  const tri = (a,b,c,ink) => {
    const [first,second,third] = Array.isArray(ink) ? ink : [ink,ink,ink];
    vertex(a,first); vertex(b,second); vertex(c,third);
  };
  const quad = (a,b,c,d,ink) => {
    tri(a,b,c,ink);
    tri(a,c,d,ink);
  };
  build({tri,quad});
  return new Float32Array(data);
}
const tint = (ink, light) =>
  (Math.round((ink>>16)*light)<<16) | (Math.round((ink>>8 & 255)*light)<<8) | Math.round((ink & 255)*light);

const cuts = new Map([
  ['jeffrey', () => bob(JEFFREY_HAIR)],
  ['lenko', () => bob({ H: 0x060609, h: 0x131318, l: 0x303039 })],
  ['reira', () => bob({ H: 0xb3246b, h: 0xf2579f, l: 0xffa3d3 })], // pink (2026-12-19, @jeffrey)
  ['alexf', alexf],
  ['fifi', afro],
]);
const LOCKS = 24, POINTS = 7, SIZE = LOCKS * POINTS * 4;
const {sin, cos, PI} = Math;
const clamp = (x, limit) => Math.max(-limit, Math.min(limit, x));

function crown(quad, base, shine) {
  // Sweep outwards from an off-centre part. Round the temples back
  // above the eyes and let the lower rim overlap the pinned roots.
  const point = (a, t) => {
    const r = sin(t * PI / 2), front = Math.max(0, cos(a));
    const x = .231 * sin(a) * r - .026 * (1-r);
    const part = Math.exp(-((x + .026) ** 2) / .00075);
    return [x, 1.713 + .232 * cos(t * PI / 2) + .037 * front**3 * r - .019 * part,
      -.009 + .207 * cos(a) * r + .016 * front * part * r];
  };
  // Broad sections sweep out from the part, narrowing at the temples.
  for (const side of [-1,1]) {
    const lock = (u,t,ridge) => {
      const a = -.115 + side * u * (1.24 + .38*t);
      const y = 1.751 + .15*t + (.029+.013*t)*sin(PI*u) - (.095+.057*t)*u*u;
      const radius = Math.sqrt(1 - (Math.max(0,y-1.743)/.215)**2);
      const lift = (.006 + ridge*.011) * sin(PI*u) - .028*t**6;
      return [.236*radius*sin(a) + lift*sin(a), y,
        -.006 + (.219*radius+lift)*cos(a)];
    };
    for (let j=0; j<7; j++) {
      const t=j/7, mid=(j+.56)/7, u=(j+1)/7;
      for (let k=0;k<9;k++) {
        const a=k/9, b=(k+1)/9;
        const glint = Math.max(0, 1 - Math.abs(a-.46+.14*t)*4);
        quad(lock(a,t,0),lock(a,mid,1),lock(b,mid,1),lock(b,t,0),
          tint(base,.72 + .19*t + .16*glint));
        quad(lock(a,mid,1),lock(a,u,0),lock(b,u,0),lock(b,mid,1),
          tint(j%3 === 1 ? shine : base,.84 + .12*t + .39*glint));
      }
    }
  }
  for (let k = 0; k < 40; k++) {
    const a = k * PI / 20, b = (k+1) * PI / 20;
    const strand = .91 + .08 * cos(k*13.7);
    for (let j = 0; j < 6; j++) {
      const t = j/6, u = (j+1)/6;
      const ink = tint(j === 2 && k%4 !== 1 ? shine : base, strand * (1.12 - .26*t));
      quad(point(a,t), point(b,t), point(b,u), point(a,u), ink);
    }
  }
}

function bob({ H: shadow, h: base, l: shine }) {
  const rest = new Float32Array(SIZE), bindings = [];
  const mesh = model(({quad}) => {
    crown(quad, base, shine);
    const step = (2*PI - 1.83) / LOCKS;
    for (let i = 0; i < LOCKS; i++) {
      const angle = .915 + (i+.5)*step, side = sin(angle);
      const length = .39 + .021 * sin(i * 2.4) - .045 * Math.max(0, cos(angle));
      const ridge = .008 * cos(i*5);
      const rows = [];
      for (let j = 0; j < POINTS; j++) {
        const t = j/(POINTS-1), id = i*POINTS+j;
        const a = angle + .115 * side * sin(PI*t) + .038*sin(i*4)*t;
        const radius = .226 + ridge + .012*sin(t*PI) - .026*t**4 - .013*(1-t)**6;
        const x = radius * sin(a), y = 1.759 - length*t, z = -.008 + (radius-.025)*cos(a);
        rest.set([x,y,z,t], id*4);
        const w = step * (.16 - .145*t**6);
        const row = [-1,-.16,.12,1].map((s,k) => {
          const bulge = k === 1 || k === 2 ? .009 : 0;
          return [x + s*w*cos(a) + bulge*sin(a), y, z - s*w*sin(a) + bulge*cos(a)];
        });
        if (j) {
          const last = rows[j-1], shade = 1 - .34*t;
          const inks = [tint(base, shade), tint(shine, shade * (.86+.13*sin(i*9))), tint(shadow, 1.15*shade)];
          for (let k = 0; k < 3; k++) {
            quad(last[k], last[k+1], row[k+1], row[k], inks[k]);
            bindings.push(id-1,id-1,id, id-1,id,id);
          }
        }
        rows.push(row);
      }
    }
  });
  return {rest, mesh, bindings:new Uint16Array(bindings)};
}

function alexf() {
  const rest = new Float32Array(SIZE), bindings = [];
  const mesh = model(({quad,tri}) => {
    crown(quad, 0x241d20, 0x554141);
    // The silver mustache stays with the face, ahead of the moving
    // strands in the buffer. Sweep each half out to a turned-up tip.
    const sections = [ // x, height, depth, radius
      [0, 1.575, .185, .024], [.038, 1.576, .183, .037],
      [.076, 1.561, .174, .035], [.108, 1.544, .161, .024],
      [.139, 1.544, .145, .013], [.161, 1.565, .126, 0],
    ];
    for (const side of [-1,1]) {
      let prev;
      for (const [x,y,z,r] of sections) {
        const ring = Array.from({length:8}, (_,k) =>
          [side*x, y + r*cos(k*PI/4), z + .9*r*sin(k*PI/4)]);
        if (prev) for (let k=0; k<8; k++) {
          const next = (k+1)%8;
          const ink = tint(0xc6c6c6, .75+.25*cos((k+.5)*PI/4));
          if (r) quad(prev[k],ring[k],ring[next],prev[next],ink);
          else tri(prev[k],ring[k],prev[next],ink);
        }
        prev = ring;
      }
    }
    // Broad waves down the back, with the front locks falling forward
    // over the shoulders. Each pair of spans shares a spring link.
    const step = (2*PI-1.8)/LOCKS, spans = 2*(POINTS-1);
    const inks = [0x302327, 0x584347, 0x161216];
    for (let i=0; i<LOCKS; i++) {
      const a = .9 + (i+.5)*step, side = sin(a), forward = cos(a);
      const length = .84 - .1*forward + .045*sin(i*2.4);
      const front = Math.max(0,forward);
      let prev, last;
      for (let j=0; j<=spans; j++) {
        const t = j/spans, id = i*POINTS+Math.round(j/2);
        const wave = sin(t*3.8*PI + forward + .42*sin(i*1.4) - .85);
        const flare = Math.min(1,t*4), drape = Math.min(1,t*t*4);
        const radius = .217 + .008*cos(i*5) + flare*(.056 + .031*wave);
        const sweep = .043*flare*sin(t*3.6*PI + side*1.4 + .55*sin(i*.84));
        const x = (radius - .056*front*drape)*side + sweep*forward**2;
        const y = 1.759 - length*t;
        const z = -.014 + (.19 + .06*flare)*forward + .115*front*(1-front)*drape - sweep*side*(1-1.6*front);
        if (j%2 === 0) rest.set([x,y,z,t], id*4);
        const width = (.034 + .013*flare)*(1-.96*t**8);
        const row = [-1,-.18,.12,1].map((s,k) => {
          const ridge = k===1 || k===2 ? .013 : 0;
          return [x + s*width*forward + ridge*side, y, z - s*width*side + ridge*forward];
        });
        if (prev) {
          const light = .82 + .22*wave + .15*cos(i*3.7);
          for (let k=0;k<3;k++) {
            quad(prev[k],prev[k+1],row[k+1],row[k],tint(inks[k],light));
            bindings.push(last,last,id, last,id,id);
          }
        }
        prev = row;
        last = id;
      }
    }
  });
  return {rest, mesh, bindings:new Uint16Array(bindings), hideEyes:true};
}

// Fifi's afro. Overlapping curls follow short spring guides around the
// crown. The lower rows wrap behind the temples to keep the face clear.
function afro() {
  const rest = new Float32Array(SIZE), bindings = [];
  for (let i=0; i<LOCKS; i++) {
    const a = 2*PI*i/LOCKS;
    for (let j=0; j<POINTS; j++) {
      const t = j/(POINTS-1), radius = .15 + .115*t;
      rest.set([radius*sin(a), 1.79+.19*t, radius*cos(a)-.04, .68*t], (i*POINTS+j)*4);
    }
  }
  const mesh = model(({tri}) => {
    // Stagger the pentagons like an icosahedron, shading from gold
    // underneath to lemon on the rounded tips.
    function curl(x,y,z,r,phase,guide) {
      const tilt = .78*sin(phase);
      const point = (a,h) => {
        const w = r*Math.sqrt(1-h*h), u = w*sin(a), v = h*r;
        return [x+u*cos(tilt)-v*sin(tilt),y+u*sin(tilt)+v*cos(tilt),z+w*cos(a)];
      };
      const top = point(0,1), bottom = point(0,-1);
      const upper = [], lower = [];
      for (let i=0;i<5;i++) {
        const a = phase + i*2*PI/5;
        upper.push(point(a,.45));
        lower.push(point(a+PI/5,-.45));
      }
      const light = Math.min(1,.94+.06*sin(phase*7)+.12*(y-1.8));
      const gold = tint(0xffc408,light), yellow = tint(0xffec0c,light);
      for (let i=0;i<5;i++) {
        const k = (i+1)%5;
        tri(top,upper[i],upper[k],[0xfffa78,yellow,yellow]);
        tri(upper[i],lower[i],upper[k],[yellow,gold,yellow]);
        tri(lower[i],lower[k],upper[k],[gold,gold,yellow]);
        tri(bottom,lower[k],lower[i],[0xbb6905,gold,gold]);
        for (let n=0;n<12;n++) bindings.push(guide);
      }
    }
    // A tighter row pins the hairline above the eyebrows.
    for (let i=-4;i<=4;i++) {
      const a=i*.254;
      curl(.217*sin(a),1.767-.04*(1-cos(a)),.195*cos(a),.066,2.4*i,0);
    }
    const rows = [1,7,13,18,21,22,16,15,13,10,6,1];
    for (const [j,count] of rows.entries()) {
      const theta = j*PI/(rows.length-1), width = sin(theta);
      const gap = j<6 ? 0 : 1.04;
      for (let i=0;i<count;i++) {
        const phase = (i+17*j)*2.39996;
        const a = gap + (i+(j%2 ? .52 : .18))*(2*PI-2*gap)/count + .036*sin(phase);
        const x = .317*width*sin(a), z = -.054+.29*width*cos(a);
        const y = 1.809+.29*cos(theta)+.015*sin(phase*4);
        const lock = Math.round(a*LOCKS/(2*PI))%LOCKS;
        const guide = lock*POINTS + (j<5 ? 6 : j===5 ? 5 : 4);
        curl(x,y,z,.082+.009*cos(phase*3),phase,guide);
      }
    }
  });
  return {rest, mesh, bindings:new Uint16Array(bindings), lift:.16};
}

// One invocation per guide. Work in head space so a delayed frame can
// never leave a root behind. Integrate with short steps, project the links
// back to length, then push them out of the skull and clear of the eyes.
const shader = `
const N = ${POINTS}u;
struct Frame { force: vec4f, turn: vec4f }
@group(0) @binding(0) var<uniform> frame: Frame;
@group(0) @binding(1) var<storage, read> rest: array<vec4f>;
@group(0) @binding(2) var<storage, read_write> offsets: array<vec4f>;
@group(0) @binding(3) var<storage, read_write> velocity: array<vec4f>;
@compute @workgroup_size(${LOCKS})
fn solve(@builtin(local_invocation_index) strand: u32) {
  let base = strand*N;
  let count = max(1u, u32(ceil(frame.force.w * 120.)));
  let dt = frame.force.w / f32(count);
  var p: array<vec3f, N>;
  var v: array<vec3f, N>;
  var old: array<vec3f, N>;
  for (var j = 0u; j < N; j++) {
    let i = base+j;
    p[j] = rest[i].xyz;
    if (frame.turn.w == 0.) {
      p[j] += offsets[i].xyz;
      v[j] = velocity[i].xyz;
    }
  }
  for (var s = 0u; s < count; s++) {
    for (var j = 1u; j < N; j++) {
      let r = rest[base+j];
      let lever = r.xyz - vec3f(0.,1.59,0.);
      let load = frame.force.xyz - cross(frame.turn.xyz, lever);
      let spring = mix(380., 63., r.w);
      old[j] = p[j];
      v[j] += dt * (load*r.w + (r.xyz-p[j])*spring - 9.*v[j]);
      p[j] += dt*v[j];
    }
    for (var iter = 0u; iter < 4u; iter++) {
      for (var j = 1u; j < N; j++) {
        let r = rest[base+j];
        let d = p[j]-p[j-1u];
        let fix = d * (1. - distance(r.xyz,rest[base+j-1u].xyz) / max(.00001,length(d)));
        let weight = select(.5, 0., j == 1u);
        p[j-1u] += weight*fix;
        p[j] -= (1.-weight)*fix;
        let radii = vec3f(.225,.226,.196);
        let center = vec3f(0.,1.59,0.);
        let q = (p[j]-center)/radii;
        if (length(q)<1.) { p[j] = center + normalize(q)*radii; }
        let delta = p[j]-r.xyz;
        p[j] = r.xyz + delta*min(1.,.126*r.w/max(.00001,length(delta)));
        // Keep hanging locks clear of the eyes. Crown guides can
        // extend across the forehead above the temples.
        if (r.y < 1.76 && p[j].z > .08) {
          p[j].x = sign(r.x)*max(abs(p[j].x), .177);
          p[j].z = min(.156,p[j].z);
        }
      }
    }
    for (var j = 1u; j < N; j++) { v[j] = (p[j]-old[j])/dt; }
  }
  for (var j = 0u; j < N; j++) {
    let i = base+j;
    offsets[i] = vec4f(p[j]-rest[i].xyz,0.);
    velocity[i] = vec4f(v[j],0.);
  }
}`;

// Rax projects the same triangles into the world, glass and portrait on
// the CPU. Only the 2.6 KiB of guide offsets comes back, never a frame wait.
async function compute(device, rest) {
  const pipeline = await device.createComputePipelineAsync({label:'Pal hair',layout:'auto',
    compute:{module:device.createShaderModule({code:shader}),entryPoint:'solve'}});
  const {STORAGE, UNIFORM, MAP_READ, COPY_SRC, COPY_DST} = GPUBufferUsage;
  const size = rest.byteLength, buffer = (usage, bytes=size) => device.createBuffer({size:bytes,usage});
  const input = buffer(UNIFORM|COPY_DST,32), roots = buffer(STORAGE|COPY_DST);
  const offsets = buffer(STORAGE|COPY_SRC), velocity = buffer(STORAGE), read = buffer(MAP_READ|COPY_DST);
  device.queue.writeBuffer(roots,0,rest);
  const buffers = [input,roots,offsets,velocity];
  const group = device.createBindGroup({layout:pipeline.getBindGroupLayout(0),
    entries:buffers.map((buffer,binding) => ({binding,resource:{buffer}}))});
  return {
    async solve(frame, out) {
      device.queue.writeBuffer(input,0,frame);
      const encoder = device.createCommandEncoder(), pass = encoder.beginComputePass();
      pass.setPipeline(pipeline);
      pass.setBindGroup(0,group);
      pass.dispatchWorkgroups(1);
      pass.end();
      encoder.copyBufferToBuffer(offsets,0,read,0,size);
      device.queue.submit([encoder.finish()]);
      await read.mapAsync(GPUMapMode.READ);
      out.set(new Float32Array(read.getMappedRange()));
      read.unmap();
    },
    destroy() { for (const b of [...buffers,read]) b.destroy(); },
  };
}

const styles = new Map();
export function hairStyle(handle) {
  const id = handle?.toLowerCase();
  const cut = cuts.get(id);
  if (!cut) return null;
  if (!styles.has(id)) styles.set(id, cut());
  return styles.get(id);
}

function comb({mesh, bindings}, offsets, out) {
  let pos = mesh.length - bindings.length*6;
  for (let j = 0; j < bindings.length; j++, pos+=6) {
    const at = bindings[j]*4;
    for (let a = 0; a < 3; a++) out[pos+a] = mesh[pos+a]+offsets[at+a];
  }
  return out;
}

// The replay needs only the guides until somebody watches it.
class HairPose {
  constructor(style, offsets) {
    this.style = style;
    this.offsets = offsets.slice();
  }
  hairMesh() {
    return this.vertices ??= comb(this.style, this.offsets, this.style.mesh.slice());
  }
}

// One simulation per wearer in a view, shared by every camera that sees them.
// No GPU work or geometry allocation until the handle is actually present.
export class PalHair {
  constructor(device, style) {
    this.style = style;
    this.mesh = style.mesh.slice();
    // The card can keep this mesh until the simulation delivers another pose.
    Object.defineProperty(this.mesh, 'poseRevision', { writable: true, value: 0 });
    this.offsets = new Float32Array(SIZE);
    this.applied = new Float32Array(SIZE);
    this.frame = new Float32Array(8);
    this.ready = device && compute(device, style.rest).then(gpu => {
      if (this.closed) gpu.destroy();
      else { this.gpu = gpu; this.reset = true; }
    }).catch(error => this.fallback(error));
  }

  fallback(error) {
    this.gpu?.destroy();
    this.gpu = null;
    if (!this.closed) console.warn('Pal hair using the lighter motion model', error);
  }

  destroy() {
    this.closed = true;
    this.gpu?.destroy();
    this.gpu = null;
  }

  record() {
    return this.recorded ??= new HairPose(this.style, this.applied);
  }

  pose(now, key, p, yaw, pitch, roll, air) {
    if (this.at === now && this.key === key) return this.mesh;
    const style = this.style;
    const elapsed = (now-this.at)/1000;
    const restart = key !== this.key || !(elapsed > 0 && elapsed < 1) ||
      Math.hypot(p.x-this.x, p.y-this.y, p.z-this.z) > 3;
    const dt = restart ? 1/60 : Math.min(1/15, elapsed);
    const vx = p.vx || 0, vy = p.vy || 0, vz = p.vz || 0;
    const rate = (a,b) => restart ? 0 : clamp((a-b)/elapsed, 36);
    const dragX = .72*((air?.x || 0)-vx) - .48*rate(vx,this.vx);
    const dragZ = .72*((air?.z || 0)-vz) - .48*rate(vz,this.vz);
    const wrap = yaw - this.yaw;
    const spin = restart ? 0 : Math.atan2(sin(wrap),cos(wrap))/elapsed;
    const frame = this.frame;
    frame[0] = clamp(cos(yaw)*dragX - sin(yaw)*dragZ - 8*sin(roll), 16);
    frame[1] = clamp(-2 - .58*rate(vy,this.vy) - .3*vy, 18);
    frame[2] = clamp(sin(yaw)*dragX + cos(yaw)*dragZ + 8*sin(pitch), 16);
    frame[3] = dt;
    frame[4] = clamp(rate(pitch,this.pitch)*7, 60);
    frame[5] = clamp(spin*7, 60);
    frame[6] = clamp(rate(roll,this.roll)*7, 60);
    this.at = now; this.key = key; this.yaw = yaw; this.pitch = pitch; this.roll = roll;
    this.x = p.x; this.y = p.y; this.z = p.z; this.vx = vx; this.vy = vy; this.vz = vz;
    if (restart) {
      this.reset = true;
      // A pending read belongs to the old life. Let it finish into its own array.
      if (this.pending) this.offsets = new Float32Array(SIZE);
      else this.offsets.fill(0);
    }
    if (this.gpu) {
      // Bound the outstanding work even if the GPU falls behind. Only
      // commit a completed pose on the next frame, never mid-render.
      if (!this.pending) {
        frame[7] = Number(this.reset);
        this.reset = false;
        this.pending = this.gpu.solve(frame, this.offsets)
          .catch(error => this.fallback(error))
          .finally(() => { this.pending = null; });
      } else if (!restart) return this.mesh;
    } else {
      // WebGL and canvas use a damped bend, increasing towards each tip.
      // The rest curve already hangs at full length under gravity.
      const k = 1-Math.exp(-dt*11);
      frame[1] += 2;
      for (let j = 0; j < SIZE; j += 4) {
        const x = style.rest[j], z = style.rest[j+2], t = style.rest[j+3];
        for (let axis = 0; axis < 3; axis++) {
          const turn = axis === 0 ? -z : axis === 2 ? x : 0;
          const delta = t*t * clamp((frame[axis]+frame[5]*turn)*.009, axis===1 ? .026 : .081);
          this.offsets[j+axis] += (delta-this.offsets[j+axis])*k;
        }
      }
    }
    // A GPU read may finish after this pose, before the tape samples it.
    this.applied.set(this.offsets);
    this.recorded = null;
    this.mesh.poseRevision++;
    return comb(style, this.applied, this.mesh);
  }
}
