// One arc for the stone and the sound.
function ease(t) {
  t = Math.max(0, Math.min(1, t));
  return t*t*(3-2*t);
}

// The local swimmer, the death notice and the new body are sampled on
// different ticks. Follow them without ever stepping back or snapping ahead.
export function advanceCrossing(time, target, dt) {
  if (time == null) return target;
  const step = Math.min(.1, Math.max(0, dt));
  const error = target - (time + step);
  // The death notice runs on buffered world time, behind local movement.
  // A large correction here brakes the camera just before the handoff.
  return time + step * (1 + Math.max(-.04, Math.min(.1, 5*error)));
}

// The travelling front starts at the sternum. The articulated skin's
// points, colours and shadow all use the same pose before it is uploaded.
export function bodyForm(altitude) {
  return 1 - Math.max(0, Math.min(1, (altitude-9)/21))**2;
}
export const chest = 1.14;
export const growth = (form, distance) => ease((1.76*form - Math.min(distance, 1.3))/.46);
export function materialize(P, C, form) {
  if (form >= 1) return;
  for (let i=0; i<P.length; i+=3) {
    const x=P[i], y=P[i+1]-chest, z=P[i+2];
    const amount = growth(form, Math.hypot(x,y,z));
    P[i]=x*amount; P[i+1]=chest+y*amount; P[i+2]=z*amount;
    const light = 1-ease((amount-.55)/.45);
    C[i] += (.36 + .64*amount - C[i])*light;
    C[i+1] += (1 - C[i+1])*light;
    C[i+2] += (1 - .28*amount - C[i+2])*light;
  }
}

// The bright tip of the filament is also the source of the upper harmonic.
export function emitter(p, form) {
  const a = 8*form + (p.seat ?? 0)*.7, r = .12 + 1.25*form;
  return { x:p.x+r*Math.cos(a), y:p.y-.56-1.2*form, z:p.z+r*Math.sin(a) };
}
export function returnMotion(sunk, altitude = null) {
  const air = altitude != null;
  const rush = air ? ease(altitude/30) : ease((sunk-.44)/.56);
  const pull = air ? 0 : ease(sunk/.44)*(1-rush);
  // Leave a little tension in the stone for the last few metres.
  const bend = air ? .68*ease(altitude/25) + .32*ease(altitude/5) : ease((sunk-.12)/.68);
  return { pull, rush, bend };
}

// The leading edge crosses the court during the dissolve. As the hum
// drops an octave it passes the coping, followed by a second, softer wave.
export function waveRadius(mix, returning, rush) {
  return 2 + 8*ease(returning && !mix ? 1 : mix) + (returning ? 14*(1-rush) : 0);
}

// Use the same uneven wavefront for the surface and its loose particles.
function waveDistance(x,z) {
  return Math.hypot(x,z) + 1.25*Math.sin(.43*x+.29*z) + .62*Math.sin(.8*z-.27*x);
}

// Sample broad stone faces once. Keep the corners so a lifted splinter
// starts and ends on the same triangle even while the bank is moving.
export function stoneSeeds(stones) {
  const seeds = [];
  for (let i=0; i<stones.length; i+=11) {
    const [a,b,c] = stones[i];
    const area = (b[0]-a[0])*(c[2]-a[2]) - (c[0]-a[0])*(b[2]-a[2]);
    if (Math.abs(area) < .065) continue;
    if (Math.hypot(a[0],a[2]) < 2) continue;
    const radius = waveDistance(a[0],a[2]);
    const spin = i*2.399963;
    seeds.push({corners:[a,b,c], radius, spin, speed:.5+.5*Math.sin(i*17.7)});
  }
  return seeds;
}

export function stoneShards(seeds, front, strength, tri) {
  if (!strength) return;
  for (const {corners,radius,spin,speed} of seeds) {
    const t = (front-radius+1.4)/(5.5+3*speed);
    if (t <= 0 || t >= 1) continue;
    const arc = 4*t*(1-t)*strength;
    const [a] = corners;
    const hollow = speed > .84;
    const size = ease(arc*4)*(1+arc*(hollow ? 1.6 : .25));
    const angle = (speed-.5)*9*arc;
    const cos = Math.cos(angle), sin = Math.sin(angle);
    const dx = 2*arc*Math.cos(spin), dz = 2*arc*Math.sin(spin);
    const dy = arc*(1.8+speed*5.7);
    const chip = corners.map(([x,y,z]) => [
      a[0]+dx+size*((x-a[0])*cos-(z-a[2])*sin),
      a[1]+dy+size*(y-a[1]+(z-a[2])*Math.sin(angle*2)),
      a[2]+dz+size*((z-a[2])*cos+(x-a[0])*sin),
    ]);
    const ink = speed > .78 ? 0xffcd76 : speed < .42 ? 0x6aefff : 0xbafaff;
    if (hollow) {
      const inner = chip.map(p => p.map((v,i) => v*.68+.32*(chip[0][i]+chip[1][i]+chip[2][i])/3));
      for (let k=0;k<3;k++) {
        const j = (k+1)%3;
        tri(chip[k],chip[j],inner[k],ink);
        tri(inner[k],chip[j],inner[j],ink);
        tri(inner[k],chip[j],chip[k],ink);
        tri(inner[j],chip[j],inner[k],ink);
      }
    } else {
      tri(...chip,ink);
      tri(chip[2],chip[1],chip[0],ink);
    }
    // A smaller flake shears off each corner at a different speed.
    for (let k=0;k<3;k++) {
      const [x,y,z] = corners[k];
      const r = (.6+k*.55)*arc;
      const u = x+dx+r*Math.cos(spin+k*2), v = y+dy+r, w = z+dz+r*Math.sin(spin+k*2);
      const size = (.09+.12*speed)*arc;
      const p = [u-size,v,w], q = [u+size,v+size,w-size], tip = [u,v,w+2*size];
      tri(p,q,tip,ink);
      tri(tip,q,p,ink);
    }
  }
}

// Recover each corner in the bowl's coordinates using the ocean basis.
// The stone folds in place even when the player turns away from the centre.
export function seaVertexShader(wgsl) {
  const triple = wgsl ? 'let' : 'vec3', v3 = wgsl ? 'vec3f' : 'vec3';
  const f = wgsl ? 'let' : 'float', pair = wgsl ? 'let' : 'vec2';
  const v = wgsl ? 'vec2f' : 'vec2';
  return `
${wgsl ? 'fn bendSea(p:vec2f, invZ:f32) -> vec3f' :
  'uniform vec3 up, east, seaEye; uniform vec2 scale, shift; uniform float seaBend, seaFront; vec3 bendSea(vec2 p, float invZ)'} {
  ${f} amount = ${wgsl ? 'layer.seaBend' : 'seaBend'};
  if (amount == 0. || invZ <= .014 || invZ >= 1.) { return ${v3}(p,0.); }
  ${pair} focal = ${wgsl ? 'layer.scale' : 'scale'};
  ${pair} origin = ${wgsl ? 'vec2f(layer.shiftX, layer.shiftY)' : 'shift'};
  ${f} z = 1./invZ;
  ${pair} xy = (p-origin)*z/focal;
  ${triple} vertical = ${wgsl ? 'layer.up' : 'up'};
  ${triple} side = ${wgsl ? 'layer.east.xyz' : 'east'};
  ${triple} along = cross(vertical,side);
  ${triple} point = ${v3}(xy,z);
  ${triple} world = ${wgsl ? 'layer.seaEye.xyz' : 'seaEye'} +
    ${v3}(dot(point,side),dot(point,vertical),dot(point,along));
  // Fold the banks, coping and rail together. The centre stays open
  // for the returning body and the swell dies out beyond the deck.
  ${f} r = length(world.xz);
  ${f} bank = smoothstep(1.8,7.,r)*(1.-smoothstep(16.6,20.,r))
    *(1.-smoothstep(5.5,9.,abs(world.y)))*smoothstep(1.,11.,z);
  if (bank <= 0.) { return ${v3}(p,0.); }
  ${pair} n = world.xz/r;
  ${triple} radial = side*n.x + along*n.y;
  // A compression, a trough and a weaker overtone travel out across the stone.
  ${f} front = ${wgsl ? 'layer.seaEye.w' : 'seaFront'};
  ${f} d = r + 1.25*sin(.43*world.x+.29*world.z) + .62*sin(.8*world.z-.27*world.x) - front;
  ${f} crest = 1.-smoothstep(.35,3.6,abs(d));
  ${f} echo = 1.-smoothstep(.1,2.8,abs(d+6.));
  ${f} pulse = crest + .77*echo;
  ${f} ridge = n.x*(n.x*n.x-3.*n.y*n.y);
  ${f} lift = (2.8+1.15*ridge)*pulse - 1.25*(1.-smoothstep(0.,2.6,abs(d+3.)));
  ${f} spread = .72*sin(d)*pulse + .045*r*ridge;
  ${triple} offset = amount*bank*(radial*spread + vertical*(lift+.07*r*ridge));
  return ${v3}(origin + (xy+offset.xy)*focal/(z+offset.z), amount*bank*pulse);
}`;
}

// The barycentric edges are those of the deformed mesh, including clipped
// triangles. Keep the finest tessellation dark instead of filling it white.
export function seaWireShader(wgsl) {
  const f = wgsl ? 'let' : 'float', v = wgsl ? 'vec3f' : 'vec3';
  const triple = wgsl ? 'let' : 'vec3';
  return `
${wgsl ? 'fn seaWire(ink:vec3f, edge:vec3f, width:vec3f, wave:f32) -> vec3f' :
  'vec3 seaWire(vec3 ink, vec3 edge, vec3 width, float wave)'} {
  ${triple} w = max(width,${v}(.0001));
  ${triple} px = edge/w;
  ${f} line = (1.-smoothstep(.42,1.05,min(px.x,min(px.y,px.z)))) *
    smoothstep(.8,3.2,1./max(w.x,max(w.y,w.z)));
  ${triple} filament = mix(${v}(.05,.71,1.),${v}(1.,.88,.48),smoothstep(.78,1.,wave));
  ${triple} cage = mix(ink*.09+${v}(.008,.031,.085),filament,line);
  return mix(ink,cage,smoothstep(.17,.76,wave));
}`;
}

// Save the submerged view with sqrt(1 / (2*z)) in alpha, the same scale
// as the scene's distance mask. The incoming view keeps its live depth.
export function returnShader(wgsl) {
  const f = wgsl ? 'let' : 'float';
  return `
${wgsl ? 'fn crossSea(p:vec2f, sky:vec3f, invZ:f32, phase:f32, motion:f32) -> vec3f' :
  'vec3 crossSea(vec2 p, vec3 sky, float invZ, float phase, float motion)'} {
  // Depth controls opacity only. Both views use the same screen pixel.
  ${wgsl ? 'let uv = vec2f(.5) + p*vec2f(.5,-.5)' : 'vec2 uv = vec2(.5) + p*vec2(.5,-.5)'};
  ${wgsl ? 'let sea = textureSampleLevel(undertow, atmosphere, uv, 0.)' :
    'vec4 sea = textureLod(undertow, turned(uv), 0.)'};
  if (motion < .5) { return mix(sea.rgb, sky, phase); }
  // The deck emerges first. Nearer submerged silhouettes linger.
  ${f} deck = smoothstep(.009,.034,invZ);
  ${f} body = smoothstep(.17,.36,sea.a);
  ${f} t = phase + .9*(deck-body)*phase*(1.-phase);
  return mix(sea.rgb, sky, smoothstep(0.,1.,t));
}`;
}

const inks = [0x79faff, 0xc0ffee, 0xffbf69, 0x73aaff];
// Each little filament has its own height, speed and kink. Its two ends
// stay in room coordinates, so the streaks foreshorten and pass the eye.
export function dropLines(p, age, impact, ground, form = 1) {
  const lines = [];
  const landed = impact >= 0;
  const t = landed ? impact : age;
  const fade = landed ? (1-t)**2 : ease(age*3) * ease((p.y-ground-1.7)/3);
  const x = p.x, z = p.z, y = landed ? ground : p.y;
  for (let i=0; i<32; i++) {
    const a = i*2.39996 + (p.seat ?? 0)*.7, u = (i*.618034 + t*(1.1 + i%5*.14))%1;
    const r = landed ? .12 + (1-fade)*(.55+i%7*.32) : .42 + i%9*.17;
    const dx = Math.cos(a)*r, dz = Math.sin(a)*r;
    const h = landed ? .045 + t*(1-t)*(2+i%5) : Math.max(ground-y+.04, u*5-3.7);
    const envelope = fade*(landed ? ease(t*14) : ease(u*6)*ease((1-u)*6));
    const len = (.07 + (i%4)**2*.087)*envelope;
    const kink = .14*Math.sin(19*t+i*27)*envelope;
    const base = [x+dx, y+h, z+dz];
    const tip = [x+dx+kink, y+h+len, z+dz-kink*.3];
    lines.push([...base, ...tip, inks[i%4]]);
    if (i%3 === 0) lines.push([...tip, tip[0]-kink*1.6, tip[1]+.035*envelope, tip[2]+kink, 0xa9eaff]);
  }
  if (!landed && form > 0 && form < 1) {
    let end = emitter(p,form);
    const trail = .22*ease(form*5)*ease((1-form)*5);
    for (let j=1; j<=12; j++) {
      const q = emitter(p,form-trail*j/12);
      lines.push([q.x,q.y,q.z,end.x,end.y,end.z,j<4 ? 0xffe49a : 0x79faff]);
      end=q;
    }
  }
  // A tapered, split column anchored to the exact point of contact.
  if (landed) {
    const high = 8*fade*Math.min(1,t*12);
    for (let k=0; k<7; k++) {
      const a = k*2.4 + 2*t, radius = (.12+k*.055)*fade;
      const dx = Math.cos(a)*radius, dz = Math.sin(a)*radius;
      const mid = [x+dx, y+.05+high*.24, z+dz];
      lines.push([x+dx*.4,y+.025,z+dz*.4,...mid,inks[k%4]],
        [...mid,x+dx*.2,y+.08+high*(1-k*.08),z+dz*.2,k%2 ? 0xffe49a : 0x9ffaff]);
    }
  }
  return lines;
}
