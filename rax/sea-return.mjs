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
  return time + step * (1 + Math.max(0, Math.min(.075, 4*error)));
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
  const bend = air ? .48*ease(altitude/25) + .52*ease(altitude/3.8) : ease((sunk-.08)/.62);
  return { pull, rush, bend };
}

// The leading edge crosses the court during the dissolve. As the hum
// drops an octave it passes the coping, followed by a second, softer wave.
export function waveRadius(mix, returning, rush) {
  return 2 + 8*(returning && !mix ? 1 : mix) + (returning ? 14*(1-Math.sqrt(rush)) : 0);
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
${wgsl ? 'fn bendSea(p:vec2f, tex:vec4f) -> vec3f' :
  'uniform vec3 up, east, seaEye; uniform vec2 scale, shift; uniform float seaBend, seaFront; uniform int flagstone; vec3 bendSea(vec2 p, vec4 tex)'} {
  ${f} invZ = tex.z;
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
  // Fold the banks, coping and rail together. Only the paving moves
  // under the returning body. The swell dies out beyond the deck.
  ${f} r = length(world.xz);
  ${f} stone = step(0.,tex.w)*(1.-step(.5,abs(tex.w-${wgsl ? 'layer.flagstone' : 'float(flagstone)'})));
  ${f} bank = mix(smoothstep(1.8,7.,r),1.,stone)*(1.-smoothstep(16.6,20.,r))
    *(1.-smoothstep(5.5,9.,abs(world.y)))*smoothstep(1.,5.,z);
  if (bank <= 0.) { return ${v3}(p,0.); }
  ${pair} n = world.xz/max(.001,r);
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
  // All corners of a paving stone carry the same grain band. Separate
  // neighbouring tiles along their actual joints, then spring them home.
  ${f} band = floor(tex.x*z/64.+.5);
  ${f} seat = front + .45*r + .11*band;
  ${f} loose = stone*smoothstep(3.,8.,seat)*(1.-smoothstep(24.,30.,seat));
  ${f} bounce = sin(1.12*seat + 2.4*band + 3.*(1.-amount));
  ${f} jump = loose*(.85+1.35*bounce);
  ${triple} slide = (side*cos(band*2.4)+along*sin(band*2.4))*.41*loose;
  ${triple} offset = amount*bank*(radial*spread + vertical*(lift+.07*r*ridge+jump) + slide);
  return ${v3}(origin + (xy+offset.xy)*focal/max(.6,z+offset.z), amount*bank*max(pulse,.68*loose));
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
  const pair = wgsl ? 'let' : 'vec2', v = wgsl ? 'vec2f' : 'vec2';
  const c = wgsl ? 'vec3f' : 'vec3', color = wgsl ? 'let' : 'vec3';
  return `
// The last live beat closes in from all four edges. At zero BPM a single
// horizontal fracture opens onto the moving drop. Never bake it into the sea.
${wgsl ? 'fn pulseGlass(ink:vec3f, p:vec2f, pulse:vec2f) -> vec3f' :
  'vec3 pulseGlass(vec3 ink, vec2 p, vec2 pulse)'} {
  ${f} x = abs(p.x);
  if (pulse.y > 0.) {
    ${f} t = 1.-pulse.y;
    ${f} split = smoothstep(0.,.24,t)*(.084*(abs(fract(p.x*2.4+.08)-.5)-.25)
      + .105*(abs(fract(p.x*5.7)-.5)-.25) + .046*(abs(fract(p.x*19.)-.5)-.25)
      + .014*(abs(fract(p.x*61.3)-.5)-.25));
    ${f} gap = abs(p.y-split) - (1.42-.39*x)*t*t;
    ${f} red = smoothstep(-.035,.008,gap)*smoothstep(0.,.87,pulse.y);
    ${f} scar = (1.-smoothstep(.004,.021,abs(gap)))*pulse.y;
    return mix(ink,${c}(.94,.012,.04) + .12*ink,.93*red) + scar*${c}(1.,.88,.59);
  }
  ${f} beat = abs(pulse.x);
  ${f} y = abs(p.y);
  ${f} corner = max(0.,1.-abs(x-y)/.38);
  ${f} edge = max(x,y) + .10*min(x*x,y*y) + .076*corner*corner;
  ${f} front = .98-.17*beat;
  ${f} weight = smoothstep(front-.12,front+.14,edge);
  ${f} rim = 1.-smoothstep(.0,.047,abs(edge-front));
  ${color} tint = mix(${c}(.96,.032,.09),${c}(.08,.86,1.),step(pulse.x,0.));
  return mix(ink,tint*(1.-.64*weight),beat*weight) + tint*(.29*beat*rim);
}

// Three sheets pass the eye at different depths. The cells reset only
// while invisible. Only the bubbles move, never the pixels behind them.
${wgsl ? 'fn seaFoam(ray:vec2f, cycle:f32) -> f32' : 'float seaFoam(vec2 ray, float cycle)'} {
  ${f} age = fract(cycle);
  ${pair} grid = ray*(7.4-6.4*age) + ${v}(17.3,5.7)*floor(cycle);
  ${pair} cell = floor(grid);
  ${f} seed = fract(sin(dot(cell,${v}(17.7,43.3)))*4321.7);
  ${f} phase = seed*31. + age*8.;
  ${pair} centre = .5 + .4*fract(seed*${v}(11.,19.)) - .2 + .075*${v}(sin(phase),cos(phase*.8));
  ${f} size = .026+.145*seed*seed*seed;
  ${pair} delta = (fract(grid)-centre)*${v}(1.+.11*sin(phase),1.-.11*sin(phase))/size;
  ${f} d = length(delta);
  ${f} rim = 1.-smoothstep(.025,.25,abs(d-.82));
  ${f} shine = 1.-smoothstep(.06,.38,length(delta-${v}(-.36,.48)));
  return (.48*rim+shine+.09*(1.-smoothstep(.6,1.,d)))*smoothstep(0.,.16,age)*(1.-smoothstep(.78,1.,age));
}
${wgsl ? 'fn seaFlow(ink:vec3f, ray:vec2f, t:f32) -> vec3f' : 'vec3 seaFlow(vec3 ink, vec2 ray, float t)'} {
  ${f} r = length(ray);
  ${f} wake = smoothstep(0.,.13,t);
  ${f} water = wake*(1.-smoothstep(.69,1.93,t));
  ${f} cycle = 1.02*t+.16*t*t;
  ${f} foam = seaFoam(ray,cycle)+seaFoam(ray,cycle+3.33)+seaFoam(ray,cycle+7.67);
  ${f} beams = sin(11.*ray.x+4.*ray.y+2.6*t+sin(3.*ray.y-3.*t));
  ${f} light = .43 + .57/(1.+3.*r*r) + .09*beams + .055*sin(19.*r-15.*t+beams);
  ${f} glow = wake*(1.-smoothstep(1.18,2.75,t))*foam;
  ${f} shaft = max(0.,beams)*max(0.,sin(5.*ray.x-4.*ray.y+t*3.));
  return ink + water*shaft*light*${c}(.03,.16,.06) + water*light*${c}(.028,.42,.6)*(1.-ink) + glow*${c}(.72,1.,1.);
}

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
  const fade = landed ? (1-t)**2 : ease(age*3) * ease((p.y-ground-1.7)/1.15);
  const x = p.x, z = p.z, y = landed ? ground : p.y;
  for (let i=0; i<32; i++) {
    const a = i*2.39996 + (p.seat ?? 0)*.7, u = (i*.618034 + t*(1.1 + i%5*.14))%1;
    const r = landed ? .12 + (1-fade)*(.55+i%7*.32) : .42 + i%9*.17 + .16*Math.sin(13*t+i);
    const dx = Math.cos(a)*r, dz = Math.sin(a)*r;
    const h = landed ? .045 + t*(1-t)*(2+i%5) : Math.max(ground-y+.04, u*7-5.7);
    const envelope = fade*(landed ? ease(t*14) : ease(u*6)*ease((1-u)*6));
    const len = (.07 + (i%4)**2*(landed ? .087 : .15))*envelope;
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
