// One arc for the projection and the sound.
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
  return time + step * (1 + Math.max(-.25, Math.min(.25, 5*error)));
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
  return { focal: 1 + .02*pull - .01*rush, pull, rush, bend };
}

// Recover each corner in the bowl's coordinates using the ocean basis.
// The stone folds in place even when the player turns away from the centre.
export function seaVertexShader(wgsl) {
  const triple = wgsl ? 'let' : 'vec3', v3 = wgsl ? 'vec3f' : 'vec3';
  const f = wgsl ? 'let' : 'float', pair = wgsl ? 'let' : 'vec2';
  const v = wgsl ? 'vec2f' : 'vec2';
  return `
${wgsl ? 'fn bendSea(p:vec2f, invZ:f32) -> vec2f' :
  'uniform vec3 up, east, seaEye; uniform vec2 scale, shift; uniform float seaBend; vec2 bendSea(vec2 p, float invZ)'} {
  ${f} amount = ${wgsl ? 'layer.seaBend' : 'seaBend'};
  if (amount == 0. || invZ <= .014 || invZ >= 1.) { return p; }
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
  if (bank <= 0.) { return p; }
  ${pair} n = world.xz/r;
  ${triple} radial = side*n.x + along*n.y;
  // Three high crests tied to the bowl's axes. A shorter transverse
  // wave travels down their sides as the hum falls an octave.
  ${f} crest = n.x*(n.x*n.x-3.*n.y*n.y);
  ${f} phase = (1.-amount)*7.;
  ${f} fold = sin(.72*r + 2.4*n.y - phase);
  ${f} shear = sin(.57*world.x - .39*world.z + phase);
  ${f} spread = r*(.205*crest + .068*fold);
  ${f} lift = r*(.10 + .205*crest) + 1.6*fold;
  ${triple} offset = amount*bank*(radial*spread + vertical*lift
    + (along*n.x - side*n.y)*1.45*shear);
  return origin + (xy+offset.xy)*focal/(z+offset.z);
}`;
}

// Save the submerged view with sqrt(1 / (2*z)) in alpha, the same scale
// as the scene's distance mask. The incoming view keeps its live depth.
export function returnShader(wgsl) {
  const scalar = wgsl ? 'let' : 'float', pair = wgsl ? 'let' : 'vec2';
  const v = wgsl ? 'vec2f' : 'vec2', c = wgsl ? 'vec3f' : 'vec3';
  const color = wgsl ? 'let' : 'vec3';
  const fetch = uv => wgsl ? `textureSampleLevel(undertow, atmosphere, ${uv}, 0.)` :
    `textureLod(undertow, turned(${uv}), 0.)`;
  return `
${wgsl ? 'fn fissure(ray:vec2f, z:f32, lane:f32, width:f32) -> vec3f' :
  'vec3 fissure(vec2 ray, float z, float lane, float width)'} {
  // Intersect the view ray with a slanted sheet of broken water. Each
  // crack stays on its plane as the eye approaches and passes through.
  ${scalar} hit = z / max(.15, 1. + lane*.24*ray.x - .13*ray.y);
  ${pair} point = ray * max(0., hit);
  ${scalar} y = point.y + lane*1.73;
  ${scalar} chips = fract(sin(floor(y*12.)*53.17)*731.31)-.5;
  ${scalar} seam = point.x + (.46 + .19*lane)*point.y + .32*sin(y*1.9)
    + .13*sin(y*5.7) + .048*sin(y*15.) + .096*chips;
  ${scalar} gap = width - abs(seam) - .12*sin(y*3.1+lane);
  ${scalar} front = smoothstep(0., .6, hit);
  ${scalar} distanceToEdge = abs(gap) / (.3 + .13*abs(hit));
  ${scalar} shine = exp(-distanceToEdge*29.) + .23*exp(-distanceToEdge*4.);
  return ${c}(mix(1., smoothstep(-.19,.19,gap), front), shine*front,
    sign(seam)*front*(1.+chips)*exp(-distanceToEdge*1.6));
}
${wgsl ? 'fn crossSea(p:vec2f, ray:vec2f, sky:vec3f, invZ:f32, phase:f32, motion:f32) -> vec3f' :
  'vec3 crossSea(vec2 p, vec2 ray, vec3 sky, float invZ, float phase, float motion)'} {
  ${pair} axis = ${v}(.5,-.5);
  ${pair} uv = ${v}(.5) + p*axis;
  if (motion < .5) { return mix(${fetch('uv')}.rgb, sky, phase); }
  ${scalar} travel = phase*11.;
  ${scalar} pulse = 4.*phase*(1.-phase);
  // The deck reaches the split before the horizon. Depth discontinuities
  // in the live room cut real silhouettes into the parting water.
  ${scalar} surface = smoothstep(.009,.034,invZ);
  ${scalar} width = .03 + phase*1.85 + .63*surface;
  ${color} a = fissure(ray, 5.-travel, -1., width);
  ${color} b = fissure(ray, 7.5-travel, 0., width*1.22);
  ${color} c = fissure(ray, 10.-travel, 1., width*1.47);
  ${scalar} bend = pulse*(.018*a.z + .012*b.z + .008*c.z);
  // Sample near and far separately. Warping one UV by its own depth
  // would stretch the water across the silhouette as it moves.
  ${pair} drift = (p*.09 + ${v}(.018,.105))*phase;
  ${pair} distant = uv - axis*(drift*.03 + ${v}(bend,-bend*.45));
  ${pair} closeUp = uv - axis*drift;
  ${wgsl ? 'let' : 'vec4'} sea = ${fetch('distant')};
  ${wgsl ? 'let' : 'vec4'} body = ${fetch('closeUp')};
  // Fill the water revealed behind a departing surface with deep fog.
  ${color} deep = mix(sea.rgb, ${c}(.013,.081,.12), smoothstep(.17,.36,sea.a));
  ${scalar} foreground = smoothstep(.17,.36,body.a)*(1.-smoothstep(.25,.62,phase));
  ${scalar} opening = a.x*(.24 + b.x*(.23 + .53*c.x));
  ${scalar} cover = smoothstep(0.,.22,phase)*opening;
  ${color} glow = ${c}(.16,.92,1.)*a.y + a.x*(${c}(.27,.52,1.)*b.y
    + b.x*${c}(1.,.69,.32)*c.y);
  ${color} water = deep + ${c}(.012,.088,.13)*a.x*pulse;
  ${color} room = mix(water, sky, cover) + glow*pulse*.28;
  return mix(room, body.rgb, foreground);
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
