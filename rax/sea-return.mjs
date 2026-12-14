// The last submerged view stays on the card. The sky above the player's
// next spawn is rendered live through it, without a second world draw.
export function returnShader(wgsl) {
  const scalar = wgsl ? 'let' : 'float', pair = wgsl ? 'let' : 'vec2';
  const v = wgsl ? 'vec2f' : 'vec2', c = wgsl ? 'vec3f' : 'vec3';
  const fetch = wgsl ? 'textureSampleLevel(undertow, atmosphere, uv, 0.)' :
    'textureLod(undertow, turned(uv), 0.)';
  return `
${wgsl ? 'fn tearField(p:vec2f, phase:f32) -> vec3f' : 'vec3 tearField(vec2 p, float phase)'} {
  // Long diagonal folds, displaced again in narrow horizontal slices.
  ${scalar} y = p.y - phase*.52;
  ${scalar} band = floor(y*63.);
  ${scalar} slip = fract(sin(band*53.17)*731.31)-.5;
  ${scalar} fold = p.x + .34*y + .14*sin(4.*y + 3.*phase)
    + .047*sin(15.*y - 4.*phase) + .017*sin(51.*y) + slip*.046;
  ${scalar} strand = sin(10.*fold + 2.2*phase) + .38*sin(23.*fold - 5.*phase);
  ${scalar} edge = .5 + .22*fold + .14*strand + .04*slip;
  ${scalar} pulse = 4.*phase*(1.-phase);
  return ${c}(phase-edge, pulse*(.023*strand+.054*slip), pulse);
}
${wgsl ? 'fn crossSea(p:vec2f, sky:vec3f, cut:vec3f, phase:f32, motion:f32) -> vec3f' :
  'vec3 crossSea(vec2 p, vec3 sky, vec3 cut, float phase, float motion)'} {
  ${pair} xy = p*(1.-.18*phase*motion) - ${v}(cut.y,.26*cut.y)*motion;
  ${pair} uv = ${v}(.5) + xy*${v}(.5,-.5);
  ${scalar} rim = exp(-abs(cut.x)*115.) * cut.z * motion;
  ${scalar} slit = smoothstep(-.11,.11,cut.x);
  ${scalar} cover = mix(phase,slit,motion*min(1.,cut.z*2.4));
  ${wgsl ? 'let' : 'vec3'} glint = mix(${c}(.02,.88,1.),${c}(1.,.69,.25),smoothstep(-.01,.01,cut.x));
  return mix(${fetch}.rgb, sky, cover) + glint * rim * .83;
}`;
}

const inks = [0x79faff, 0xc0ffee, 0xffbf69, 0x73aaff];
// Each little filament has its own height, speed and kink. Its two ends
// stay in room coordinates, so the streaks foreshorten and pass the eye.
export function dropLines(p, age, impact, ground) {
  const lines = [];
  const landed = impact >= 0;
  const t = landed ? impact : age;
  const fade = landed ? (1-t)**2 : Math.min(1, age*5);
  const x = p.x, z = p.z, y = landed ? ground : p.y;
  for (let i=0; i<32; i++) {
    const a = i*2.39996 + (p.seat ?? 0)*.7, u = (i*.618034 + t*(1.1 + i%5*.14))%1;
    const r = landed ? .12 + (1-fade)*(.55+i%7*.32) : .42 + i%9*.17;
    const dx = Math.cos(a)*r, dz = Math.sin(a)*r;
    const h = landed ? .045 + t*(1-t)*(2+i%5) : Math.max(ground-y+.04, u*5-3.7);
    const len = (.07 + (i%4)**2*.087)*fade;
    const kink = .14*Math.sin(19*t+i*27)*fade;
    const base = [x+dx, y+h, z+dz];
    const tip = [x+dx+kink, y+h+len, z+dz-kink*.3];
    lines.push([...base, ...tip, inks[i%4]]);
    if (i%3 === 0) lines.push([...tip, tip[0]-kink*1.6, tip[1]+.035*fade, tip[2]+kink, 0xa9eaff]);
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
