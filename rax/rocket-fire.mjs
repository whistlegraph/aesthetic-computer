// A cloud material for the motor, the expanding combustion front and
// the cooler air it entrains. Keep it in the same depth pass as the
// other smoke. One unit of local radius extends to each edge of the quad.
export const ROCKET_PHASE = 864; // beyond the burning wave (800..835)
export const FIRE=0, SOOT=1, EXHAUST=2, GLARE=3;
const clamp = x=>Math.max(0,Math.min(1,x));
const cards = new Map();
export function rocketCloud(kind, life, density=1, tint=0) {
  // Four seconds of phase space per material, 96 timesteps in a puff's
  // lifetime. The fractional field is coverage, independent of lifetime.
  // Extra banks select the flame's rim colour without shifting its age.
  const phase=24*ROCKET_PHASE + 96*(kind+4*tint) + Math.round(clamp(life)*95);
  const alpha=Math.round(clamp(density)*32), key=phase*33+alpha;
  if (cards.has(key)) return cards.get(key);
  const mark=-8-phase-.125-.75*alpha/32;
  const point=(x,y)=>[x,y,0,mark,x,y];
  const a=point(-1,-1), b=point(1,-1), c=point(1,1), d=point(-1,1);
  const mesh=new Float32Array([...a,...b,...c,...a,...c,...d]);
  if (cards.size>=384) cards.delete(cards.keys().next().value);
  cards.set(key,mesh);
  return mesh;
}

// Warp the small eddies with the large ones. The yellow-hot gas thins
// from the outside in, leaving glowing fissures in an opaque shell of soot.
// The software rasterizer does the same work once per covered pixel.
export function rocketPixel(phase, density, x, y, out) {
  const rr=x*x+y*y;
  if (rr>=1) { out[3]=0; return out; }
  const track=Math.floor(phase/4), tint=Math.floor(track/4), kind=track-4*tint;
  const t=(phase-track*4)*(24/95);
  if (kind===GLARE) {
    const core=Math.exp(-16*rr);
    out[0]=1; out[1]=.39+.6*core; out[2]=.065+.72*core;
    out[3]=clamp(density*(.58*(1-rr)**3+core+
      .5*Math.exp(-46*Math.abs(y))*(1-rr)**2));
    return out;
  }
  const u=x+.09*Math.sin(5*y-5*t+2*x), v=y-.63*t+.105*Math.cos(6*x+3*t);
  const a=Math.sin(6*u-5*v-2*t)+.72*Math.sin(8*v+4*u+3*t);
  const b=Math.sin(14*v+11*u+1.58*a)+.72*Math.sin(16*u-10*v+2.1*a-3*t);
  const c=Math.sin(29*u+33*v+2.9*b)+.68*Math.sin(37*u-27*v+2.2*b+3*a);
  const d=Math.sin(71*v-52*u+3*c+b)+.58*Math.sin(113*u+96*v+3.8*c);
  const flow=.19*a+.15*b+.085*c+.042*d;
  const r=Math.sqrt(rr), rim=clamp((1-r)*5);
  const depth=clamp(1-r+.38*flow);
  const cloud=rim*(1-Math.exp(-4.9*depth));
  const light=clamp(.45+.49*y+.66*flow+.12*c);
  if (kind===FIRE) {
    const heat=clamp(1.58-1.46*t-.84*r+.82*flow+.08*d);
    const gold=heat*heat, white=gold*gold*heat;
    const ash=(.068+.26*light)*(1-.7*heat);
    // The thin skin of hot gas catches violet and ice blue. Trace the
    // moving folds of the flame, never the circular edge of its card.
    const lip=clamp(1-Math.abs(depth-.175)*6.7);
    const edge=lip*lip*clamp(1.5-1.85*t)*clamp(3*r-1);
    const ice=clamp(.22+.12*tint+.4*a+.15*c);
    out[0]=Math.min(1,ash+heat*3.6)*(1-.6*edge*ice);
    out[1]=Math.min(1,ash+1.14*gold+.095*heat+(.25+.65*ice)*edge);
    out[2]=Math.min(1,ash+.018+.8*white+.94*edge);
    out[3]=clamp(density*cloud*(1.14+.2*heat+.6*edge));
  } else {
    const exhaust=kind===EXHAUST, gray=exhaust ? .39+.48*light : .09+.32*light;
    const ember=exhaust ? Math.max(0,1-t*5) : (1-t)**3*clamp(.56-y+.48*flow);
    out[0]=Math.min(1,gray+.82*ember);
    out[1]=Math.min(1,gray+.245*ember);
    out[2]=Math.min(1,gray+.042+.04*ember);
    out[3]=density*cloud;
  }
  if (out[3]<.015) out[3]=0;
  return out;
}

export function rocketShader(wgsl) {
  const f=wgsl ? 'let' : 'float', v=wgsl ? 'vec4f' : 'vec4';
  const signature=wgsl ? 'fn rocketPixel(phase:f32,density:f32,p:vec2f) -> vec4f'
    : 'vec4 rocketPixel(float phase,float density,vec2 p)';
  return `${signature} {
    ${f} rr=dot(p,p);
    if (rr>=1.) { return ${v}(0.); }
    ${f} track=floor(phase*.25);
    ${f} tint=floor(track*.25);
    ${f} kind=track-4.*tint;
    ${f} t=(phase-track*4.)*(24./95.);
    if (kind==3.) {
      ${f} core=exp(-16.*rr);
      ${f} halo=(1.-rr)*(1.-rr);
      ${f} glow=density*(.58*halo*(1.-rr)+core+.5*exp(-46.*abs(p.y))*halo);
      return ${v}(1.,.39+.6*core,.065+.72*core,min(1.,glow));
    }
    ${f} u=p.x+.09*sin(5.*p.y-5.*t+2.*p.x);
    ${f} v=p.y-.63*t+.105*cos(6.*p.x+3.*t);
    ${f} a=sin(6.*u-5.*v-2.*t)+.72*sin(8.*v+4.*u+3.*t);
    ${f} b=sin(14.*v+11.*u+1.58*a)+.72*sin(16.*u-10.*v+2.1*a-3.*t);
    ${f} c=sin(29.*u+33.*v+2.9*b)+.68*sin(37.*u-27.*v+2.2*b+3.*a);
    ${f} d=sin(71.*v-52.*u+3.*c+b)+.58*sin(113.*u+96.*v+3.8*c);
    ${f} flow=.19*a+.15*b+.085*c+.042*d;
    ${f} r=sqrt(rr);
    ${f} rim=clamp((1.-r)*5.,0.,1.);
    ${f} depth=clamp(1.-r+.38*flow,0.,1.);
    ${f} cloud=rim*(1.-exp(-4.9*depth));
    ${f} light=clamp(.45+.49*p.y+.66*flow+.12*c,0.,1.);
    if (kind==0.) {
      ${f} heat=clamp(1.58-1.46*t-.84*r+.82*flow+.08*d,0.,1.);
      ${f} gold=heat*heat;
      ${f} white=gold*gold*heat;
      ${f} ash=(.068+.26*light)*(1.-.7*heat);
      ${f} lip=clamp(1.-abs(depth-.175)*6.7,0.,1.);
      ${f} edge=lip*lip*clamp(1.5-1.85*t,0.,1.)*clamp(3.*r-1.,0.,1.);
      ${f} ice=clamp(.22+.12*tint+.4*a+.15*c,0.,1.);
      ${f} opacity=density*cloud*(1.14+.2*heat+.6*edge);
      if (opacity<.015) { return ${v}(0.); }
      return min(${v}(1.),${v}(min(1.,ash+heat*3.6)*(1.-.6*edge*ice),
        ash+1.14*gold+.095*heat+(.25+.65*ice)*edge,ash+.018+.8*white+.94*edge,opacity));
    }
    ${f} exhaust=step(1.5,kind);
    ${f} gray=mix(.09+.32*light,.39+.48*light,exhaust);
    ${f} ember=mix((1.-t)*(1.-t)*(1.-t)*clamp(.56-p.y+.48*flow,0.,1.),max(0.,1.-t*5.),exhaust);
    ${f} opacity=density*cloud;
    if (opacity<.015) { return ${v}(0.); }
    return min(${v}(1.),${v}(gray+.82*ember,gray+.245*ember,gray+.042+.04*ember,opacity));
  }`;
}
