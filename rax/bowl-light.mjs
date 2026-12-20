import { BOWL_COURT, BOWL_LIP } from './skate-bowl.mjs';
import { SERVE } from './bowl-soccer.mjs';

// World pass only. The screen mask, HUD and drawing stored in the bowl keep
// their own inks. The same seven floats feed both layers of both GPU lenses.
export const unlit = [0, 0, 0, 0, 0, 0, 0];
export function bowlLights(midnight, game, flower) {
  // Rocket Fight carries the position of a moving fire, with the final
  // component below -5 encoding the remaining heat of the shock.
  if (flower?.rocket && !game) {
    const {open,power,wave,rocket:{x,y,z},heat}=flower;
    return [Math.max(midnight,.82*open),power,wave,x,y,z,-6-heat];
  }
  // A negative fourth component makes the orb a lamp colour and charge
  // instead of the ball position and kick. A live game keeps its goal lights.
  if (flower && !game) return [Math.max(midnight,.78*flower.open),flower.power,
    flower.wave,...flower.score.lamp,(flower.center ? -3 : -1)-flower.heat];
  const ball = game?.ball;
  return [midnight, game?.power || 0, game?.wave || 0,
    ball?.x || 0, ball?.y || 0, ball?.z || 0, ball ? 1 + game.kick : 0];
}

// Aim from the eight existing lamps under the coping to their pools on
// the flat. The axial lamps take the cool colour, as in courtLight.
const lamps=Array.from({length:8},(_,i)=>{
  const a=i*Math.PI/4, x=Math.sin(a), z=Math.cos(a);
  return {lamp:[x*(BOWL_LIP-.14),3.76,z*(BOWL_LIP-.14)],pool:[x*9,.1,z*9]};
});
const moon=[[.32,.72,1],[.48,.42,1]], neon=[[.02,.98,1],[1,.065,.56]];
export function bowlVolumes(volumes,lights,flower) {
  const [night,game,,,,,orb]=lights;
  const power=Math.max(.62*night,game);
  if (power<.01) return;
  const active=orb<0 ? power*(1+.2*flower.heat) : power;
  const bulbs=orb<0 ? [flower.score.rim,flower.score.lamp] : neon;
  const colors=!game ? moon : !night ? bulbs :
    moon.map((rgb,i)=>rgb.map((v,c)=>v+(bulbs[i][c]-v)*game));
  for (let i=0;i<lamps.length;i++) {
    const {lamp,pool}=lamps[i], color=colors[i%2];
    volumes.beam(lamp,pool,.48,1.72,color,.18*active,i+80);
    volumes.glint(lamp,1.28,color,.63*active);
  }
}

// The software rasterizer already knows each stone's deck coordinates.
// A smaller footprint avoids reconstructing eye rays in its pixel loop.
export function stoneGlow(out,x,z,lights) {
  const [night,game,wave,bx,by,bz,ball] = lights;
  const r = Math.sqrt(x*x+z*z);
  const axis = Math.min(Math.abs(x),Math.abs(z)), diag = Math.abs(Math.abs(x)-Math.abs(z))*.7071;
  const side = Math.min(axis,diag), edge = r-BOWL_LIP, line = r-BOWL_COURT;
  const bank = 1/(1+.48*side*side+edge*edge);
  const strip = Math.abs(edge+.1)<.05 ? (side<.6 ? 128*night : 0)+game*160 : 0;
  const reflected = 30/(1+.09*r*r) + 44/(1+.3*side*side+.25*(r-9)**2);
  const strength = night*(71*bank+reflected) + game*78*bank + strip + game*120/(1+line*line*280);
  const cool = Math.min(1,Math.max(0,.5+.5*(diag-axis)));
  if (ball<=-6) {
    const heat=-6-ball, d=Math.hypot(x-bx,by,z-bz);
    const crest=wave ? Math.max(0,1-Math.abs(d-wave)/.56) : 0;
    const fire=heat*game*398/(1+.42*d*d), rim=heat*game*158*crest;
    out[0]=strength*(1-.96*cool)+fire+.38*rim;
    out[1]=strength*(.27+.6*cool)+fire*.39+.69*rim;
    out[2]=strength*(.045+.955*cool)+fire*.085+rim;
    return;
  }
  if (ball<0) {
    const center = ball < -2.5, heat = (center ? -3 : -1)-ball;
    const d = center ? Math.hypot(x,z) : Math.sqrt((x-.13)**2+(z-5.73)**2);
    const flare = game * (144/(1+.3*d*d)+(wave ? 139*Math.max(0,1-Math.abs(d-wave)) : 0));
    out[0] = strength*(bx+(bz-bx)*cool) + flare*(bx+(1-bx)*heat);
    out[1] = strength*(by+(bx-by)*cool) + flare*(by+(.32-by)*heat);
    out[2] = strength*(bz+(by-bz)*cool) + flare*(bz+(.07-bz)*heat);
    return;
  }
  const goal = game ? Math.hypot(x-SERVE.x,z-SERVE.z) : 0;
  const gold = game * (110/(1+goal*goal) + (wave ? 156*Math.max(0,1-Math.abs(goal-wave)) : 0));
  const glow = ball ? ball*104/(1+3*((bx-x)**2+by**2+(bz-z)**2)) : 0;
  out[0] = strength*(.5+.5*game)*(1-.80*cool) + gold + .14*glow;
  out[1] = strength*(.4-.33*game+(.32+.6*game)*cool) + .54*gold + glow;
  out[2] = strength*(1-.44*game*(1-cool)) + .075*gold + .73*glow;
}

// The nearest of eight lights under the coping is on an axis or a diagonal.
// Work in deck metres so their pools follow the raft, even as it rolls.
export function bowlLightShader(wgsl) {
  const v = wgsl ? 'vec3f' : 'vec3', f = wgsl ? 'let' : 'float';
  const color = wgsl ? 'let' : v, mutable = wgsl ? 'var' : v;
  const signature = wgsl
    ? 'fn courtLight(ink: vec3f, p: vec3f, stone: bool, night: f32, game: f32, wave: f32, orb: vec4f) -> vec3f'
    : 'vec3 courtLight(vec3 ink, vec3 p, bool stone, float night, float game, float wave, vec4 orb)';
  return signature + ` {
    ${mutable} lit = ink * (${v}(1.) - ${v}(.31, .25, .085) * night);
    if (stone) {
      ${f} r = length(p.xz);
      ${f} axial = min(abs(p.x),abs(p.z));
      ${f} diagonal = abs(abs(p.x)-abs(p.z))*.707107;
      ${f} side = min(axial,diagonal);
      ${f} bank = 1.-smoothstep(.25,3.6,abs(r-${BOWL_LIP}));
      ${f} lamp = 1./(1.+.48*side*side+.38*(4.-p.y)*(4.-p.y));
      ${f} pool = 1.-smoothstep(0.,4.5,side);
      ${f} cool = smoothstep(-1.,1.,diagonal-axial);
      ${color} moon = mix(${v}(.48,.42,1.),${v}(.32,.72,1.),cool);
      ${mutable} neon = mix(${v}(1.,.065,.56),${v}(.02,.98,1.),cool);
      if (orb.w <= -6.) {
        neon=mix(${v}(1.,.27,.045),${v}(.04,.87,1.),cool);
      } else if (orb.w < 0.) {
        neon = mix(orb.xyz,orb.zxy,cool);
        ${f} center = step(2.5,-orb.w);
        ${f} distanceToStem = length(p-${v}(.13,0.,5.73)*(1.-center));
        ${f} ring = 1.-smoothstep(.08,1.,abs(distanceToStem-wave));
        ${color} bloom = mix(orb.xyz,${v}(1.,.32,.07),-1.-orb.w-2.*center);
        lit += bloom*game*(.56/(1.+.3*distanceToStem*distanceToStem) + step(.001,wave)*ring*.55);
      }
      ${color} hue = mix(moon,neon,game);
      ${f} key = 1.-smoothstep(.34,.60,side);
      ${f} edge = abs(p.y-3.76)+max(0.,r-${BOWL_LIP});
      ${f} strip = 1.-smoothstep(.035,.10,edge);
      ${f} line = abs(r-${BOWL_COURT});
      ${f} court = 1.-smoothstep(.012,.065,line);
      // Reflections reach the flat of the bowl. Fill the centre softly
      // between the pools without lifting the surrounding ocean.
      ${f} bounce = pool*(1.-smoothstep(1.,5.,abs(r-9.)));
      ${f} spill = (bank*lamp*.47 + bounce*.22 + .12/(1.+.09*r*r)) * night;
      lit += (ink + ${v}(.34)) * hue * (spill + game * (.48*bank*lamp + .18/(1.+line*line*6.)));
      lit += (hue + ${v}(.28)) * bank * strip * (.49*night*key + game*(.72+.35*key));
      lit += neon * game * (.53*court + .22/(1.+edge*edge*30.)*bank);
    }
    if (orb.w < -6.) {
      ${f} heat=-6.-orb.w;
      ${f} d=length(p-orb.xyz);
      ${f} ring=step(.001,wave)*(1.-smoothstep(.03,.58,abs(d-wave)));
      ${f} glow=1.8/(1.+.42*d*d);
      lit+=(${v}(1.,.39,.085)*glow+${v}(.38,.69,1.)*.71*ring)*heat*game*(.74+.48*ink);
    }
    if (game > 0. && orb.w >= 0.) {
      ${color} toGoal = p - ${v}(${SERVE.x},${SERVE.y},${SERVE.z});
      ${f} d = length(toGoal);
      ${f} crest = 1.-smoothstep(.06,1.25,abs(d-wave));
      ${f} gold = .45/(1.+1.7*d*d) + step(.001,wave)*crest*.65;
      lit += ${v}(1.,.54,.075)*game*gold;
      if (orb.w > 0.) {
        ${color} delta = p - orb.xyz;
        ${f} halo = orb.w/(1.+3.2*dot(delta,delta));
        lit += ${v}(.14,1.,.73)*halo*(.42+ink*.6);
      }
    }
    return lit;
  }`;
}
