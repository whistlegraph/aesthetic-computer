// 🚀 Rocket Fight's numbers and rax's own answers, for the room:  node roblox/titles/rax/rox.mjs
//
//   rax/raxette.mjs       ROCKET_BUTTON (the stone in the southwest bank), ROCKET_SPEED, ROCKET_CLIP, ROCKET_SECONDS,
//                         AFTERGLOW, launchers, rocketCooldown, SABERS (a fighter's colour), Duel, duelState
//   rax/match.mjs         Match, run whole: pressStone, useItem, fireGun, stepRocket, explode, damage; ROCKET_SELF,
//                         ROCKET_KNOCK; and, read from its source, the blast's reach, its harm, the fuse, where the
//                         two stand at the count, and how many rockets fly at once
//   rax/world.mjs         HZ, CFG, SCHEME_LEAD, SCHEME_IDLE, SCHEME_CELEBRATION · rax/trampoline.mjs BOWL_TRAMPOLINE
//   rax/armory.mjs        houseRox: the Rox's own program, its slabs and capsules (read from the source it compiles)
//   rax/rox-model.mjs     the glass on it and its five cells (from its source); roxState, the cells lit
//   rax/rocket-show.mjs   the rocket's hull, fins and jet, its wake and its burst (from its source)
//   rax/rocket-fire.mjs   rocketPixel: the colours of the fire, the soot, the exhaust and the glare
//   rax/scheme-line.mjs   duelObjective: what the board says
//
// Written as src/shared/RoxBaked.luau, which shared/Rox.luau works from, and as tests/rox-cases.luau, rax's own
// answers (its blasts, its launcher's beat, whole fights and the board's words, all by rax's own Match), which
// tests/rox.luau holds shared/Rox.luau to. parity.mjs says when either file is behind rax.
import { readFileSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { Match, ROCKET_SELF, ROCKET_KNOCK } from '../../../rax/match.mjs';
import { ROCKET_BUTTON, ROCKET_SPEED, ROCKET_CLIP, ROCKET_SECONDS, AFTERGLOW, SABERS, launchers, rackApproach, duelState } from '../../../rax/raxette.mjs';
import { CFG, HZ, STAGE_HALF, STAGE, BARE_STAGE, SCHEME_LEAD, SCHEME_IDLE, SCHEME_CELEBRATION, roofBoxes } from '../../../rax/world.mjs';
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';
import { houseRox } from '../../../rax/armory.mjs';
import { roxState } from '../../../rax/rox-model.mjs';
import { rocketPixel, FIRE, SOOT, EXHAUST, GLARE } from '../../../rax/rocket-fire.mjs';
import { duelObjective } from '../../../rax/scheme-line.mjs';

if (!BARE_STAGE) throw new Error('rox.mjs: rax is not its open bowl here (RAX_FULL_STAGE, or a node test): run it plainly');
const n = v => String(Math.round(v * 1e6) / 1e6 || 0);
const list = values => `{ ${values.join(', ')} }`;
const hex = c => `0x${c.toString(16).padStart(6, '0')}`;
const source = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');
function read(text, pattern, what) {
  const found = pattern.exec(text);
  if (!found) throw new Error(`rox.mjs: ${what} is not where it was in rax`);
  return found.slice(1).map(Number);
}
const match = source('match.mjs'), model = source('rox-model.mjs'), show = source('rocket-show.mjs'), duelSource = source('raxette.mjs');

// 💥 The blast (match.mjs:4309 explode): how far it reaches and how it falls off, where on a body it is measured to,
// the least of its throw that is upward, what it takes, and when a body comes apart.
const [reach] = read(match, /if \(distance >= ([\d.]+) && p\.seat !== direct\) continue;/, 'a blast\'s reach');
const [falloff] = read(match, /const force = Math\.max\(0, 1 - distance \/ ([\d.]+)\);/, 'a blast\'s falloff');
const [chest] = read(match, /dy = p\.y - ([\d.]+) - r\.y,/, 'where a body is measured to');
const [lift] = read(match, /p\.vy \+= Math\.max\(([\d.]+), dir\.y\) \* force \* knock;/, 'a blast\'s lift');
const [direct, splash] = read(match, /const dmg = p\.seat === direct \? (\d+) : Math\.ceil\((\d+) \* force \* \(r\.rox && p\.seat === r\.owner \? ROCKET_SELF : 1\)\);/, 'a blast\'s harm');
const [apart] = read(match, /kind: distance < ([\d.]+) \|\| p\.seat === direct \? 'blast' : 'shot'/, 'a body coming apart');
const [cover] = read(match, /wallDistance\(r, dir, distance, this\.objects, this\.tick \/ HZ, this\.half\)\) < distance - ([\d.]+)/, 'a blast\'s cover');
const [airborne] = read(match, /const airborne = !p\.onGround && !p\.swimming && Math\.abs\(p\.vy\) > ([\d.]+);/, 'a body in the air');
// (match.mjs:4411 stepRocket the fuse; :1954 how many fly; :1541 where the two stand; :2014 how far the aim looks)
const [fuse] = read(match, /if \(distance < travel \|\| this\.tick - r\.born > ([\d.]+) \* HZ\) \{/, 'the fuse');
const [most] = read(match, /while \(this\.rockets\.length > (\d+)\) this\.rockets\.shift\(\);\n\s*this\.emit\('launch', \{ seat: p\.seat, at: h, rox: 1/, 'how many rockets fly');
const [standB, standA] = read(match, /const x=i \? ([\d.]+) : (-[\d.]+), z=0;/, 'where the two stand');
const [aim] = read(match, /bodyRay\(p,f,q,(\d+),this\.tick\) : Infinity,this\.firstSurface\(p,f,\d+\)\);/, 'how far the aim looks');
const [health] = read(duelSource, /for \(const id of this\.holders\) match\.seats\[id\]\.player\.health = (\d+);/, 'a fighter\'s health');
if (falloff !== reach || standB !== -standA) throw new Error('rox.mjs: a blast or the two places are not as they were in rax/match.mjs');

// 🔫 The Rox (armory.mjs:121 ROX, through houseRox's own geometry): its slabs and capsules, each in its ink.
const geometry = houseRox({ id: launchers[0], x: 0, z: 0 }).geometry;
const parts = [];
{
  let ink = 0xc0c0c0;
  for (const [, op, words] of geometry.source.matchAll(/\((ink|slab|capsule) ([^()]*)\)/g)) {
    const v = words.trim().split(/\s+/).map(Number);
    if (v.some(Number.isNaN)) throw new Error('rox.mjs: the Rox\'s program has a form this does not read');
    if (op === 'ink') ink = (v[0] << 16) | (v[1] << 8) | v[2];
    else parts.push({ op, v, ink });
  }
  // (Each is held to the box rax itself makes of it: a slab's corners, a capsule's ends with half its width round them.
  // The front sleeve's box is longer by its slide, armory.mjs:126 `move`: the sleeve is drawn here at rest.)
  const same = (a, b) => Math.abs(a - b) < 1e-6;
  if (parts.length !== geometry.boxes.length) throw new Error('rox.mjs: the Rox has parts this does not read');
  parts.forEach(({ op, v }, i) => {
    const b = geometry.boxes[i], pad = op === 'capsule' ? v[6] / 2 : 0;
    const low = [0, 1, 2].map(k => Math.min(v[k], v[k + 3]) - pad), high = [0, 1, 2].map(k => Math.max(v[k], v[k + 3]) + pad);
    if (!same(b.x, (low[0] + high[0]) / 2) || !same(b.y, (low[1] + high[1]) / 2) || !same(b.w, high[0] - low[0]) || !same(b.h, high[1] - low[1]) || b.d < high[2] - low[2] - 1e-6 || b.d > high[2] - low[2] + 0.0501)
      throw new Error(`rox.mjs: the Rox's part ${i + 1} is not the box rax makes of it`);
  });
}
const muzzle = geometry.boxes.reduce((best, b) => (b.z + b.d / 2 > best.z ? { y: b.y, z: b.z + b.d / 2 } : best), { y: 0, z: -Infinity }); // (world.mjs:1745 muzzleOf)
// (rox-model.mjs:8 its lights; :60 the glass's plane; :82-86 the bezel and the glass; :113 the pixels; :135 the cells)
const lights = /const mint=0x([0-9a-f]{6}), ice=0x[0-9a-f]{6}, coral=0x([0-9a-f]{6}), shell=0x[0-9a-f]{6}, dark=0x[0-9a-f]{6};/.exec(model);
const [nx, ny, base, back] = read(model, /const point=\(u,v,h\)=>\[([\d.]+)\*h-[\d.]+\*v,([\d.]+)\+[\d.]+\*h\+[\d.]+\*v,([\d.]+)-u\];/, 'the glass\'s plane').concat(0);
const bezel = /pad\(0,0,([\d.]+),([\d.]+),[\d.]+,([\d.]+),0x([0-9a-f]{6}),0x[0-9a-f]{6}\);/.exec(model);
const glass = /pad\(0,0,([\d.]+),([\d.]+),[\d.]+,([\d.]+),0x([0-9a-f]{6})\);\n\s*pad\(-/.exec(model);
const [pixelDepth] = read(model, /const pixel=\(x,y,w,h,ink,depth=([\d.]+)\)=>pad\(x\*\.001,y\*\.001,w\*\.001,h\*\.001,0,depth,ink\);/, 'a pixel of the glass');
const cells = /for \(let i=0;i<ROCKET_CLIP;i\+\+\) pixel\(\(i-2\)\*(\d+),(-?\d+),(\d+),(\d+),\n\s*i<cells \? cells===1 \? coral : mint : 0x([0-9a-f]{6})\);/.exec(model);
if (!lights || !bezel || !glass || !cells || nx !== 0.8 || base !== 0.03 || back !== 0) throw new Error('rox.mjs: the Rox\'s glass is not where it was in rax/rox-model.mjs');

// 🚀 The rocket (rocket-show.mjs:63 missile, :103 jet, :112 rocketWake, :125 rocketPlume, :228 drawRocketFight).
const showInks = /const mint=0x([0-9a-f]{6}), berry=0x([0-9a-f]{6});/.exec(show);
const shell = /const shell=\[0x([0-9a-f]{6}),/.exec(show);
if (!showInks || !shell) throw new Error('rox.mjs: the rocket\'s inks are not where they were in rax/rocket-show.mjs');
const inkOf = word => ({ mint: showInks[1], berry: showInks[2], shell: shell[1] })[word] ?? /^0x([0-9a-f]{6})$/.exec(word)?.[1];
const hull = [...show.matchAll(/tube\((-?[\d.]+),(-?[\d.]+),([\d.]+),([\d.]+),(\w+)(?:,[^)]*)?\);/g)].map(([, z0, z1, r0, r1, ink]) => {
  const color = inkOf(ink);
  if (!color) throw new Error(`rox.mjs: the rocket's hull has an ink this does not know: ${ink}`);
  return [Number(z0), Number(z1), Math.max(Number(r0), Number(r1)), color];
});
if (hull.length !== 9) throw new Error('rox.mjs: the rocket\'s hull is not the nine rings it was in rax/rocket-show.mjs');
const [noseWide, noseFrom, noseTo] = read(show, /tri\(rim\(i,([\d.]+),([\d.]+)\),rim\(i\+1,[\d.]+,[\d.]+\),\[0,0,([\d.]+)\],\[berry,berry,0x[0-9a-f]{6}\]\);/, 'the rocket\'s nose');
const [finRoot, finFront, finOut, finBack] = read(show, /const root=p\(([\d.]+),0,(-[\d.]+)\), end=p\(([\d.]+),0,(-[\d.]+)\), back=p\(/, 'the rocket\'s fins');
const jet = /const p=n=>\[([\d.]+)\*Math\.sin\(n\*tau\/12\),[\d.]+\*Math\.cos\(n\*tau\/12\),0\];\n\s*tri\(p\(i\),p\(i\+1\),\[0,0,-\(i%2 \? ([\d.]+) : ([\d.]+)\)\],\[0x([0-9a-f]{6}),0x([0-9a-f]{6}),0x([0-9a-f]{6})\]\);/.exec(show);
const [jetBack] = read(show, /draw\(jet,x-dir\.x\*([\d.]+),y-dir\.y\*[\d.]+,z-dir\.z\*[\d.]+,yaw,pitch,burn,0,false\);/, 'the jet\'s place');
const [spin] = read(show, /draw\(missile,x,y,z,yaw,pitch,1,still \? 0 : flight\*([\d.]+),false\);/, 'the rocket\'s spin');
const [wakeFrom, wakeLife] = read(show, /const end=ROCKET_SPEED\*flight, start=Math\.max\(([\d.]+),end-ROCKET_SPEED\*\(([\d.]+)-age\)\);/, 'the wake');
const [wakeSeen, wakeWide, wakeGrows] = read(show, /emit\(EXHAUST,t,\(cheap \? [\d.]+ : ([\d.]+)\)\*\(1-t\)\*\*2,[\s\S]*?at\.z-dir\.z\*back\+Math\.cos\(a\)\*spread,([\d.]+)\+([\d.]+)\*t,a\+\.5\*t\);/, 'the wake\'s puffs');
const [frontLife, frontFrom, frontGrows, frontRate] = read(show, /const t=age\/([\d.]+), r=([\d.]+)\+([\d.]+)\*\(1-Math\.exp\(-(\d+)\*age\)\);/, 'the burst\'s front');
const [burstScale] = read(show, /const \{at,age,rocket\}=e, seed=rocket\.id\*[\d.]+, scale=still \? [\d.]+ : ([\d.]+);/, 'the burst\'s size');
const [lobes] = read(show, /for \(let i=0;i<\(cheap \? (\d+) : \d+\);i\+\+\) \{\n\s*const a=seed\+2\.39996\*i, k=Math\.sin\(a\*3\.14\), b=Math\.cos\(a\*2\.06\);/, 'the burst\'s lobes');
const [glareLife, glareWide] = read(show, /if \(!still && age<([\d.]+)\) emit\(GLARE,t,[\d.]+\*\(1-age\/[\d.]+\)\*\*2,at\.x,at\.y\+[\d.]+,at\.z,([\d.]+),0\);/, 'the burst\'s glare');
if (!jet) throw new Error('rox.mjs: the jet is not where it was in rax/rocket-show.mjs');
// (rocket-fire.mjs:27 rocketPixel: a cloud's middle, by how much of its life is gone.)
const cloud = (kind, life) => {
  const out = rocketPixel(4 * kind + life * 95 / 24, 1, 0, 0, [0, 0, 0, 0]);
  return hex((Math.round(out[0] * 255) << 16) | (Math.round(out[1] * 255) << 8) | Math.round(out[2] * 255));
};

export const baked = () => `-- Made by rox.mjs from rax/raxette.mjs, match.mjs, world.mjs, trampoline.mjs, armory.mjs, rox-model.mjs, rocket-show.mjs
-- and rocket-fire.mjs. Do not edit. Run it again when rax moves a thing:  node roblox/titles/rax/rox.mjs
-- 🚀 Rocket Fight's numbers: rax's metres and seconds, rax's places (its z is Roblox's -z), the court's top at 0.
--   rocket   how fast it flies (m/s, straight: nothing pulls it down); the seconds before it bursts by itself; how
--            many fly at once
--   gun      its rockets; the seconds before the next, which is twice as long after the last of them, when it has
--            filled itself again
--   blast    how far it reaches (m), falling off evenly to nothing there; where on a body it is measured to, under
--            the eye; what it takes of a body it met (direct) and of one at its middle (splash); the part of that
--            its own shooter takes (self); the throw at its middle (knock, m/s) and the least of it that is upward
--            (lift); how near a body comes apart; the slack a wall is given (cover); and how fast up or down a
--            body must be going to have been hit in the air
--   duel     a fighter's health at the count; the seconds of the count, of the result, and of a launcher left
--            alone; where the two stand at the count (x, and z is 0), 15 m apart and facing; how far the aim looks
--   stone    the stone's bearing in the bank: who stands on which side of it takes which launcher
--   eye      a standing body's eye over its soles · mat: the cloth a rocket comes off, its middle, radius and height
--   inks     the two fighters (rose and ice)
--   rox      the launcher: each part { ink, x0, y0, z0, x1, y1, z1 } a slab by its corners, or with a width after
--            them a rod by its ends; the first is the grip · muzzle: the end the rocket leaves (y, z)
--   glass    the display on its upper facet: the way it faces (nx, ny), its middle's height and z; the bezel and
--            the glass { wide, tall, out, ink }; the five cells: their pitch along it, their row, their size,
--            how far out, and lit, the last one, and dark
--   missile  the rocket: its hull's rings { z0, z1, radius, ink }; its nose (radius, from, to); a fin (its root
--            and its tip out from the axis, its front and back along it); the jet behind it (radius, its two
--            lengths, how far back, its three inks); and its roll, radians a second
--   wake     the exhaust left behind: seconds it lasts, how thick it is seen, its radius and how it grows
--   burst    the fire: seconds of its front, the front's radius r0 + r1·(1 − e^(−rate·age)), all of it \`scale\`
--            times that; its lobes; the glare's seconds and reach; the seconds until all of it is gone
--   fire     the colours of a cloud's middle: the fire new, half burnt and dying; soot; exhaust new and old; glare
return {
	hz = ${HZ}, eye = ${n(CFG.eyeHeight)},
	rocket = { speed = ${n(ROCKET_SPEED)}, fuse = ${n(fuse)}, most = ${most} },
	gun = { clip = ${ROCKET_CLIP}, every = ${n(ROCKET_SECONDS)} },
	blast = { reach = ${n(reach)}, chest = ${n(chest)}, direct = ${direct}, splash = ${splash}, self = ${n(ROCKET_SELF)}, knock = ${n(ROCKET_KNOCK)}, lift = ${n(lift)}, apart = ${n(apart)}, cover = ${n(cover)}, air = ${n(airborne)} },
	duel = { health = ${health}, lead = ${n(SCHEME_LEAD / HZ)}, party = ${n(SCHEME_CELEBRATION / HZ)}, idle = ${n(SCHEME_IDLE / HZ)}, stand = ${n(standB)}, aim = ${aim} },
	stone = { bearing = ${n(ROCKET_BUTTON.bearing)} },
	mat = { x = ${n(BOWL_TRAMPOLINE.x)}, z = ${n(BOWL_TRAMPOLINE.z)}, y = ${n(BOWL_TRAMPOLINE.height)}, half = ${n(BOWL_TRAMPOLINE.half)} },
	inks = { ${hex(SABERS[0].color)}, ${hex(SABERS[1].color)} },
	rox = {
		${parts.map(p => `{ ${hex(p.ink)}, ${p.v.slice(0, p.op === 'capsule' ? 7 : 6).map(n).join(', ')} }`).join(',\n\t\t')},
	},
	muzzle = { y = ${n(muzzle.y)}, z = ${n(muzzle.z)} },
	glass = { nx = ${n(nx)}, ny = ${n(Math.sqrt(1 - nx * nx))}, y = ${n(ny)}, z = ${n(base)},
		bezel = { ${bezel.slice(1, 4).map(Number).map(n).join(', ')}, 0x${bezel[4]} }, pane = { ${glass.slice(1, 4).map(Number).map(n).join(', ')}, 0x${glass[4]} },
		cells = { pitch = ${n(cells[1] / 1000)}, row = ${n(cells[2] / 1000)}, wide = ${n(cells[3] / 1000)}, tall = ${n(cells[4] / 1000)}, out = ${n(pixelDepth)}, lit = 0x${lights[1]}, last = 0x${lights[2]}, dark = 0x${cells[5]} } },
	missile = {
		hull = { ${hull.map(([z0, z1, r, ink]) => `{ ${n(z0)}, ${n(z1)}, ${n(r)}, 0x${ink} }`).join(', ')} },
		nose = { ${n(noseWide)}, ${n(noseFrom)}, ${n(noseTo)} }, fin = { root = ${n(finRoot)}, tip = ${n(finOut)}, front = ${n(finFront)}, back = ${n(finBack)} },
		jet = { r = ${n(jet[1])}, long = ${n(jet[2])}, short = ${n(jet[3])}, back = ${n(jetBack)}, inks = { 0x${jet[4]}, 0x${jet[5]}, 0x${jet[6]} } }, spin = ${n(spin)}, mint = 0x${showInks[1]}, berry = 0x${showInks[2]},
	},
	wake = { life = ${n(wakeLife)}, from = ${n(wakeFrom)}, seen = ${n(wakeSeen)}, wide = ${n(wakeWide)}, grows = ${n(wakeGrows)} },
	burst = { front = ${n(frontLife)}, r0 = ${n(frontFrom)}, r1 = ${n(frontGrows)}, rate = ${n(frontRate)}, scale = ${n(burstScale)}, lobes = ${lobes}, glare = ${n(glareLife)}, glareWide = ${n(glareWide)}, after = ${n(AFTERGLOW)} },
	fire = { new = ${cloud(FIRE, 0.05)}, half = ${cloud(FIRE, 0.45)}, dying = ${cloud(FIRE, 0.85)}, soot = ${cloud(SOOT, 0.5)}, exhaust = ${cloud(EXHAUST, 0.05)}, smoke = ${cloud(EXHAUST, 0.6)}, glare = ${cloud(GLARE, 0)} },
}
`;

// rax's own answers, by rax's own Match on its own court (as rax/test/rocket-fight.test.mjs sets one up).
const f = v => Number.isFinite(v) ? String(Math.round(v * 1e9) / 1e9 || 0) : 'false';
function court(count = 3) {
  const m = new Match();
  m.half = STAGE_HALF;
  m.now = () => Date.UTC(2026, 11, 13);
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  for (let i = 0; i < count; i++) Object.assign(m.seats[m.join()].player, {
    ...rackApproach(i, 'rocket'), y: CFG.eyeHeight, onGround: true, skyEntry: false, vx: 0, vy: 0, vz: 0, health: 54 });
  return m;
}
const take = (m, id) => m.pressStone('rocket', id, m.bowlTurn);
const press = (m, id = 0, extra = {}) => m.useItem(m.seats[id], { use: true, ...extra });
function fight() {
  const m = court();
  if (!take(m, 0) || !take(m, 1)) throw new Error('rox.mjs: rax did not start a fight');
  for (let i = 0; i < SCHEME_LEAD; i++) m.step();
  return m;
}

// 💥 Blasts. A fight (or one body alone), the two as they stand, a burst at a place, and what rax does:
// { alone, burst x y z, the body met (0 none, 1 the shooter, 2 the rival), the shooter { x, eye, z, health, in the air },
//   the rival the same, then after: the shooter's health and the throw it got (x, y, z), the rival's the same, who won
//   (0 nobody, 1 the shooter, 2 the rival), and the hits as rax reports them { who, harm, direct, air, ko … } }
function blasts() {
  const rows = [], eye = CFG.eyeHeight;
  const one = (alone, at, direct, a, b) => {
    const m = alone ? court(1) : fight();
    if (alone && !take(m, 0)) throw new Error('rox.mjs: rax did not lend a launcher');
    press(m);
    const shot = m.rockets.pop();
    if (!shot) throw new Error('rox.mjs: rax did not fire');
    const p = m.seats[0].player, q = alone ? null : m.seats[1].player;
    const put = (body, s) => Object.assign(body, { x: s[0], y: s[1], z: s[2], health: s[3], vx: 0, vy: s[4] ? 4 : 0, vz: 0, onGround: !s[4] });
    put(p, a); if (q) put(q, b);
    const before = [p, q].map(body => body && { vx: body.vx, vy: body.vy, vz: body.vz });
    m.events.length = 0;
    m.explode({ ...shot, x: at[0], y: at[1], z: at[2] }, direct === 1 ? 0 : direct === 2 ? 1 : -1);
    const after = (body, i) => body ? [body.health, body.vx - before[i].vx, body.vy - before[i].vy, body.vz - before[i].vz].map(f) : [0, 0, 0, 0];
    const hits = m.events.find(e => e.type === 'blast')?.rocket?.hits ?? [];
    const winner = m.duel.result ? m.duel.result.winner + 1 : 0;
    rows.push(`{ ${alone}, ${at.map(f).join(', ')}, ${direct}, { ${a.map((v, i) => i === 4 ? String(!!v) : f(v)).join(', ')} }, { ${(b || [0, 0, 0, 0, 0]).map((v, i) => i === 4 ? String(!!v) : f(v)).join(', ')} }, `
      + `${after(p, 0).join(', ')}, ${after(q, 1).join(', ')}, ${winner}, { ${hits.flatMap(h => [h.seat + 1, h.dmg, !!h.direct, !!h.air, !!h.ko]).join(', ')} } }`);
  };
  const A = [-7.5, eye, 0, 100, 0], B = [7.5, eye, 0, 100, 0];
  // (The two far apart: a burst at every distance from the shooter, at its feet, beside it and over it.)
  for (const far of [0, 0.4, 1, 1.5, 2, 2.19, 2.21, 3, 3.5, 3.99, 4.01, 6])
    for (const [ux, uy, uz] of [[1, 0, 0], [0, 0, 1], [0.6, 0.8, 0], [0, 1, 0]])
      one(false, [A[0] + ux * far, eye - 0.7 + uy * far, uz * far], 0, A, B);
  // (And from the rival; the two near each other; hurt already; in the air; met directly; and one alone.)
  for (const far of [0, 1, 2, 3, 3.9]) one(false, [B[0] - far, eye - 0.7, 0], 0, A, B);
  for (const [gap, at] of [[0.4, 0], [2, 1], [4, 2], [3, 1.5], [5, 2.5], [7, 3.9]])
    for (const [ha, hb] of [[100, 100], [1, 1], [30, 100], [100, 30], [41, 40], [20, 80]])
      one(false, [A[0] + at, eye - 0.7, 0], 0, [A[0], eye, 0, ha, 0], [A[0] + gap, eye, 0, hb, 0]);
  for (const direct of [1, 2]) for (const air of [0, 1]) for (const hp of [100, 37])
    one(false, [direct === 1 ? A[0] : -4, eye, 0], direct, [A[0], eye, 0, hp, air], [-4, eye, 0, hp, air]);
  one(false, [A[0] + 1, eye + 2, 1], 0, [A[0], eye + 3, 0, 100, 1], [A[0] + 2, eye + 2, 2, 100, 1]);
  for (const far of [0, 0.5, 1.3, 2, 3.2, 3.99, 4.5]) for (const hp of [100, 54, 12, 1])
    one(true, [A[0] + far * 0.6, eye - 0.7 + far * 0.8, 0], 0, [A[0], eye, 0, hp, 0]);
  one(true, [A[0], eye, 0], 1, [A[0], eye, 0, 100, 1]);
  return rows;
}

// ⏱️ The launcher's beat: a fight or one alone, ticks at which the trigger is pulled (from the first it could be),
// and after each pull whether a rocket left, the rockets in it, and the ticks until the next may (fireGun, rocketCooldown).
function beats() {
  const rows = [], cadence = Math.round(HZ * ROCKET_SECONDS);
  for (const alone of [false, true]) for (const pulls of [
    Array.from({ length: 14 }, (_, i) => i * cadence), Array.from({ length: 30 }, (_, i) => i * 20), [0, 1, 47, 48, 49, 96, 97, 300, 301, 349, 350, 400, 448, 449, 495, 496, 497, 544, 591, 592, 593],
  ]) {
    const m = alone ? court(1) : fight();
    if (alone && !take(m, 0)) throw new Error('rox.mjs: rax did not lend a launcher');
    const start = m.tick, gun = m.held(0), seen = [];
    for (const at of pulls) {
      m.tick = start + at;
      const flying = m.rockets.length;
      m.rockets.length = 0; // (none is left to fly: only the launcher is asked)
      press(m);
      seen.push(at, m.rockets.length > 0, gun.ammo, Math.max(0, (gun.ready ?? 0) - m.tick));
      void flying;
    }
    rows.push(`{ ${alone}, ${list(seen)} }`);
  }
  return rows;
}

// 🎮 Whole fights, as a script of what is done and what rax says after each thing:
//   { "take", who, x, z }   a body at a place presses the stone      { "step", ticks }   the room's clock goes on
//   { "pull", who }   its trigger       { "drop", who }   X       { "die", who }   it is ended by something else
//   { "hit", who }   its rocket meets its rival        { "leave", who }   it is gone from the room
//   { "miss" }   the rockets in the air meet nothing
// and after each: { the phase (0 nothing, 1 solo, 2 countdown, 3 fight, 4 won), the count, the launcher each body has
// (0 none, 1, 2), the winner, the rockets in each launcher, whether a rocket left, whether the court is taken }
const PHASES = [null, 'solo', 'countdown', 'fight', 'won'];
function fights() {
  const play = (name, people, script) => {
    const m = court(people), frames = [];
    for (const [what, who, a, b] of script) {
      let fired = false;
      if (what === 'take') { Object.assign(m.seats[who].player, { x: a, z: b }); take(m, who); }
      else if (what === 'step') for (let i = 0; i < who; i++) m.step();
      else if (what === 'pull') { const had = m.rockets.length; press(m, who); fired = m.rockets.length > had; }
      else if (what === 'drop') press(m, who, { drop: true });
      else if (what === 'die') m.damage(who, 100, -1);
      else if (what === 'hit') { const q = m.seats[1 - who].player; m.explode({ ...m.rockets.find(r => r.owner === who), x: q.x, y: q.y, z: q.z }, 1 - who); }
      else if (what === 'leave') m.leave(who);
      else if (what === 'miss') m.rockets.length = 0; // (what is in the air goes wide: the script is of the launchers, not of an aim)
      // (One fallen is stood up again where it fell, as a body back from the shop is: the script goes on with it.)
      if (what === 'die' || what === 'hit') { m.duel.step(m); for (const s of m.seats) if (s && !s.player.alive) Object.assign(s.player, { alive: true, health: 100 }); }
      const { duel, tick, players } = m.snapshot();
      const state = duel ? duelState(m.duel, tick, players, 0) : null;
      frames.push(`{ { ${[what, who, a, b].filter(v => v !== undefined).map(v => typeof v === 'string' ? JSON.stringify(v) : f(v)).join(', ')} }, ${state ? PHASES.indexOf(state.phase) : 0}, ${state?.count ?? 0}, `
        + `${list(Array.from({ length: people }, (_, i) => m.duel.holders.indexOf(i) + 1))}, ${m.duel.result ? m.duel.result.winner + 1 : 0}, `
        + `${list(launchers.map(id => m.items.get(id)?.ammo ?? 0))}, ${fired}, ${m.bowlScheme === 'rocket'} }`);
    }
    return `{ name = ${JSON.stringify(name)}, people = ${people},\n\t\t\tframes = {\n\t\t\t\t${frames.join(',\n\t\t\t\t')},\n\t\t\t} }`;
  };
  const at = seat => { const p = rackApproach(seat, 'rocket'); return [p.x, p.z]; };
  const lead = SCHEME_LEAD, party = SCHEME_CELEBRATION, idle = SCHEME_IDLE;
  return [
    play('one alone fires, and gives the launcher back', 2, [['take', 0, ...at(0)], ['take', 0, ...at(0)], ['pull', 0], ['step', 10], ['pull', 0], ['step', 48], ['pull', 0], ['drop', 0], ['pull', 0], ['take', 1, ...at(1)], ['drop', 1]]),
    play('one alone ends itself: nobody has won', 2, [['take', 0, ...at(0)], ['pull', 0], ['die', 0], ['step', 1], ['take', 1, ...at(0)], ['step', 5]]),
    play('one alone leaves it for a minute', 1, [['take', 0, ...at(0)], ['step', idle - 1], ['pull', 0], ['step', idle - 1], ['step', 1], ['step', 1]]),
    play('the second launcher starts the count', 3, [['take', 1, ...at(1)], ['pull', 1], ['take', 0, ...at(0)], ['take', 2, ...at(0)], ['pull', 0], ['step', 1], ['step', 59], ['step', 60], ['step', 59], ['pull', 1], ['step', 1], ['pull', 1], ['pull', 0], ['drop', 0], ['drop', 1],
      ['miss'], ['step', 48], ['pull', 0], ['hit', 0], ['step', 1], ['pull', 0], ['take', 2, ...at(1)], ['step', party - 2], ['step', 1], ['step', 1]]),
    play('both on one side of the stone', 2, [['take', 0, ...at(1)], ['take', 1, ...at(1)], ['step', lead], ['pull', 0], ['hit', 0], ['step', 1], ['step', party]]),
    play('a fighter ended by something else loses', 2, [['take', 0, ...at(0)], ['take', 1, ...at(1)], ['step', 30], ['die', 1], ['step', 1], ['step', party], ['take', 1, ...at(1)], ['take', 0, ...at(0)], ['step', lead + 5], ['die', 0], ['step', party - 1], ['take', 0, ...at(0)]]),
    play('a fighter who leaves ends it with no winner', 2, [['take', 0, ...at(0)], ['take', 1, ...at(1)], ['step', lead], ['pull', 0], ['leave', 1], ['step', 2], ['take', 0, ...at(0)]]),
    play('a fight left alone for a minute', 2, [['take', 0, ...at(0)], ['take', 1, ...at(1)], ['step', lead], ['pull', 1], ['miss'], ['step', idle - 1], ['step', 1], ['step', 1]]),
  ];
}

// 🔋 The cells lit on a launcher's glass (rox-model.mjs:90 roxState): the rockets in it, the ticks since its last, → the cells.
function glasses() {
  const rows = [];
  for (let ammo = 1; ammo <= ROCKET_CLIP; ammo++) for (const age of [null, 0, 1, 10, 19, 20, 38, 39, 47, 48, 57, 58, 76, 77, 95, 96, 200])
    rows.push(`{ ${ammo}, ${age ?? -1}, ${roxState({ id: launchers[0], ammo, shotAt: age == null ? undefined : 0 }, age ?? 0, true).cells} }`);
  return rows;
}

// 🪧 The board (scheme-line.mjs:109 duelObjective), for the first fighter (1), the second (2) and a body beside the stone (3):
// { the holders (0 none), ticks since the count began (-1: none), the result's winner and loser, the two's health,
//   who reads it, the control's name, → whether it is shown, its progress, its count, its line }
function boards() {
  const rows = [], players = [{ health: 100 }, { health: 37 }, { ...rackApproach(0, 'rocket'), y: CFG.eyeHeight, alive: true, health: 80 }];
  const members = [0, 1, 2].map(seat => ({ seat, handle: 'abc'[seat] }));
  for (const [holders, since, winner, loser] of [[[0, null], -1], [[null, 1], -1], [[0, 1], 0], [[0, 1], 59], [[0, 1], 60], [[0, 1], 179], [[0, 1], 180], [[0, 1], 359], [[0, 1], 360], [[0, 1], 540], [[0, 1], 725], [[1, 0], 400],
    [[null, null], -1, 0, 1], [[null, null], -1, 1, 0]])
    for (const seat of [0, 1, 2]) for (const use of ['RT', 'F']) {
      const tick = 1000, duel = { kind: 'rocket', holders, startedAt: since < 0 ? null : tick - since, ...(winner != null && { result: { winner, loser, endedAt: tick } }) };
      const card = duelObjective(duel, members, seat, players, tick, use);
      rows.push(`{ ${list(holders.map(h => h == null ? 0 : h + 1))}, ${since}, ${winner == null ? 0 : winner + 1}, ${loser == null ? 0 : loser + 1}, ${seat + 1}, ${JSON.stringify(use)}, ${!!card}, ${JSON.stringify(card?.progress ?? '')}, ${card?.count ?? 0}, ${JSON.stringify(card?.action ?? '')} }`);
    }
  return rows;
}

// 🧍 Where the two stand at the count (match.mjs:1541), and a rocket let go: where it is every 30 ticks, and the tick it bursts by itself.
function stands() {
  const m = court();
  take(m, 1); take(m, 0);
  return m.duel.holders.map(id => m.seats[id].player).flatMap(p => [f(p.x), f(p.z), f(p.yaw)]);
}
function fuses() {
  const m = court(1), p = m.seats[0].player;
  take(m, 0);
  Object.assign(p, { x: 0, z: 0, y: 6, pitch: 89, yaw: 0, onGround: false });
  press(m);
  const r = m.rockets[0], start = [r.x, r.y, r.z, r.dir.x, r.dir.y, r.dir.z], seen = [];
  let burst = 0;
  for (let i = 1; i <= 400 && !burst; i++) {
    Object.assign(p, { x: 0, z: 0, y: 6, vx: 0, vy: 0, vz: 0, health: 100 }); // (held where it is, out of its own rocket's way)
    m.step();
    if (m.events.some(e => e.type === 'blast')) burst = i;
    else if (i % 30 === 0 && m.rockets[0]) seen.push(f(r.x), f(r.y), f(r.z));
  }
  return `{ ${start.map(f).join(', ')}, ${burst}, ${list(seen)} }`;
}

export const cases = () => `-- Made by rox.mjs: rax's own answers, by its own Match on its own court (match.mjs pressStone, useItem, fireGun, stepRocket,
-- explode, damage; raxette.mjs Duel, duelState; rox-model.mjs roxState; scheme-line.mjs duelObjective). Do not edit.
return {
	-- alone, the burst (x, y, z), the body met (0 none, 1 the shooter, 2 the rival), the shooter and the rival { x, eye, z, health, in the air },
	-- then the shooter's health and throw (x, y, z), the rival's, the winner (0 none, 1 the shooter, 2 the rival), and rax's hits { who, harm, direct, air, ko … }
	blasts = {
		${blasts().join(',\n\t\t')},
	},
	-- alone, and for each pull: the tick, whether a rocket left, the rockets in the launcher after, the ticks until the next
	beats = {
		${beats().join(',\n\t\t')},
	},
	-- whole fights: what is done, and after it the phase (0 nothing, 1 solo, 2 countdown, 3 fight, 4 won), the count, each body's launcher,
	-- the winner, the rockets in each launcher, whether a rocket left, whether the court is taken
	fights = {
		${fights().join(',\n\t\t')},
	},
	-- the rockets in a launcher, the ticks since its last (-1: none yet), the cells lit
	glass = {
		${glasses().join(',\n\t\t')},
	},
	-- the holders, ticks since the count began, the winner, the loser, who reads, the control, whether shown, progress, count, line
	boards = {
		${boards().join(',\n\t\t')},
	},
	-- the two at the count: x, z, yaw (rax's degrees) each
	stands = ${list(stands())},
	-- a rocket let go (x, y, z, its way), the tick it bursts by itself, and where it is every 30 ticks
	fuse = ${fuses()},
}
`;

export const FILES = { 'src/shared/RoxBaked.luau': baked, 'tests/rox-cases.luau': cases };
if (process.argv[1] === fileURLToPath(import.meta.url)) {
  for (const [file, make] of Object.entries(FILES)) writeFileSync(new URL('./' + file, import.meta.url), make());
  console.log(JSON.stringify({ speed: ROCKET_SPEED, clip: ROCKET_CLIP, reach, parts: parts.length, hull: hull.length }));
}
