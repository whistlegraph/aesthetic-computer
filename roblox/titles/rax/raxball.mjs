// ⚽ Raxball's numbers and rax's own answers, for the room:  node roblox/titles/rax/raxball.mjs
//
//   rax/ball.mjs          BALL, KICK_REACH, FLIGHT_TICKS, bowlStep, bowlAt, kickBall; and, read from its source,
//                         the fall, the bounce, the roll, the kick and the loft it keeps to itself
//   rax/bowl-soccer.mjs   SERVE (the stone in the west bank: the hatch the ball comes out of and the goal it is
//                         kicked back into), insideSocket, atServe, createBowlSoccer; from its source, how deep
//                         the ball is parked, how fast it comes out and is thrown, and the seconds of each phase
//   rax/world.mjs         SCHEME_LEAD, SCHEME_IDLE, SCHEME_CELEBRATION, insideRaxball
//   rax/skate-bowl.mjs    bowlDome: the glass that closes the bowl while a ball is out
//   rax/bowl-ship.mjs     boardWaterline: the pool the ball floats on
//   rax/soccer-panels.mjs the ball's four inks (from its source)
//   rax/sfx.mjs           a hard kick's speed (from its source)
//
// Written as src/shared/RaxballBaked.luau, which shared/Raxball.luau works from, and as tests/raxball-cases.luau,
// rax's own answers (its ball flown, kicked and floated, and whole serves played by rax's own createBowlSoccer),
// which tests/raxball.luau holds shared/Raxball.luau to. parity.mjs says when either file is behind rax.
import { readFileSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { BALL, KICK_REACH, FLIGHT_TICKS, bowlStep, bowlAt, kickBall } from '../../../rax/ball.mjs';
import { SERVE, insideSocket, atServe, createBowlSoccer } from '../../../rax/bowl-soccer.mjs';
import { CFG, HZ, STAGE_HALF, BARE_STAGE, SCHEME_LEAD, SCHEME_IDLE, SCHEME_CELEBRATION, insideRaxball } from '../../../rax/world.mjs';
import { bowlDome, bowlHeight } from '../../../rax/skate-bowl.mjs';
import { boardWaterline, tide } from '../../../rax/bowl-ship.mjs';
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';

if (!BARE_STAGE) throw new Error('raxball.mjs: rax is not its open bowl here (RAX_FULL_STAGE, or a node test): run it plainly');
const n = v => String(Math.round(v * 1e6) / 1e6 || 0);
const list = values => `{ ${values.join(', ')} }`;
const hex = c => `0x${c.toString(16).padStart(6, '0')}`;
const source = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');
function read(text, pattern, what) {
  const found = pattern.exec(text);
  if (!found) throw new Error(`raxball.mjs: ${what} is not where it was in rax`);
  return found.slice(1).map(Number);
}
const ball = source('ball.mjs'), soccer = source('bowl-soccer.mjs'), panels = source('soccer-panels.mjs'), sfx = source('sfx.mjs'), world = source('world.mjs');

// (ball.mjs:63 the fall, the bounce, the roll, the kick, the loft; :92, :117 a bounce needs 1.5 m/s; :111 the water's
// drag; :121 the speed it stops at; :170 where a foot reaches up to; :182 the most a kick lofts; :131 how far ahead it is shown)
const [G, BOUNCE, ROLL, KICK, LOFT] = read(ball, /const G = ([\d.]+), BOUNCE = ([\d.]+), ROLL = ([\d.]+), KICK = ([\d.]+), LOFT = ([\d.]+);/, 'the ball\'s laws');
const [hard] = read(ball, /approach > ([\d.]+) \? BOUNCE : 0, 1 - ROLL\*DT\);\n      b\.vx = v\.x; b\.vy = v\.y; b\.vz = v\.z;\n    \}\n  \}\n  if \(b\.y === BALL\.r/, 'a bounce\'s least speed');
const [drag] = read(ball, /b\.vx \*= ([\d.]+); b\.vz \*= [\d.]+;\n  \} else \{/, 'the water\'s drag');
const [rest] = read(ball, /if \(b\.y === BALL\.r && Math\.hypot\(b\.vx, b\.vz\) < ([\d.]+)\) b\.vx = b\.vz = 0;/, 'the speed it stops at');
const [float] = read(ball, /const floatAt = \(b, age\) => boardWaterline\(age, b\.x, b\.z\) \+ BALL\.r \* ([\d.]+);/, 'how high it floats');
const [shin] = read(ball, /if \(ball\.y - BALL\.r > feet \+ ([\d.]+) \|\| ball\.y \+ BALL\.r < feet\) return;/, 'a foot\'s reach up');
const [loftMost] = read(ball, /ball\.vy = Math\.max\(ball\.vy, Math\.min\(([\d.]+), closing \* LOFT\)\);/, 'a kick\'s loft');
const [ahead] = read(ball, /export const bowlHorizon = b => b\.clear === true \? COAST : ([\d.]+);/, 'how far ahead it is shown');
// (bowl-soccer.mjs:38 depth; :208-213 the pop; :192, :232, :240, :243 the lid, the drop, the close, a serve nobody won;
// :226 how far out clears the stone; :228 the mouth; :36 atServe)
const [depth] = read(soccer, /const depth = (-?[\d.]+);/, 'the hatch\'s depth');
const [out] = read(soccer, /const d = depth \+ ([\d.]+) \* age \* DT;/, 'the ball\'s way out');
const [throwUp, throwOut] = read(soccer, /Object\.assign\(ball, \{ vy: ([\d.]+), vx: ([\d.]+), vz: 0 \}\);/, 'the throw');
const [lid] = read(soccer, /opening = ease\(Math\.min\(1,age \/ ticks\(([\d.]+)\)\)\);/, 'the lid');
const [clear] = read(soccer, /if \(distance > ([\d.]+)\) cleared = true;/, 'how far out clears the stone');
const [mouth] = read(soccer, /cleared && distance <= BALL\.r\+([\d.]+) && distance >= -BALL\.r/, 'the goal\'s mouth');
const [drop] = read(soccer, /const t = age \/ ticks\(([\d.]+)\);/, 'the drop');
const [close] = read(soccer, /opening = 1 - ease\(age \/ ticks\(([\d.]+)\)\);/, 'the close');
const [nobody] = read(soccer, /age >= \(winner === null \? ticks\(([\d.]+)\) : SCHEME_CELEBRATION\)/, 'a serve nobody won');
const [serveReach, serveNear] = read(soccer, /Math\.hypot\(p\.x-x,p\.z-z\)<([\d.]+) &&\n\s*Math\.abs\(p\.y-CFG\.eyeHeight-bowlHeight\(p\.x,p\.z,STAGE_HALF\)\)<([\d.]+);/, 'the serve\'s reach');
const [slack] = read(world, /return p\.y-eye >= ground-([\d.]+) && r < cap\.rim &&/, 'the court\'s floor');
// (soccer-panels.mjs:9 the ball's inks, :54-56 their order round it; sfx.mjs:3113 a kick at full strength)
const inks = /const plum = 0x([0-9a-f]{6}), citrus = 0x([0-9a-f]{6}), mint = 0x([0-9a-f]{6}), flame = 0x([0-9a-f]{6});/.exec(panels);
if (!inks) throw new Error('raxball.mjs: the ball\'s inks are not where they were in rax/soccer-panels.mjs');
const [strong] = read(sfx, /const hit = Math\.min\(1, Math\.hypot\(vx, vy, vz\) \/ ([\d.]+)\);/, 'a hard kick');
const DOME = bowlDome(STAGE_HALF);

export const baked = () => `-- Made by raxball.mjs from rax/ball.mjs, bowl-soccer.mjs, world.mjs, skate-bowl.mjs, soccer-panels.mjs and sfx.mjs.
-- Do not edit. Run it again when rax moves a thing:  node roblox/titles/rax/raxball.mjs
-- ⚽ Raxball's numbers: rax's metres and seconds, rax's places (its z is Roblox's -z), the court's top at 0.
--   ball     its radius; the fall (m/s²); what a bounce keeps, and the least speed into a face that bounces;
--            the roll's drag a second; the speed it stops at; the water's drag a tick, and how much of its
--            radius floats over the water's face
--   kick     a body meets it within \`reach\` of its middle, from the feet up to \`shin\` over them; it leaves with
--            the closing speed times \`push\`, and \`loft\` of that upward, \`most\` at the most; \`strong\` is the
--            speed of a kick at full voice
--   stone    the stone in the west bank, hatch and goal: its middle (brought forward of the bank), the cosine
--            and sine of its face's lean, and its outline on that face, { downhill, along … }
--   serve    who may press: within \`reach\` over the ground, feet within \`near\` of the marble, inside the court
--            (\`slack\` under the floor is still in, and the mat's pit counts as floor)
--   hatch    how deep the ball is parked behind the face; how fast it comes out; the throw, out and up, when it
--            is clear; how far out it must go before a return can score, and the mouth's slack
--   times    seconds: the count before the ball, the lid opening, the ball dropping home, the lid closing, the
--            celebration, the wait after a serve nobody won, a serve left alone, and a court with nobody playing
--   dome     the glass: the sphere's middle over the court, its radius, and where it stands on the marble
--   mat      the trampoline's radius and the pit under it · half: the roof's radius
--   ahead    seconds a screen flies the ball on from the room's last word · every: the ticks between words
--   inks     the ball: plum, citrus, mint, flame
return {
	hz = ${HZ}, half = ${n(STAGE_HALF)}, eye = ${n(CFG.eyeHeight)},
	ball = { r = ${n(BALL.r)}, g = ${n(G)}, bounce = ${n(BOUNCE)}, hard = ${n(hard)}, roll = ${n(ROLL)}, rest = ${n(rest)}, drag = ${n(drag)}, float = ${n(float)} },
	kick = { reach = ${n(KICK_REACH)}, shin = ${n(shin)}, push = ${n(KICK)}, loft = ${n(LOFT)}, most = ${n(loftMost)}, strong = ${n(strong)} },
	stone = { x = ${SERVE.x}, y = ${SERVE.y}, z = ${n(SERVE.z)}, c = ${SERVE.c}, s = ${SERVE.s},
		corners = ${list(SERVE.corners.flatMap(([a, b]) => [String(a), String(b)]))} },
	serve = { reach = ${n(serveReach)}, near = ${n(serveNear)}, slack = ${n(slack)} },
	hatch = { depth = ${n(depth)}, out = ${n(out)}, throwOut = ${n(throwOut)}, throwUp = ${n(throwUp)}, clear = ${n(clear)}, mouth = ${n(mouth)} },
	times = { lead = ${n(SCHEME_LEAD / HZ)}, lid = ${n(lid)}, drop = ${n(drop)}, close = ${n(close)}, party = ${n(SCHEME_CELEBRATION / HZ)}, nobody = ${n(nobody)}, idle = ${n(SCHEME_IDLE / HZ)}, empty = ${n(SCHEME_LEAD / HZ)} },
	dome = { y = ${DOME.y}, radius = ${DOME.radius}, lip = ${n(DOME.lip)}, rim = ${n(DOME.rim)} },
	mat = { half = ${n(BOWL_TRAMPOLINE.half)}, pit = ${n(BOWL_TRAMPOLINE.pit)} },
	ahead = ${n(ahead)}, every = ${FLIGHT_TICKS},
	inks = { plum = 0x${inks[1]}, citrus = 0x${inks[2]}, mint = 0x${inks[3]}, flame = 0x${inks[4]} },
}
`;

// rax's own answers.
const f = v => Number.isFinite(v) ? String(Math.round(v * 1e9) / 1e9 || 0) : 'false';
const START = 1797120000; // (the sea's first second: bowl-ship.mjs:14; places.mjs reads it and parity holds it)
if (tide(START + 20).age !== 20 || tide(START + 20).cycle !== 0) throw new Error('raxball.mjs: the sea clock is not where it was in rax');

// 🌊 The water a ball floats on, by the seconds of a wave and the place (ball.mjs:68 floatAt over bowl-ship.mjs boardWaterline).
function waters() {
  const rows = [];
  for (const age of [0, 8.9, 9.5, 10.4, 11, 12, 20, 41.9, 43, 45.5, 47, 50, 53, 56, 57.5, 58, 120])
    for (const [x, z] of [[0, 0], [1.2, -0.7], [3.7, 0], [-3.9, 1], [6, 6], [-10.2, 0.3], [0, 11.4], [-12.4, 0.2], [9.3, -9.3], [0, 13.5], [13.9, 0]])
      rows.push(`{ ${age}, ${x}, ${z}, ${f(boardWaterline(age, x, z) + BALL.r * float)} }`);
  return rows;
}
// 🥅 The mouth: a place on the stone's face, a margin, and whether it is inside the outline (bowl-soccer.mjs:29).
function mouths() {
  const rows = [];
  for (let i = 0; i < 90; i++) {
    const u = Math.sin(i * 2.399963) * (0.1 + i % 9 * 0.14), v = Math.cos(i * 2.399963) * (0.1 + i % 7 * 0.17), margin = [0, BALL.r, 0.1][i % 3];
    rows.push(`{ ${n(u)}, ${n(v)}, ${n(margin)}, ${insideSocket(Number(n(u)), Number(n(v)), Number(n(margin)))} }`);
  }
  return rows;
}
// 🦶 A kick: the ball, a body, and what the ball is after (ball.mjs:166 kickBall).
function kicks() {
  const rows = [];
  for (let i = 0; i < 80; i++) {
    const a = i * 2.399963, far = [0, 0.2, 0.5, 0.73, 0.75, 1][i % 6], pace = [0, 3, 10, 14][i % 4], to = a + [0, 0.4, Math.PI, 1.8][(i >> 2) % 4];
    const b = { x: 2 + Math.sin(a) * far, y: BALL.r + [0, 0, 0.5, 1.1, 1.7][i % 5], z: -3 + Math.cos(a) * far, vx: [0, 2, -6][i % 3], vy: [0, 1, -3, 7][i % 4], vz: [0, -1.5][i % 2] };
    const p = { x: 2, y: CFG.eyeHeight + [0, 0, 0.4, -0.5][(i >> 1) % 4], z: -3, vx: Math.sin(to) * pace, vz: Math.cos(to) * pace };
    const before = [b.x, b.y, b.z, b.vx, b.vy, b.vz].map(f);
    const kicked = kickBall(b, p) === true;
    rows.push(`{ ${before.join(', ')}, ${f(p.x)}, ${f(p.y - CFG.eyeHeight)}, ${f(p.z)}, ${f(p.vx)}, ${f(p.vz)}, ${kicked}, ${[b.x, b.y, b.z, b.vx, b.vy, b.vz].map(f).join(', ')} }`);
  }
  return rows;
}
// 🏐 A flight: a ball let go, the seconds of the wave it starts in, and where it is every tenth tick of 360
// (ball.mjs:126 bowlStep: the marble, the coping, the glass and the water).
function flights() {
  const rows = [];
  for (const [age, ...start] of [
    [100, 0, 3, 0, 0, 0, 0], [100, -11.9, 1.4, 0, 8, 4, 0], [100, 2, 0.34, -3, 9, 0, 7], [100, 0, 1, 0, 3, 30, -2], [100, 5, 2, 5, 14, 9, 14],
    [100, -4, 0.34, 6, -20, 2, 1], [100, 9, 0.34, 0, 6, 0, 0], [100, 0, 12, 4, 12, 10, 0], [100, 13.2, 4.6, 0, 3, 1, 2], [100, 1, 0.34, 1, 0.1, 0, 0.05],
    [7, 3, 0.34, 2, 1, 0, -1], [11, -5, 0.34, 1, 4, 3, 0], [20, 6, 5, -2, -3, 0, 5], [40, 0, 0.34, 0, 0, 0, 0], [44, 8, 2.8, 1, -6, 2, 3], [52, -2, 1, -2, 2, 0, 2]]) {
    const b = Object.fromEntries(['x', 'y', 'z', 'vx', 'vy', 'vz'].map((k, i) => [k, start[i]]));
    const seen = [];
    for (let i = 1; i <= 360; i++) {
      const afloat = bowlStep(b, age + i / HZ);
      if (i % 10 === 0) seen.push(f(b.x), f(b.y), f(b.z), f(b.vx), f(b.vy), f(b.vz), afloat ? 1 : 0);
    }
    rows.push(`{ ${age}, ${start.join(', ')}, ${list(seen)} }`);
  }
  return rows;
}
// ⏩ A word from the room flown on by a screen (ball.mjs:150 bowlAt): the word, the seconds since, where it is shown.
function aheads() {
  const rows = [];
  for (const [wash, ...s] of [[100, 2, 0.34, -3, 9, 0, 7], [100, 0, 3, 0, 1, 6, -2], [100, 4, 0.34, 4, 0, 0, 0], [20, 3, 2.7, 1, 2, 0, 0], [100, -11, 0.8, 0.2, -9, 2, 0]])
    for (const seconds of [0, 0.004, 1 / 60, 0.021, 0.1, 0.2, 0.25, 0.4, -1]) {
      const [x, y, z, vx, vy, vz] = s, at = bowlAt({ x, y, z, vx, vy, vz, wash }, seconds);
      rows.push(`{ ${wash}, ${s.join(', ')}, ${seconds}, ${f(at.x)}, ${f(at.y)}, ${f(at.z)} }`);
    }
  return rows;
}
// 🧍 Who is in the court, and who may press (world.mjs:894 insideRaxball; bowl-soccer.mjs:36 atServe): the feet, the answers.
function courts() {
  const rows = [];
  for (let i = 0; i < 120; i++) {
    const a = i * 2.399963, r = [0, 2, 3.59, 3.61, 9, 10.5, 12, 13.2, 13.59, 13.61, 15][i % 11], lift = [0, 0, -0.1, -0.3, 0.6, 1.1, 3, 9, 14, 19][i % 10];
    const x = i % 4 === 0 ? SERVE.x + Math.sin(a) * [0.4, 2, 3.1, 3.3][(i >> 2) % 4] : Math.sin(a) * r, z = i % 4 === 0 ? SERVE.z + Math.cos(a) * [0.4, 2, 3.1, 3.3][(i >> 2) % 4] : Math.cos(a) * r;
    const feet = bowlHeight(x, z, STAGE_HALF) + lift, p = { alive: true, x, y: feet + CFG.eyeHeight, z };
    rows.push(`{ ${f(x)}, ${f(feet)}, ${f(z)}, ${!!insideRaxball(p)}, ${!!atServe(p)} }`);
  }
  return rows;
}

// 🎮 Whole serves, played by rax's own createBowlSoccer against a match that is only a clock and bodies.
// Each tick: the bodies as they stand (x, feet, z, vx, vz each), and after the step the phase, the cue, the
// ball, the lid, the last to touch it and the winner (a body's number from 1, 0 for none).
const PHASES = ['ready', 'countdown', 'pop', 'play', 'drop', 'close', 'scored'], CUES = [null, 'open', 'pop', 'kick', 'net', 'goal'];
function serve(name, age, ticks, people, script, every = 1, leave = null) {
  const stand = (seat, x, z) => ({ seat, alive: true, x, z, y: bowlHeight(x, z, STAGE_HALF) + CFG.eyeHeight, vx: 0, vz: 0, onGround: true });
  const match = { tick: 0, seats: people.map(([x, z], seat) => ({ player: stand(seat, x, z) })), now: () => (START + age + match.tick / HZ) * 1000,
    ballBodies() { return this.seats.filter(s => s?.player.alive && game.playing(s)).map(s => s.player); } };
  const game = createBowlSoccer(match);
  if (!game.open(match.seats[0].player)) throw new Error(`raxball.mjs: rax did not open a serve for ${name}`);
  const frames = [];
  let goals = 0;
  match.onAction = what => { if (what === 'goal') goals++; };
  for (let i = 0; i < ticks; i++) {
    match.tick++;
    script(match, game);
    const bodies = match.seats.map(s => { const p = s.player; return [p.x, p.y - CFG.eyeHeight, p.z, p.vx, p.vz].map(v => String(v || 0)).join(', '); }); // (whole, so a kick is rax's to the last place)
    game.step();
    if (match.tick % every) continue;
    const { phase, cue, serve: opening, lastTouch, winner } = game.panels, b = game.ball;
    frames.push(`{ { ${bodies.join(', ')} }, ${PHASES.indexOf(phase)}, ${CUES.indexOf(cue ?? null)}, ${[b.x, b.y, b.z].map(f).join(', ')}, ${f(opening)}, ${lastTouch == null ? 0 : lastTouch + 1}, ${winner == null ? 0 : winner + 1} }`);
  }
  const scores = game.panels.scores || [];
  return `{ name = ${JSON.stringify(name)}, age = ${age}, every = ${every},${leave ? ` leave = { ${leave.join(', ')} },` : ''} people = ${people.length}, goals = ${goals}, scores = ${list(match.seats.map((_, i) => String(scores.find(([seat]) => seat === i)?.[1] || 0)))},\n\t\t\tframes = {\n\t\t\t\t${frames.join(',\n\t\t\t\t')},\n\t\t\t} }`;
}
// A body that gets behind the ball and runs it at the stone (a stand-in for a hand on the stick: rax moves nobody here).
const chase = (who, pace = 10, swim = false) => (match, game) => {
  const p = match.seats[who].player, b = game.ball;
  if (game.panels.phase !== 'play') return Object.assign(p, { vx: 0, vz: 0 });
  const gx = SERVE.x - b.x, gz = SERVE.z - b.z, g = Math.hypot(gx, gz) || 1;
  const behind = { x: b.x - gx / g * 1.5, z: b.z - gz / g * 1.5 };
  if (Math.hypot(p.x - behind.x, p.z - behind.z) < 0.4) p.run = true;
  if (p.run && (b.x - p.x) * gx + (b.z - p.z) * gz < 0) p.run = false;
  const [tx, tz] = p.run ? [gx, gz] : [behind.x - p.x, behind.z - p.z], t = Math.hypot(tx, tz) || 1;
  p.vx = tx / t * pace; p.vz = tz / t * pace;
  p.x += p.vx / HZ; p.z += p.vz / HZ;
  const r = Math.hypot(p.x, p.z);
  if (r > 12) { p.x *= 12 / r; p.z *= 12 / r; }
  p.y = (swim ? Math.max(bowlHeight(p.x, p.z, STAGE_HALF), b.y - BALL.r - 0.3) : bowlHeight(p.x, p.z, STAGE_HALF)) + CFG.eyeHeight;
};
const still = () => {};
const POOL = Number(process.env.POOL || 500), PACE = Number(process.env.PACE || 6);
function serves() {
  const both = (match, game) => { chase(0, 7)(match, game); chase(1, 10)(match, game); };
  // (The visit that pressed is gone at tick 260, and another body has its seat: nobody is playing.)
  const gone = (match, game) => { if (match.tick === 260) match.seats[0] = { player: { ...match.seats[0].player } }; };
  return [
    serve('one player scores', 100, 520, [[SERVE.x + 2, 0]], chase(0)),
    serve('two players share the ball', 100, 420, [[SERVE.x + 2.4, 1.6], [-6, -2]], both),
    serve('kicked about a full pool', 14, POOL, [[SERVE.x + 2, 0.5]], chase(0, PACE, true)),
    serve('left alone, the serve is called off', 100, SCHEME_LEAD + 30 + SCHEME_IDLE, [[SERVE.x + 2.2, 1.8]], still, 30),
    serve('its only player gone, the serve is called off', 100, 480, [[SERVE.x + 2.2, 1.8]], gone, 1, [260, 1]),
  ];
}

export const cases = () => `-- Made by raxball.mjs: rax's own answers (ball.mjs bowlStep, bowlAt, kickBall and the water under it;
-- bowl-soccer.mjs insideSocket, atServe and whole serves by createBowlSoccer; world.mjs insideRaxball). Do not edit.
return {
	-- seconds into a wave, a place, and how high a ball floats there (false: no water)
	water = {
		${waters().join(',\n\t\t')},
	},
	-- a place on the stone's face (downhill, along), a margin, and whether it is in the mouth
	mouth = {
		${mouths().join(',\n\t\t')},
	},
	-- the ball (x, y, z, vx, vy, vz), a body (x, feet, z, vx, vz), whether it was kicked, and the ball after
	kicks = {
		${kicks().join(',\n\t\t')},
	},
	-- seconds into a wave, the ball let go, and every tenth tick of 360: x, y, z, vx, vy, vz, afloat
	flights = {
		${flights().join(',\n\t\t')},
	},
	-- the wave's seconds at the room's word, the word (x, y, z, vx, vy, vz), seconds since, and where it is shown
	ahead = {
		${aheads().join(',\n\t\t')},
	},
	-- feet (x, y, z), whether they are in the court, and whether they may press the stone
	court = {
		${courts().join(',\n\t\t')},
	},
	-- whole serves (every: the ticks between the frames kept; over 1, the bodies stand still · leave: a tick, and the body that is no longer playing from it): per tick { the bodies, phase (1 ready … 7 scored, less one), cue (0 none, open, pop, kick, net, goal), the ball, the lid, last touch, winner }
	serves = {
		${serves().join(',\n\t\t')},
	},
}
`;

export const FILES = { 'src/shared/RaxballBaked.luau': baked, 'tests/raxball-cases.luau': cases };
if (process.argv[1] === fileURLToPath(import.meta.url)) {
  for (const [file, make] of Object.entries(FILES)) writeFileSync(new URL('./' + file, import.meta.url), make());
  console.log(JSON.stringify({ ball: BALL.r, stone: [SERVE.x, SERVE.y, SERVE.z].map(v => Math.round(v * 1000) / 1000), dome: DOME.radius }));
}
