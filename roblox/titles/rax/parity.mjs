// Whether the room's places are still rax's:  node roblox/titles/rax/parity.mjs
// `titles.mjs check rax` runs this, and fails on what it finds.
//
//   made     the tables made from rax (places.mjs, weather.mjs, light.mjs, gibshop.mjs: their FILES) are made again from rax as it is
//            now and must be what is written. One behind is named with the command that brings it up.
//   typed    a number of rax's that a Luau file still carries by hand is read out of that file and held to rax's
//            own, from its modules where they give it and from places.mjs where it is read from rax's source.
//            A line that has moved is a failure too: say here where it went.
//
// → a line of what was held, or an error that names every difference.
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { FILES as places } from './places.mjs';
import { FILES as weather } from './weather.mjs';
import { FILES as light } from './light.mjs';
import { FILES as gibshop } from './gibshop.mjs';
import { FILES as raxball } from './raxball.mjs';
import { FILES as rox } from './rox.mjs';
import { FILES as calls } from './calls.mjs';
import { CHIME, BELL_GRIP } from '../../../rax/bell-grip.mjs';
import { WALK } from '../../../rax/bowl-walk.mjs';
import { BOWL_LIP, bowlHeight } from '../../../rax/skate-bowl.mjs';
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';
import { FULL_AT, DRAIN_AT, WASH_END, SEA_PERIOD, SHIP_SEA, arrival, oilFront } from '../../../rax/bowl-ship.mjs';
import { REEL_STOPS } from '../../../rax/heads-round.mjs';
import { ENEMIES } from '../../../rax/enemies.mjs';
import { HZ, STAGE_HALF, SCHEME_LEAD } from '../../../rax/world.mjs';

const luau = name => readFileSync(new URL('./' + name, import.meta.url), 'utf8');
const rax = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');

export function parity() {
  const wrong = [];
  let held = 0;
  // Made: each generator's files, made again.
  for (const [by, files] of Object.entries({ 'places.mjs': places, 'weather.mjs': weather, 'light.mjs': light, 'gibshop.mjs': gibshop, 'raxball.mjs': raxball, 'rox.mjs': rox, 'calls.mjs': calls }))
    for (const [file, make] of Object.entries(files)) {
      held++;
      if (luau(file) !== make()) wrong.push(`${file} is behind rax: node roblox/titles/rax/${by}`);
    }

  // Typed: `pattern`'s groups in a Luau file, as numbers, against rax's.
  const same = (a, b) => Math.abs(a - b) <= 1e-9 * Math.max(1, Math.abs(b));
  function typed(file, what, pattern, want) {
    held++;
    const found = pattern.exec(luau(file));
    if (!found) return wrong.push(`${file}: ${what} is not where parity.mjs reads it`);
    const got = found.slice(1).map(Number);
    if (got.length !== want.length || got.some((v, i) => !same(v, want[i])))
      wrong.push(`${file}: ${what} is ${got.join(', ')} and rax's is ${want.join(', ')}`);
  }
  // (What rax keeps inside a module, through the table places.mjs makes of it.)
  const made = places['src/shared/Places.luau']();
  const of = (name, keys) => {
    const row = new RegExp(`\\b${name} = \\{([^}]*)\\}`).exec(made)?.[1] ?? '';
    return keys.map(key => Number(new RegExp(`\\b${key} = (-?[\\d.]+)`).exec(row)?.[1]));
  };
  const [epoch, period, flood] = of('tide', ['epoch', 'period', 'flood']);
  const [oilFrom, oilTo, oilNear, oilLead, oilSpeed] = of('oil', ['from', 'to', 'near', 'lead', 'speed']);
  if (period !== SEA_PERIOD || oilFront(oilLead) !== WALK.outer || !same(oilFront(oilLead + 1), WALK.outer - oilSpeed)) wrong.push('places.mjs reads the sea clock or the oil wrongly');
  const step = -Math.PI * (3 - Math.sqrt(5));
  const STEP = /STEP = -math\.pi \* \((\d) - math\.sqrt\((\d)\)\)/;
  const lipHigh = bowlHeight(STAGE_HALF, 0, STAGE_HALF), posts = CHIME.posts.map(() => '(-?[\\d.]+)').join(', ');

  // 🌊 The sea clock and the wave (bowl-ship.mjs:14, :23-30, :225-230).
  typed('src/shared/Tide.luau', 'the sea clock', /EPOCH = (\d+), PERIOD = (\d+), FLOOD = ([\d.]+), FULL = ([\d.]+), DRAIN = ([\d.]+), END = ([\d.]+),/, [epoch, SEA_PERIOD, flood, FULL_AT, DRAIN_AT, WASH_END]);
  typed('src/client/Wash.luau', 'the walk', /OUTER = ([\d.]+), INNER = ([\d.]+), WALK_Y = ([\d.]+),/, [WALK.outer, WALK.inner, WALK.y]);
  typed('src/client/Wash.luau', 'a wave\'s bearing', STEP, [3, 5]);
  typed('src/client/Wash.luau', 'the sheet\'s arrival', /function Wash\.arrival\(along\) return ([\d.]+) \+ \(Wash\.OUTER - along\) \/ ([\d.]+) end/, [arrival(WALK.outer), 1 / (arrival(WALK.outer - 1) - arrival(WALK.outer))]);
  typed('src/client/Wash.luau', 'the oil\'s lip', /function Wash\.oilFront\(t\) return Wash\.OUTER - \(t - ([\d.]+)\) \* ([\d.]+) end/, [oilLead, oilSpeed]);
  typed('src/client/Wash.luau', 'the oil\'s time and reach', /if age < ([\d.]+) or age > ([\d.]+) or not Wash\.oilWave\(cycle\)[^\n]*\n[^\n]*\n[^\n]*Wash\.oilFront\(age\)\) < ([\d.]+)/, [oilFrom, oilTo, oilNear]);
  typed('src/client/Wash.luau', 'the mat under the pool', /CORE = ([\d.]+), DRAIN_RADIUS = ([\d.]+),/, [BOWL_TRAMPOLINE.half, BOWL_TRAMPOLINE.half + BOWL_TRAMPOLINE.ring / 2]);
  typed('src/client/Sea.luau', 'a wave\'s bearing', STEP, [3, 5]);
  typed('src/client/Surface.luau', 'the sea\'s face', /^local SEA = (-?[\d.]+)$/m, [SHIP_SEA.level]);
  // 🎐 The bells (bell-grip.mjs:16 CHIME, :59 BELL_GRIP).
  typed('src/client/Bells.luau', 'the rail', /^local RAIL_AT, WALK_Y, RAIL = ([\d.]+), ([\d.]+), ([\d.]+)$/m, [WALK.railAt, WALK.y, WALK.rail]);
  typed('src/client/Bells.luau', 'the bells\' hang', new RegExp(`^local FAN, ARM, RISE, LIP, POSTS = math\\.pi / ([\\d.]+), ([\\d.]+), ([\\d.]+), ([\\d.]+), \\{ ${posts} \\}$`, 'm'), [Math.PI / CHIME.fan, CHIME.arm, CHIME.rise, CHIME.lip, ...CHIME.posts]);
  typed('src/client/Bells.luau', 'a bell\'s grip', /^local GRIP = \{ hold = ([\d.]+), reach = ([\d.]+), tall = ([\d.]+), swing = ([\d.]+), ease = ([\d.]+), high = ([\d.]+) \}$/m, [BELL_GRIP.hold, BELL_GRIP.reach, BELL_GRIP.tall, BELL_GRIP.swing, BELL_GRIP.ease, BELL_GRIP.high]);
  typed('src/client/Bells.luau', 'the sea under the bells', /SEA, WATERLINE = [\d.]+, (-?[\d.]+),/, [SHIP_SEA.level]);
  typed('src/client/Bells.luau', 'the bells\' sea clock', /^local TIDE = \{ epoch = (\d+), period = (\d+), step = -math\.pi \* \((\d) - math\.sqrt\((\d)\)\), end_ = ([\d.]+), drain = ([\d.]+) \}$/m, [epoch, SEA_PERIOD, 3, 5, WASH_END, DRAIN_AT]);
  // 🛹 The lip a board meets (skate-bowl.mjs BOWL_LIP, bowlHeight).
  typed('src/client/Board.luau', 'the lip', /^local LIP, LIP_HIGH, RAIL, LIFT, MOST_AIR, OLLIE = ([\d.]+), ([\d.]+),/m, [BOWL_LIP, lipHigh]);
  // 👹 Flying Heads (heads-round.mjs:18 REEL_STOPS, :19 faces; world.mjs:43 SCHEME_LEAD; match.mjs:135 HEAD).
  const faces = /const faces = \[([^\]]+)\];/.exec(rax('heads-round.mjs'))?.[1].replaceAll("'", '"').replaceAll(',', ', ');
  for (const file of ['src/client/Heads.luau', 'src/server/Scheme.luau']) {
    held++;
    if (!faces || !luau(file).includes(`local FACES = { ${faces} }`)) wrong.push(`${file}: the reels' faces are not rax's (${faces})`);
  }
  typed('src/client/Heads.luau', 'the reels and the lead', /^local STOPS, LEAD, LOUD = \{ ([\d.]+), ([\d.]+), ([\d.]+) \}, ([\d.]+),/m, [...REEL_STOPS.map(t => t / HZ), SCHEME_LEAD / HZ]);
  const head = /export const HEAD = \{ r: ENEMIES\.head\.r, speed: ([\d.]+), fastest: ([\d.]+), bite: biteReach\(\{\}\), from: [\d.]+, gap: ([\d.]+), rest: [\d.]+, first: [\d.]+, down: [\d.]+, hp: ([\d.]+), knock: ([\d.]+), spring: ([\d.]+) \}/.exec(rax('match.mjs'));
  if (!head) wrong.push('parity.mjs: HEAD is not where it was in rax/match.mjs');
  else typed('src/server/Scheme.luau', 'a head', /^local HEAD = \{ r = ([\d.]+), speed = ([\d.]+), fastest = ([\d.]+), gap = ([\d.]+), hp = ([\d.]+), knock = ([\d.]+), spring = ([\d.]+) \}$/m, [ENEMIES.head.r, ...head.slice(1).map(Number)]);
  typed('src/server/Scheme.luau', 'the roof\'s radius', /^local M, HZ, LEAD, HALF = 1 \/ 0\.3, (\d+), Places\.lead, (\d+)$/m, [HZ, STAGE_HALF]);

  if (wrong.length) throw new Error('The room is not where rax is:\n  ' + wrong.join('\n  '));
  return `${held} held to rax`;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) console.log(parity());
