// The room's light, out of rax's own modules and lines:  node roblox/titles/rax/light.mjs
//
//   rax/sky.mjs          skyAt and overcast, run for each of the day's pictures: the sky's three colours, the sun's
//                        colour, how far into the night it is and how many stars (its KEYS are not exported, so the
//                        answers are written down, one row a picture); skyAt's sun, for the cases
//   rax/bowl-ship.mjs    voyage and fromDeck, run for the cases: the raft's heading, and the sun as a level deck on
//                        that heading sees it
// What rax keeps inside a line of a shader or a function cannot be asked for, so it is read out of the line itself.
// A line that has moved or changed its shape stops this with its name: say here where it went.
//   rax/lens-host.mjs    sunlit: the lamp's colour and strength, the sky's and the ground's share, the exposure
//   rax/view.mjs         the moon's strength beside the sun's, the ring of boxes that casts the bowl's own shadow,
//                        the light at a pistol's muzzle
//   rax/bowl-light.mjs   courtLight: the night's tint, the eight lamps under the coping and the strip at each
//   rax/bowl-ship.mjs    the voyage's clock, speed and globe
//   rax/glow-stones.mjs  how far a lit stone lights what stands on it
//   rax/sky.mjs          the glow round the sun
//
// Written as src/shared/LightBaked.luau, which src/shared/Light.luau reads, and tests/light-cases.luau, which
// tests/light.luau holds Light.luau to. `titles.mjs check rax` makes both again and fails if either is behind
// (parity.mjs). Lengths are rax's metres, and x and z are rax's (its z is Roblox's -z).
import { readFileSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { skyAt, overcast, STEPS } from '../../../rax/sky.mjs';
import { voyage, fromDeck } from '../../../rax/bowl-ship.mjs';

const rax = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');
const NUMBER = '(-?\\d*\\.?\\d+)\\.?';
// The numbers of one of rax's lines. `shape` is the line with # where a number stands; spaces are as written.
function line(file, shape) {
  const pattern = new RegExp(shape.split('#').map(part => part.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')).join(NUMBER));
  const found = pattern.exec(rax(file));
  if (!found) throw new Error(`light.mjs: rax/${file} no longer has the line "${shape}"`);
  return found.slice(1).map(Number);
}
const n = v => String(Math.round(v * 1e12) / 1e12);
const list = values => `{ ${values.map(n).join(', ')} }`;
const hex = c => `0x${c.toString(16).padStart(6, '0')}`;

export function baked() {
  const [, , , , , , from, to, gain, riseFrom, riseTo] = line('lens-host.mjs', 'let sun = mix(vec3f(#, #, #), vec3f(#, #, #), smoothstep(#, #, high)) * power * power * # * smoothstep(#, #, dot(l, layer.up));');
  const sun = line('lens-host.mjs', 'let sun = mix(vec3f(#, #, #), vec3f(#, #, #), smoothstep(');
  const above = line('lens-host.mjs', 'let above = max(pow(mix(layer.sky.rgb, layer.zenith.rgb, #), vec3f(#)) * (# + # * power), vec3f(#, #, #));');
  const below = line('lens-host.mjs', 'let below = vec3f(#, #, #) * (sun * high + above * #);');
  const [matte] = line('lens-host.mjs', 'matter * mix(below, above, #), soft);');
  const [exposure] = line('lens-host.mjs', 'let whole = pow(filmic((direct + ambient) * #), vec3f(');
  const power = line('view.mjs', 'light:{lamp,power:!lamp ? # : lamp===sunNow ? # : #,');
  const rim = line('view.mjs', 'const RIM_SIDES = #, RIM_TOP = WALK.y - #, RIM_IN = WALK.inner + #, RIM_DEEP = #;');
  const [rimSlack] = line('view.mjs', 'w: 2 * (RIM_IN + RIM_DEEP) * Math.tan(Math.PI / RIM_SIDES) + #, h: RIM_TOP, d: RIM_DEEP };');
  const muzzle = line('view.mjs', 'volumes?.point([x,y,z], #, [#,#,#], # * (1 - age)); }');
  const tint = line('bowl-light.mjs', 'lit = ink * (${v}(1.) - ${v}(#, #, #) * night);');
  const moon = line('bowl-light.mjs', 'moon = mix(${v}(#,#,#),${v}(#,#,#),cool);');
  const lamp = line('bowl-light.mjs', 'lamp = 1./(1.+#*side*side+#*(#-p.y)*(#-p.y));');
  const bank = line('bowl-light.mjs', 'bank = 1.-smoothstep(#,#,abs(r-${BOWL_LIP}));');
  const [, pool] = line('bowl-light.mjs', 'pool = 1.-smoothstep(#,#,side);');
  const [spill] = line('bowl-light.mjs', 'spill = (bank*lamp*# + bounce*');
  const [stripY] = line('bowl-light.mjs', 'edge = abs(p.y-#)+max(0.,r-${BOWL_LIP});');
  const stripEdge = line('bowl-light.mjs', 'strip = 1.-smoothstep(#,#,edge);');
  const key = line('bowl-light.mjs', 'key = 1.-smoothstep(#,#,side);');
  const [lift, stripGain] = line('bowl-light.mjs', 'lit += (hue + ${v}(#)) * bank * strip * (#*night*key + game*');
  const date = line('bowl-ship.mjs', 'const epoch = Date.UTC(#,#,#)/1000, speed = #, radius = #;');
  const foot = line('glow-stones.mjs', 'if (delta.y>.015 && delta.y<#. && d<#) {');
  const glow = line('sky.mjs', 'const wide = toSun ** (# - # * low) * (# + # * low), tight = toSun ** # * #;');
  const lit = line('sky.mjs', 'const up = Math.min(1, Math.max(0, sky.sun.y / #)), lit = Math.min(1, Math.max(0, (sky.sun.y + #) / #));');
  const rows = [], snow = [];
  for (let step = 0; step < STEPS; step++) {
    const s = skyAt(step / STEPS), o = overcast(s);
    rows.push(`{ ${hex(s.zenith)}, ${hex(s.mid)}, ${hex(s.horizon)}, ${hex(s.sunColor)}, ${n(s.midnight)}, ${n(s.stars)} }`);
    snow.push(`{ ${hex(o.zenith)}, ${hex(o.mid)}, ${hex(o.horizon)}, ${hex(o.sunColor)} }`);
  }
  return `-- Made by light.mjs from rax/sky.mjs, lens-host.mjs, view.mjs, bowl-light.mjs, bowl-ship.mjs and glow-stones.mjs. Do not edit.
--   steps     the pictures of the sky in a day (sky.mjs STEPS)
--   voyage    the raft's clock (seconds since 1970), its speed in m/s and the globe's radius (bowl-ship.mjs:14)
--   direct    the lamp: its colour low and well up, the heights between which it turns, its strength, and the
--             heights over the horizon between which it comes on (lens-host.mjs sunlit)
--   power     the lamp's power with no sky, as the sun, and as the moon (view.mjs light)
--   above     the sky's light: the share of the zenith in it, its gamma, the least of it and what the lamp's power
--             adds, and the floor it never goes under (lens-host.mjs sunlit)
--   below     the ground's light: its tint, and the share of the sky's in it · matte: the sky's share on a soft face
--   exposure  what the light is scaled by before the film's curve
--   rim       the boxes that cast the bowl's own shadow: how many, how far under the walk's top, how far out from
--             its inner edge, how deep, and the slack in a box's width (view.mjs RIM_SIDES)
--   muzzle    the light at a pistol's muzzle: metres, colour, strength (view.mjs volumes.point)
--   night     the court by night (bowl-light.mjs courtLight): what the stone loses of each colour, the lamps' colour
--             on a diagonal and on an axis, a lamp's falloff sideways and by height and its height, how far from the
--             lip its bank reaches, how far sideways its pool, the share it spills; the strip's height, its edges,
--             its ends, what is added to its colour and its strength
--   foot      a lit stone lights what is up to this high over it, and this near (metres squared) (glow-stones.mjs floorBounce)
--   glow      the wide glow round the sun: its share of the sun's colour well up, what a low sun adds, how high is
--             well up, and how far under the horizon the glow starts and over what height it comes (sky.mjs airColor)
--   rows      a picture of the sky: overhead, part-way down, the horizon, the sun's colour, midnight, stars (sky.mjs skyAt)
--   snow      the same picture under a snow sky: overhead, part-way down, the horizon, the sun's colour (sky.mjs overcast)
return {
	steps = ${STEPS},
	voyage = { epoch = ${Date.UTC(date[0], date[1], date[2]) / 1000}, speed = ${n(date[3])}, radius = ${n(date[4])} },
	direct = { low = ${list(sun.slice(0, 3))}, high = ${list(sun.slice(3, 6))}, from = ${n(from)}, to = ${n(to)}, gain = ${n(gain)}, rise = ${list([riseFrom, riseTo])} },
	power = { none = ${n(power[0])}, sun = ${n(power[1])}, moon = ${n(power[2])} },
	above = { zenith = ${n(above[0])}, gamma = ${n(above[1])}, least = ${n(above[2])}, more = ${n(above[3])}, floor = ${list(above.slice(4))} },
	below = { tint = ${list(below.slice(0, 3))}, sky = ${n(below[3])} }, matte = ${n(matte)},
	exposure = ${n(exposure)},
	rim = { sides = ${n(rim[0])}, under = ${n(rim[1])}, out = ${n(rim[2])}, deep = ${n(rim[3])}, slack = ${n(rimSlack)} },
	muzzle = { reach = ${n(muzzle[0])}, color = ${list(muzzle.slice(1, 4))}, level = ${n(muzzle[4])} },
	night = { tint = ${list(tint)}, diagonal = ${list(moon.slice(0, 3))}, axis = ${list(moon.slice(3))},
		side = ${n(lamp[0])}, height = ${n(lamp[1])}, y = ${n(lamp[2])}, bank = ${n(bank[1])}, pool = ${n(pool)}, spill = ${n(spill)},
		strip = { y = ${n(stripY)}, edge = ${list(stripEdge)}, ends = ${list(key)}, lift = ${n(lift)}, gain = ${n(stripGain)} } },
	foot = { high = ${n(foot[0])}, near = ${n(foot[1])} },
	glow = { wide = ${n(glow[2])}, low = ${n(glow[3])}, up = ${n(lit[0])}, under = ${n(lit[1])}, over = ${n(lit[2])} },
	rows = {
		${rows.join(',\n\t\t')},
	},
	snow = {
		${snow.join(',\n\t\t')},
	},
}
`;
}

// The sky's hours, the seconds and the headings the cases are asked at.
const HOURS = [0, 0.1, 0.2, 0.2499, 0.25, 0.26, 0.31, 0.4, 0.5, 0.62, 0.7, 0.7499, 0.75, 0.76, 0.8, 0.9, 0.9999];
const SECONDS = [1797120000, 1798848000, 1798851777, 1799000043, 1800123456, 1830000211, 1900000000, 2100000000];
const LEVEL = { right: [1, 0, 0], up: [0, 1, 0], forward: [0, 0, 1] };

export const cases = () => `-- Made by light.mjs: rax's own answers (sky.mjs skyAt, bowl-ship.mjs voyage and fromDeck). Do not edit.
return {
	-- the sky's hour, and where its sun is (rax's x, y and z)
	sun = {
${HOURS.map(t => { const s = skyAt(t).sun; return `\t\t{ ${n(t)}, ${n(s.x)}, ${n(s.y)}, ${n(s.z)} },`; }).join('\n')}
	},
	-- a second since 1970, and the raft's heading then, in degrees
	heading = {
${SECONDS.map(s => `\t\t{ ${s}, ${n(voyage(s).heading)} },`).join('\n')}
	},
	-- the sky's hour, a heading, and the sun as a level deck on that heading sees it
	deck = {
${HOURS.flatMap(t => [0, 63, 117.5, 270].map(heading => { const s = fromDeck({ ...LEVEL, heading }, skyAt(t).sun); return `\t\t{ ${n(t)}, ${heading}, ${n(s.x)}, ${n(s.y)}, ${n(s.z)} },`; })).join('\n')}
	},
}
`;

export const FILES = { 'src/shared/LightBaked.luau': baked, 'tests/light-cases.luau': cases };
if (process.argv[1] === fileURLToPath(import.meta.url))
  for (const [file, make] of Object.entries(FILES)) writeFileSync(new URL('./' + file, import.meta.url), make());
