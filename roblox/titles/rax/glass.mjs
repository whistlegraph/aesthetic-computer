// 🪞 The bowl's glass for the room, out of rax's own module (rax/glass.mjs GLASS, GLASS_HEAL, GLASS_SMASH, bowlMirror,
// glassMeshes), as src/shared/GlassBaked.luau; and rax's own answers for a spread of places (glassDistance, glassAt,
// glassPoint), as tests/glass-cases.luau, which tests/glass.luau holds src/shared/Glass.luau to. Lengths are rax's
// metres and places are rax's own (its z is Roblox's -z).  node roblox/titles/rax/glass.mjs
import { readFileSync, writeFileSync } from 'node:fs';
import { GLASS, GLASS_HEAL, GLASS_SMASH, GLASS_STANDS, bowlMirror, glassMeshes, glassDistance, glassAt, glassPoint, glassNormal, bankGlass, cutsBankGlass } from '../../../rax/glass.mjs';

const n = v => String(Math.round(v * 1e6) / 1e6);
const hex = ([r, g, b]) => [r, g, b].map(v => Math.round(Math.min(1, v) * 255).toString(16).padStart(2, '0')).join('');
// The silvered face where nothing is reflected, and the rim's dark metal seen square on: the colours of rax's own
// meshes (glass.mjs:113 PLAIN_INK, RIM_INK; a corner is x, y, z, r, g, b, and the rim's third face is its south one).
const { plain, rim } = glassMeshes();
const ink = (mesh, corner) => hex([...mesh.slice(corner * 6 + 3, corner * 6 + 6)]);

// 🪨 The bank's silvered tiles (glass.mjs:146-201, :252-261). Their numbers are inside rax's module and not handed
// out, so they are read off its own lines, and this stops when a line is not as it was. Then rax's own
// cutsBankGlass is asked whether it agrees with what was read.
const source = readFileSync(new URL('../../../rax/glass.mjs', import.meta.url), 'utf8');
const read = (line, what) => {
  const found = source.match(line);
  if (!found) throw new Error(`rax/glass.mjs: ${what} is not where it was`);
  return found.slice(1).map(Number);
};
const [plane] = read(/const tilePlane = ([\d.]+);/, 'the tiles\' plane');
const [bankW, bankH, near, low] = read(/const bank = \{ w: ([\d.]+), h: ([\d.]+), near: ([\d.]+), low: ([\d.]+) \};/, 'the bank\'s box');
const [across, top] = read(/Math\.abs\(origin\[0\]\)>([\d.]+) \|\| origin\[2\]<bank\.near \|\| origin\[1\]<bank\.low \|\| origin\[1\]>([\d.]+)\) return;/, 'which stones are silvered');
const [liftY, liftZ] = read(/vertices\.push\(x,y\+([\d.]+),z-([\d.]+),1,1,1\);/, 'how far a tile\'s glass stands off its stone');
const [wall] = read(/wall \? -([\d.]+) : -tilePlane/, 'where the stone is cut for the tiles\' picture');
const box = (x, y, z) => ({ xMin: x - 0.01, xMax: x + 0.01, yMin: y - 0.01, yMax: y + 0.01, zMin: z - 0.01, zMax: z + 0.01 });
const inBox = (x, y, z) => Math.abs(x) < bankW / 2 && z > near && z < plane && y > 0 && y < bankH;
for (const [x, y, z] of [[0, 1, 12], [2.9, 1, 12], [3.1, 1, 12], [0, 4.1, 12], [0, 4.3, 12], [0, 1, 10.9], [0, 1, 13.6], [0, 1, 13.7], [0, -0.1, 12]])
  if (!!cutsBankGlass(box(x, y, z)) !== inBox(x, y, z)) throw new Error(`rax/glass.mjs: the bank's box is not what its lines say at ${x}, ${y}, ${z}`);
// Which stones rax silvers, asked of its own bankGlass with a stone's middle (view.mjs:1382: the middle is what chooses).
const MIDDLES = [[0, 1, 12], [2.1, 1, 12], [2.3, 1, 12], [-2.2, 2, 12.5], [0, 0.5, 11.2], [0, 0.6, 11.3], [0, 3.5, 13.4], [0, 3.6, 13.4], [1, 2, 10.9], [1, 2, 11], [-1.5, 3, 13.2], [0, 0, 5], [0, 1, -12], [-2.21, 1.5, 12]];
const silver = bankGlass();
const silvered = MIDDLES.map((middle) => {
  const before = silver.mesh().length;
  silver.face([middle[0] - 0.2, middle[1], middle[2]], [middle[0] + 0.2, middle[1], middle[2]], [middle[0], middle[1] + 0.2, middle[2] + 0.1], middle);
  return silver.mesh().length > before ? 1 : 0;
});

writeFileSync(new URL('./src/shared/GlassBaked.luau', import.meta.url), `-- Made by glass.mjs from rax/glass.mjs. Do not edit.
-- The bowl's mirror: rax's metres, rax's places (its z is Roblox's -z).
--   x, z      its middle on the court · yaw: the way its north face looks, radians from north toward east
--   w, h      how wide and how tall the whole of it is, rim and all · thick · rim: the rim's breadth
--   nx, nz    the way its north face looks
--   heal      seconds a broken glass stays broken · smash: mph into it at which a body breaks it
--   plain     the silvered face where nothing is reflected · metal: the rim
--   code      its $code
--   stands    whether rax stands that pane up at all (glass.mjs:99 GLASS_STANDS)
--   tile      the bank's silvered stones (glass.mjs:146-201): \`plane\`, where their one upright mirror is (z); \`w\`, \`h\`,
--             \`near\`, the box they are in (across, up, and its near z); a stone is silvered whose middle is within
--             \`across\` of the middle line, at \`near\` or past it, and from \`low\` to \`top\` up; \`wall\`, the z the
--             stone is cut back to in their picture (glass.mjs:257); \`liftY\`, \`liftZ\`, how far the glass stands off the stone
return {
	x = ${n(GLASS.x)}, z = ${n(GLASS.z)}, yaw = ${n(GLASS.yaw)}, w = ${n(GLASS.w)}, h = ${n(GLASS.h)}, thick = ${n(GLASS.thick)}, rim = ${n(GLASS.rim)},
	nx = ${n(glassNormal.x)}, nz = ${n(glassNormal.z)},
	heal = ${n(GLASS_HEAL)}, smash = ${n(GLASS_SMASH)},
	plain = "${ink(plain, 0)}", metal = "${ink(rim, 12)}",
	code = ${JSON.stringify(bowlMirror.code)},
	stands = ${GLASS_STANDS},
	tile = { plane = ${n(plane)}, w = ${n(bankW)}, h = ${n(bankH)}, near = ${n(near)}, low = ${n(low)}, across = ${n(across)}, top = ${n(top)}, wall = ${n(wall)}, liftY = ${n(liftY)}, liftZ = ${n(liftZ)} },
}
`);

const PLACES = [[0, 1, 0], [0, 1, 6.6], [0.4, 2.5, 6.42], [1.9, 0.5, 5.75], [2.3, 0.5, 5.6], [-0.8, 4.9, 8.4], [-0.8, 5.2, 8.4], [3, 1.7, 9], [-5, 1.7, 2], [0.05, 1, 6.68], [0.2, -0.2, 6.51], [-1.5, 7, 9.97]];
const cases = PLACES.map(([x, y, z]) => {
  const p = glassPoint({ x, y, z });
  return `\t{ ${[x, y, z, glassDistance(x, z), glassAt({ x, y, z }) ? 1 : 0, glassAt({ x, y, z }, 0.12, 0.3) ? 1 : 0, p.x, p.y, p.z].map(n).join(', ')} },`;
});
writeFileSync(new URL('./tests/glass-cases.luau', import.meta.url), `-- Made by glass.mjs: rax's own answers (glass.mjs glassDistance, glassAt, glassPoint). Do not edit.
-- a place (x, y, z); how far north of the glass's plane it is; whether it is at the pane, and whether it is with
-- 0.3 m more round its sides; and the point of the pane nearest it
return {
${cases.join('\n')}
}
`);
writeFileSync(new URL('./tests/glass-tiles.luau', import.meta.url), `-- Made by glass.mjs: rax's own answers (glass.mjs bankGlass). Do not edit.
-- a stone's middle (x, y, z) and whether rax silvers it
return {
${MIDDLES.map((m, i) => `\t{ ${[...m, silvered[i]].map(n).join(', ')} },`).join('\n')}
}
`);
console.log('the glass', GLASS.w, 'by', GLASS.h, 'at', GLASS.x, GLASS.z, PLACES.length, 'places');
