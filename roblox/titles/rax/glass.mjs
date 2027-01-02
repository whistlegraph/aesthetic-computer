// 🪞 The bowl's glass for the room, out of rax's own module (rax/glass.mjs GLASS, GLASS_HEAL, GLASS_SMASH, bowlMirror,
// glassMeshes), as src/shared/GlassBaked.luau; and rax's own answers for a spread of places (glassDistance, glassAt,
// glassPoint), as tests/glass-cases.luau, which tests/glass.luau holds src/shared/Glass.luau to. Lengths are rax's
// metres and places are rax's own (its z is Roblox's -z).  node roblox/titles/rax/glass.mjs
import { writeFileSync } from 'node:fs';
import { GLASS, GLASS_HEAL, GLASS_SMASH, bowlMirror, glassMeshes, glassDistance, glassAt, glassPoint, glassNormal } from '../../../rax/glass.mjs';

const n = v => String(Math.round(v * 1e6) / 1e6);
const hex = ([r, g, b]) => [r, g, b].map(v => Math.round(Math.min(1, v) * 255).toString(16).padStart(2, '0')).join('');
// The silvered face where nothing is reflected, and the rim's dark metal seen square on: the colours of rax's own
// meshes (glass.mjs:113 PLAIN_INK, RIM_INK; a corner is x, y, z, r, g, b, and the rim's third face is its south one).
const { plain, rim } = glassMeshes();
const ink = (mesh, corner) => hex([...mesh.slice(corner * 6 + 3, corner * 6 + 6)]);

writeFileSync(new URL('./src/shared/GlassBaked.luau', import.meta.url), `-- Made by glass.mjs from rax/glass.mjs. Do not edit.
-- The bowl's mirror: rax's metres, rax's places (its z is Roblox's -z).
--   x, z      its middle on the court · yaw: the way its north face looks, radians from north toward east
--   w, h      how wide and how tall the whole of it is, rim and all · thick · rim: the rim's breadth
--   nx, nz    the way its north face looks
--   heal      seconds a broken glass stays broken · smash: mph into it at which a body breaks it
--   plain     the silvered face where nothing is reflected · metal: the rim
--   code      its $code
return {
	x = ${n(GLASS.x)}, z = ${n(GLASS.z)}, yaw = ${n(GLASS.yaw)}, w = ${n(GLASS.w)}, h = ${n(GLASS.h)}, thick = ${n(GLASS.thick)}, rim = ${n(GLASS.rim)},
	nx = ${n(glassNormal.x)}, nz = ${n(glassNormal.z)},
	heal = ${n(GLASS_HEAL)}, smash = ${n(GLASS_SMASH)},
	plain = "${ink(plain, 0)}", metal = "${ink(rim, 12)}",
	code = ${JSON.stringify(bowlMirror.code)},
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
console.log('the glass', GLASS.w, 'by', GLASS.h, 'at', GLASS.x, GLASS.z, PLACES.length, 'places');
