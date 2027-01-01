// The obby's course for the room, out of rax's own modules (rax/obby.mjs STONES, OBBY_BUTTON, POOL_SPIKES;
// rax/stone-glyphs.mjs obbyScore; rax/obby-stones.mjs stoneFace, strokeWeight, faceOffset), and how loud each
// of its sounds is before sound.mjs makes it as loud as a file can be (sounds.mjs obby). Written as one Luau
// table, which server/Obby.luau, client/Obby.luau and shared/ObbyRun.luau read. Lengths are rax's metres and
// places are rax's own (its z is Roblox's -z).  node roblox/titles/rax/obby.mjs
import { writeFileSync } from 'node:fs';
import { STONES, OBBY_BUTTON, POOL_SPIKES } from '../../../rax/obby.mjs';
import { obbyScore } from '../../../rax/stone-glyphs.mjs';
import { obby, obbyVoice } from './sounds.mjs';

const score = obbyScore(), count = STONES.length;
const n = v => String(Math.round(v * 1e5) / 1e5);
const list = values => `{ ${values.join(', ')} }`;

// The stone: its middle, and how far out its face reaches. rax's plug is its flagstone's own outline at 0.62
// of its size, and its face 0.925 of that (stone-plug.mjs:26, 66); here it is a disc of the outline's mean reach.
const { x, y, z, bearing, edge } = OBBY_BUTTON;
const reach = edge.reduce((sum, [ex, ey, ez]) => sum + Math.hypot(ex - x, ey - y, ez - z), 0) / edge.length;
const button = `{ x = ${n(x)}, y = ${n(y)}, z = ${n(z)}, bearing = ${n(bearing)}, radius = ${n(reach * 0.62 * 0.925)} }`;

// A pad's drawing faces the next landing, and the summit's the way it was come to (obby-stones.mjs:172 stoneFace).
// (obby-stones.mjs:44 faceOffset, :74 strokeWeight)
const offset = i => (i >= count - 3 ? 0.02 : 0);
const weight = i => (i >= count - 3 ? 0.57 : i >= 2 && i <= 4 ? 0.79 : 1.04);
const stones = STONES.map((stone, i) => {
  const next = STONES[i + 1] ?? stone, from = stone.summit ? STONES[i - 1] : stone;
  const yaw = Math.atan2(next.x - from.x, next.z - from.z);
  const inner = Math.min(...stone.outline.map(([u, v]) => Math.hypot(u, v)));
  return `{ x = ${n(stone.x)}, y = ${n(stone.y)}, z = ${n(stone.z)}, angle = ${n(stone.angle)}, nx = ${n(stone.nx)}, nz = ${n(stone.nz)}, `
    + `track = ${n(stone.track)}, radius = ${n(stone.radius)}, heat = ${n(stone.heat)}, sway = ${n(stone.sway)}, speed = ${n(stone.speed)}, `
    + `summit = ${stone.summit}, dx = ${n(Math.sin(yaw))}, dz = ${n(Math.cos(yaw))}, size = ${n(inner * 1.63)}, `
    + `outline = ${list(stone.outline.flat().map(n))} }`;
});

// (The sung bank too: sounds.mjs obbyVoice. Without rax/sounds/imab-pop.mp3 or ffmpeg there is none, and the pads strike their notes.)
const voice = obbyVoice();
const sung = voice.keys.map(k => `{ stop = ${n(k.end)}, from = ${n(k.loopStart)}, to = ${n(k.loopEnd)}, speed = ${n(k.speed)}, harmony = ${n(k.harmonySpeed)}, level = ${n(k.level)} }`);
const cone = voice.levels.map(row => JSON.stringify(row.map(v => String.fromCharCode(97 + Math.round(10 * v))).join('')));
const peaks = Object.entries({ ...obby(), ...voice.sounds }).map(([name, samples]) => {
  let most = 0;
  for (const s of samples) most = Math.max(most, Math.abs(s));
  return `${name} = ${n(most / 1.8)}`; // (without rax's master, 1.8, which sounds.mjs puts in every sample)
});

writeFileSync(new URL('./src/shared/ObbyCourse.luau', import.meta.url), `-- Made by obby.mjs from rax/obby.mjs, rax/stone-glyphs.mjs and sounds.mjs. Do not edit.
-- Butterfly Cosplayer's climb: rax's metres, rax's places (its z is Roblox's -z).
--   button    the stone that starts it: its middle on the bank, its bearing, and its face's reach
--   melody    a pad's note, as MIDI · syllables, what it sings · durations, how long its stroke is drawn, in ms
--   weights, offsets   how heavy a stroke is cut, and how far its face marks sit under the head
--   paths     a stroke of the drawing to a pad: { u, v, u, v … }
--   stones    a pad: its middle at rest, its bearing and the way it sways (nx, nz), how far (sway) and how quick
--             (speed, radians a tick), the way its drawing faces (dx, dz) and how large (size), and its outline
--             round its middle: { x, z, x, z … }
--   spikes    the pool's teeth: { x, z, height … }, each 0.245 out at its foot
--   peaks     the loudest each sound is, at rax's level of 1
--   sung      a pad's word in the recording (sounds.mjs obbyVoice; rax/obby-speakers.mjs:157): where the word ends, where
--             its vowel is held from and to, in seconds; how much quicker the held vowel and the harmony are played;
--             and how far the cone is out while the vowel is held, 0 to 1
--   cone      how far a pad's cone is out through its word, sixty to the second, a letter each: a is 0, k is 1 (:187)
return {
	button = ${button},
	melody = ${list(score.melody)},
	syllables = ${list(score.marks.map(([word]) => JSON.stringify(word)))},
	durations = ${list(score.durations)},
	weights = ${list(STONES.map((_, i) => weight(i)))},
	offsets = ${list(STONES.map((_, i) => offset(i)))},
	paths = {
		${score.paths.map(path => list(path.flat().map(n))).join(',\n\t\t')},
	},
	stones = {
		${stones.join(',\n\t\t')},
	},
	spikes = ${list(POOL_SPIKES.flatMap(({ x, z, h }) => [n(x), n(z), n(h)]))},
	peaks = { ${peaks.join(', ')} },
	sung = {
		${sung.join(',\n\t\t')},
	},
	cone = ${list(cone)},
}
`);
console.log(count, 'pads', score.paths.reduce((sum, path) => sum + path.length - 1, 0), 'strokes\' spans', POOL_SPIKES.length, 'teeth', peaks.length, 'sounds');
