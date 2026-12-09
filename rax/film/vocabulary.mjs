// 🎬 The film camera's words. A shot is said as one line, the way a shot list
// says it, and settled into one of camera.mjs's shots against where everyone
// stands when it is called:
//
//   push cu low left @nova 85mm f/1.4 hunt 2s
//   [move] [setup] [size] [angle] [side] [direction] subjects [from …] [at …]
//   [focus …] [focus word] [lens] [stop] [rig] [smooth n] [degrees] [metres] [seconds] [free] [cut]
//
// `canonical(line)` prints a line in that order with each word's canonical
// name ("dolly in close-up on nova" → "push cu @nova"), and `VOCABULARY`
// lists every word with what it means (README.md prints it). Subjects are
// handles (`@nova`, or any word that is not a camera word), `ball` (the
// ball in play), or a point `(x, y, z)`. `kip > nova` goes from one to the
// other (a rack, a pan, a whip); `kip and nova` frames both (two); `kip on
// nova` looks past one at the other (ots, pov). Numbers carry their units:
// `85mm` or `24>108mm`, `f/1.4` or `f/4>f/1.4`, `2s`, `40°`, `3m`.
import { aim } from './camera.mjs';

const entry = (says, aka = [], more = {}) => ({ says, aka, ...more });

// 📐 Sizes: how much of a standing person the frame's height holds (metres at
// the subject), and the lens and stop a crew would reach for. The camera
// stands where that lens holds that much (24 mm gate: distance = height × mm / 24).
export const SIZES = {
  ecu: entry('extreme close-up: the eyes', ['extreme-close-up', 'xcu', 'detail'], { height: 0.22, lens: 100, stop: 2 }),
  cu: entry('close-up: the head', ['close-up', 'closeup', 'close'], { height: 0.45, lens: 85, stop: 2 }),
  mcu: entry('medium close-up: head and shoulders', ['medium-close-up', 'medium-close', 'bust'], { height: 0.8, lens: 65, stop: 2.2 }),
  ms: entry('medium shot: from the waist', ['medium', 'mid', 'medium-shot', 'waist'], { height: 1.25, lens: 50, stop: 2.8 }),
  mls: entry('medium long (cowboy): from the knees', ['medium-long', 'cowboy', 'american', 'knees'], { height: 1.75, lens: 40, stop: 2.8 }),
  ls: entry('long (full) shot: head to toe', ['long', 'full', 'full-shot', 'long-shot', 'fs'], { height: 2.5, lens: 35, stop: 4 }),
  ws: entry('wide shot: the person in their place', ['wide', 'wide-shot'], { height: 6, lens: 24, stop: 5.6 }),
  els: entry('extreme long shot: the place, a person in it', ['extreme-long', 'extreme-wide', 'ews', 'xls', 'vista'], { height: 18, lens: 18, stop: 8 }),
};
// 📐 Angles: where the camera stands above or below what it looks at (rise in degrees).
export const ANGLES = {
  eye: entry('eye level', ['eye-level', 'level', 'straight-on'], { rise: 0 }),
  high: entry('high angle: looking down on them', ['high-angle'], { rise: 30 }),
  low: entry('low angle: looking up at them', ['low-angle'], { rise: -22 }),
  overhead: entry("bird's eye: straight down on them", ['birds-eye', 'bird', 'top', 'top-down', 'topdown', 'gods-eye'], { rise: 84 }),
  worm: entry("worm's eye: from the ground", ['worms-eye', 'ground', 'floor'], { ground: 0.12 }),
  dutch: entry('Dutch angle: the horizon tipped (dutch 25° tips further; dutch right tips the other way)', ['dutch-angle', 'canted', 'canted-angle', 'oblique'], { roll: 15 }),
};
// 📐 Sides: where the camera stands round them, from their face (their left is +).
export const SIDES = {
  quarter: entry('three-quarter: a little to their left, the usual', ['three-quarter', '3/4'], { turn: 30 }),
  front: entry('straight at their face', ['frontal', 'head-on', 'face-on'], { turn: 0 }),
  profile: entry('side on (profile right for their right)', ['side-on'], { turn: 90 }),
  back: entry('from behind them', ['behind', 'rear'], { turn: 180 }),
};
// 👥 Setups: who the camera is with.
export const SETUPS = {
  single: entry('one subject (the usual)', ['solo']),
  two: entry('two-shot: both in frame (two kip and nova; three for a group)', ['two-shot', '2-shot', 'group', 'three', 'three-shot', 'group-shot']),
  ots: entry('over the shoulder: past one, onto the other (ots kip on nova; ots left for the left shoulder)', ['over-the-shoulder', 'over', 'dirty-single']),
  pov: entry('point of view: through their eyes (pov kip on nova, or where they look)', ['point-of-view', 'subjective', 'first-person']),
  snorricam: entry('body mount: rigged to them, facing them, the world swinging behind', ['body-mount', 'chest-rig', 'snorri']),
  establishing: entry('establishing: high and wide on the place (and free of the walls)', ['establish', 'master', 'opener']),
  insert: entry('insert: a detail, close (insert ball)', ['cutaway']),
};
// 🎥 Moves: what the camera does over the shot's seconds.
export const MOVES = {
  still: entry('locked off: the camera holds, turning only to keep them', ['static', 'lock', 'locked', 'locked-off', 'fixed', 'hold', 'tripod'], { seconds: 0 }),
  push: entry('push in: the camera rolls toward them', ['push-in', 'dolly-in', 'track-in', 'creep', 'creep-in'], { seconds: 2.5 }),
  pull: entry('pull out: the camera rolls back and the place opens round them', ['pull-out', 'pull-back', 'dolly-out', 'track-out', 'reveal'], { seconds: 2.5 }),
  truck: entry('truck: the camera slides sideways, its aim held (truck right)', ['crab', 'slide'], { seconds: 3 }),
  crane: entry('crane up: the camera rises on them (crane down sinks)', ['boom', 'jib', 'pedestal', 'rise'], { seconds: 3 }),
  pan: entry('pan: the camera turns where it stands (pan kip > nova; pan right 40°)', ['pan-across'], { seconds: 1.6 }),
  tilt: entry('tilt up: the camera nods from their feet to their face (tilt down)', ['nod'], { seconds: 1.8 }),
  whip: entry('whip pan: a pan so fast it smears (whip kip > nova)', ['whip-pan', 'swish', 'swish-pan', 'flash-pan'], { seconds: 0.3 }),
  zoom: entry('zoom in: the lens lengthens where the camera stands (zoom out)', ['zoom-in'], { seconds: 2 }),
  crash: entry('crash zoom: the lens snaps in', ['crash-zoom', 'snap-zoom', 'snap'], { seconds: 0.28 }),
  vertigo: entry('dolly zoom: the camera backs off as the lens lengthens; they keep their size and the world behind swells (vertigo in)', ['dolly-zoom', 'zolly', 'hitchcock', 'trombone', 'contra-zoom'], { seconds: 4 }),
  arc: entry('arc: the camera walks a quarter way round them (arc 180°, arc right)', ['arc-shot', 'half-orbit'], { seconds: 3 }),
  orbit: entry('orbit: round and round them, a turn every n seconds', ['circle', '360', 'spin', 'carousel'], { seconds: 10 }),
  follow: entry('follow: behind them as they go', ['chase', 'tail', 'tracking', 'track-behind'], { seconds: 0 }),
  lead: entry('lead: ahead of them, backing away as they come', ['lead-in', 'leading', 'retreat', 'backtrack'], { seconds: 0 }),
  track: entry('tracking shot: beside them as they go (track right)', ['side-track', 'parallel', 'travelling', 'traveling'], { seconds: 0 }),
};
// 🔎 Focus words.
export const FOCUS = {
  follow: entry('follow focus: the subject held sharp wherever they go (the usual)', ['follow-focus']),
  rack: entry('rack focus: from one to the other (rack kip > nova)', ['rack-focus', 'pull-focus', 'focus-pull']),
  hunt: entry('autofocus: the lens finds them itself, hunting past first', ['af', 'autofocus', 'auto', 'auto-focus', 'hunting']),
  deep: entry('deep focus: stopped down, everything sharp', ['deep-focus', 'stopped-down', 'pinhole'], { stop: 11 }),
  shallow: entry('shallow focus: wide open, the rest melts', ['shallow-focus', 'wide-open', 'bokeh', 'open'], { stop: 1.4 }),
  soft: entry('soft: nothing in focus (a dream, waking)', ['defocus', 'out-of-focus', 'blur', 'dream']),
};
// 🤲 Rigs: what holds the camera.
export const RIGS = {
  tripod: entry('a head on legs: still (the usual)', ['sticks', 'legs']),
  handheld: entry('hand-held: an operator breathing', ['hand-held', 'shaky', 'documentary', 'verite', 'shoulder'], { shake: 1 }),
  steadicam: entry('Steadicam: a slow float', ['steady', 'float', 'floating', 'gimbal', 'glide'], { float: 1 }),
};
const DIRECTIONS = ['left', 'right', 'up', 'down', 'in', 'out'];
const JOINS = { '>': 'to', to: 'to', then: 'to', and: 'and', '&': 'and', '+': 'and', on: 'on', onto: 'on', from: 'from', at: 'at', focus: 'focus' };
const TABLES = { move: MOVES, setup: SETUPS, size: SIZES, angle: ANGLES, side: SIDES, focus: FOCUS, rig: RIGS };
const lookup = new Map();
for (const [kind, table] of Object.entries(TABLES))
  for (const [word, e] of Object.entries(table)) for (const name of [word, ...e.aka]) if (!lookup.has(name)) lookup.set(name, { kind, word });
// Spoken phrases close up into one word each ("close up" → close-up).
const PHRASES = [...lookup.keys()].filter((w) => w.includes('-')).sort((a, b) => b.length - a.length);

export const VOCABULARY = Object.entries(TABLES).map(([kind, table]) => ({ kind, words: Object.entries(table).map(([word, e]) => ({ word, says: e.says, aka: e.aka })) }));

// One line → a plan: which words were said, in their canonical names.
export function parse(line) {
  let text = ` ${String(line).toLowerCase()} `.replace(/[→⟶]|->/g, '>').replace(/[’']/g, '').replace(/\s*>\s*/g, ' > ');
  const points = [];
  text = text.replace(/\(\s*(-?[\d.]+)\s*,\s*(-?[\d.]+)\s*,\s*(-?[\d.]+)\s*\)/g, (_, x, y, z) => ` pt${points.push([+x, +y, +z]) - 1} `);
  for (const phrase of PHRASES) text = text.replaceAll(` ${phrase.replaceAll('-', ' ')} `, ` ${phrase} `);
  const plan = { subjects: [] };
  let join = null, numbers = (token) => {
    let m;
    if ((m = /^(\d+(?:\.\d+)?)(?:mm)?>(\d+(?:\.\d+)?)mm$/.exec(token))) return (plan.lens = [+m[1], +m[2]]), true;
    if ((m = /^(\d+(?:\.\d+)?)mm$/.exec(token))) return (plan.lens = [+m[1]]), true;
    if ((m = /^f\/?(\d+(?:\.\d+)?)(?:>f?\/?(\d+(?:\.\d+)?))?$/.exec(token))) return (plan.stop = m[2] ? [+m[1], +m[2]] : [+m[1]]), true;
    if ((m = /^(\d+(?:\.\d+)?)s$/.exec(token))) return (plan.seconds = +m[1]), true;
    if ((m = /^(-?\d+(?:\.\d+)?)(?:°|deg)$/.exec(token))) return (plan.degrees = +m[1]), true;
    if ((m = /^(\d+(?:\.\d+)?)m$/.exec(token))) return (plan.metres = +m[1]), true;
    return false;
  };
  const tokens = text.split(/\s+/).filter(Boolean).flatMap((t) => (/^[a-z@][\w.-]*>[a-z@]/.test(t) ? t.split('>').flatMap((p, i) => (i ? ['>', p] : [p])) : [t]));
  for (let i = 0; i < tokens.length; i++) {
    const token = tokens[i];
    if (token in JOINS && !(token === 'focus' && /^(on|>)$/.test(tokens[i + 1] || '') === false && !tokens[i + 1])) {
      if (token === 'focus' && lookup.get(tokens[i + 1])?.kind === 'focus') continue;
      join = JOINS[token];
      continue;
    }
    if (numbers(token)) continue;
    if (token === 'cut' || token === 'blend') { plan.cut = token === 'cut'; continue; }
    if (token === 'free' || token === 'outside') { plan.free = true; continue; }
    if (token === 'smooth') { const n = Number(tokens[i + 1]); plan.smooth = Number.isFinite(n) ? (i++, n) : 5; continue; }
    if (DIRECTIONS.includes(token)) { plan.direction ??= token; continue; }
    const known = lookup.get(token);
    if (known) {
      if (known.kind === 'focus' && known.word === 'follow' && !plan.move && token === 'follow') { plan.move = 'follow'; continue; } // ("follow" alone is the move; "follow-focus" the focus)
      if (known.kind === 'setup' && known.word === 'two' && /^three/.test(token)) plan.group = 3;
      plan[known.kind] = known.word;
      continue;
    }
    // Anything else is somebody (or the ball, or a point).
    const who = /^pt(\d+)$/.test(token) ? points[+token.slice(2)] : token.replace(/^@/, '');
    if (join === 'to') plan.to = who;
    else if (join === 'on') plan.on = who;
    else if (join === 'from') plan.from = who;
    else if (join === 'at') plan.at = who;
    else if (join === 'focus') plan.focusOn = who;
    else plan.subjects.push(who);
    join = null;
  }
  return plan;
}

const said = (who) => (Array.isArray(who) ? `(${who.join(', ')})` : who === 'ball' ? 'ball' : `@${who}`);
const range = (a, unit = '', pre = '') => (a.length > 1 ? `${pre}${a[0]}>${pre}${a[1]}${unit}` : `${pre}${a[0]}${unit}`);
// A plan (or a line) → its canonical line.
export function canonical(line) {
  const p = typeof line === 'string' ? parse(line) : line, out = [];
  if (p.move) out.push(p.move);
  if (p.setup && p.setup !== 'single') out.push(p.group === 3 && p.setup === 'two' ? 'three' : p.setup);
  if (p.size) out.push(p.size);
  if (p.angle) out.push(p.angle);
  if (p.side) out.push(p.side);
  if (p.direction) out.push(p.direction);
  const [first, ...rest] = p.subjects;
  if (first != null) out.push(said(first));
  for (const r of rest) out.push('and', said(r));
  if (p.to != null) out.push('>', said(p.to));
  if (p.on != null) out.push('on', said(p.on));
  if (p.from != null) out.push('from', said(p.from));
  if (p.at != null) out.push('at', said(p.at));
  if (p.focusOn != null) out.push('focus', said(p.focusOn));
  if (p.focus) out.push(p.focus);
  if (p.lens) out.push(range(p.lens, 'mm'));
  if (p.stop) out.push(range(p.stop, '', 'f/'));
  if (p.rig) out.push(p.rig);
  if (p.smooth != null) out.push('smooth', String(p.smooth));
  if (p.degrees != null) out.push(`${p.degrees}°`);
  if (p.metres != null) out.push(`${p.metres}m`);
  if (p.seconds != null) out.push(`${p.seconds}s`);
  if (p.free) out.push('free');
  if (p.cut != null) out.push(p.cut ? 'cut' : 'blend');
  return out.join(' ');
}

const RAD = Math.PI / 180;
const flat = (a, b) => Math.hypot(b.x - a.x, b.z - a.z);
const xyz = (p) => [p.x, p.y, p.z];
const isPoint = (who) => Array.isArray(who);
const place = (who, find) => (isPoint(who) ? { x: who[0], y: who[1], z: who[2], yaw: 0, thing: true } : find(who) && { ...find(who), thing: who === 'ball' });
const handle = (who) => (isPoint(who) ? who : who);

// 🎬 A line (or a plan) → a camera.mjs shot, against where everyone stands
// now (`find`), and where the camera was (`previous`, for a rack or a pan
// that keeps its place). Null while somebody it names is not here yet.
export function settle(line, find, previous = null, { within } = {}) {
  const p = typeof line === 'string' ? parse(line) : line;
  const names = [...p.subjects, p.to, p.on, p.focusOn].filter((w) => w != null);
  const at0 = Object.fromEntries(names.map((w) => [String(w), place(w, find)]));
  if (names.some((w) => !at0[String(w)])) return null;
  const move = p.move || 'still', setup = p.setup || 'single';
  const seconds = p.seconds ?? MOVES[move]?.seconds ?? 0;
  const shot = { words: canonical(p), seconds, ease: move === 'crash' ? 'out' : 'inOut', within: p.free || setup === 'establishing' || p.size === 'els' ? false : within };
  const subject = p.subjects[0] ?? p.on ?? p.to;
  // A rack, pan, whip or zoom with no size keeps the camera where it was.
  const keep = previous && !p.size && !p.from && setup === 'single' && ['still', 'pan', 'whip', 'zoom', 'crash'].includes(move) && (p.focus === 'rack' || move !== 'still' || subject == null);
  if (keep) {
    Object.assign(shot, { kind: 'still', at: xyz(previous.base ?? previous), yaw: previous.base?.yaw ?? previous.yaw, pitch: previous.base?.pitch ?? previous.pitch,
      focalLength: previous.focalLength, aperture: previous.aperture });
  }
  if (subject == null && !keep) return null;
  const S = subject != null ? at0[String(subject)] : null;
  const size = SIZES[p.size || (setup === 'insert' ? 'ecu' : setup === 'establishing' ? 'els' : setup === 'two' ? 'ms' : 'mcu')];
  const lens = p.lens?.[0] ?? (setup === 'pov' ? 28 : setup === 'snorricam' ? 18 : size.lens);
  const stop = p.stop?.[0] ?? FOCUS[p.focus]?.stop ?? (setup === 'pov' ? 2.8 : size.stop);
  shot.focalLength ??= lens;
  shot.aperture ??= stop;
  if (p.lens?.[1]) shot.focalLengthTo = p.lens[1];
  if (p.stop?.[1]) shot.apertureTo = p.stop[1];
  if (S && !keep) {
    // How much the frame holds at the subject, and what it aims at: a person's eyes a third down from the top.
    const height = size.height * (S.thing ? 2.4 : 1);
    const centre = S.thing ? S.y : Math.max(S.y - height / 6, S.y * 0.5);
    const lookY = centre - S.y;
    const dist = p.metres ?? (height * lens) / 24;
    const angle = ANGLES[p.angle] || ANGLES.eye;
    const sideTurn = (SIDES[p.side] || SIDES.quarter).turn * (p.side === 'profile' && p.direction === 'right' ? -1 : 1);
    const bearing = ((S.yaw || 0) + (S.thing ? 0 : sideTurn)) * RAD;
    let rise = angle.rise ?? 0, camY, horiz;
    if (angle.ground != null) { camY = angle.ground; horiz = Math.sqrt(Math.max(0.01, dist * dist - (centre - camY) ** 2)); }
    else if (rise) { camY = Math.max(0.25, centre + dist * Math.sin(rise * RAD)); horiz = dist * Math.cos(rise * RAD); }
    else { camY = Math.max(centre, S.y - 0.1); horiz = dist; }
    const spot = (h, y = camY, b = bearing) => [S.x + Math.sin(b) * h, y, S.z + Math.cos(b) * h];
    const aimAt = { x: S.x, y: centre, z: S.z };
    let at = p.from != null ? (isPoint(p.from) ? p.from : xyz(at0[String(p.from)])) : spot(horiz);
    Object.assign(shot, { kind: 'still', at, look: handle(subject), lookY });
    if (setup === 'two') {
      const people = [S, ...p.subjects.slice(1).map((w) => at0[String(w)])];
      const mid = { x: people.reduce((s, q) => s + q.x, 0) / people.length, y: S.y, z: people.reduce((s, q) => s + q.z, 0) / people.length };
      const across = Math.max(...people.map((q) => flat(mid, q))) * 2 + 1.3;
      const h2 = Math.max(height, (across * 9) / 16), d2 = p.metres ?? (h2 * lens) / 24, c2 = Math.max(S.y - h2 / 6, S.y * 0.5);
      const [a, b] = [people[0], people.at(-1)], nx = -(b.z - a.z), nz = b.x - a.x, facing = people.reduce((s, q) => [s[0] + Math.sin((q.yaw || 0) * RAD), s[1] + Math.cos((q.yaw || 0) * RAD)], [0, 0]);
      const sign = nx * facing[0] + nz * facing[1] >= 0 ? 1 : -1, n = Math.hypot(nx, nz) || 1;
      at = p.from != null ? at : [mid.x + (sign * nx / n) * d2, Math.max(c2, S.y - 0.1), mid.z + (sign * nz / n) * d2];
      Object.assign(shot, { at, look: [mid.x, c2, mid.z], lookY: 0, focusOn: [mid.x, c2, mid.z] });
    } else if (setup === 'ots' && p.on != null) {
      // Past one shoulder of the near one, onto the far one's face.
      const B = at0[String(p.on)], ux = (S.x - B.x) / (flat(S, B) || 1), uz = (S.z - B.z) / (flat(S, B) || 1), hand = p.direction === 'left' ? -1 : 1;
      at = [S.x + ux * 0.55 - uz * 0.32 * hand, S.y + 0.03, S.z + uz * 0.55 + ux * 0.32 * hand];
      Object.assign(shot, { at, look: handle(p.on), lookY: -0.13, focusOn: handle(p.on), focalLength: p.lens?.[0] ?? 50 });
    } else if (setup === 'pov') {
      Object.assign(shot, { kind: 'follow', who: handle(subject), back: -0.12, up: 0, side: 0, smooth: p.smooth ?? 9, look: p.on != null ? handle(p.on) : undefined, lookY: 0, ahead: p.on != null ? undefined : 6 });
      delete shot.at;
    } else if (setup === 'snorricam') {
      Object.assign(shot, { kind: 'follow', who: handle(subject), back: -0.75, up: -0.08, side: 0, lookY: -0.08 });
      delete shot.at;
    }
    if (p.at != null) Object.assign(shot, { look: isPoint(p.at) ? p.at : handle(p.at), lookY: 0 });
    const there = { x: shot.at?.[0], y: shot.at?.[1], z: shot.at?.[2] };
    // The moves.
    if (move === 'push' || move === 'pull') {
      const back = (q, f) => q.map((v, i) => [aimAt.x, aimAt.y, aimAt.z][i] + (v - [aimAt.x, aimAt.y, aimAt.z][i]) * f);
      const far = back(shot.at, p.metres ? 1 + 2 / Math.max(1, dist) : 1.6);
      Object.assign(shot, { kind: 'move', from: move === 'push' ? far : shot.at, to: move === 'push' ? shot.at : far });
      delete shot.at;
    } else if (move === 'truck') {
      const toward = aim(there, aimAt), side = (toward.yaw + (p.direction === 'left' ? 90 : -90)) * RAD, span = Math.max(1.5, dist * 0.6);
      const off = (f) => [there.x + Math.sin(side) * span * f, there.y, there.z + Math.cos(side) * span * f];
      Object.assign(shot, { kind: 'move', from: off(-0.5), to: off(0.5), yaw: toward.yaw, pitch: toward.pitch, focusOn: handle(subject) });
      delete shot.look; delete shot.at;
    } else if (move === 'crane') {
      const lift = Math.max(1.2, dist * 0.5), low = Math.max(0.3, there.y - lift * 0.4), high = there.y + lift;
      const [a, b] = p.direction === 'down' ? [high, low] : [low, high];
      Object.assign(shot, { kind: 'move', from: [there.x, a, there.z], to: [there.x, b, there.z] });
      delete shot.at;
    } else if (move === 'pan' || move === 'whip') {
      if (p.to != null) shot.lookTo = handle(p.to);
      else {
        const from = aim(there, aimAt), by = p.degrees ?? 45;
        Object.assign(shot, { yaw: from.yaw, pitch: from.pitch, yawTo: from.yaw + (p.direction === 'right' ? -by : by), focusOn: handle(subject) });
        delete shot.look;
      }
    } else if (move === 'tilt') {
      const feet = aim(there, { x: S.x, y: 0.15, z: S.z }), face = aim(there, aimAt);
      const [a, b] = p.direction === 'down' ? [face, feet] : [feet, face];
      Object.assign(shot, { yaw: a.yaw, pitch: a.pitch, pitchTo: b.pitch, focusOn: handle(subject) });
      delete shot.look;
    } else if (move === 'zoom' || move === 'crash') {
      const f = p.direction === 'out' ? 1 / 2.2 : move === 'crash' ? 3.5 : 2.2;
      if (!p.lens?.[1]) shot.focalLengthTo = Math.round(shot.focalLength * f);
    } else if (move === 'vertigo') {
      const [f0, f1] = p.lens?.length > 1 ? p.lens : p.direction === 'in' ? [85, 24] : [24, 85];
      const d0 = (height * f0) / 24, d1 = (height * f1) / 24;
      Object.assign(shot, { kind: 'move', from: spot(d0), to: spot(d1), focalLength: f0, focalLengthTo: f1 });
      delete shot.at;
    } else if (move === 'arc' || move === 'orbit') {
      const sweep = (p.degrees ?? 90) * (p.direction === 'right' ? -1 : 1);
      Object.assign(shot, { kind: 'orbit', around: handle(subject), radius: Math.max(0.6, horiz), height: camY, phase: bearing / RAD, lookY },
        move === 'arc' ? { sweep } : { period: (p.seconds ?? 10) * (p.direction === 'right' ? -1 : 1), seconds: 0 });
      delete shot.at; delete shot.look;
    } else if (move === 'follow' || move === 'lead' || move === 'track') {
      const s = p.direction === 'right' ? -1 : 1;
      Object.assign(shot, { kind: 'follow', who: handle(subject), up: camY - S.y, lookY, smooth: p.smooth ?? 5 },
        move === 'follow' ? { back: horiz, side: 0.35 * s } : move === 'lead' ? { back: -horiz, side: 0.3 * s } : { back: 0, side: horiz * s });
      delete shot.at; delete shot.look;
    }
  }
  // Focus.
  if (p.focus === 'rack' && p.to != null) {
    Object.assign(shot, { focusOn: handle(subject), focusOnTo: handle(p.to) });
    if (move === 'still') { shot.seconds = p.seconds ?? 0.8; delete shot.lookTo; }
  }
  if (p.focusOn != null) shot.focusOn = handle(p.focusOn);
  if (p.focus === 'soft') Object.assign(shot, { focusDistance: 0.3, focusOn: undefined });
  if (p.focus === 'hunt') shot.autofocus = true;
  if (shot.focusOn === undefined) delete shot.focusOn;
  if (!shot.focusOn && !shot.look && S && !shot.focusDistance) shot.focusOn = handle(subject);
  // Angle, rig and the operator's hands.
  const dutch = ANGLES[p.angle]?.roll;
  if (dutch) shot.roll = (p.degrees ?? dutch) * (p.direction === 'right' ? -1 : 1);
  if (p.rig === 'handheld') shot.shake = 1;
  if (p.rig === 'steadicam') shot.float = 1;
  if (p.smooth != null) shot.smooth = p.smooth;
  if (shot.seconds === 0) delete shot.seconds;
  for (const key of Object.keys(shot)) if (shot[key] === undefined) delete shot[key];
  return shot;
}
