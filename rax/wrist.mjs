import { isSchemeDrone, isThreat, trainerRows } from './drone-training.mjs';
import { groundContacts } from './enemies.mjs';
import { AXIS, mapIconSquares } from './symbols.mjs';
// ⌚ The screen on the wrist (2026-11-29, @jeffrey: "i dont see the wrist
// watch like within the world it sort of blacks out … i want it to be like a
// screen on the wrist that LODs on closeup"). Every body wears a small screen
// on its left forearm, just above the wrist. It is a grid of pixels drawn as
// a standing screen's is (view.mjs gridModel), and how fine that grid is goes
// by how far the eye is from it (screen-lod.mjs, scaled from a screen four
// metres wide to this one): a few squares across a room, the tape or the time
// read plainly with the wrist brought up to the eye.
//
// What it shows: the time, and for the body that wears it the last tape it
// kept, played over and over as a map from above (who stood where, and the
// heads coming). Gone in to (R, or RB on a pad with nothing to lock), the arm
// comes up into the forward view, with the room visible behind it. The
// tape plays there, on the wrist's own face, as the room it was taken in: the
// tape's world is drawn a second time from the tape's own camera, cut to the
// face's four corners and laid on it (insetTriangles), with the room that is
// there now still all round it (2026-11-30, @jeffrey: "the wrist watch doesnt
// show the world outside ... make it diagetic"). Nothing is painted over the
// world and the world is never changed for the tape's.
//
// This file is what can be worked out without a card: where the screen is on
// the arm and which way it faces, where the eye stands to read it, how fine
// its grid is, and its pixels.
import { paintRozWallpaper, rozFrame } from './roz-wallpaper.mjs';
import { SCREEN_SPAN, screenDetail, screenRows } from './screen-lod.mjs';
import { painter, pointerEvent } from './panel.mjs'; // 🧩 (the menu's piece paints and is pointed at as a world panel's is)

// (Metres. `back`: how far up the forearm from the wrist its middle is.
// `proud`: how far its face stands off the forearm's own middle line. `eye`:
// how far off the eye stands, gone in to it. `fill`: how much of the picture,
// the longer way, its face then takes: most of it, with the room still seen
// all round.)
// (`proud` is more than the forearm and the band are from the bone's line to their corners: both are square in section (the band 0.118 by 0.124, so 0.086 to a corner), and the face is not turned with them, so at 0.066 a corner of each came up through the face and lay across it: 2026-11-29.)
export const WRIST = { w: 0.12, h: 0.0675, back: 0.09, proud: 0.094, eye: 0.3, fill: 0.8 };
// The coarsest grid on which a tape is the room itself, drawn small (below): on a coarser one, farther off, it is the map.
export const TAPE_COLS = 64;

const unit = (v) => { const l = Math.hypot(v[0], v[1], v[2]) || 1; return [v[0] / l, v[1] / l, v[2] / l]; };

// Where the screen is and how it is turned, from the arm as it is drawn:
// `elbow` and `wrist` are the forearm's ends, `head` the wearer's own eye,
// `left` the way out from its left side (level), and `raise` how far the arm
// has come up, 0 to 1. Hanging, the face looks out from the body's side;
// raised, it looks at the wearer's eye. `on` is the point of the forearm it
// sits over, `n` the way its face looks, and `yaw` and `pitch` turn a model
// that faces -z (gridModel's) to look that way (project.mjs draw).
export function wristPose({ elbow, wrist, head, left, raise = 0 }) {
  const along = unit([elbow[0] - wrist[0], elbow[1] - wrist[1], elbow[2] - wrist[2]]);
  const on = [wrist[0] + along[0] * WRIST.back, wrist[1] + along[1] * WRIST.back, wrist[2] + along[2] * WRIST.back];
  const out = unit(left), up = unit([head[0] - on[0], head[1] - on[1], head[2] - on[2]]), k = Math.max(0, Math.min(1, raise));
  let n = unit([out[0] + (up[0] - out[0]) * k, out[1] + (up[1] - out[1]) * k, out[2] + (up[2] - out[2]) * k]);
  // (Never straight up or down: a face that looks along the sky has no level edge to stand on.)
  // 📐 The face lies on the forearm: it looks square off the bone, as near to the wearer's eye as that allows. (It looked straight at the eye until 2026-11-29, whatever the bone's slope: the forearm comes up to the chest at a slope of a half, so the bone ran up through the face's own plane toward the wrist, and the sleeve and the band stood over half the face.)
  const dot = n[0] * along[0] + n[1] * along[1] + n[2] * along[2];
  if (Math.abs(dot) < 0.95) n = unit([n[0] - along[0] * dot, n[1] - along[1] * dot, n[2] - along[2] * dot]);
  if (Math.hypot(n[0], n[2]) < 0.2) n = unit([n[0] + out[0] * 0.25, n[1], n[2] + out[2] * 0.25]);
  const level = Math.hypot(n[0], n[2]);
  return { x: on[0] + n[0] * WRIST.proud, y: on[1] + n[1] * WRIST.proud, z: on[2] + n[2] * WRIST.proud, on, n, yaw: Math.atan2(-n[0], -n[2]), pitch: Math.atan2(n[1], level) };
}
// The mitten extends along local +Y. The wrist meets the rounded base of
// its cuff, 14 cm below and 3.5 cm behind the mesh origin (view.mjs softHand).
export const HAND = { x: [-0.08, 0.09], y: [-0.18, 0.15], z: [-0.1, 0.075] };
export function wristHand({ elbow, wrist }) {
  const dx = wrist[0] - elbow[0], dy = wrist[1] - elbow[1], dz = wrist[2] - elbow[2];
  const yaw = Math.atan2(dx, dz), pitch = Math.atan2(Math.hypot(dx, dz), dy);
  // Apply the same pitch-then-yaw transform as the mesh, keeping its cuff
  // centered on the solved wrist even when the arm swings or the watch rises.
  const cuffY = -0.14 * Math.cos(pitch) + 0.035 * Math.sin(pitch);
  const cuffZ = -0.14 * Math.sin(pitch) - 0.035 * Math.cos(pitch);
  return { x: wrist[0] - cuffZ * Math.sin(yaw), y: wrist[1] - cuffY,
    z: wrist[2] - cuffZ * Math.cos(yaw), yaw, pitch };
}
// 💪 Where the left hand is brought to be read, and which way its elbow is
// held: across in front of the chest, the elbow out and low. `body`: x and z,
// `base` its feet, `eyeHeight`, `ahead` and `right` its level ways ({ x, z }).
export function readingArm({ x, z, base, eyeHeight, ahead, right }) {
  return { to: [x + ahead.x * 0.42 - right.x * 0.05, base + eyeHeight - 0.38, z + ahead.z * 0.42 - right.z * 0.05], pole: [-right.x, -0.5, -right.z] };
}
// 🏃 The pose is found as the arm is drawn, which is after the eye is placed:
// the eye of one frame reads the wrist of the frame before. Standing, they
// are the same. Running, the body has gone on by then (eight centimetres a
// frame, on a face twelve wide) and turned, and the face slid off the middle
// and stood at an angle. So the pose is kept with where its body was and how
// it was turned (`from`: x, y, z, yaw in degrees), and is carried to where
// the body is now (`me`) before the eye goes by it.
export function carried(pose, from, me) {
  if (!from || !me) return pose;
  const d = (((me.yaw || 0) - (from.yaw || 0)) * Math.PI) / 180, c = Math.cos(d), s = Math.sin(d);
  const spin = ([vx, vy, vz]) => [vx * c + vz * s, vy, -vx * s + vz * c];
  const at = (px, py, pz) => { const [rx, ry, rz] = spin([px - from.x, py - from.y, pz - from.z]); return [me.x + rx, me.y + ry, me.z + rz]; };
  const [x, y, z] = at(pose.x, pose.y, pose.z), n = spin(pose.n);
  return { ...pose, x, y, z, on: at(pose.on[0], pose.on[1], pose.on[2]), n, yaw: Math.atan2(-n[0], -n[2]), pitch: Math.atan2(n[1], Math.hypot(n[0], n[2])) };
}
// 📋 The wrist's menu (2026-11-29, @jeffrey: "the replay cam when dying … needs to be on wrist too … after respawn"): a row of buttons along the foot of the face, pressed with its pointer. Each is placed by its share of the face (x and y from -1 to 1, y up), so the page that hit-tests the pointer and the view that draws them agree. `items`: [{ id, label }].
export const wristApps = [{ id: 'clock', label: 'Clock' }, { id: 'xyz', label: 'XYZ' }, { id: 'radio', label: 'Radio' }];
export function wristRadioRows(stations, selected) {
  const rows = [{ id: 'volume-down', label: 'vol -', x0: .03, x1: .46, y0: -.46, y1: -.15 },
    { id: 'volume-up', label: 'vol +', x0: .49, x1: .92, y0: -.46, y1: -.15 }];
  for (const [i, station] of stations.entries()) {
    const x0 = i % 2 ? .03 : -.92, y1 = i < 2 ? .18 : -.15;
    rows.push({ id: 'tune:' + station.id, label: station.label, selected: station === selected,
      x0, x1: x0 + .89, y1, y0: y1 - .31 });
  }
  return rows;
}
export function wristXYZ(p, compact = false) {
  return ['x','y','z'].map(axis => Number.isFinite(p?.[axis])
    ? compact ? String(Math.round(p[axis])) : p[axis].toFixed(1) : '–');
}
export function wristTheme(daylight, cloud, underwater) {
  if (underwater) return 'water';
  const light = daylight * (1 - .55 * (cloud || 0));
  return light > .50 ? 'day' : light > .065 ? 'twilight' : 'night';
}
const watchColors = {
  day: { ground:0xf8f2e3, text:0x15202a, dim:0x49515b, axes:[0xa02c32,0x1d6333,0x26589a] },
  twilight: { ground:0x2a1b26, text:0xfff2d5, dim:0xd3ada5 },
  water: { ground:0x08232b, text:0xeafff6, dim:0x9ebfc0 },
  night: { ground:0x10203a, text:0xdff3ff, dim:0xb3c2d1 },
};
export function wristMenu(items) {
  const n = items.length, gap = n >= 5 ? 0.04 : 0.08, w = n ? (1.84 - gap * (n - 1)) / n : 0;
  return items.map((it, k) => ({ ...it, x0: -0.92 + k * (w + gap), x1: -0.92 + k * (w + gap) + w, y0: -0.92, y1: -0.5 }));
}
// Which of them the pointer is on, or null.
export const wristHit = (buttons, at) => (at && buttons.find((b) => at.x >= b.x0 && at.x <= b.x1 && at.y >= b.y0 && at.y <= b.y1)) || null;

// 📋 The scores tab's list (view.mjs): everyone the server keeps (scores.mjs), and whoever is
// seated in this room now, whether or not the server has said so yet. `kept`:
// its rows() as they came; `here`: [{ name, k, d, color, own }], the room's own.
// Someone here is drawn in their seat's colour, and their counts are never
// fewer than what this room has seen of them.
export function scoreList(kept, here = []) {
  const byName = new Map(), rows = [];
  for (const [name, k, d, at] of kept || []) if (typeof name === 'string') byName.set(name.toLowerCase(), { name, k: k | 0, d: d | 0, at: Number(at) || 0 });
  for (const h of here) {
    const p = byName.get(h.name.toLowerCase());
    const row = { name: h.name, k: Math.max(p?.k || 0, h.k), d: Math.max(p?.d || 0, h.d), at: Infinity, color: h.color, own: h.own };
    if (h.name === 'guest') rows.push(row); // (a guest with no name is only ever the room's own row)
    else byName.set(h.name.toLowerCase(), row);
  }
  return [...byName.values(), ...rows].sort((a, b) => b.k - a.k || b.at - a.at || a.d - b.d);
}
// 🧩 The wrist's menu is a piece of its own (2026-11-29, @jeffrey: "the wrist can run an ac piece dedicated for the in wrist menus … it's like we have menu system there"). It is shaped as an AC piece is (panel.mjs): `boot`, `paint({ wipe, ink, write, box, screen, text })` and `act({ event, screen })`, and it is painted on the face's own grid of pixels, so the menu is part of the screen on the arm and is seen in the room with it, not laid over the picture. The page says what it is to show (`set`: the tabs, the open one, and the scores and the time) and hears what is pressed (`press(id)`); what a press does is the page's (client.mjs). Its pointer is AC's: `move`, `touch` and `lift` at a pixel of the grid named by `screen`, which may be any size, since everything in it is placed by its share of the face (wristMenu's).
// The coarsest grid the menu is painted on: on a coarser one, the wrist not yet up to the eye, the face is the plain one (the time, or the tape's map).
export const WRIST_MENU_COLS = 128;
export const RAISED_MENU_COLS = 384;
// The grid the page's pointer events are said on (any will do; this is the finest the face has).
export const WRIST_EVENTS = { width: 256, height: 144 };
const rgbOf = (n) => [(n >> 16) & 255, (n >> 8) & 255, n & 255];
// The four round-ended cyan strokes and white hotspot of AC's precise.svg,
// on the wrist's pixel grid. Each span is [left, top, width, height].
const CURSOR_ARMS = [
  [-1, -5, 3, 2], [0, -6, 1, 4], [-1, 4, 3, 2], [0, 3, 1, 4],
  [-5, -1, 2, 3], [-6, 0, 4, 1], [4, -1, 2, 3], [3, 0, 4, 1],
];
const CURSOR_DOT = [[0, -1, 1, 1], [-1, 0, 3, 1], [0, 1, 1, 1]];
export function wristCrosshair(pressure, rect) {
  for (const spans of [CURSOR_ARMS, CURSOR_DOT]) {
    for (const [x, y, w, h] of spans) rect(x - 1, y - 1, w + 2, h + 2, 0x10131c, true);
  }
  for (const [x, y, w, h] of CURSOR_ARMS) rect(x, y, w, h, 0x00ffff, false);
  const fill = Math.round(Math.max(0, Math.min(1, pressure)) * 3);
  for (const [x, y, w, h] of CURSOR_DOT) rect(x, y, w, h, y >= 2 - fill ? 0x22dcbc : 0xffffff, false);
}
// Raise the forearm into the middle of the viewport. Magnification expands it around the
// selected pixel so the pointer stays on the same control.
export function raisedWrist(eye, forward, right, up, sx, sy, magnification = 1, cursor = null, frame = null) {
  // Bring the glass inside the bend of the raised upper arm. Its projected
  // size is set below, independently of this distance.
  const depth = frame?.depth ?? 0.10;
  // 🎯 In the middle of the view, as large as it fits (2026-11-30, @jeffrey: "center it on viewport so its more visible … rather than the top left"): up to nine tenths of the width and seven tenths of the height, so it is always whole on the screen.
  const base = Math.min((sx > sy ? 0.9 : 0.86) * 2 * depth / (sx * WRIST.w), 0.7 * 2 * depth / (sy * WRIST.h));
  const maxScale = frame ? Math.min(frame.w * depth / (sx * (WRIST.w + 0.014)), frame.h * depth / (sy * (WRIST.h + 0.014))) : Infinity;
  const scale = frame ? maxScale * 0.98 : base;
  const mag = Math.min(Math.max(1, Math.min(2.2, magnification)), maxScale / scale);
  let dx = -(cursor?.x || 0) * (mag - 1) * scale * WRIST.w / 2;
  let dy = -(cursor?.y || 0) * (mag - 1) * scale * WRIST.h / 2;
  if (frame) {
    // Clamp the entire casing, including when zooming at a corner of the glass.
    const slackX = Math.max(0, (frame.w * depth / sx - scale * mag * (WRIST.w + 0.014)) / 2);
    const slackY = Math.max(0, (frame.h * depth / sy - scale * mag * (WRIST.h + 0.014)) / 2);
    dx = frame.x * depth / sx + Math.max(-slackX, Math.min(slackX, dx));
    dy = frame.y * depth / sy + Math.max(-slackY, Math.min(slackY, dy));
  }
  const center = [eye.x, eye.y, eye.z].map((v, i) => v + depth * forward[i] + dx * right[i] + dy * up[i]);
  // The casing grows with the face. Mount the forearm behind its back.
  const on = center.map((v, i) => v + (WRIST.proud + 0.042 * scale * mag) * forward[i]);
  return { center, scale: scale * mag, elbow: on.map((v, i) => v - (0.28 - WRIST.back) * right[i]), wrist: on.map((v, i) => v + WRIST.back * right[i]) };
}
// Eight small warning lights around the watch face. Each carries the nearest
// contact in its sector, measured in 3D, with front at twelve o'clock.
// (`reach`: how far off a head is heard, 14 m; 🎧 further in headphones, phones.mjs PHONES.reach, each light's steps and `nearest` stretched with it, so the beeps quicken sooner.)
export function wristThreats(wearer, heads, yaw=wearer?.yaw || 0, reach=14, training=null) {
  let lights=0, nearest=Infinity;
  const step=reach/14;
  if (wearer) for (const [,x,y,z,,kind] of heads || []) {
    if (!isThreat(kind,training)) continue;
    const dx=x-wearer.x,dy=y-wearer.y,dz=z-wearer.z, distance=Math.hypot(dx,dy,dz)/step;
    if (!(distance<14)) continue;
    nearest=Math.min(nearest,distance);
    const turn=yaw*Math.PI/180-Math.atan2(dx,dz);
    const sector=(Math.round(turn*4/Math.PI)+8)&7, shift=sector*2;
    const level=distance<4 ? 3 : distance<8 ? 2 : 1;
    if (level>((lights>>>shift)&3)) lights=(lights&~(3<<shift))|(level<<shift);
  }
  return {lights,nearest:Number.isFinite(nearest)?nearest:null};
}
const warningPositions=[[.5,0],[.78,0],[1,.5],[.78,1],[.5,1],[.22,1],[0,.5],[.22,0]];
const WRIST_TABS = {
  front: [0x61e8f4, [14, 17, 21, 17, 14]],
  radio: [0xffce83, [1, 2, 31, 21, 31]],
  orbit: [0xb59bff, [3, 13, 21, 22, 24]],
  replay: [0xff9381, [8, 12, 14, 12, 8]],
  scores: [0xc1f38d, [4, 4, 5, 21, 21]],
  history: [0xf3a6d8, [4, 14, 20, 10, 4]],
  time: [0x61e8f4, [14, 21, 23, 17, 14]],
};
// The wrist pixel font has straight punctuation and unaccented Latin glyphs.
function trackText(value) {
  return (value || '').normalize('NFD').replace(/[\u0300-\u036f]/g, '')
    .replace(/[‘’]/g, "'").replace(/[“”]/g, '"').replace(/[–—]/g, '-');
}
export function wristPiece({ press = () => {}, hover = () => {} } = {}) {
  // `items`: [{ id, label }]; `tab`: the open one's id; `scores`: [{ name, k, d, color, own }] or null; `face`: the wrist's own picture (paintWrist's, for the replay tab's map); `time`: { h, m }.
  // `scoresOf`: whose they are, the list's heading ('room', or 'rax' for everyone the server keeps); `scorePage`: which page of them is open (it goes round: past the last is the first).
  let data = { items: [], tab: null, scores: null, face: null, time: null }, buttons = [], at = null, down = null, hovered = null, scoresSig = '';
  const share = (e, screen) => (e.x < 0 || e.y < 0 ? null : { x: (e.x / screen.width) * 2 - 1, y: 1 - (e.y / screen.height) * 2 });
  return {
    set(next) {
      // (The list may be everyone who has been here: its word is made when the list is another one, not on every frame.)
      if ('scores' in next && next.scores !== data.scores) scoresSig = (next.scores || []).map((r) => `${r.name}${r.k}/${r.d}`).join(';');
      data = { ...data, ...next }; if (next.items || next.rows) buttons = [...wristMenu(data.items), ...(data.rows || [])]; return this;
    },
    // The buttons as they are laid now, with the open one (`on`) and the one under the pointer (`over`).
    get buttons() { return buttons.map((b) => ({ ...b, on: b.id === data.tab || !!b.selected, over: !!wristHit([b], at) })); },
    get pointer() { return at; },
    // What its picture depends on, as a word: the face is made again only when this changes.
    sig: (now = performance.now()) => `${data.theme || 'night'}|${data.tab === 'radio' ? rozFrame(now)+':'+(data.warningLights||0) : ''}|${data.playback || ''}|${data.radioStatus || ''}|${data.radioWave?.revision || 0}|${data.radioNow ? (data.radioNow.loading ? 'loading' : data.radioNow.title || '') + '/' + (data.radioNow.artist || '') : ''}|${data.caption || ''}|${!!data.overlayCursor}|${data.tab}|${data.tab === 'xyz' ? data.xyz?.join(',') : ''}|${buttons.map((b) => b.id + b.label + (b.selected ? '*' : '')).join(',')}|${data.overlayCursor ? wristHit(buttons, at)?.id || '-' : at ? `${at.x.toFixed(2)},${at.y.toFixed(2)}` : '-'}|${down}|${data.time ? `${data.time.h}:${data.time.m}` : ''}|${scoresSig}|${data.tab === 'scores' ? `${data.lifetimeDeaths ?? ''}/${data.scoresOf || ''}/${data.scorePage || 0}` : ''}|${data.tab === 'replay' && data.face?.kind === 'tape' ? data.face.progress?.toFixed(2) : ''}`,
    boot() { buttons = wristMenu(data.items || []); },
    paint({ wipe, ink, write, box, screen, text }) {
      const W = screen.width, H = screen.height, px = (fx) => ((fx + 1) / 2) * W, py = (fy) => ((1 - fy) / 2) * H, size = Math.max(1, Math.round(W / 175)), lh = text.height(size) + 2 * size;
      const palette = watchColors[data.theme] || watchColors.night;
      const light = data.theme === 'day';
      const bodyInk = color => color === PALE ? palette.text : color === 0x8b90a0 || color === 0x9aa0b0 ? palette.dim : light && [0xffe066,0xffd485].includes(color) ? 0x70431a : color;
      const words = (color, value, x, y, scale = size) => ink(...rgbOf(color)).write(value, { x, y, size: scale });
      const foot = Math.floor(py(-0.46));
      wipe(...rgbOf(palette.ground));
      if (data.tab === 'radio') {
        paintRozWallpaper(screen);
        if (data.theme && data.theme !== 'night') ink(...rgbOf(palette.ground), light ? 233 : 165).box(0, 0, W, H);
      }
      // 🕰️ The time, small, at the top right: a watch is still a watch with its menu up.
      if (data.time && data.tab !== 'clock' && data.tab !== 'xyz' && !(data.tab === 'scores' && Number.isFinite(data.lifetimeDeaths)) && data.tab !== 'history' && data.tab !== 'front' && data.tab !== 'orbit' && !data.playback) { const t = `${String(data.time.h).padStart(2, '0')}:${String(data.time.m).padStart(2, '0')}`; words(palette.dim, t, W - text.width(t, size) - 4, 3); }
      const title = (label, color = 0xffe066) => words(bodyInk(color), label, 4, 3);
      if (data.tab === 'xyz') {
        const values = data.xyz || wristXYZ(null), axes = palette.axes || [AXIS.x, AXIS.y, AXIS.z];
        const label = values.join(',');
        const scale = Math.max(1, Math.min(Math.floor((W*.94) / text.width(label)), Math.floor(foot*.72 / text.height())));
        let x = Math.round((W-text.width(label,scale))/2);
        const y = Math.round((foot-text.height(scale))/2);
        values.forEach((value, i) => {
          if (i) { words(palette.dim, ',', x, y, scale); x += text.width(',',scale)+scale; }
          words(axes[i], value, x, y, scale);
          x += text.width(value,scale)+scale;
        });
      } else if (data.tab === 'clock') {
        const clock = [data.time?.h || 0, data.time?.m || 0].map(v => String(v).padStart(2, '0')).join(':');
        const scale = Math.max(1, Math.min(Math.floor(H * .31 / text.height()), Math.floor(W * .82 / text.width(clock))));
        words(palette.text, clock, Math.round((W - text.width(clock, scale)) / 2), Math.round(.06 * H), scale);
      } else if (data.tab === 'scores') {
        // 📑 Kills and deaths, most kills first, this body's own line in white. The list is everyone who has been in rax (2026-12-06, @jeffrey: "why doesnt scores show all users who have been in rax"; it was the six best of the bodies seated in this room), so it is in pages: as many lines as the face holds, the page and how many there are beside the heading, and the tab pressed again turns to the next (client.mjs wristAction).
        const heading = data.scoresOf || 'room';
        let rowLimit = foot, lifetime = null, right = 0;
        if (Number.isFinite(data.lifetimeDeaths)) {
          lifetime = `lifetime deaths ${data.lifetimeDeaths}`;
          right = W - 4 - text.width(lifetime, size);
        }
        const all = data.scores || [], held = () => Math.max(1, Math.floor((rowLimit - 3 - lh) / lh));
        const paged = (n) => (all.length > n ? `${heading} ${'9'.repeat(String(Math.ceil(all.length / n)).length * 2 + 1)}` : heading); // (the heading at its widest: the count's digits twice and the stroke between)
        if (lifetime && right < 8 + text.width(paged(held()), size)) { rowLimit -= lh; right = -1; }
        const per = held(), pages = Math.max(1, Math.ceil(all.length / per)), page = ((data.scorePage | 0) % pages + pages) % pages;
        title(pages > 1 ? `${heading} ${page + 1}/${pages}` : heading);
        if (lifetime) words(PALE, lifetime, right < 0 ? 4 : right, right < 0 ? rowLimit : 3);
        const rows = all.slice(page * per, page * per + per), kx = Math.floor(W * 0.66), dx = Math.floor(W * 0.83);
        if (!rows.length && 3 + 2 * lh <= rowLimit) ink(...rgbOf(0x8b90a0)).write('no scores yet', { x: 4, y: 3 + lh, size });
        rows.forEach((r, k) => {
          const y = 3 + (k + 1) * lh;
          if (y + lh > rowLimit) return;
          let name = r.name;
          while (name.length > 1 && text.width(name, size) > kx - 8) name = name.slice(0, -1);
          ink(...rgbOf(r.own ? 0xffffff : r.color ?? PALE)).write(name, { x: 4, y, size });
          ink(...rgbOf(0x7dff7a)).write(`${r.k}`, { x: kx, y, size }); ink(...rgbOf(0x8b90a0)).write('k', { x: kx + text.width(`${r.k}`, size) + 2, y, size });
          ink(...rgbOf(0xff6b6b)).write(`${r.d}`, { x: dx, y, size }); ink(...rgbOf(0x8b90a0)).write('d', { x: dx + text.width(`${r.d}`, size) + 2, y, size });
        });
      } else if (data.tab === 'replay') {
        // 📼 The death's tape as its map (who stood where, the heads coming), and what a press of the tab again does.
        title('replay');
        ink(...rgbOf(0x9aa0b0)).write('press again to play', { x: 4, y: 3 + lh, size });
        const dots = data.face?.kind === 'tape' ? data.face.dots || [] : [], top = 3 + 2 * lh, side = Math.max(4, foot - top - 3), cx = W - side / 2 - 6, cy = top + side / 2, r = Math.max(1, Math.round(W / 96));
        ink(...rgbOf(TRACK)).box(Math.floor(cx - side / 2), Math.floor(cy - side / 2), Math.floor(side), Math.floor(side), 'outline');
        for (const d of dots) {
          const x=Math.round(cx+d.x*side/2), y=Math.round(cy-d.y*side/2);
          const pen=ink(...rgbOf(d.ink ?? PALE));
          if (d.icon && mapIconSquares(d.icon,d.ink,(col,row)=>pen.box(x+(col-4)*r,y+(row-4)*r,r,r))) continue;
          const radius=(d.big ? 2 : 1)*r;
          pen.box(x-radius,y-radius,2*radius,2*radius);
        }
      } else if (data.tab === 'radio') {
        const status = data.radioStatus || 'off';
        title(status);
        const x0 = 4 + text.width(status, size) + 3 * size;
        const x1 = W - 4 - (data.time ? text.width('00:00', size) + 3 * size : 0);
        const mid = 3 + Math.floor(text.height(size) / 2), amp = Math.max(2, mid - 3);
        const lane = Math.floor((x1 - x0 - 3 * size) / 2);
        for (let ear = 0; ear < 2 && lane > 1; ear++) {
          const x = x0 + ear * (lane + 3 * size), trace = data.radioWave?.channels[ear];
          const count = Math.min(lane, trace ? trace.length / 2 : 1);
          ink(...rgbOf(light ? (ear ? 0x97376f : 0x156073) : (ear ? 0xff79cf : 0x62f9ff)));
          let last = null;
          for (let i = 0; i < count; i++) {
            let hi = 0, lo = 0;
            if (trace) {
              const bins = trace.length / 2, start = Math.floor(i * bins / count), end = Math.floor((i + 1) * bins / count);
              hi = trace[2 * start]; lo = trace[2 * start + 1];
              for (let j = start + 1; j < end; j++) { hi = Math.max(hi, trace[2 * j]); lo = Math.min(lo, trace[2 * j + 1]); }
            }
            let top = mid - Math.round(hi * amp / 15), bottom = mid - Math.round(lo * amp / 15);
            const next = Math.round((top + bottom) / 2);
            if (last !== null) { top = Math.min(last, top); bottom = Math.max(last, bottom); }
            const start = Math.floor(i * lane / count);
            box(x + start, top, Math.floor((i + 1) * lane / count) - start, bottom - top + size);
            last = next;
          }
        }
        const available = W - 8;
        const fit = value => {
          let width = 0, shown = '';
          for (const ch of value) {
            width += text.width(ch, size) + (shown ? size : 0);
            if (width > available) break;
            shown += ch;
          }
          return shown;
        };
        if (data.radioNow) {
          const name = trackText(data.radioNow.title) || (data.radioNow.loading ? 'Reading title...' : 'Title unavailable');
          let shown = fit(name);
          if (shown.length < name.length) {
            const cycle = name + '   ';
            const elapsed = Math.max(0, performance.now() - (data.radioNow.at || 0));
            const step = Math.floor(elapsed / 250) % (cycle.length + 6);
            const start = Math.max(0, step - 6);
            shown = fit(cycle.slice(start) + cycle.slice(0, start));
          }
          words(palette.text, shown, 4, 3 + lh);
        }
        const controlsTop = Math.floor(py(.10));
        const byline = data.caption || trackText(data.radioNow?.artist);
        if (byline && 3 + 2 * lh + text.height(size) <= controlsTop)
          words(bodyInk(data.caption ? 0xffd485 : 0x9aa0b0), fit(byline), 4, 3 + 2 * lh);
      } else if (data.tab === 'time') {
        title('time warp');
      }
      if (data.playback) ink(...rgbOf(0xffe066)).write(data.playback, { x: 3, y: Math.floor(H * 0.55), size });
      // 📋 The tabs along the face's foot: the open one a brighter blue, the one under the pointer yellow, its word in the middle.
      for (const b of buttons) {
        const x0 = Math.round(px(b.x0)), x1 = Math.round(px(b.x1)), y0 = Math.round(py(b.y1)), y1 = Math.round(py(b.y0)), over = wristHit([b], at), on = b.id === data.tab || b.selected;
        const tab = WRIST_TABS[b.id], accent = tab?.[0] ?? 0x61e8f4;
        const color = over ? (down === b.id ? 0xffffff : accent) : on ? 0x284955 : 0x192939;
        ink(...rgbOf(color)).box(x0, y0, x1 - x0, y1 - y0);
        ink(...rgbOf(accent)).box(x0, y0, on || over ? x1 - x0 : Math.min(5 * size, x1 - x0), size);
        if (over) ink(255, 255, 255).box(x0, y1 - size, x1 - x0, size);
        let label = b.label;
        const scale = Math.max(1, Math.min(
          Math.floor((y1 - y0 - 2) / text.height()), Math.floor((x1 - x0 - 2) / Math.max(1, text.width(label)))));
        while (label.length > 1 && text.width(label, scale) > x1 - x0 - 2) label = label.slice(0, -1);
        const icon = tab && W >= 192 && y1 - y0 >= text.height(scale) + 8 * size;
        if (icon) {
          const ix = Math.round((x0 + x1 - 5 * size) / 2), iy = Math.round((y0 + y1 - text.height(scale) - 6 * size) / 2);
          ink(...rgbOf(over ? 0x10131c : accent));
          tab[1].forEach((bits, r) => { for (let c = 0; c < 5; c++) if (bits & (16 >> c)) box(ix+c*size, iy+r*size, size, size); });
        }
        words(over ? 0x10131c : on ? accent : PALE, label, Math.round((x0 + x1 - text.width(label, scale)) / 2),
          Math.round((y0 + y1 - text.height(scale) + (icon ? 6 * size : 0)) / 2), scale);
      }
      // Center the crosshair on the same face pixel the menu hit-tests.
      if (data.tab==='radio' && data.warningLights) {
        const u=Math.max(1,Math.round(W/72));
        for (let s=0;s<warningPositions.length;s++) {
          const level=(data.warningLights>>>(2*s))&3;
          if (!level) continue;
          const [fx,fy]=warningPositions[s], x=Math.round(fx*(W-3*u)),y=Math.round(fy*(H-3*u));
          ink(30,16,26); box(x,y,3*u,3*u);
          const color=[0,0xffbd56,0xff854b,0xff445e][level];
          ink(...rgbOf(color)); box(x+u,y,u,3*u); box(x,y+u,3*u,u);
        }
      }
      if (at && !data.overlayCursor) {
        const u = Math.max(1, Math.round(W / 160)), x = Math.round(px(at.x)), y = Math.round(py(at.y));
        wristCrosshair(0, (c, r, w, h, color) => ink(...rgbOf(color)).box(x + c * u, y + r * u, w * u, h * u));
      }
    },
    act({ event: e, screen = WRIST_EVENTS }) {
      if (e.is('move') || e.is('draw')) {
        at = share(e, screen);
        const hit = wristHit(buttons, at);
        if (hit && hit.id !== hovered) hover(buttons.indexOf(hit));
        hovered = hit?.id ?? null;
      }
      else if (e.is('touch')) { at = share(e, screen); down = wristHit(buttons, at)?.id ?? null; }
      else if (e.is('lift')) { const hit = wristHit(buttons, share(e, screen)); if (down && hit?.id === down) press(down); down = null; }
    },
  };
}
// The page's pointer, a share of the face (-1 to 1, y up) or null for off it, said to the piece as an AC pointer event named `name` ('move', 'touch', 'lift').
export function wristPointer(piece, name, at, screen = WRIST_EVENTS) {
  const x = at ? ((at.x + 1) / 2) * screen.width : -1, y = at ? ((1 - at.y) / 2) * screen.height : -1;
  piece.act({ event: pointerEvent(name, x, y), screen });
}
// The piece painted on a fresh grid `cols` wide. → { cols, rows, pixels }, as wristPixels gives.
export function wristPiecePixels(piece, cols) {
  const rows = screenRows(cols), g = painter(cols, rows);
  piece.paint({ ...g, screen: g.screen });
  return { cols, rows, pixels: g.screen.pixels };
}
// 📺 A face losing its signal (2026-12-06, @jeffrey: "ur radio screen should skizz out on connection / reload"): bands of rows torn sideways, the picture rolled up its own height, rows dropped to dark, a dark bar going down it, red pulled off to one side, and static. `amount` 0 to 1; it is another one thirty times a second. `mild` (motion reduced): the static alone, thin, four times a second. → new pixels; the ones given are left as they were (a piece's own surface is painted once and shown many times). The static is dashes, not single pixels: the view makes a face of runs of one colour (gridModel), and a face of specks is a hundred thousand of them.
export function wristSkizz(pixels, cols, rows, amount, now, mild = false) {
  const a = Math.max(0, Math.min(1, amount)), out = new Uint8ClampedArray(pixels.length), frame = Math.floor(now / (mild ? 250 : 33));
  const hash = (n, m = 0) => { let h = (Math.imul(n | 0, 374761393) + Math.imul(m | 0, 668265263) + Math.imul(frame, 2246822519)) | 0; h = Math.imul(h ^ (h >>> 13), 1274126177); return ((h ^ (h >>> 16)) >>> 0) / 4294967296; };
  if (mild) out.set(pixels);
  else {
    const band = Math.max(2, Math.round(rows / 14)), roll = hash(1) < a * .45 ? Math.floor(hash(2) * rows * a * .6) : 0;
    const bar = ((frame * 33 / 800) % 1) * 1.3 - .15, split = Math.round(cols * .02 * a);
    for (let j = 0; j < rows; j++) {
      const b = Math.floor(j / band), from = (j + roll) % rows, at = j * cols * 4;
      if (hash(b * 3 + (j % band > band / 2), 3) < a * .16) { for (let i = 0; i < cols; i++) { out[at + i * 4] = 6; out[at + i * 4 + 1] = 8; out[at + i * 4 + 2] = 14; out[at + i * 4 + 3] = 255; } continue; }
      const tear = hash(b, 4) < a * .7 ? Math.round((hash(b, 5) - .5) * cols * .5 * a) : 0;
      const dim = Math.abs(j / rows - bar) < .07 ? 1 - .65 * a : 1;
      for (let i = 0; i < cols; i++) {
        const x = ((i + tear) % cols + cols) % cols, k = (from * cols + x) * 4, r = (from * cols + ((x + split) % cols)) * 4, o = at + i * 4;
        out[o] = pixels[r] * dim; out[o + 1] = pixels[k + 1] * dim; out[o + 2] = pixels[k + 2] * dim; out[o + 3] = 255;
      }
    }
  }
  const unit = Math.max(1, Math.round(cols / 128)), dashes = Math.round(a * (mild ? 40 : 260));
  for (let n = 0; n < dashes; n++) {
    const i0 = Math.floor(hash(n, 6) * cols), j0 = Math.floor(hash(n, 7) * rows), long = unit * (1 + Math.floor(hash(n, 8) * 6)), v = mild ? 120 : 40 + hash(n, 9) * 215;
    for (let j = j0; j < Math.min(rows, j0 + unit); j++) for (let i = i0; i < Math.min(cols, i0 + long); i++) {
      const o = (j * cols + i) * 4;
      if (mild) { out[o] = (out[o] + v) >> 1; out[o + 1] = (out[o + 1] + v) >> 1; out[o + 2] = (out[o + 2] + v) >> 1; }
      else out[o] = out[o + 1] = out[o + 2] = v;
    }
  }
  return out;
}
// Where the eye stands to read it: straight out from the face.
export const wristEye = (pose, far = WRIST.eye) => ({ x: pose.x + pose.n[0] * far, y: pose.y + pose.n[1] * far, z: pose.z + pose.n[2] * far });
// How many times the lens must close, from WRIST.eye off, for the face to
// take `fill` of the picture each way: `sx` and `sy` are the projector's
// scales (a point one metre to a side at one metre is sx from the middle).
export const wristZoom = (sx, sy, fill = WRIST.fill, far = WRIST.eye) => Math.max(1, (fill * far) / Math.max((WRIST.w / 2) * sx, (WRIST.h / 2) * sy));
// The grid and the step rate for a wrist screen `distance` metres from the
// eye, through a lens closed `zoom` times: a standing screen's tiers, for a
// screen this wide. `cols` is the grid it has now (held a little past a
// tier's edge, as a standing screen's is).
export function wristDetail(distance, zoom = 1, cols = 0) {
  return screenDetail(((distance / Math.max(0.01, zoom)) * SCREEN_SPAN) / WRIST.w, { cols });
}

// Digits three squares wide and five tall, a row a number, the left square its high bit.
export const TINY_DIGITS = [[7, 5, 5, 5, 7], [2, 6, 2, 2, 7], [7, 1, 7, 4, 7], [7, 1, 7, 1, 7], [5, 5, 7, 1, 1], [7, 4, 7, 1, 7], [7, 4, 7, 5, 7], [7, 1, 1, 1, 1], [7, 5, 7, 5, 7], [7, 5, 7, 1, 7]];
const GROUND = 0x10203a, TRACK = 0x24365a, PALE = 0xdff3ff, RED = 0xff3b3b;
// The face's pixels, RGBA, on a grid `cols` by `rows`. Everything is placed
// by its share of the face and not by a count of pixels, so the same face is
// a smudge on sixteen columns and sharp on two hundred.
//   { kind: 'clock', h, m, s, colon, rec, ink }: the time, a bar for the seconds; `rec`: a red light, top left (its deck is out)
//   { kind: 'tape', dots: [{ x, y, ink, big }], progress, rec }: a map from above, x and y from -1 to 1 (y up), and how far through the tape it is
// Never all dark: its ground is a lit blue, so a face with nothing on it is still seen to be a screen.
export function paintWrist(pixels, cols, rows, face = {}) {
  const put = (i, j, ink) => { const k = (j * cols + i) * 4; pixels[k] = (ink >> 16) & 255; pixels[k + 1] = (ink >> 8) & 255; pixels[k + 2] = ink & 255; pixels[k + 3] = 255; };
  for (let j = 0; j < rows; j++) for (let i = 0; i < cols; i++) put(i, j, GROUND);
  // (A rectangle given as shares of the face, never thinner than one pixel. Both its edges go to the nearest line of the grid, so two that meet on the face meet on the grid.)
  const block = (u0, v0, u1, v1, ink) => {
    const i0 = Math.max(0, Math.min(cols - 1, Math.round(u0 * cols))), j0 = Math.max(0, Math.min(rows - 1, Math.round(v0 * rows)));
    const i1 = Math.max(i0 + 1, Math.min(cols, Math.round(u1 * cols))), j1 = Math.max(j0 + 1, Math.min(rows, Math.round(v1 * rows)));
    for (let j = j0; j < j1; j++) for (let i = i0; i < i1; i++) put(i, j, ink);
  };
  const bar = (share, ink) => { block(0.06, 0.84, 0.94, 0.92, TRACK); if (share > 0) block(0.06, 0.84, 0.06 + 0.88 * Math.min(1, share), 0.92, ink); };
  if (face.kind === 'tape') {
    for (const d of face.dots || []) {
      if (!(Math.abs(d.x) <= 1 && Math.abs(d.y) <= 1)) continue;
      const u = 0.5 + d.x * 0.5 * (rows / cols) * 0.84, v = 0.42 - d.y * 0.36, r = d.big ? 0.05 : 0.032; // (the map is square: as wide as the face is tall)
      const cell=Math.max(1,Math.round(rows/96));
      if (d.icon && mapIconSquares(d.icon,d.ink,(col,row,ink)=>{
        const x=Math.round(u*cols)+(col-4)*cell, y=Math.round(v*rows)+(row-4)*cell;
        block(x/cols,y/rows,(x+cell)/cols,(y+cell)/rows,ink);
      })) continue;
      block(u - r * (rows / cols), v - r, u + r * (rows / cols), v + r, d.ink ?? PALE);
    }
    bar(face.progress || 0, RED);
  } else {
    const ink = face.ink ?? PALE, h = Math.floor(face.h || 0) % 24, m = Math.floor(face.m || 0) % 60;
    // Four digits and the two dots between: seventeen squares across (3 1 3 1 1 1 3 1 3), five down.
    const cells = [[0, Math.floor(h / 10)], [4, h % 10], [10, Math.floor(m / 10)], [14, m % 10]], U0 = 0.1, UW = 0.8 / 17, V0 = 0.16, VH = 0.56 / 5;
    for (const [at, digit] of cells) for (let r = 0; r < 5; r++) for (let c = 0; c < 3; c++)
      if ((TINY_DIGITS[digit][r] >> (2 - c)) & 1) block(U0 + (at + c) * UW, V0 + r * VH, U0 + (at + c + 1) * UW, V0 + (r + 1) * VH, ink);
    if (face.colon !== false) for (const r of [1, 3]) block(U0 + 8 * UW, V0 + r * VH, U0 + 9 * UW, V0 + (r + 1) * VH, ink);
    bar((face.s || 0) / 60, 0x7dff7a);
  }
  if (face.rec) block(0.05, 0.06, 0.05 + 0.07 * (rows / cols) * 1.6, 0.06 + 0.07 * 1.6, RED);
  return pixels;
}
// A fresh face's pixels on the grid `cols` wide.
export function wristPixels(cols, face) {
  const rows = screenRows(cols);
  return { cols, rows, pixels: paintWrist(new Uint8ClampedArray(cols * rows * 4), cols, rows, face) };
}
// One moment of a tape as the map's dots: `snap` is what the room said then
// (its `players`, by seat, and its `heads`: [id, x, y, z, yaw]), `centre`
// where the map's middle is (the wearer, as it fell), `span` how many metres
// from the middle its edge is, and `colorOf` a seat's colour. The wearer's
// own dot is the larger. What is past the edge is left off.
export function tapeDots(snap, centre, { span = 16, colorOf = () => PALE, seat = -1 } = {}) {
  const dots = [];
  if (!snap || !centre) return dots;
  const at = (x, z) => ({ x: (x - centre.x) / span, y: (z - centre.z) / span });
  const contacts=trainerRows(snap).concat(groundContacts(snap.drones,centre.y<0 ? snap.officePatrol : null,snap.beyond));
  for (const [,x,,z,,kind='head'] of contacts) {
    const d=at(x,z);
    if (Math.abs(d.x)>1 || Math.abs(d.y)>1) continue;
    const icon=isSchemeDrone(kind) ? 'drone' : kind==='brass-molar' ? 'tooth' : kind;
    dots.push({...d,icon,ink:isThreat(kind,snap.training) ? RED : 0xaab6bd});
  }
  (snap.players || []).forEach((p, i) => {
    if (!p || p.alive === false || !Number.isFinite(p.x) || !Number.isFinite(p.z)) return;
    const d = at(p.x, p.z);
    if (Math.abs(d.x) <= 1 && Math.abs(d.y) <= 1) dots.push({ ...d, ink: colorOf(i), big: i === seat });
  });
  return dots;
}

// 📼 The tape on the face itself. The card draws one picture a frame, from
// one list of triangles already put where they go in that picture (project.mjs
// writes them: x and y from -1 to 1, a depth from 0 to 1, a colour). So a
// second world is shown inside the first as the face cam is (view.mjs): it is
// drawn by a camera of its own into the end of the same list, and those
// triangles are then taken back out, cut to that camera's own square, and put
// down again inside the four corners the face has in the main picture.

// The face's four corners in the world, a hair proud of its glass, in the
// order they are seen from in front of it: top left, top right, bottom right,
// bottom left (a model that faces -z has its +x at the left of whoever looks
// at it; turned as project.mjs draw turns it, pitch and then yaw).
export function wristCorners(pose, proud = 0.0015) {
  const cp = Math.cos(pose.pitch), sp = Math.sin(pose.pitch), cy = Math.cos(pose.yaw), sy = Math.sin(pose.yaw);
  return [[1, 1], [-1, 1], [-1, -1], [1, -1]].map(([sx, sv]) => {
    const lx = (sx * WRIST.w * (pose.scale || 1)) / 2, ly = (sv * WRIST.h * (pose.scale || 1)) / 2, lz = -proud, py = ly * cp - lz * sp, pz = ly * sp + lz * cp;
    return [pose.x + lx * cy + pz * sy, pose.y + py, pose.z - lx * sy + pz * cy];
  });
}
// Where a tape's own camera stands and what it looks at: behind the body the
// tape follows (`me`: x, y its eye, z, yaw and pitch in degrees), `boom`
// metres off and a little over it, swung `orbit` degrees round it. Straight
// behind, it looks where the body looks; swung round, at the body.
export function tapeCamera(me, { orbit = 0, boom = 3.2 } = {}) {
  const y = (me.yaw * Math.PI) / 180, p = ((me.pitch || 0) * Math.PI) / 180, dir = { x: Math.sin(y) * Math.cos(p), y: Math.sin(p), z: Math.cos(y) * Math.cos(p) };
  const a = (orbit * Math.PI) / 180, back = { x: -dir.x * Math.cos(a) - dir.z * Math.sin(a), y: -dir.y + 0.22, z: dir.x * Math.sin(a) - dir.z * Math.cos(a) }, l = Math.hypot(back.x, back.y, back.z) || 1;
  const eye = { x: me.x + (back.x / l) * boom, y: Math.max(me.y - 1.2, me.y + (back.y / l) * boom), z: me.z + (back.z / l) * boom }, on = Math.max(0, 1 - Math.abs(orbit) / 45) * 6;
  return { eye, aim: { x: me.x + dir.x * on, y: me.y - 0.25 + dir.y * on, z: me.z + dir.z * on } };
}
export function wristFilmAt(frames, tick) {
  if (!frames?.length || tick < frames[0].tick || tick > frames.at(-1).tick + 8) return null;
  let lo = 0, hi = frames.length;
  while (lo + 1 < hi) {
    const mid = (lo + hi) >>> 1;
    if (frames[mid].tick <= tick) lo = mid;
    else hi = mid;
  }
  return tick - frames[lo].tick <= 8 ? frames[lo] : null;
}
// The live wrist camera circles the wearer at chest height. Its bearing is
// relative to the room so turning the body leaves the swing continuous.
export function wristOrbitCamera(me, angle) {
  const aim = { x: me.x, y: me.y - 0.55, z: me.z };
  const eye = { x: me.x - Math.sin(angle) * 3.2, y: me.y + 0.5, z: me.z - Math.cos(angle) * 3.2 };
  return { eye, aim };
}
// The triangles `start` to `end` of the list `v` (eighteen numbers each: three
// corners of x, y, depth, red, green, blue), which a camera of its own has
// just drawn, are taken out, cut to that camera's square and written back
// from `start` inside `quad`: the face's corners in the main picture, in
// wristCorners' order, each { x, y, near, far } with `near` and `far` the
// depths of a thin layer just in front of the face there. Returns how many
// triangles the list now holds; never more than `max`.
//   Depth: the tape's own depths (a - b / metres, as its camera wrote them)
//   are spread again from `from` metres to `to` and squeezed into that layer,
//   so the tape is in order within itself, lies on the face, and is hidden by
//   whatever is nearer than the face (a hand before it). The layer is thin
//   and a depth has only so many steps: where two things of the tape fall on
//   one step the later drawn wins, so they are written far ones first.
//   `ground`: [r, g, b], laid over the whole face first, behind everything
//   (the tape's sky). `lift`: added to each green, which tells the card these
//   are a screen's pixels (project.mjs). `most`: how many triangles are
//   taken; the rest are dropped.
// (Its working room is kept between calls, grown and never let go, so a tape on the wrist makes no garbage frame after frame: 2026-11-30.)
const inset = { src: new Float32Array(0), order: new Uint32Array(0), key: new Float32Array(0), P: new Float64Array(6 * 12), Q: new Float64Array(6 * 12) };
export function insetTriangles(v, start, end, max, quad, { a = 1, b = 0.05, from = 0.6, to = 600, ground = null, lift = 0, most = 20000 } = {}) {
  const n = Math.max(0, Math.min(end - start, most));
  if (inset.src.length < n * 18) { inset.src = new Float32Array(Math.ceil(n * 1.5) * 18); inset.order = new Uint32Array(Math.ceil(n * 1.5)); inset.key = new Float32Array(Math.ceil(n * 1.5)); }
  const src = inset.src;
  src.set(v.subarray(start * 18, (start + n) * 18));
  const [TL, TR, BR, BL] = quad, A = to / (to - from), B = (to * from) / (to - from);
  let count = start;
  const corner = (x, y, depth, r, g, bl) => {
    const s = (x + 1) / 2, t = (y + 1) / 2, w0 = (1 - s) * (1 - t), w1 = s * (1 - t), w2 = s * t, w3 = (1 - s) * t, at = count * 18 + put * 6;
    const near = w0 * BL.near + w1 * BR.near + w2 * TR.near + w3 * TL.near, far = w0 * BL.far + w1 * BR.far + w2 * TR.far + w3 * TL.far;
    v[at] = w0 * BL.x + w1 * BR.x + w2 * TR.x + w3 * TL.x; v[at + 1] = w0 * BL.y + w1 * BR.y + w2 * TR.y + w3 * TL.y;
    v[at + 2] = near + (far - near) * Math.max(0, Math.min(1, depth));
    v[at + 3] = r; v[at + 4] = g < 3.5 ? g + lift : g; v[at + 5] = bl;
    put++;
  };
  let put = 0;
  if (ground) for (const three of [[[-1, -1], [1, -1], [1, 1]], [[-1, -1], [1, 1], [-1, 1]]]) {
    if (count >= max) return count;
    put = 0;
    for (const [x, y] of three) corner(x, y, 1, ground[0], ground[1], ground[2]);
    count++;
  }
  // Far ones first, by each triangle's farthest corner.
  const order = inset.order.subarray(0, n), key = inset.key;
  for (let i = 0; i < n; i++) { order[i] = i; key[i] = Math.max(src[i * 18 + 2], src[i * 18 + 8], src[i * 18 + 14]); }
  order.sort((p, q) => key[q] - key[p]);
  let P = inset.P, Q = inset.Q;
  for (let o = 0; o < n; o++) {
    const k = order[o] * 18;
    let m = 3, out = 0, all = true;
    // (All of it off one side of the square: nothing of it is in the picture. All of it inside: it is not cut.)
    for (let axis = 0; axis < 2 && !out; axis++) for (const side of [-1, 1]) {
      const c0 = src[k + axis] * side, c1 = src[k + 6 + axis] * side, c2 = src[k + 12 + axis] * side;
      if (c0 > 1 && c1 > 1 && c2 > 1) { out = 1; break; }
      if (c0 > 1 || c1 > 1 || c2 > 1) all = false;
    }
    if (out) continue;
    for (let i = 0; i < 18; i++) P[i] = src[k + i];
    if (!all) for (let axis = 0; axis < 2 && m >= 3; axis++) for (const side of [-1, 1]) {
      let q = 0;
      for (let i = 0; i < m; i++) {
        const f = i * 6, g = ((i + 1) % m) * 6, ca = P[f + axis] * side, cb = P[g + axis] * side;
        if (ca <= 1) { for (let c = 0; c < 6; c++) Q[q * 6 + c] = P[f + c]; q++; }
        if (ca <= 1 !== cb <= 1) { const t = (1 - ca) / (cb - ca); for (let c = 0; c < 6; c++) Q[q * 6 + c] = P[f + c] + (P[g + c] - P[f + c]) * t; q++; }
      }
      { const swap = P; P = Q; Q = swap; } m = q;
      if (m < 3) break;
    }
    for (let i = 1; i + 1 < m; i++) {
      if (count >= max) return count;
      put = 0;
      for (const c of [0, i, i + 1]) corner(P[c * 6], P[c * 6 + 1], A - (B * (a - P[c * 6 + 2])) / b, P[c * 6 + 3], P[c * 6 + 4], P[c * 6 + 5]);
      count++;
    }
  }
  return count;
}

// ⎋ What is never done for a tape (2026-11-30, @jeffrey: "the wrist screen
// doesnt work ... its all black around it ... i thought it would be like
// zooming into the player"). Until then a death's own tape still took the
// whole picture: the room was put away for the tape's, drawn small, and the
// dark painted round it, with a hand on a deck drawn in that dark; so the
// first tape anyone saw, and the only one seen without a key, was black all
// round. Every tape is worn now. What the page hands the view for a tape that
// has come to the moment `again` (null: none is playing), taken out by hand
// (`held`) or a death's own while its body is down:
//   replaying  always false: the room is never put away for a tape
//   worn       a tape is playing, on a wrist screen in the room
//   deckIn     the eye is to go in to that screen
export const tapePlan = (again, held = false, out = false) => ({ replaying: false, worn: again !== null, deckIn: !!(held || out || again !== null) });
// Where the wrist screen is when its wearer is down and there is no arm to
// wear it: it hangs in the air where the body fell, at the height of a chest,
// turned back and a little up, the way the eye is already looking at the
// place from. `me`: x, y (where its eye was), z and yaw in degrees;
// `eyeHeight` the body's. A pose as wristPose gives one.
export function fallenPose(me, eyeHeight = 1.7, now = 0) {
  const y = ((me.yaw || 0) * Math.PI) / 180, n = unit([-Math.sin(y), 0.3, -Math.cos(y)]), level = Math.hypot(n[0], n[2]);
  const at = [me.x, me.y - eyeHeight + 1.15 + Math.sin(now / 900) * 0.015, me.z];
  return { x: at[0], y: at[1], z: at[2], on: at, n, yaw: Math.atan2(-n[0], -n[2]), pitch: Math.atan2(n[1], level) };
}
// The way the eye goes in to the wrist: where it is `k` of the way (0 where
// it was, `from`; 1 standing off the face, wristEye). From behind the body
// (`third`) it goes straight in. Out of the body's own eye it does not: it
// first draws back out of the head, up and to the left behind the shoulder
// (`over`), so the body and its raised arm are seen, and then comes down over
// the shoulder to the wrist: one curve, with no cut in it. `me` is the body
// (x, y its eye, z, yaw in degrees).
export function wristPath(from, pose, k, { me = null, third = false } = {}) {
  const to = wristEye(pose), t = Math.max(0, Math.min(1, k));
  if (third || !me) return { x: from.x + (to.x - from.x) * t, y: from.y + (to.y - from.y) * t, z: from.z + (to.z - from.z) * t };
  const y = ((me.yaw || 0) * Math.PI) / 180, ahead = [Math.sin(y), Math.cos(y)], left = [Math.cos(y), -Math.sin(y)];
  const over = { x: me.x - ahead[0] * 1.5 + left[0] * 0.75, y: me.y + 0.65, z: me.z - ahead[1] * 1.5 + left[1] * 0.75 };
  const a = (1 - t) * (1 - t), b = 2 * (1 - t) * t, c = t * t;
  return { x: a * from.x + b * over.x + c * to.x, y: a * from.y + b * over.y + c * to.y, z: a * from.z + b * over.z + c * to.z };
}
// ⎋ Escape, in layers (2026-11-30, @jeffrey: "we hit escape once to go back
// to playing and esc again to prompt ... it sort of doubles the escape
// mechanism"). What one press of Escape (or B on a pad) is to do: with the
// deck out it only puts the deck away ('wrist'); a press that comes within
// `quiet` ms of that is the same press heard a second way, and does nothing
// ('spent'); any other is Escape as it was ('pass').
export const escapeStep = ({ deckOut = false, now = 0, stowedAt = -Infinity, quiet = 450 } = {}) => (deckOut ? 'wrist' : now - stowedAt < quiet ? 'spent' : 'pass');
