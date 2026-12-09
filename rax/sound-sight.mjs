// 👂 Sound sight (2026-12-06, @jeffrey: "when L2 in the drone is pressed can it
// also highlight sound sources / color them and when we are mousing over we can
// intensify them / like headphones on another user for example"). While a drone
// holds its lens (LT, Z, the right button), whatever makes a sound says where
// it is, here: each sound module calls `heard` as it sets its own voice, the
// view draws a ring at each place (view.mjs), and the one nearest the aim is
// louder in the mix while the rest step back.
// Closed, `heard` returns at its first line and nothing is kept.

// kind → [the ring's colour, its one word, what it is called under the aim]
export const KINDS = {
  phones: [0xff7ad9, 'phones', 'headphones'],
  radio: [0xffc14d, 'radio', 'radio'],
  board: [0x7de0ff, 'board', 'skateboard'],
  drone: [0xa7f070, 'drone', 'drone'],
  enemy: [0xff6b6b, 'enemy', 'enemy'],
  shot: [0xffffff, 'shot', 'gunfire'],
  sound: [0xd0d4e0, 'sound', 'sound'],
};
export const LIFT = 2.2, DUCK = 0.45; // the gain of the one aimed at, and of every other that has a gain to turn
const BRIEF = 700; // ms a one-shot (a round, a clack) stays marked after it sounds

let open = false, hover = null, hoverCan = false, marked = false, who = null;
const sources = new Map(); // id → { id, kind, x, y, z, level, owner, word, can, until }: `until` 0 for what is said again each frame
const buses = new Map(); // id → { node, at }: a gain a voice plays through, for the lift and the duck

const finite = p => p && Number.isFinite(p.x) && Number.isFinite(p.y) && Number.isFinite(p.z);
const clock = () => globalThis.performance?.now?.() ?? Date.now();

// Once a frame, before the sounds are set. `on`: the lens is held in a drone.
// `names`: seat → what that body is called. → whether it is open.
export function sightFrame(on, names = null, now = clock()) {
  on = !!on;
  if (!on && !open) return false;
  who = names;
  if (!on) { open = false; hover = null; hoverCan = false; sources.clear(); level(); return false; }
  open = true;
  for (const [id, s] of sources) if (!(s.until > now)) sources.delete(id); // (what lasts is said again this frame)
  if (!marked) { hover = null; hoverCan = false; } // (no picture drew the marks last frame: nothing is aimed at)
  marked = false;
  level();
  return true;
}
export const sightOpen = () => open;

// A sound, from the module that makes it. `id` null: a one-shot, known by where
// it is (two at one spot are one mark, and the first to name its kind names it).
// `owner`: a seat, or a name. `can`: its gain can be turned (it has a bus, or is a held tone).
export function heard(id, kind, place, loud = 1, { owner = null, word = '', can = false, now = clock() } = {}) {
  if (!open || !finite(place)) return;
  const brief = id == null;
  if (brief) id = '~' + Math.round(place.x * 2) + ',' + Math.round(place.y * 2) + ',' + Math.round(place.z * 2);
  loud = Number.isFinite(loud) ? Math.max(0, Math.min(1, loud)) : 0;
  const was = sources.get(id);
  if (was) {
    Object.assign(was, { x: place.x, y: place.y, z: place.z, level: Math.max(was.level, loud), can: was.can || can, until: brief ? now + BRIEF : was.until });
    if (word) was.word = word;
    if (was.kind === 'sound') was.kind = kind;
    return;
  }
  sources.set(id, { id, kind: KINDS[kind] ? kind : 'sound', x: place.x, y: place.y, z: place.z, level: loud, owner, word, can, until: brief ? now + BRIEF : 0 });
}

// Every body in headphones: nothing of theirs is in this page's mix (their radio is in their ears alone), so it is a mark and a name only.
export function heardBodies(players = [], self = -1) {
  if (!open) return;
  for (let i = 0; i < players.length; i++) {
    const p = players[i];
    if (i !== self && p?.alive && p.phones) heard('phones:' + i, 'phones', p, .25 + .75 * Math.min(1, (p.loud || 0) / 100), { owner: i });
  }
}

export const sightSources = () => [...sources.values()];
export const sightHover = () => hover;

// What a source is called under the aim: "@handle · headphones".
export function sightName(s) {
  const owner = typeof s.owner === 'number' ? who?.(s.owner) || 'player ' + (s.owner + 1) : s.owner;
  return [owner, s.word || KINDS[s.kind][2]].filter(Boolean).join(": ");
}

// A source's own beat, the same every frame (from its id, not from where it is on the screen, which moves as the lens zooms).
const phaseOf = (id) => { let h = 0; for (const ch of String(id)) h = (h * 31 + ch.charCodeAt(0)) | 0; return ((h >>> 0) % 6283) / 1000; };

// The one nearest the aim, of marks { id, x, y } in screen pixels, within `reach` of it: its id, or null.
export function pickSource(marks, aim = { x: 0, y: 0 }, reach = Infinity) {
  let best = null, least = reach;
  for (const m of marks) {
    const d = Math.hypot(m.x - aim.x, m.y - aim.y);
    if (d <= least) { least = d; best = m.id; }
  }
  return best;
}

// Where each source is on the screen, for the view: `project(x, y, z)` → { x, y } in -1..1 (or null behind the eye),
// W × H the picture, `unit` a HUD pixel, `aim` the reticle or the pointer in pixels from the middle (y up),
// `taken` the HUD's own boxes (from the top left), which no mark is drawn over. The aimed-at one is `hot`, and is kept as the hover.
export function sightMarks(project, W, H, unit = 1, aim = { x: 0, y: 0 }, taken = []) {
  const marks = [];
  for (const s of sources.values()) {
    const at = project(s.x, s.y, s.z);
    if (!at || Math.abs(at.x) > 1 || Math.abs(at.y) > 1) continue;
    // (Not rounded to the HUD's pixels: a mark goes where its source is, smoothly, as the lens zooms and turns.)
    const x = at.x * W / 2, y = at.y * H / 2, px = W / 2 + x, py = H / 2 - y;
    if (taken.some(r => r.w && r.h && px >= r.x && py >= r.y && px < r.x + r.w && py < r.y + r.h)) continue;
    const [ink, tag] = KINDS[s.kind];
    marks.push({ id: s.id, x, y, r: (3 + 6 * s.level) * unit, ink, tag, level: s.level, can: s.can, name: '', hot: false, phase: phaseOf(s.id) });
  }
  hover = pickSource(marks, aim, Math.max(24 * unit, Math.min(W, H) * .14));
  const hot = marks.find(m => m.id === hover);
  if (hot) { hot.hot = true; hot.name = sightName(sources.get(hot.id)); }
  hoverCan = !!hot?.can; marked = true;
  return marks;
}

// How much louder or quieter a source is than itself: the aimed-at one up, the rest down, and all as they were with
// nothing aimed at, or with the aim on something that has no gain to turn (a body's headphones).
export function sightMix(id) {
  if (!open || !hover || !hoverCan) return 1;
  return id === hover ? LIFT : DUCK;
}

// A gain for one voice to play through on its way to `out`, kept by its id; `sightDrop` when the voice is let go.
export function sightBus(audio, id, out) {
  const node = audio.createGain();
  node.gain.value = 1;
  node.connect(out);
  buses.set(id, { node, at: 1 });
  return node;
}
export function sightDrop(id) { buses.delete(id); }

// (Only a gain that has changed is set: nothing is asked of the mixer while the sight is closed.)
function level() {
  for (const [id, b] of buses) {
    const want = sightMix(id);
    if (want === b.at) continue;
    b.at = want;
    const t = b.node.context?.currentTime;
    if (Number.isFinite(t)) b.node.gain.setTargetAtTime(want, t, .08);
    else b.node.gain.value = want;
  }
}
